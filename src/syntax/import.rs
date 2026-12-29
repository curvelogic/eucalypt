//! Import analysis.
//!
//! We analyse imports at the AST stage so we can get binding right on
//! desugar into core syntax.
#[cfg(not(target_arch = "wasm32"))]
use crate::driver::source::ParsedAst;
use crate::syntax::error::SyntaxError;
use crate::syntax::input::Input;
use crate::syntax::rowan::kind::{SyntaxKind, SyntaxNode};
use petgraph::algo;
use petgraph::graph::Graph;
use petgraph::graph::NodeIndex;
use petgraph::visit::{Bfs, Walker};
use std::collections::HashMap;
use std::str::FromStr;
use thiserror::Error;

/// What each import names, by the id of the file it is written in and the
/// import as written there: one relative path may name a different file in
/// each file that imports it.
pub type ResolvedImports = HashMap<(usize, Input), Input>;

/// Analyse and load an import graph
pub struct ImportGraph {
    /// Import analysis
    graph: Graph<Input, ()>,
}

impl Default for ImportGraph {
    fn default() -> Self {
        ImportGraph {
            graph: Graph::new(),
        }
    }
}

impl ImportGraph {
    /// Scrape import `Input`s from a Rowan AST without registering them in
    /// the graph. The caller finds what each names (see
    /// [`ResolvedImports`]) before registering it.
    #[cfg(not(target_arch = "wasm32"))]
    pub fn scrape_rowan_ast_imports(ast: &ParsedAst) -> Result<Vec<Input>, ImportError> {
        let mut imports = Vec::new();
        read_rowan_ast_imports(ast, &mut imports)?;
        Ok(imports)
    }

    /// Register a set of (already-resolved) import `Input`s for a source
    /// input in the graph, and return them for further loading.
    pub fn register_imports(
        &mut self,
        input: Input,
        imports: Vec<Input>,
    ) -> Result<Vec<Input>, ImportError> {
        let source_node = self.encounter_input(input);

        for i in &imports {
            let target_node = self.encounter_input(i.clone());
            self.graph.add_edge(source_node, target_node, ());
        }
        Ok(imports)
    }

    /// Add a input to the graph for a file which cannot import others
    /// (e.g. data formats like YAML, JSON...)
    pub fn add_leaf(&mut self, input: Input) -> Result<(), ImportError> {
        self.encounter_input(input);
        Ok(())
    }

    /// Check for cycles in the import graph
    pub fn check_for_cycles(&self) -> Result<(), ImportError> {
        match algo::toposort(&self.graph, None) {
            Ok(_) => Ok(()),
            Err(c) => Err(ImportError::Cycle(Box::new(
                self.graph[c.node_id()].clone(),
            ))),
        }
    }

    /// Retrieve all locators contributing to a translation unit
    pub fn unit_inputs(&self, input: &Input) -> Result<Vec<&Input>, ImportError> {
        if let Some(i) = self.find_index(input) {
            Ok(Bfs::new(&self.graph, i)
                .iter(&self.graph)
                .map(|id| &self.graph[id])
                .collect())
        } else {
            Err(ImportError::UnknownInput(Box::new(input.clone())))
        }
    }

    /// Find the node index for the specified input.
    ///
    /// Two inputs with the same locator (file path / URL) and format but
    /// different names are the same graph node.
    fn find_index(&self, input: &Input) -> Option<NodeIndex> {
        self.graph
            .node_indices()
            .find(|&i| self.graph[i].same_content(input))
    }

    /// Add an input to the graph if it isn't already there and return
    /// the node index.  Deduplication is by content, so `lens=lens.eu`
    /// and `optics=lens.eu` resolve to the same node.
    fn encounter_input(&mut self, input: Input) -> NodeIndex {
        match self.find_index(&input) {
            Some(i) => i,
            None => self.graph.add_node(input),
        }
    }

    /// Reference to the petgraph Graph itself
    pub fn graph(&self) -> &Graph<Input, ()> {
        &self.graph
    }
}

/// An error in reading, loading or analysing the import graph.
#[derive(PartialEq, Debug, Clone, Error, Eq)]
pub enum ImportError {
    #[error("bad import syntax")]
    ImportSyntax(#[from] SyntaxError),
    #[error("load failure in test")]
    LoadFailure(),
    #[error("detected cycle involving {0}")]
    Cycle(Box<Input>),
    #[error("unknown input {0}")]
    UnknownInput(Box<Input>),
    #[error("git imports require a commit SHA for reproducibility")]
    GitImportMissingCommit,
    #[error("git import block is missing required field: {0}")]
    GitImportMissingField(String),
}

/// Read all imports specified in the Rowan AST and add them to imports
#[cfg(not(target_arch = "wasm32"))]
fn read_rowan_ast_imports(ast: &ParsedAst, imports: &mut Vec<Input>) -> Result<(), ImportError> {
    use rowan::ast::AstNode;
    match ast {
        ParsedAst::Unit(unit) => read_imports(unit.syntax(), imports),
        ParsedAst::Soup(soup) => read_imports(soup.syntax(), imports),
    }
}

/// Scrape the imports a parsed unit or expression declares, without
/// registering them in any graph. Available on every target: the WASM
/// pipeline, which has no `ParsedAst`, uses it to find the embedded libraries
/// a unit imports.
pub fn scrape_imports(syntax: &SyntaxNode) -> Result<Vec<Input>, ImportError> {
    let mut imports = Vec::new();
    read_imports(syntax, &mut imports)?;
    Ok(imports)
}

/// Read the imports in the metadata of every unit, block and declaration at or
/// below `syntax`. A key called `import` anywhere else is ordinary data.
fn read_imports(syntax: &SyntaxNode, imports: &mut Vec<Input>) -> Result<(), ImportError> {
    use crate::syntax::rowan::ast::{BlockMetadata, DeclarationMetadata, HasSoup};
    use rowan::ast::AstNode;

    for node in syntax.descendants() {
        let soup = match node.kind() {
            SyntaxKind::DECL_META => DeclarationMetadata::cast(node).and_then(|m| m.soup()),
            SyntaxKind::BLOCK_META => BlockMetadata::cast(node).and_then(|m| m.soup()),
            _ => None,
        };
        if let Some(soup) = soup {
            read_metadata_imports(&soup, imports)?;
        }
    }
    Ok(())
}

/// Read the `import` key of a metadata block.
fn read_metadata_imports(
    soup: &crate::syntax::rowan::ast::Soup,
    imports: &mut Vec<Input>,
) -> Result<(), ImportError> {
    use crate::syntax::rowan::ast::{AstToken, DeclarationKind, Element, HasSoup};

    let mut elements = soup.elements();
    let (Some(element), None) = (elements.next(), elements.next()) else {
        // Metadata that has to be evaluated declares no imports.
        return Ok(());
    };
    match element {
        Element::Block(block) => {
            for decl in block.declarations() {
                let is_import = decl.head().is_some_and(|head| {
                    matches!(head.classify_declaration(),
                        DeclarationKind::Property(prop) if prop.text() == "import")
                });
                if let Some(value) = decl.body().filter(|_| is_import).and_then(|b| b.soup()) {
                    scrape_rowan_imports(&value, imports)?;
                }
            }
            Ok(())
        }
        Element::ParenExpr(paren) => match paren.soup() {
            Some(soup) => read_metadata_imports(&soup, imports),
            None => Ok(()),
        },
        _ => Ok(()),
    }
}

/// Extract import values from a Rowan soup
fn scrape_rowan_imports(
    soup: &crate::syntax::rowan::ast::Soup,
    imports: &mut Vec<Input>,
) -> Result<(), ImportError> {
    use crate::syntax::rowan::ast::Element;

    for element in soup.elements() {
        match element {
            Element::Lit(literal) => {
                if let Some(crate::syntax::rowan::ast::LiteralValue::Str(s)) = literal.value() {
                    if let Some(import_str) = s.value() {
                        match Input::from_str(import_str) {
                            Ok(input) => {
                                imports.push(input);
                            }
                            Err(e) => {
                                return Err(ImportError::ImportSyntax(e));
                            }
                        }
                    }
                }
            }
            Element::Block(block) => {
                // Try to parse as a git import block: { git: "url", commit: "sha", import: "path" }
                if let Some(input) = parse_git_import_block(&block)? {
                    imports.push(input);
                }
            }
            Element::List(list) => {
                // Handle list of imports
                for item in list.items() {
                    scrape_rowan_imports(&item, imports)?;
                }
            }
            _ => {
                // Other elements might contain imports recursively
            }
        }
    }
    Ok(())
}

/// Parse a block element as a git import descriptor.
///
/// Looks for `git`, `commit`, and `import` string-valued keys. Returns
/// `None` if the block does not contain a `git` key (so it is not a git
/// import). Returns an error if the block has a `git` key but is missing
/// the mandatory `commit` field.
fn parse_git_import_block(
    block: &crate::syntax::rowan::ast::Block,
) -> Result<Option<Input>, ImportError> {
    use crate::syntax::input::Locator;
    use crate::syntax::rowan::ast::{AstToken, DeclarationKind, HasSoup};

    let mut url: Option<String> = None;
    let mut commit: Option<String> = None;
    let mut path: Option<String> = None;

    for decl in block.declarations() {
        let Some(head) = decl.head() else {
            continue;
        };
        if let DeclarationKind::Property(prop) = head.classify_declaration() {
            let key = prop.text();
            let value = decl
                .body()
                .and_then(|b| b.soup())
                .and_then(|s| extract_first_string_from_soup(&s));

            match key {
                "git" => {
                    url = value;
                }
                "commit" => {
                    commit = value;
                }
                "import" => {
                    path = value;
                }
                _ => {}
            }
        }
    }

    // If there is no `git` key, this is not a git import block — ignore it.
    let url = match url {
        Some(u) => u,
        None => return Ok(None),
    };

    let commit = commit.ok_or(ImportError::GitImportMissingCommit)?;
    let path = path.ok_or_else(|| ImportError::GitImportMissingField("import path".to_string()))?;

    // A git import can be namespaced the same way a plain filesystem import
    // can, by prefixing the repository-relative path with `name=`:
    //   { git: "...", commit: "...", import: "x=lib/xml.eu" }
    // binds the imported file's declarations under `x.` rather than
    // splicing them directly into scope.
    let (name, path) = crate::syntax::input::split_name_prefix(&path);
    let path = path.to_string();

    let input = Input::from(Locator::Git { url, commit, path });
    Ok(Some(match name {
        Some(n) => input.with_name(&n),
        None => input,
    }))
}

/// Extract the text value of the first string literal found in a soup.
fn extract_first_string_from_soup(soup: &crate::syntax::rowan::ast::Soup) -> Option<String> {
    use crate::syntax::rowan::ast::Element;

    for element in soup.elements() {
        if let Element::Lit(lit) = element {
            if let Some(val) = lit.value() {
                if let Some(s) = val.string_value() {
                    return Some(s.to_string());
                }
            }
        }
    }
    None
}

#[cfg(test)]
pub mod test {
    use super::*;
    use crate::syntax::input::Locator;

    #[test]
    pub fn test_import_graph_basic() {
        let mut g = ImportGraph::default();

        // Test adding a leaf (data file)
        let input = Input::from(Locator::Resource("test.yaml".to_string()));
        g.add_leaf(input.clone()).unwrap();

        assert_eq!(g.graph().node_count(), 1);

        // Test that the input is found
        assert!(g.find_index(&input).is_some());
    }

    #[test]
    pub fn test_cycle_detection() {
        let g = ImportGraph::default();

        // Empty graph should have no cycles
        assert!(g.check_for_cycles().is_ok());
    }
}
