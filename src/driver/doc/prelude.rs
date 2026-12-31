//! The prelude reference: a page for each group of functions, a table of the
//! operators by precedence, and an index.
//!
//! The prelude itself says what goes where. The `doc-pages` list in its unit
//! metadata names the pages and the sections of each, in order, and the `##`
//! heading above a declaration names its section. Nothing here knows the name
//! of a page, a section or a function.

use std::collections::{HashMap, HashSet};
use std::fs;
use std::path::Path;

use super::extract::{
    block_value, collapse_whitespace, extract_block_text, metadata_unit_block, DocEntry, DocKind,
    OperatorInfo, OperatorPosition,
};
use super::signature::{capitalised, doc_signature, usage};
use crate::core::metadata::{
    CALL_PRECEDENCE, CATENATION_PRECEDENCE, DEFAULT_PRECEDENCE, LOOKUP_PRECEDENCE,
    PRECEDENCE_LEVELS,
};
use crate::core::metadata_keys as keys;
use crate::driver::error::EucalyptError;
use crate::syntax::rowan::ast::{self, Unit};

// ── Layout ───────────────────────────────────────────────────────────────────

/// A page of the reference, as `doc-pages` in the unit metadata describes it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Page {
    /// The name of its file, without `.md`
    name: String,
    title: String,
    /// What the index says of it
    about: String,
    /// The headings of its sections, in order
    sections: Vec<String>,
}

/// Read the `doc-pages` list from a unit's metadata.
pub fn extract_pages(unit: &Unit) -> Result<Vec<Page>, String> {
    let list = metadata_unit_block(unit)
        .and_then(|block| block_value(&block, keys::DOC_PAGES.name))
        .and_then(|soup| soup.unwrapped_singleton());
    let Some(ast::Element::List(list)) = list else {
        return Err("the unit metadata has no `doc-pages` list".to_string());
    };
    list.items()
        .map(|item| {
            let Some(ast::Element::Block(block)) = item.unwrapped_singleton() else {
                return Err("`doc-pages` has an item that is not a block".to_string());
            };
            let text = |key: &str| {
                extract_block_text(&block, key)
                    .ok_or_else(|| format!("a page in `doc-pages` has no `{key}`"))
            };
            let sections = match block_value(&block, "sections")
                .and_then(|soup| soup.unwrapped_singleton())
            {
                Some(ast::Element::List(list)) => list
                    .items()
                    .filter_map(|item| {
                        crate::core::desugar::literal::written_text(&item.unwrapped_singleton()?)
                    })
                    .collect(),
                _ => return Err("a page in `doc-pages` has no `sections` list".to_string()),
            };
            Ok(Page {
                name: text("page")?,
                title: text("title")?,
                about: text("about")?,
                sections,
            })
        })
        .collect()
}

/// A binding of the prelude with the section it belongs to.
struct Row<'a> {
    entry: &'a DocEntry,
    section: &'a str,
}

/// Every documented binding at any depth. A namespace at the top level is
/// introduced by its doc string and has no row of its own; a block within it
/// has a row and is followed by its members.
fn rows(entries: &[DocEntry]) -> Vec<Row<'_>> {
    fn members<'a>(children: &'a [DocEntry], section: &'a str, rows: &mut Vec<Row<'a>>) {
        for entry in children.iter().filter(|entry| entry.is_public()) {
            rows.push(Row { entry, section });
            members(&entry.children, section, rows);
        }
    }
    let mut rows = Vec::new();
    for entry in entries.iter().filter(|entry| entry.is_public()) {
        let section = entry.section.as_deref().unwrap_or_default();
        if entry.children.is_empty() {
            rows.push(Row { entry, section });
        } else {
            members(&entry.children, section, &mut rows);
        }
    }
    rows
}

/// The faults in how the prelude's declarations are laid out on pages.
pub fn layout_faults(entries: &[DocEntry], pages: &[Page]) -> Vec<String> {
    let rows = rows(entries);
    let used: HashSet<&str> = rows.iter().map(|row| row.section).collect();
    let mut faults = Vec::new();
    let mut listed: HashSet<&str> = HashSet::new();
    for page in pages {
        for section in &page.sections {
            if !listed.insert(section) {
                faults.push(format!("section \"{section}\" is listed twice"));
            }
            if !used.contains(section.as_str()) {
                faults.push(format!(
                    "section \"{section}\" of page `{}` has no declarations",
                    page.name
                ));
            }
        }
    }
    let mut reported: HashSet<&str> = HashSet::new();
    for row in &rows {
        if !listed.contains(row.section) && reported.insert(row.section) {
            faults.push(format!(
                "`{}` is under the heading \"{}\", which no page in `doc-pages` lists",
                row.entry.qualified_name(),
                row.section
            ));
        }
    }
    faults
}

// ── Tables ───────────────────────────────────────────────────────────────────

/// The doc string as a table cell: without its signature or its final full
/// stop, and on one line.
fn description(entry: &DocEntry) -> String {
    let doc = entry.doc.as_deref().unwrap_or_default();
    let text = collapse_whitespace(doc_signature(entry).map_or(doc, |s| s.rest));
    let text = capitalised(&text);
    let text = match text.strip_suffix('.') {
        Some(rest) if !rest.ends_with("etc") => rest,
        _ => &text,
    };
    escape_cell(text)
}

/// A pipe ends a table cell, in code too.
fn escape_cell(text: &str) -> String {
    text.replace('|', "\\|")
}

fn table(rows: &[&Row<'_>]) -> String {
    let mut lines = vec![
        "| Function | Description |".to_string(),
        "|----------|-------------|".to_string(),
    ];
    for row in rows {
        let entry = row.entry;
        let form = match (&entry.kind, &entry.namespace) {
            (DocKind::Operator(op), _) => op.form.clone(),
            (DocKind::Brackets, _) | (_, None) => usage(entry),
            (_, Some(namespace)) => format!("{namespace}.{}", usage(entry)),
        };
        lines.push(format!(
            "| `{}` | {} |",
            escape_cell(&form),
            description(entry)
        ));
    }
    lines.join("\n")
}

// ── Pages ────────────────────────────────────────────────────────────────────

/// The hand-written text for a place on a page, if there is any.
fn supplement(page: &str, slug: &str, dir: &Path) -> Option<String> {
    let text = fs::read_to_string(dir.join(page).join(format!("{slug}.md"))).ok()?;
    // A checkout on Windows may have changed the line endings
    let text = text.replace("\r\n", "\n");
    let text = text.trim();
    (!text.is_empty()).then(|| text.to_string())
}

/// The supplements in `dir` that no page takes in, as when a section has
/// been renamed.
pub fn unused_supplements(pages: &[Page], dir: &Path) -> Vec<String> {
    let mut used: HashSet<String> = ["index/footer", "operators/top", "operators/default"]
        .map(str::to_string)
        .into();
    for page in pages {
        let slugs = page.sections.iter().map(|section| section_slug(section));
        for slug in slugs.chain(["top".to_string(), "default".to_string()]) {
            used.insert(format!("{}/{slug}", page.name));
        }
    }
    let list = |dir: &Path| fs::read_dir(dir).into_iter().flatten().flatten();
    let mut faults: Vec<String> = list(dir)
        .flat_map(|page| {
            list(&page.path())
                .map(move |file| page.path().join(file.file_name()))
                .collect::<Vec<_>>()
        })
        .filter(|path| path.extension().is_some_and(|ext| ext == "md"))
        .filter_map(|path| {
            let slug = path.file_stem()?.to_str()?;
            let page = path.parent()?.file_name()?.to_str()?;
            (!used.contains(&format!("{page}/{slug}")))
                .then(|| format!("supplement {page}/{slug}.md belongs to no page or section"))
        })
        .collect();
    faults.sort();
    faults
}

/// The name of the supplement for a section: its heading in lower case with
/// a hyphen for each run of anything but letters and digits.
fn section_slug(heading: &str) -> String {
    heading
        .to_ascii_lowercase()
        .split(|c: char| !c.is_ascii_alphanumeric())
        .filter(|part| !part.is_empty())
        .collect::<Vec<_>>()
        .join("-")
}

/// The first line of every page, so that nobody corrects one by hand.
const GENERATED: &str =
    "<!-- Generated by `eu doc --prelude --output-dir` from the doc strings in \
lib/prelude.eu and the supplements/ directory: do not edit -->";

/// How a page begins. `scripts/generate-llms-full.sh` lists the page in `llms.txt`
/// with the description.
fn page_top(title: &str, description: &str) -> Vec<String> {
    vec![
        format!("# {title}"),
        format!("<!-- description: {description} -->"),
        GENERATED.to_string(),
    ]
}

fn category_page(
    page: &Page,
    rows: &[Row<'_>],
    entries: &[DocEntry],
    supplements: &Path,
) -> String {
    let mut parts = page_top(&page.title, &page.about);
    parts.extend(supplement(&page.name, "top", supplements));
    for section in &page.sections {
        parts.push(format!("## {section}"));
        // A section that is one namespace opens with the namespace's own doc
        // string.
        let mut heads = entries
            .iter()
            .filter(|e| e.is_public() && e.section.as_deref() == Some(section));
        if let (Some(head), None) = (heads.next(), heads.next()) {
            if !head.children.is_empty() {
                parts.extend(head.doc.as_ref().map(|doc| format!("> {doc}")));
            }
        }
        let rows: Vec<&Row<'_>> = rows.iter().filter(|r| r.section == section).collect();
        if !rows.is_empty() {
            parts.push(table(&rows));
        }
        parts.extend(supplement(&page.name, &section_slug(section), supplements));
    }
    parts.extend(supplement(&page.name, "default", supplements));
    parts.join("\n\n") + "\n"
}

/// An operator that is part of the syntax rather than declared anywhere.
struct BuiltInOperator {
    /// How it is written
    form: &'static str,
    precedence: i32,
    description: &'static str,
}

/// The operators that are part of the syntax. All are left-associative.
const BUILT_IN_OPERATORS: &[BuiltInOperator] = &[
    BuiltInOperator {
        form: "b.k",
        precedence: LOOKUP_PRECEDENCE,
        description: "Look up the name `k` in block `b`, or evaluate an expression in its scope",
    },
    BuiltInOperator {
        form: "f(x)",
        precedence: CALL_PRECEDENCE,
        description: "Call `f`, with no space before the bracket; also `f[x]` and `f{x: 1}`",
    },
    BuiltInOperator {
        form: "x f",
        precedence: CATENATION_PRECEDENCE,
        description: "Catenation: apply `f` to `x`, the pipeline style",
    },
];

/// How an operator groups, as the table of operators says it.
fn grouping(op: &OperatorInfo) -> &'static str {
    match op.position {
        OperatorPosition::Prefix => "prefix",
        OperatorPosition::Postfix => "postfix",
        OperatorPosition::Binary if op.right_associative => "right",
        OperatorPosition::Binary => "left",
        OperatorPosition::Nullary => "",
    }
}

fn operators_page(rows: &[Row<'_>], supplements: &Path) -> String {
    // The operators that the language itself defines come first in a level.
    let mut lines: Vec<(i32, String)> = Vec::new();
    let mut line = |precedence: i32, form: &str, grouping: &str, text: &str| {
        let level = PRECEDENCE_LEVELS
            .iter()
            .filter(|(_, value)| *value == precedence)
            .map(|(name, _)| format!("`:{name}`"))
            .collect::<Vec<_>>()
            .join(", ");
        lines.push((
            precedence,
            format!("| {precedence} | {level} | {form} | {grouping} | {text} |"),
        ));
    };
    for op in BUILT_IN_OPERATORS {
        let form = format!("`{}`", op.form);
        line(op.precedence, &form, "left", op.description);
    }
    for row in rows {
        if let DocKind::Operator(op) = &row.entry.kind {
            // A constant such as `∅` takes no operands, so it binds nothing.
            if op.position != OperatorPosition::Nullary {
                let form = format!("`{}`", escape_cell(&op.form));
                line(op.precedence, &form, grouping(op), &description(row.entry));
            }
        }
    }
    lines.sort_by_key(|(precedence, _)| std::cmp::Reverse(*precedence));
    let table: Vec<String> = [
        "| Precedence | Level | Operator | Groups | Description |",
        "|-----------:|-------|----------|--------|-------------|",
    ]
    .into_iter()
    .map(str::to_string)
    .chain(lines.into_iter().map(|(_, line)| line))
    .collect();

    let mut parts = page_top(
        "Operator Precedence Table",
        "Every operator in the prelude, with its precedence and how it groups",
    );
    parts.extend(supplement(OPERATORS, "top", supplements));
    parts.push(table.join("\n"));
    parts.push("## Precedence Levels".to_string());
    parts.push(format!(
        "The names that `precedence:` accepts in an operator's metadata, beside a \
number. An operator with no `precedence:` has {DEFAULT_PRECEDENCE}."
    ));
    let mut levels = vec![
        "| Level | Precedence |".to_string(),
        "|-------|-----------:|".to_string(),
    ];
    levels.extend(
        PRECEDENCE_LEVELS
            .iter()
            .map(|(name, value)| format!("| `:{name}` | {value} |")),
    );
    parts.push(levels.join("\n"));
    parts.extend(supplement(OPERATORS, "default", supplements));
    parts.join("\n\n") + "\n"
}

fn index_page(
    pages: &[Page],
    rows: &[Row<'_>],
    unit_doc: Option<&str>,
    supplements: &Path,
) -> String {
    let mut lists = Vec::new();
    for page in pages {
        let count = rows
            .iter()
            .filter(|row| page.sections.iter().any(|s| s == row.section))
            .count();
        lists.push(format!(
            "- [{}]({}.md) -- {} ({count} entries)",
            page.title, page.name, page.about
        ));
    }
    let operators = rows
        .iter()
        .filter(|row| matches!(row.entry.kind, DocKind::Operator(_)))
        .count();
    let mut parts = page_top(
        "Prelude Reference",
        "The pages of the prelude reference, and the libraries that ship with eucalypt",
    );
    parts.extend(unit_doc.map(str::to_string));
    parts.push("## Categories".to_string());
    parts.push(lists.join("\n"));
    parts.push(format!(
        "*{} entries in total.* The {operators} operators among them are also in the\n\
         [Operator Precedence Table]({OPERATORS}.md).",
        rows.len()
    ));
    parts.extend(supplement("index", "footer", supplements));
    parts.join("\n\n") + "\n"
}

// ── Output ───────────────────────────────────────────────────────────────────

/// The name of the page that lists the operators by precedence.
const OPERATORS: &str = "operators";

/// Every page of the reference, by file name.
pub fn render_pages(
    entries: &[DocEntry],
    pages: &[Page],
    supplements: &Path,
    unit_doc: Option<&str>,
) -> Vec<(String, String)> {
    let rows = rows(entries);
    let mut files: Vec<(String, String)> = pages
        .iter()
        .map(|page| {
            (
                format!("{}.md", page.name),
                category_page(page, &rows, entries, supplements),
            )
        })
        .collect();
    files.push((
        format!("{OPERATORS}.md"),
        operators_page(&rows, supplements),
    ));
    files.push((
        "index.md".to_string(),
        index_page(pages, &rows, unit_doc, supplements),
    ));
    files
}

/// Write the pages to `dir`.
pub fn write_pages(files: &[(String, String)], dir: &Path) -> Result<(), EucalyptError> {
    let failed = |path: &Path, e: std::io::Error| {
        EucalyptError::FileCouldNotBeWritten(path.display().to_string(), Some(e.to_string()))
    };
    fs::create_dir_all(dir).map_err(|e| failed(dir, e))?;
    for (name, text) in files {
        let path = dir.join(name);
        fs::write(&path, text).map_err(|e| failed(&path, e))?;
    }
    eprintln!("Generated {} pages in {}", files.len(), dir.display());
    Ok(())
}

/// The faults in `dir` as a copy of the pages: any that differ or are
/// missing, and any there that would not be generated.
pub fn stale_pages(files: &[(String, String)], dir: &Path) -> Vec<String> {
    let expected: HashMap<&str, &str> = files
        .iter()
        .map(|(name, text)| (name.as_str(), text.as_str()))
        .collect();
    let mut faults = Vec::new();
    for (name, text) in files {
        match fs::read_to_string(dir.join(name)) {
            // A checkout on Windows may have changed the line endings
            Ok(found) if found.replace("\r\n", "\n") == *text => {}
            Ok(_) => faults.push(format!("{name} is out of date")),
            Err(_) => faults.push(format!("{name} is missing")),
        }
    }
    let mut extra: Vec<String> = fs::read_dir(dir)
        .into_iter()
        .flatten()
        .flatten()
        .filter_map(|file| file.file_name().into_string().ok())
        .filter(|name| name.ends_with(".md") && !expected.contains_key(name.as_str()))
        .map(|name| format!("{name} is not one of the pages"))
        .collect();
    extra.sort();
    faults.extend(extra);
    faults
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::driver::doc::extract_doc_entries;
    use crate::syntax::rowan::parse_unit;

    const SOURCE: &str = r#"
{ doc: "About."
  doc-pages: [
    { page: :one title: "One" about: "the first" sections: ["Names", "Space"] },
    { page: :two title: "Two" about: "the second" sections: ["Signs"] }] }

## Names

` "`f(x)` - point-free | piped."
f: g

` { doc: "Not shown" export: :internal }
hidden: 1

## Signs

` { doc: "`l ++ r` - joined." export: :suppress associates: :right precedence: :append }
(l ++ r): l

` "`∅` - nothing."
(∅): []

## Space

` { doc: "A namespace." export: :suppress }
ns: {
  ` "`ns.g(x)` - inside, etc."
  g(x): x
}

## Names

` "Later."
last: 1
"#;

    fn pages() -> (Vec<DocEntry>, Vec<Page>) {
        let parsed = parse_unit(SOURCE);
        assert!(parsed.errors().is_empty(), "{:?}", parsed.errors());
        let unit = parsed.tree();
        (extract_doc_entries(&unit), extract_pages(&unit).unwrap())
    }

    fn page(name: &str) -> String {
        let (entries, pages) = pages();
        assert_eq!(layout_faults(&entries, &pages), Vec::<String>::new());
        render_pages(&entries, &pages, Path::new("no-such-directory"), None)
            .into_iter()
            .find(|(file, _)| file == name)
            .expect("the page")
            .1
    }

    #[test]
    fn a_page_gathers_its_sections_in_the_order_listed() {
        let expected = "## Names\n\n\
            | Function | Description |\n|----------|-------------|\n\
            | `f(x)` | Point-free \\| piped |\n\
            | `last` | Later |\n\n\
            ## Space\n\n> A namespace.\n\n\
            | Function | Description |\n|----------|-------------|\n\
            | `ns.g(x)` | Inside, etc. |\n";
        let one = page("one.md");
        assert!(one.ends_with(expected), "{one}");
    }

    #[test]
    fn operators_are_listed_by_precedence_with_the_built_in_ones() {
        let page = page("operators.md");
        let line = "| 45 | `:append` | `l ++ r` | right | Joined |";
        let at = page.find(line).unwrap_or_else(|| panic!("{page}"));
        assert!(page.find("| 90 |").unwrap() < at && at < page.find("| 20 |").unwrap());
        assert!(!page.contains('∅'), "{page}");
    }

    #[test]
    fn the_index_counts_what_is_documented() {
        let index = page("index.md");
        for line in [
            "- [One](one.md) -- the first (3 entries)",
            "- [Two](two.md) -- the second (2 entries)",
            "*5 entries in total.* The 2 operators",
        ] {
            assert!(index.contains(line), "missing {line:?}: {index}");
        }
    }

    #[test]
    fn a_section_that_no_page_lists_is_a_fault() {
        let (entries, mut pages) = pages();
        pages[1].sections = vec!["Unused".to_string(), "Names".to_string()];
        let faults = layout_faults(&entries, &pages).join("\n");
        for part in [
            "\"Unused\" of page `two` has no declarations",
            "\"Names\" is listed twice",
            "`++` is under the heading \"Signs\"",
        ] {
            assert!(faults.contains(part), "missing {part:?}: {faults}");
        }
    }
}
