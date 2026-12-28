//! Type aliases and the scopes that declare them.
//!
//! A let declares the aliases that `type-def:` and `result-def:` name in its
//! bindings, and a metadata block those in its `types:`, for the expression it
//! describes. An alias is kept as it was written, with the scope in which its
//! own names have their meaning, so what it stands for does not depend on where
//! it is used.

use std::collections::HashMap;

use crate::common::depth::{MAX_EXPANDED_TYPE_DEPTH, MAX_EXPANDED_TYPE_SIZE};
use crate::common::sourcemap::Smid;

use super::check::contains_var_named;
use super::parse::ParseError;
use super::types::{Type, TypeVarId};

/// A flat map from alias name to its `Type`, as the prelude summary and the
/// language server keep the aliases of a whole program.
pub type AliasMap = HashMap<String, Type>;

/// One scope of an [`AliasScopes`].
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct ScopeId(usize);

/// A type, and the scope in which the names in it have their meaning.
#[derive(Clone, Debug)]
pub struct ScopedType {
    pub ty: Type,
    pub scope: ScopeId,
}

#[derive(Clone)]
struct Alias {
    of: ScopedType,
    /// What binds the type if it is recursive.
    binder: TypeVarId,
}

#[derive(Default)]
struct Scope {
    parent: Option<ScopeId>,
    aliases: HashMap<String, Alias>,
}

/// The aliases a program declares, by scope.
pub struct AliasScopes {
    scopes: Vec<Scope>,
    current: ScopeId,
    /// How many binding values the current scope is inside.
    depth: usize,
    exported: Exported,
}

/// The aliases met so far by name alone, with the depth of the declaration, for
/// a use that none of the scopes around it declares. Of two with one name the
/// outer one is kept, or else the later.
#[derive(Clone, Default)]
pub struct Exported(HashMap<String, (usize, Alias)>);

impl Default for AliasScopes {
    fn default() -> Self {
        AliasScopes::new(&AliasMap::new())
    }
}

impl AliasScopes {
    /// Scopes with `aliases` in the outermost.
    pub fn new(aliases: &AliasMap) -> Self {
        let mut scopes = AliasScopes {
            scopes: vec![Scope::default()],
            current: ScopeId(0),
            depth: 0,
            exported: Exported::default(),
        };
        for (name, ty) in aliases {
            scopes.declare(name.clone(), Smid::default(), scopes.here(ty.clone()));
        }
        scopes
    }

    /// `ty`, with its names as they are in the current scope.
    pub fn here(&self, ty: Type) -> ScopedType {
        ScopedType {
            ty,
            scope: self.current,
        }
    }

    pub fn current(&self) -> ScopeId {
        self.current
    }

    /// Make `scope` the current scope, and return the one that was.
    pub fn enter(&mut self, scope: ScopeId) -> ScopeId {
        std::mem::replace(&mut self.current, scope)
    }

    /// Enter a new scope inside the current one, and return the one that was.
    pub fn enter_new(&mut self) -> ScopeId {
        self.scopes.push(Scope {
            parent: Some(self.current),
            aliases: HashMap::new(),
        });
        self.enter(ScopeId(self.scopes.len() - 1))
    }

    /// Count the declarations from here to [`Self::leave_value`] as inside the
    /// value of a binding.
    pub fn enter_value(&mut self) {
        self.depth += 1;
    }

    pub fn leave_value(&mut self) {
        self.depth -= 1;
    }

    /// Declare the alias `name` for `of` in the current scope. Its declaration
    /// is at `smid`.
    pub fn declare(&mut self, name: String, smid: Smid, of: ScopedType) {
        let alias = self.declare_unexported(name.clone(), smid, of);
        self.export(name, alias);
    }

    /// Declare an alias as [`Self::declare`] does, for the current scope only.
    fn declare_unexported(&mut self, name: String, smid: Smid, of: ScopedType) -> Alias {
        let binder = TypeVarId::for_alias(&name, smid);
        let alias = Alias { of, binder };
        self.scopes[self.current.0]
            .aliases
            .insert(name, alias.clone());
        alias
    }

    /// Enter a new scope with `types`, those of a `types:` block, and return
    /// the one that was.
    pub fn enter_types(&mut self, types: Vec<(String, Smid, Type)>) -> ScopeId {
        let outer = self.enter_new();
        for (name, smid, ty) in types {
            let of = self.here(ty);
            self.declare_unexported(name, smid, of);
        }
        outer
    }

    /// Whether the current scope itself declares `name`.
    pub fn declares(&self, name: &str) -> bool {
        self.scopes[self.current.0].aliases.contains_key(name)
    }

    fn export(&mut self, name: String, alias: Alias) {
        if self
            .exported
            .0
            .get(&name)
            .is_none_or(|(depth, _)| self.depth <= *depth)
        {
            self.exported.0.insert(name, (self.depth, alias));
        }
    }

    /// Let the aliases of the current scope be found by name from outside it.
    pub fn export_current(&mut self) {
        for (name, alias) in self.scopes[self.current.0].aliases.clone() {
            self.export(name, alias);
        }
    }

    pub fn exported(&self) -> &Exported {
        &self.exported
    }

    pub fn set_exported(&mut self, exported: Exported) {
        self.exported = exported;
    }

    /// The aliases by name alone.
    pub fn flatten(&self) -> AliasMap {
        self.exported
            .0
            .iter()
            .map(|(name, (_, alias))| (name.clone(), alias.of.ty.clone()))
            .collect()
    }

    /// The alias that `name` stands for in `scope`, and the scope declaring it,
    /// if one around `scope` does.
    fn find(&self, name: &str, scope: ScopeId) -> Option<(Option<ScopeId>, &Alias)> {
        let mut next = Some(scope);
        while let Some(id) = next {
            let scope = &self.scopes[id.0];
            if let Some(alias) = scope.aliases.get(name) {
                return Some((Some(id), alias));
            }
            next = scope.parent;
        }
        self.exported.0.get(name).map(|(_, alias)| (None, alias))
    }

    /// Replace every `Type::Var(name)` in `of` that names an alias with the
    /// alias's type. An alias that names itself becomes a recursive
    /// `Type::Mu`; other type variables are left as they are.
    ///
    /// It is an error for the result to be nested past
    /// [`MAX_EXPANDED_TYPE_DEPTH`], too deep to check or to read again, or to
    /// have more than [`MAX_EXPANDED_TYPE_SIZE`] parts: aliases that each name
    /// the next one twice double the type at every step.
    pub fn resolve(&self, of: ScopedType) -> Result<Type, ParseError> {
        let mut expansion = Expansion {
            aliases: self,
            scope: of.scope,
            bound: Vec::new(),
            resolving: Vec::new(),
            size: 0,
        };
        expansion.expand(of.ty, 1)
    }

    /// The final return type of the function type `of`, whose return type, or
    /// the whole of it, may be an alias for a function's. `None` if it is not a
    /// function type.
    ///
    /// The result keeps its aliases by name: expanding them here as well as
    /// where the type is used would multiply the size of aliases that refer to
    /// each other.
    pub fn final_return(&self, of: ScopedType) -> Option<ScopedType> {
        let mut returned = None;
        let mut current = of;
        let mut seen = Vec::new();
        loop {
            // The function type that the names so far lead to, if any.
            let mut target = current.clone();
            while let Type::Var(name, _) = &target.ty {
                let Some((declared_in, alias)) = self.find(&name.0, target.scope) else {
                    return returned;
                };
                let key = (declared_in, name.0.clone());
                if seen.contains(&key) {
                    return returned;
                }
                seen.push(key);
                target = alias.of.clone();
            }
            let Type::Function(_, result) = target.ty else {
                return returned;
            };
            current = ScopedType {
                ty: *result,
                scope: target.scope,
            };
            returned = Some(current.clone());
        }
    }
}

/// The expansion of one type.
struct Expansion<'a> {
    aliases: &'a AliasScopes,
    /// The scope of the names in the part being expanded.
    scope: ScopeId,
    /// The names that this part's own binders bind, which are not aliases.
    bound: Vec<TypeVarId>,
    /// The aliases being replaced, by name and the scope declaring them: one
    /// met again stays a back-reference.
    resolving: Vec<(Option<ScopeId>, String)>,
    /// The parts of the type visited so far.
    size: usize,
}

impl Expansion<'_> {
    /// Expand `ty`, which is at `level` in the whole type.
    fn expand(&mut self, ty: Type, level: usize) -> Result<Type, ParseError> {
        self.size += 1;
        if self.size > MAX_EXPANDED_TYPE_SIZE {
            return Err(ParseError::expanded_too_large());
        }
        if level > MAX_EXPANDED_TYPE_DEPTH {
            return Err(ParseError::expanded_too_deep());
        }
        let mut below = |part: Type| self.expand(part, level + 1);
        Ok(match ty {
            Type::Var(ref name, _) => match self.expand_alias(name, level)? {
                Some(expanded) => expanded,
                None => ty,
            },
            Type::App(f, x) => Type::App(Box::new(below(*f)?), Box::new(below(*x)?)),
            Type::Forall(binders, body) => {
                let names: Vec<_> = binders.iter().map(|(name, _)| name.clone()).collect();
                let body = self.expand_under(&names, *body, level)?;
                Type::Forall(binders, Box::new(body))
            }
            Type::Tuple(elems) => {
                Type::Tuple(elems.into_iter().map(below).collect::<Result<_, _>>()?)
            }
            Type::PrefixList { prefix, tail } => {
                let prefix = prefix
                    .into_iter()
                    .map(&mut below)
                    .collect::<Result<_, _>>()?;
                Type::prefix_list(prefix, below(*tail)?)
            }
            Type::Function(a, b) => Type::Function(Box::new(below(*a)?), Box::new(below(*b)?)),
            Type::Record { fields, open, rows } => Type::Record {
                fields: fields
                    .into_iter()
                    .map(|(k, fp)| {
                        let expanded = below(fp.ty().clone())?;
                        Ok((k, fp.map_type(|_| expanded)))
                    })
                    .collect::<Result<_, _>>()?,
                open,
                rows,
            },
            Type::Union(variants) => {
                Type::Union(variants.into_iter().map(below).collect::<Result<_, _>>()?)
            }
            Type::Mu(x, body) => {
                let body = self.expand_under(std::slice::from_ref(&x), *body, level)?;
                Type::Mu(x, Box::new(body))
            }
            Type::Lam(x, body) => {
                let body = self.expand_under(std::slice::from_ref(&x), *body, level)?;
                Type::Lam(x, Box::new(body))
            }
            other => other,
        })
    }

    /// Expand `body`, the part of a type at `level` in which `names` are bound.
    fn expand_under(
        &mut self,
        names: &[TypeVarId],
        body: Type,
        level: usize,
    ) -> Result<Type, ParseError> {
        let outer = self.bound.len();
        self.bound.extend_from_slice(names);
        let body = self.expand(body, level + 1);
        self.bound.truncate(outer);
        body
    }

    /// What the alias `name` expands to, or `None` if it stays as it is.
    fn expand_alias(&mut self, name: &TypeVarId, level: usize) -> Result<Option<Type>, ParseError> {
        if self.bound.contains(name) {
            return Ok(None);
        }
        let aliases = self.aliases;
        let Some((declared_in, alias)) = aliases.find(&name.0, self.scope) else {
            return Ok(None);
        };
        let key = (declared_in, name.0.clone());
        if self.resolving.contains(&key) {
            return Ok(Some(Type::var(alias.binder.clone())));
        }
        self.resolving.push(key);
        let scope = std::mem::replace(&mut self.scope, alias.of.scope);
        let bound = std::mem::take(&mut self.bound);
        let expanded = self.expand(alias.of.ty.clone(), level)?;
        self.bound = bound;
        self.scope = scope;
        self.resolving.pop();
        Ok(Some(if contains_var_named(&expanded, &alias.binder.0) {
            Type::Mu(alias.binder.clone(), Box::new(expanded))
        } else {
            expanded
        }))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::core::typecheck::parse::parse_type;

    fn ty(text: &str) -> Type {
        parse_type(text).unwrap()
    }

    fn declare(scopes: &mut AliasScopes, name: &str, text: &str) {
        // A declaration has a place of its own.
        let smid =
            Smid::fake(scopes.scopes.len() * 100 + scopes.scopes[scopes.current.0].aliases.len());
        let alias = scopes.here(ty(text));
        scopes.declare(name.to_string(), smid, alias);
    }

    fn resolve(scopes: &AliasScopes, text: &str) -> Type {
        scopes.resolve(scopes.here(ty(text))).unwrap()
    }

    /// `A0: "(A1, A1)"` and so on down to `A<steps>: "number"`.
    fn doubling_aliases(steps: usize) -> AliasScopes {
        let mut scopes = AliasScopes::default();
        for i in 0..steps {
            declare(
                &mut scopes,
                &format!("A{i}"),
                &format!("(A{0}, A{0})", i + 1),
            );
        }
        declare(&mut scopes, &format!("A{steps}"), "number");
        scopes
    }

    #[test]
    fn aliases_that_double_the_type_have_a_limit() {
        let first = |scopes: &AliasScopes| scopes.resolve(scopes.here(ty("A0")));
        assert!(first(&doubling_aliases(10)).is_ok());
        let error = first(&doubling_aliases(20)).unwrap_err();
        assert!(error.message.contains("type too large"), "{error}");
    }

    #[test]
    fn an_alias_keeps_the_meaning_of_its_own_scope() {
        let mut scopes = AliasScopes::default();
        declare(&mut scopes, "Point", "number");
        declare(&mut scopes, "Line", "[Point]");
        let outer = scopes.enter_new();
        declare(&mut scopes, "Point", "string");
        assert_eq!(resolve(&scopes, "Line"), ty("[number]"));
        assert_eq!(resolve(&scopes, "Point"), ty("string"));
        scopes.enter(outer);
        assert_eq!(resolve(&scopes, "Point"), ty("number"));
    }

    #[test]
    fn an_alias_outside_its_scope_is_found_by_name() {
        let mut scopes = AliasScopes::default();
        let outer = scopes.enter_new();
        declare(&mut scopes, "Point", "number");
        scopes.enter(outer);
        assert_eq!(resolve(&scopes, "Point"), ty("number"));
    }

    #[test]
    fn a_bound_name_is_not_an_alias() {
        let mut scopes = AliasScopes::default();
        declare(&mut scopes, "item", "number");
        let bound = "forall item. item → item";
        assert_eq!(resolve(&scopes, bound), ty(bound));
    }

    #[test]
    fn an_expanded_recursive_type_does_not_expand_again() {
        let mut scopes = AliasScopes::default();
        declare(&mut scopes, "Tree", "{of: [Tree]}");
        let once = resolve(&scopes, "Tree");
        assert!(matches!(once, Type::Mu(_, _)), "{once}");
        assert_eq!(scopes.resolve(scopes.here(once.clone())).unwrap(), once);
    }

    /// A type string for one of `count` aliases that each refer to all of them.
    fn fields(count: usize) -> String {
        let fields: Vec<_> = (0..count).map(|i| format!("f{i}: A{i} | null")).collect();
        format!("{{{}}}", fields.join(", "))
    }

    #[test]
    fn aliases_that_refer_to_each_other_compare_quickly() {
        use crate::core::typecheck::subtype::{is_consistent, is_subtype};
        use crate::core::typecheck::unify::{unify, Substitution};
        let mut scopes = AliasScopes::default();
        for i in 0..5 {
            declare(&mut scopes, &format!("A{i}"), &fields(5));
        }
        // The one is a recursive type, and the other that type unfolded once,
        // with its parts expanded from there.
        let (alias, written) = (resolve(&scopes, "A0"), resolve(&scopes, &fields(5)));
        assert_ne!(alias, written);
        assert!(is_subtype(&alias, &written) && is_subtype(&written, &alias));
        assert!(is_consistent(&alias, &written));
        assert!(unify(&alias, &written, &mut Substitution::new()).is_ok());
    }

    #[test]
    fn recursive_types_of_one_name_from_two_declarations_differ() {
        use crate::core::typecheck::subtype::{is_consistent, is_subtype};
        let mut scopes = AliasScopes::default();
        declare(&mut scopes, "Tree", "{of: [Tree], n: number}");
        let numbers = resolve(&scopes, "Tree");
        scopes.enter_new();
        declare(&mut scopes, "Tree", "{of: [Tree], n: string}");
        let strings = resolve(&scopes, "Tree");
        assert_eq!(numbers.to_string(), strings.to_string());
        assert!(!is_subtype(&numbers, &strings));
        assert!(!is_consistent(&numbers, &strings));
    }

    #[test]
    fn a_final_return_type_is_found_through_aliases() {
        let mut scopes = AliasScopes::default();
        declare(&mut scopes, "F", "number → string");
        declare(&mut scopes, "Loop", "number → Loop");
        let returned = |text: &str| scopes.final_return(scopes.here(ty(text))).map(|r| r.ty);
        assert_eq!(returned("number → F"), Some(ty("string")));
        assert_eq!(returned("F"), Some(ty("string")));
        assert_eq!(returned("number → a"), Some(ty("a")));
        assert_eq!(returned("Loop"), Some(ty("Loop")));
        assert_eq!(returned("[F]"), None);
    }
}
