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
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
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
    /// What binds the type if it is recursive, and has no type variable.
    binder: TypeVarId,
}

impl Alias {
    /// Whether [`AliasScopes::declare_undecided`] declared it.
    fn is_undecided(&self) -> bool {
        matches!(&self.of.ty, Type::Var(x, _) if *x == self.binder)
    }
}

/// A type depends on an alias that [`AliasScopes::declare_undecided`] declared.
#[derive(Debug, PartialEq, Eq)]
pub struct Undecided;

#[derive(Default)]
struct Scope {
    parent: Option<ScopeId>,
    aliases: HashMap<String, Alias>,
}

/// The aliases a program declares, by scope.
pub struct AliasScopes {
    scopes: Vec<Scope>,
    current: ScopeId,
    /// The latest declaration with each binder, for a type that refers to an
    /// alias by it (see [`AliasScopes::fold`]).
    binders: HashMap<TypeVarId, (ScopeId, String)>,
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
            binders: HashMap::new(),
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

    /// Declare the alias `name`, whose type is yet to be inferred. Until it is
    /// declared again, what refers to it keeps the reference, which stands for
    /// the type that is found.
    pub fn declare_undecided(&mut self, name: String, smid: Smid) {
        let itself = self.here(Type::var(TypeVarId::for_alias(&name, smid)));
        self.declare_unexported(name, smid, itself);
    }

    /// Whether the current scope declares `name` and its type is yet to be found.
    pub fn is_undecided(&self, name: &str) -> bool {
        let aliases = &self.scopes[self.current.0].aliases;
        aliases.get(name).is_some_and(Alias::is_undecided)
    }

    /// Forget those aliases of the current scope whose type was not found.
    pub fn forget_undecided(&mut self) {
        let scope = &mut self.scopes[self.current.0];
        let binders = &mut self.binders;
        scope.aliases.retain(|_, alias| {
            let decided = !alias.is_undecided();
            if !decided {
                binders.remove(&alias.binder);
            }
            decided
        });
    }

    /// Declare an alias as [`Self::declare`] does, for the current scope only.
    fn declare_unexported(&mut self, name: String, smid: Smid, of: ScopedType) -> Alias {
        let binder = TypeVarId::for_alias(&name, smid);
        if binder.is_for_alias() {
            self.binders
                .insert(binder.clone(), (self.current, name.clone()));
        }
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

    /// `ty`, with each recursive type of an alias in it as a reference to the
    /// alias.
    ///
    /// The type inferred for a value holds the aliases of others expanded. Kept
    /// that way as an alias itself, it would multiply the size of any that refer
    /// to it, and would have only what was known of them when it was inferred.
    pub fn fold(&self, mut ty: Type) -> Type {
        if let Type::Mu(x, _) = &ty {
            if self.binders.contains_key(x) {
                return Type::var(x.clone());
            }
        }
        ty.for_each_child_mut(&mut |child| {
            *child = self.fold(std::mem::replace(child, Type::Any));
        });
        ty
    }

    /// Whether what `alias` stands for has a type variable in it, so that it is
    /// not the same type at each use.
    fn is_generic(&self, alias: &Alias) -> bool {
        let mut seen = Vec::new();
        let mut waiting = vec![alias.of.clone()];
        while let Some(of) = waiting.pop() {
            let mut generic = false;
            let mut names = Vec::new();
            of.ty.for_each_name(&mut |name| names.push(name.0.clone()));
            for name in names {
                match self.find(&name, of.scope) {
                    Some((declared_in, alias)) => {
                        let key = (declared_in, alias.binder.to_string());
                        if !seen.contains(&key) {
                            seen.push(key);
                            waiting.push(alias.of.clone());
                        }
                    }
                    None => generic = true,
                }
            }
            if generic {
                return true;
            }
        }
        false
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
        fn by_name(ty: &mut Type) {
            if let Type::Var(x, _) = ty {
                *x = TypeVarId(x.to_string());
            }
            ty.for_each_child_mut(&mut by_name);
        }
        self.exported
            .0
            .iter()
            .map(|(name, (_, alias))| {
                let mut ty = alias.of.ty.clone();
                by_name(&mut ty);
                (name.clone(), ty)
            })
            .collect()
    }

    /// The alias that `name` stands for in `scope`, and the scope declaring it,
    /// if one around `scope` does. The binder of an alias stands for it in any.
    fn find(&self, name: &str, scope: ScopeId) -> Option<(Option<ScopeId>, &Alias)> {
        if let Some((id, name)) = self.binders.get(&TypeVarId(name.to_string())) {
            if let Some(alias) = self.scopes[id.0].aliases.get(name) {
                return Some((Some(*id), alias));
            }
        }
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
            generic: HashMap::new(),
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
    /// each other. `Err` if it depends on an alias yet to be decided.
    pub fn final_return(&self, of: ScopedType) -> Result<Option<ScopedType>, Undecided> {
        let mut returned = None;
        let mut current = of;
        let mut seen = Vec::new();
        loop {
            // The function type that the names so far lead to, if any.
            let mut target = current.clone();
            while let Type::Var(name, _) = &target.ty {
                let Some((declared_in, alias)) = self.find(&name.0, target.scope) else {
                    return Ok(returned);
                };
                if alias.is_undecided() {
                    return Err(Undecided);
                }
                let key = (declared_in, alias.binder.to_string());
                if seen.contains(&key) {
                    return Ok(returned);
                }
                seen.push(key);
                target = alias.of.clone();
            }
            let Type::Function(_, result) = target.ty else {
                return Ok(returned);
            };
            current = ScopedType {
                ty: *result,
                scope: target.scope,
            };
            returned = Some(current.clone());
        }
    }
}

/// The name of an alias, and the scope declaring it, if one around its use does.
type AliasKey = (Option<ScopeId>, String);

/// The expansion of one type.
struct Expansion<'a> {
    aliases: &'a AliasScopes,
    /// The scope of the names in the part being expanded.
    scope: ScopeId,
    /// The names that this part's own binders bind, which are not aliases.
    bound: Vec<TypeVarId>,
    /// The aliases being replaced, by name and the scope declaring them: one
    /// met again stays a back-reference.
    resolving: Vec<AliasKey>,
    /// Whether each alias met so far has a type variable in it.
    generic: HashMap<AliasKey, bool>,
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
        if alias.is_undecided() {
            return Ok(Some(alias.of.ty.clone()));
        }
        let key = (declared_in, alias.binder.to_string());
        let generic = *self
            .generic
            .entry(key.clone())
            .or_insert_with(|| aliases.is_generic(alias));
        let binder = if generic {
            TypeVarId(alias.binder.to_string())
        } else {
            alias.binder.clone()
        };
        if self.resolving.contains(&key) {
            return Ok(Some(Type::var(binder)));
        }
        self.resolving.push(key);
        let scope = std::mem::replace(&mut self.scope, alias.of.scope);
        let bound = std::mem::take(&mut self.bound);
        let expanded = self.expand(alias.of.ty.clone(), level)?;
        self.bound = bound;
        self.scope = scope;
        self.resolving.pop();
        Ok(Some(if contains_var_named(&expanded, &binder.0) {
            Type::Mu(binder, Box::new(expanded))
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

    /// Each use of an alias with a type variable may have its own type for it,
    /// so its name does not tell that two uses are the same.
    #[test]
    fn a_recursive_alias_of_a_type_variable_differs_by_its_use() {
        use crate::core::typecheck::subtype::is_subtype;
        use crate::core::typecheck::unify::{apply_subst, Substitution};
        let mut scopes = AliasScopes::default();
        // `Tree` has the variable only through `Leaf`.
        declare(&mut scopes, "Tree", "{of: [Tree], n: Leaf}");
        declare(&mut scopes, "Leaf", "[a]");
        let tree = resolve(&scopes, "Tree");
        let of =
            |leaf: Type| apply_subst(&tree, &Substitution::from([(TypeVarId("a".into()), leaf)]));
        assert!(is_subtype(&of(Type::Number), &of(Type::Number)));
        assert!(!is_subtype(&of(Type::Number), &of(Type::String)));
    }

    /// These can only be compared part by part, and there is a limit to that.
    #[test]
    fn aliases_of_a_type_variable_that_refer_to_each_other_compare_in_time() {
        use crate::core::typecheck::subtype::{is_consistent, is_subtype};
        let mut scopes = AliasScopes::default();
        for i in 0..4 {
            let with_variable = fields(4).replacen('{', "{v: t, ", 1);
            declare(&mut scopes, &format!("A{i}"), &with_variable);
        }
        let (first, last) = (resolve(&scopes, "A0"), resolve(&scopes, "A3"));
        assert!(is_subtype(&first, &last) && is_consistent(&first, &last));
    }

    #[test]
    fn a_mistake_in_a_large_record_is_found() {
        use crate::core::typecheck::subtype::{is_consistent, is_subtype};
        let record = |last: &str| {
            let fields: Vec<String> = (0..20_000).map(|i| format!("a{i}: number")).collect();
            ty(&format!("{{{}, z: {last}}}", fields.join(", ")))
        };
        assert!(is_subtype(&record("number"), &record("number")));
        assert!(!is_subtype(&record("number"), &record("string")));
        assert!(!is_consistent(&record("number"), &record("string")));
    }

    #[test]
    fn an_undecided_alias_stands_for_the_type_found_later() {
        let mut scopes = AliasScopes::default();
        scopes.declare_undecided("Later".into(), Smid::fake(900));
        declare(&mut scopes, "Early", "{of: Later}");
        let inferred = scopes.fold(resolve(&scopes, "Early"));
        scopes.declare("Later".into(), Smid::fake(900), scopes.here(ty("number")));
        assert_eq!(
            scopes.resolve(scopes.here(inferred)).unwrap(),
            ty("{of: number}")
        );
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
        let returned = |text: &str| {
            scopes
                .final_return(scopes.here(ty(text)))
                .unwrap()
                .map(|r| r.ty)
        };
        assert_eq!(returned("number → F"), Some(ty("string")));
        assert_eq!(returned("F"), Some(ty("string")));
        assert_eq!(returned("number → a"), Some(ty("a")));
        assert_eq!(returned("Loop"), Some(ty("Loop")));
        assert_eq!(returned("[F]"), None);
    }

    #[test]
    fn a_final_return_type_waits_for_an_undecided_alias() {
        let mut scopes = AliasScopes::default();
        scopes.declare_undecided("Later".into(), Smid::fake(900));
        for text in ["Later", "number → Later"] {
            assert!(scopes.final_return(scopes.here(ty(text))).is_err());
        }
    }

    /// Only pairs of recursive types count towards the limit on comparing.
    #[test]
    fn a_mistake_in_a_large_tree_is_found() {
        use crate::core::typecheck::subtype::{is_consistent, is_subtype};
        let mut scopes = AliasScopes::default();
        declare(&mut scopes, "Plain", "{name: string, of: [Plain], ..}");
        declare(
            &mut scopes,
            "Generic",
            "{name: string, of: [Generic], v: a, ..}",
        );
        let tree = |last: &str| {
            let child = |i, name| format!("{{name: {name}, of: [any], v: number, x{i}: any}}");
            let mut of: Vec<String> = (0..2_000).map(|i| child(i, "string")).collect();
            of.push(child(2_000, last));
            ty(&format!(
                "{{name: string, of: ({}), v: number}}",
                of.join(", ")
            ))
        };
        for name in ["Plain", "Generic"] {
            let alias = resolve(&scopes, name);
            assert!(is_subtype(&tree("string"), &alias), "{name}");
            assert!(!is_subtype(&tree("number"), &alias), "{name}");
            assert!(!is_consistent(&tree("number"), &alias), "{name}");
        }
    }
}
