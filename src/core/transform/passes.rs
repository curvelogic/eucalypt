//! The passes over a merged core program, and the order they run in.
//!
//! Everything that compiles a program runs one of the lists of passes below
//! through [`Program::run`]: evaluation, `eu dump` (evaluation's list, stopped
//! early), WebAssembly, `eu check`, the language server and the prelude build.
//! What a pass is, and which passes follow which, is written down here and
//! nowhere else.

use std::collections::{HashMap, HashSet};
use std::time::Instant;

use crate::common::sourcemap::{Smid, SourceMap};
use crate::core::analyse_demand::DemandAnalyser;
use crate::core::binding::Scope;
use crate::core::error::CoreError;
use crate::core::expr::{CoreBinding, Expr, LetType, Primitive, RcExpr};
use crate::core::inline::{reduce, tag};
use crate::core::simplify::{compress, prune};
use crate::core::transform::{fuse, hoist};
use crate::core::typecheck::check::{resolve_type_strings, PreludeSummary};
use crate::core::typecheck::names::declared_type_names;
use crate::core::typecheck::resolve_typedata::{resolve_typedata_aliases, ResolvedTypeData};
use crate::core::verify::{binding, content};
use crate::core::{cook, dependency, reflatten};
use crate::driver::statistics::Timings;
use crate::driver::unit_interface::{OperatorInfo, UnitInterface};

/// One pass over a merged program.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Pass {
    /// Record the operators and the visibility of declarations. Cooking takes
    /// off the metadata that says so.
    ReadOperators,
    /// Resolve operator precedence and expression anaphora.
    Cook,
    /// Split recursive scopes into the smallest that will do, so that later
    /// passes see fewer recursive bindings.
    SplitLetRecs,
    /// Work out what the aliases in type strings (`s"…"`) stand for. A type
    /// string names an alias in its text, where pruning cannot see it, so this
    /// comes before any pruning. It comes before hoisting so that the checker
    /// sees `str.of` as a lookup in `str`, as `eu check` does: with a compiled
    /// prelude, hoisting makes it a global that no type summary names
    /// (eu-porum).
    ResolveTypeStrings,
    /// Take the types off the library's operators, which nothing reads from
    /// here on.
    DropOperatorTypes,
    /// Lift the functions of namespaces such as `str` to bindings of their
    /// own, so that inlining need not distribute the whole namespace.
    Hoist,
    /// Remove unused bindings, so that there is less to inline.
    Prune,
    /// Find what is certain to fail, such as `x: x`. This stops the run.
    Verify,
    /// Bind the compiled prelude's small functions around the program, for
    /// inlining to distribute. Does nothing if the prelude is in the program.
    BindPrelude,
    /// Inline small functions.
    Inline,
    /// Fold the lookups in literal blocks and lists that inlining a
    /// destructuring function leaves.
    Fuse,
    /// Remove what inlining has left unused.
    PruneInlined,
    /// Record what pruning found of the use of each binding.
    ReadDemands,
    /// Record the names of the types the program declares, before pruning
    /// removes declarations that only annotations use.
    ReadTypeNames,
    /// Put what each alias stands for in the type strings that use it.
    SubstituteTypeStrings,
}

/// Cook a program, keeping what the type checker needs of its operators.
pub const COOK: &[Pass] = &[Pass::ReadOperators, Pass::Cook];

/// Make a cooked program ready for the type checker.
pub const BEFORE_TYPE_CHECK: &[Pass] = &[Pass::ReadTypeNames, Pass::Prune, Pass::ReadDemands];

/// Verify a program that has been type checked.
pub const AFTER_TYPE_CHECK: &[Pass] = &[Pass::Verify];

/// Make a program ready to compile, apart from [`AFTER_EVALUATE_CHECK`].
///
/// `Verify` runs twice. An assignment (`x = 1`) can be told apart only before
/// `BindPrelude` where the prelude is compiled, and other mistakes only after
/// inlining.
pub const EVALUATE: &[Pass] = &[
    Pass::Cook,
    Pass::SplitLetRecs,
    Pass::ResolveTypeStrings,
    Pass::DropOperatorTypes,
    Pass::Hoist,
    Pass::Prune,
    Pass::Verify,
    Pass::BindPrelude,
    Pass::Inline,
    Pass::Inline,
    Pass::Fuse,
    Pass::PruneInlined,
    Pass::ReadDemands,
    Pass::Verify,
];

/// Finish [`EVALUATE`], once any type warnings have been shown.
pub const AFTER_EVALUATE_CHECK: &[Pass] = &[Pass::SubstituteTypeStrings];

/// Make the prelude ready to compile into a blob.
///
/// There is no inlining, which would fold most of the prelude's bindings into
/// others, nor pruning: each binding is to have a global of its own.
pub const PRELUDE: &[Pass] = &[
    Pass::ReadOperators,
    Pass::Cook,
    Pass::DropOperatorTypes,
    Pass::Hoist,
    Pass::Fuse,
];

/// `passes`, up to and including `last`.
pub fn up_to(passes: &'static [Pass], last: Pass) -> &'static [Pass] {
    match passes.iter().position(|pass| *pass == last) {
        Some(i) => &passes[..=i],
        None => passes,
    }
}

impl Pass {
    /// The name `-S` gives the time the pass takes.
    fn name(self) -> &'static str {
        match self {
            Pass::ReadOperators => "read-operators",
            Pass::Cook => "cook",
            Pass::SplitLetRecs => "split-letrecs",
            Pass::ResolveTypeStrings => "resolve-type-strings",
            Pass::DropOperatorTypes => "drop-operator-types",
            Pass::Hoist => "hoist",
            Pass::Prune => "eliminate-1",
            Pass::Verify => "verify",
            Pass::BindPrelude => "bind-prelude",
            Pass::Inline => "inline",
            Pass::Fuse => "fuse-destructure",
            Pass::PruneInlined => "eliminate-2",
            Pass::ReadDemands => "read-demands",
            Pass::ReadTypeNames => "read-type-names",
            Pass::SubstituteTypeStrings => "substitute-type-strings",
        }
    }
}

/// What is wrong with a program: one error at least.
#[derive(Debug)]
pub struct CoreErrors {
    first: CoreError,
    others: Vec<CoreError>,
}

impl CoreErrors {
    /// The first error found.
    pub fn into_first(self) -> CoreError {
        self.first
    }

    /// All of the errors, in the order they were found.
    pub fn into_vec(self) -> Vec<CoreError> {
        let mut errors = vec![self.first];
        errors.extend(self.others);
        errors
    }
}

impl From<CoreError> for CoreErrors {
    fn from(first: CoreError) -> Self {
        CoreErrors {
            first,
            others: vec![],
        }
    }
}

/// What a compiled prelude tells the passes over a program that refers to it
/// by name.
#[derive(Clone, Copy)]
pub struct CompiledPrelude<'a> {
    /// Its operators.
    pub operators: &'a HashMap<String, OperatorInfo>,
    /// The names it defines, with the global that holds each.
    pub globals: &'a HashMap<String, usize>,
    /// The functions small enough to inline.
    pub inlinable: &'a [(String, RcExpr)],
}

/// What the passes find out about the types a program declares.
#[derive(Default)]
pub struct DeclaredTypes {
    /// The names of the type aliases it declares ([`Pass::ReadTypeNames`]).
    pub names: HashSet<String>,
    /// What the type strings that use an alias stand for
    /// ([`Pass::ResolveTypeStrings`]).
    pub strings: ResolvedTypeData,
}

/// A merged program, with what the passes over it use and record.
pub struct Program<'a> {
    pub expr: &'a mut RcExpr,
    /// The map that the `Smid`s in `expr` refer to.
    pub source_map: &'a mut SourceMap,
    pub interface: &'a mut UnitInterface,
    pub types: &'a mut DeclaredTypes,
    /// The prelude, if it is compiled and so not part of `expr`.
    pub prelude: Option<CompiledPrelude<'a>>,
    /// The types of a prelude that is not part of `expr`. It is asked for them
    /// only if the program has a type string, as they take time to work out.
    pub prelude_types: &'a dyn Fn() -> Option<PreludeSummary>,
    /// Files whose definitions pruning is to keep, used or not.
    pub kept_files: &'a [usize],
}

impl Program<'_> {
    /// Run `passes` in order, adding the time each takes to `timings`.
    ///
    /// This stops at a pass that finds an error. In a debug build, which the
    /// tests are, that includes a pass that leaves a variable bound to
    /// something else than it was.
    pub fn run(
        &mut self,
        passes: impl IntoIterator<Item = Pass>,
        mut timings: Option<&mut Timings>,
    ) -> Result<(), CoreErrors> {
        for pass in passes {
            time(&mut timings, pass.name(), || self.run_pass(pass))?;
        }
        Ok(())
    }

    fn run_pass(&mut self, pass: Pass) -> Result<(), CoreErrors> {
        let expr = match pass {
            Pass::ReadOperators => {
                self.interface.extract_operators_from_expr(self.expr);
                self.interface.extract_visibility_from_expr(self.expr);
                return Ok(());
            }
            Pass::ReadDemands => {
                self.interface.extract_demands_from_expr(self.expr);
                return Ok(());
            }
            Pass::ReadTypeNames => {
                self.types.names = declared_type_names(self.expr);
                return Ok(());
            }
            Pass::ResolveTypeStrings => {
                self.types.strings = self.resolve_type_strings();
                return Ok(());
            }
            Pass::Verify => {
                let globals = self.prelude.map(|prelude| prelude.globals);
                let is_global = |name: &str| globals.is_some_and(|g| g.contains_key(name));
                let errors = content::verify_with_globals(self.expr, &is_global);
                let mut errors = errors.into_iter();
                return match errors.next() {
                    None => Ok(()),
                    Some(first) => Err(CoreErrors {
                        first,
                        others: errors.collect(),
                    }),
                };
            }
            Pass::Cook => match self.prelude {
                Some(prelude) => {
                    cook::cook_with_prelude(self.expr.clone(), prelude.operators, self.source_map)?
                }
                None => cook::cook(self.expr.clone(), self.source_map)?,
            },
            Pass::SplitLetRecs => dependency::split_letrecs(self.expr),
            Pass::DropOperatorTypes => {
                cook::fixity::drop_library_operator_types(self.expr, self.source_map)
            }
            Pass::Hoist => match self.prelude {
                Some(prelude) => hoist::hoist_with_blob_globals(self.expr, prelude.globals)?,
                None => hoist::hoist(self.expr)?,
            },
            Pass::Prune | Pass::PruneInlined => {
                let kept = |smid| {
                    self.source_map
                        .source_info_for_smid(smid)
                        .and_then(|info| info.file)
                        .is_some_and(|file| self.kept_files.contains(&file))
                };
                compress::compress(&prune::prune_keeping(self.expr, &kept))
            }
            Pass::BindPrelude => match self.prelude {
                Some(prelude) if !prelude.inlinable.is_empty() => {
                    inject_prelude_inlinable_bindings(prelude.inlinable, self.expr.clone())
                }
                _ => return Ok(()),
            },
            Pass::Inline => reduce::inline_pass(&tag::tag_combinators(self.expr)?)?,
            Pass::Fuse => fuse::fuse(self.expr)?,
            Pass::SubstituteTypeStrings => {
                if self.types.strings.is_empty() {
                    return Ok(());
                }
                resolve_typedata_aliases(self.expr, &self.types.strings)?
            }
        };
        *self.expr = expr;
        check_bindings(self.expr, pass.name())?;
        Ok(())
    }

    /// Work out what each type string that uses an alias stands for.
    ///
    /// Where the prelude is part of the program, the checker sees its types.
    /// Otherwise it is given them: without, every prelude function is of an
    /// unknown type, and an alias inferred from a value (`type-def`,
    /// `result-def`) has `any` for each field that one computes (eu-porum).
    fn resolve_type_strings(&self) -> ResolvedTypeData {
        let is_type_string =
            |e: &Expr<RcExpr>| matches!(e, Expr::Literal(_, Primitive::TypeData(_)));
        if !self.expr.any_node(is_type_string) {
            return ResolvedTypeData::new();
        }
        resolve_type_strings(self.expr, (self.prelude_types)().as_ref())
    }
}

/// `body`, with `bindings` in scope.
///
/// They are `OtherLet` bindings, which pruning removes once inlining has left
/// them unused.
fn inject_prelude_inlinable_bindings(bindings: &[(String, RcExpr)], body: RcExpr) -> RcExpr {
    let pattern = bindings
        .iter()
        .map(|(name, expr)| CoreBinding::new(name.clone(), expr.clone()))
        .collect();
    RcExpr::from(Expr::Let(
        Smid::default(),
        Scope { pattern, body },
        LetType::OtherLet,
    ))
}

/// In a debug build, check that every bound variable in `expr`, which `pass` has
/// just made, refers to the binding it names.
fn check_bindings(expr: &RcExpr, pass: &str) -> Result<(), CoreError> {
    if !cfg!(debug_assertions) {
        return Ok(());
    }
    binding::verify(expr).map_err(|e| match e {
        CoreError::InternalCompilerError(smid, message) => {
            CoreError::InternalCompilerError(smid, format!("after {pass}, {message}"))
        }
        e => e,
    })
}

/// Make a verified expression ready for the STG compiler: say which bindings
/// are sure to be used, with `analyser` if there is one, and join the scopes
/// that [`Pass::SplitLetRecs`] split, so that each is one frame at run time.
pub fn annotate(
    expr: &RcExpr,
    analyser: Option<DemandAnalyser>,
    mut timings: Option<&mut Timings>,
) -> RcExpr {
    let annotated = match analyser {
        Some(analyser) => time(&mut timings, "demand-analysis", || analyser.analyse(expr).0),
        None => expr.clone(),
    };
    time(&mut timings, "reflatten", || {
        let joined = reflatten::reflatten(&annotated);
        debug_assert_eq!(binding::verify(&joined), Ok(()), "after reflatten");
        joined
    })
}

/// Do `work`, adding the time it takes to `timings`, if they are wanted.
///
/// They never are on WebAssembly, which has no clock to read.
fn time<T>(timings: &mut Option<&mut Timings>, name: &str, work: impl FnOnce() -> T) -> T {
    let Some(timings) = timings else {
        return work();
    };
    let start = Instant::now();
    let result = work();
    timings.add(name, start.elapsed());
    result
}

#[cfg(all(test, debug_assertions))]
mod tests {
    use super::*;
    use crate::core::binding::{BoundVar, Var};
    use crate::core::expr::{acore::*, free};

    /// The error that running `pass` over `expr` gives.
    fn error_after(pass: Pass, mut expr: RcExpr) -> Option<String> {
        Program {
            expr: &mut expr,
            source_map: &mut SourceMap::new(),
            interface: &mut UnitInterface::default(),
            types: &mut DeclaredTypes::default(),
            prelude: None,
            prelude_types: &|| None,
            kept_files: &[],
        }
        .run([pass], None)
        .err()
        .map(|e| e.into_first().to_string())
    }

    #[test]
    fn a_misplaced_variable_is_found_after_inlining_and_pruning() {
        let program = |binder| {
            let name = Some("y".to_string());
            let y = Var::Bound(BoundVar {
                scope: 0,
                binder,
                name,
            });
            let y = RcExpr::from(Expr::Var(Smid::fake(1), y));
            let used = |name: &str| var(free(name));
            let_(
                vec![(free("x"), num(1)), (free("y"), num(2))],
                list(vec![used("x"), used("y"), used("here")]),
            )
            .substs(&[(free("here"), y)])
        };
        for (pass, name) in [
            (Pass::Inline, "inline"),
            (Pass::PruneInlined, "eliminate-2"),
        ] {
            assert_eq!(error_after(pass, program(1)), None);
            let error = error_after(pass, program(0)).unwrap_or_default();
            let expected = format!(
                "internal compiler error: after {name}, 'y' refers to binding 0 of scope 0, \
                 which is 'x'"
            );
            assert_eq!(error, expected);
        }
    }
}
