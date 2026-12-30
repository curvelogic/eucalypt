//! Check the height of an expression before any pass recurses over it.
use super::{location, SPINE_ALLOWANCE};
use crate::common::depth::MAX_EXPRESSION_DEPTH;
use crate::common::sourcemap::Smid;
use crate::core::error::CoreError;
use crate::core::expr::*;

/// An expression whose children are being measured.
struct Frame<'e> {
    expr: &'e RcExpr,
    on_spine: bool,
    /// The children still to measure, last first.
    children: Vec<&'e RcExpr>,
    /// The height of the tallest child so far.
    height: usize,
    /// Where to report that child as too high.
    tallest_at: Smid,
}

impl<'e> Frame<'e> {
    fn new(expr: &'e RcExpr, on_spine: bool) -> Self {
        let mut children = match &*expr.inner {
            Expr::Let(_, scope, _) => scope
                .pattern
                .iter()
                .map(|b| operator_callable(&b.expr).unwrap_or(&b.expr))
                .chain([&scope.body])
                .collect(),
            _ => expr.inner.children(),
        };
        children.reverse();
        Frame {
            expr,
            on_spine: on_spine && matches!(&*expr.inner, Expr::Let(..) | Expr::Meta(..)),
            children,
            height: 0,
            tallest_at: Smid::default(),
        }
    }

    /// Whether the spine continues into `child`.
    fn spine_goes_to(&self, child: &RcExpr) -> bool {
        self.on_spine
            && match &*self.expr.inner {
                Expr::Let(_, scope, _) => std::ptr::eq(child, &scope.body),
                Expr::Meta(_, inner, _) => std::ptr::eq(child, inner),
                _ => false,
            }
    }
}

/// The function an operator's definition wraps in metadata, all of which
/// distributing fixities strips.
fn operator_callable(definition: &RcExpr) -> Option<&RcExpr> {
    let mut expr = definition;
    loop {
        match &*expr.inner {
            Expr::Meta(_, inner, _) => expr = inner,
            Expr::Operator(_, _, _, callable) => return Some(callable),
            _ => return None,
        }
    }
}

/// Check that an uncooked expression is no higher than cooking allows, by the
/// same count and with the same error.
///
/// The expression can be of any height: brackets are limited as they are
/// parsed, but what they hold can desugar to several levels, and imported data
/// nests as it likes. So this keeps its own stack rather than recurse.
pub(super) fn check(expr: &RcExpr) -> Result<(), CoreError> {
    let mut stack = vec![Frame::new(expr, true)];
    while let Some(frame) = stack.last_mut() {
        if let Some(child) = frame.children.pop() {
            let on_spine = frame.spine_goes_to(child);
            stack.push(Frame::new(child, on_spine));
            continue;
        }

        let mut height = frame.height;
        // As in cooking, these leave no node of their own.
        if !matches!(&*frame.expr.inner, Expr::Soup(..) | Expr::ArgTuple(..)) {
            height += 1;
        }
        let at = location(frame.expr);
        let at = if at.is_source_location() {
            at
        } else {
            frame.tallest_at
        };
        let allowance = if frame.on_spine { SPINE_ALLOWANCE } else { 0 };
        if height > MAX_EXPRESSION_DEPTH + allowance {
            // With no location in it, report the nearest thing around it.
            let around = stack.iter().rev().map(|f| location(f.expr));
            let at = std::iter::once(at)
                .chain(around)
                .find(|smid| smid.is_source_location());
            return Err(CoreError::NestedTooDeeply(at.unwrap_or_default()));
        }

        stack.pop();
        if let Some(parent) = stack.last_mut() {
            if height > parent.height {
                parent.height = height;
                parent.tallest_at = at;
            }
        }
    }
    Ok(())
}

#[cfg(all(test, not(target_arch = "wasm32")))]
mod tests {
    use super::*;
    use crate::common::depth::STACK_SIZE;
    use crate::common::sourcemap::SourceMap;
    use crate::core::cook::{cook, cook_with_prelude};
    use crate::core::expr::core::{self, *};
    use std::collections::HashMap;

    fn nested(levels: usize) -> RcExpr {
        (1..levels).fold(num(Smid::fake(1), 1), |e, _| list(Smid::fake(1), vec![e]))
    }

    fn within(expr: &RcExpr) -> bool {
        check(expr).is_ok()
    }

    /// eu-szq54: nothing recurses over an expression before its height is
    /// checked, whichever way cooking is entered.
    #[test]
    fn cooking_refuses_any_height_on_a_small_stack() {
        std::thread::Builder::new()
            .stack_size(256 * 1024)
            .spawn(|| {
                // Dropping it would recurse, so do not.
                let deep = std::mem::ManuallyDrop::new(nested(200_000));
                let source_map = &mut SourceMap::new();
                for cooked in [
                    cook(RcExpr::clone(&deep), source_map),
                    cook_with_prelude(RcExpr::clone(&deep), &HashMap::new(), source_map),
                ] {
                    assert!(matches!(cooked, Err(CoreError::NestedTooDeeply(_))));
                }
            })
            .unwrap()
            .join()
            .unwrap();
    }

    /// An operator's metadata is gone before the operator is cooked, so it
    /// does not count.
    #[test]
    fn metadata_of_an_operator_does_not_count() {
        std::thread::Builder::new()
            .stack_size(STACK_SIZE)
            .spawn(|| {
                let smid = Smid::fake(1);
                let program = |value| let_(smid, vec![("p".to_string(), value)], num(smid, 1));
                let operator = |callable| {
                    core::meta(
                        smid,
                        core::infixl(smid, 50, callable),
                        nested(MAX_EXPRESSION_DEPTH + 1),
                    )
                };
                assert!(within(&program(operator(nested(MAX_EXPRESSION_DEPTH)))));
                assert!(!within(&program(operator(nested(
                    MAX_EXPRESSION_DEPTH + 1
                )))));
            })
            .unwrap()
            .join()
            .unwrap();
    }
}
