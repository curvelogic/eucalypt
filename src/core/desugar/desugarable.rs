//! The Desugarable trait

use crate::core::{error::CoreError, expr::RcExpr};

use super::Desugarer;
use codespan::Span;

/// Various AST types are desugarable into core expressions
pub trait Desugarable {
    fn desugar(&self, _: &mut Desugarer) -> Result<RcExpr, CoreError>;

    /// The names it binds for a file that imports it, and those that it
    /// imports others under, each as often as it is bound.
    fn bound_names(&self) -> Vec<String> {
        Vec::new()
    }

    /// The unquoted names in it that a later version reserves.
    fn reserved_names(&self) -> Vec<ReservedName> {
        Vec::new()
    }
}

/// An unquoted name that a later version reserves.
pub struct ReservedName {
    pub name: String,
    /// Where it is first written
    pub span: Span,
    /// Whether it is ever followed by arguments, as in `λx(1)`, which a quoted
    /// name cannot be
    pub takes_arguments: bool,
}

/// Content for desugaring
///
/// Desugaring receives a mix of ASTs which need translating and Core
/// Expression that have been parsed directly from data formats which
/// just need naming and weaving in.
///
/// Both have a `usize` for diagnostics.
/// A means of passing content to the desugar phase
pub struct Content<'a>(usize, &'a dyn Desugarable);

impl<'a> Content<'a> {
    pub fn new(file_id: usize, content: &'a dyn Desugarable) -> Self {
        Content(file_id, content)
    }

    pub fn file_id(&self) -> usize {
        self.0
    }

    pub fn content(&self) -> &dyn Desugarable {
        self.1
    }
}

/// Core expressions implement Desugarable as a no-op since they're already desugared
impl Desugarable for RcExpr {
    fn desugar(&self, _desugarer: &mut Desugarer) -> Result<RcExpr, CoreError> {
        Ok(self.clone())
    }

    fn bound_names(&self) -> Vec<String> {
        super::desugarer::let_names(self)
    }
}
