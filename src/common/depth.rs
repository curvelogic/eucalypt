//! How deeply an expression may nest, and the stack that nesting needs.
//!
//! The parser and the passes over core expressions recurse once or more for
//! each level of nesting, so a deep enough expression would exhaust the
//! native stack and kill the process. Nesting past a fixed limit is reported
//! as an error at its source location instead. A value nested too deeply to
//! render is likewise an error.

/// The most levels an expression may nest.
///
/// It bounds both the brackets open at one point of the source and the
/// height of the expression tree cooking builds, where each operator of an
/// unparenthesised chain (`1 + 1 + …`) adds a level.
pub const MAX_EXPRESSION_DEPTH: usize = 10_000;

/// The most levels a type annotation may nest.
///
/// It bounds both the recursion of the type parser and the height of the type
/// it builds, which the passes over types recurse on. An annotation is read
/// from inside the checker's recursion over the expression it belongs to, so
/// the two share a stack: the limit is a tenth of [`MAX_EXPRESSION_DEPTH`].
pub const MAX_TYPE_DEPTH: usize = 1_000;

/// The most lists and blocks a rendered value may have open at one point.
///
/// A value built at run time can nest deeper than any source expression, or
/// without end, and the exporters recurse over what they render. It also
/// bounds the memory a format that indents by depth can take.
pub const MAX_OUTPUT_DEPTH: usize = 10_000;

/// Stack size for a thread that parses and compiles eucalypt source
/// (256 MiB).
///
/// It has to hold every pass's recursion over an expression
/// [`MAX_EXPRESSION_DEPTH`] levels deep. A level takes up to about 5 KiB in
/// a release build and 24 KiB in a debug build. The memory is reserved, not
/// used, until the recursion reaches it.
pub const STACK_SIZE: usize = 256 * 1024 * 1024;
