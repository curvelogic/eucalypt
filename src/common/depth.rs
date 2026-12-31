//! How deeply an expression may nest, and the stack that nesting needs.
//!
//! The parser and the passes over core expressions recurse once or more for
//! each level of nesting, so a deep enough expression would exhaust the
//! native stack and kill the process. Nesting past a fixed limit is reported
//! as an error at its source location instead. A value nested too deeply to
//! render is likewise an error.
//!
//! The limits are sized for [`STACK_SIZE`], the stack `eu` gives its threads.
//! The WASM build cannot choose its stack: it runs on the host's, which is
//! about 1 MiB in a browser or Node.js, so its limits are lower. An unoptimised
//! WASM build, which only its tests use, takes several times the stack for a
//! level, so its limits on expressions and types are lower again.

/// The limit for this build: one that has [`STACK_SIZE`], a WASM build, or an
/// unoptimised WASM build.
const fn limit(native: usize, wasm: usize, unoptimised_wasm: usize) -> usize {
    if !cfg!(target_arch = "wasm32") {
        native
    } else if cfg!(debug_assertions) {
        unoptimised_wasm
    } else {
        wasm
    }
}

/// The most levels an expression may nest.
///
/// It bounds both the brackets open at one point of the source and the
/// height of the expression tree cooking builds, where each operator of an
/// unparenthesised chain (`1 + 1 + …`) adds a level.
///
/// Under Node.js, a release WASM build first overflowed at 666 levels of
/// `{a: … }.a`, and an unoptimised one at 68.
pub const MAX_EXPRESSION_DEPTH: usize = limit(10_000, 500, 50);

/// The most levels a type annotation may nest.
///
/// It bounds both the recursion of the type parser and the height of the type
/// it builds, which the passes over types recurse on. An annotation is read
/// from inside the checker's recursion over the expression it belongs to, so
/// the two share a stack: the limit is lower than [`MAX_EXPRESSION_DEPTH`].
///
/// The levels are those of the type, not of its text, so a type within the
/// limit stays within it when `eu` renders it, with brackets the source did
/// not have, and reads it again.
pub const MAX_TYPE_DEPTH: usize = limit(1_000, 50, 25);

/// The most levels a type may have once its aliases are expanded.
///
/// Aliases put one annotation inside another, so this is higher than
/// [`MAX_TYPE_DEPTH`]. The checker still has the stack for such a type inside
/// the deepest expression it takes, and so does the parser when an `s"…"`
/// type is read again at run time.
pub const MAX_EXPANDED_TYPE_DEPTH: usize = limit(2_000, 100, 50);

/// The most parts a type may have once its aliases are expanded.
///
/// Aliases that each name the next one twice double the type at every step, so
/// a few dozen of them, well within [`MAX_EXPANDED_TYPE_DEPTH`], would take
/// more memory than any machine has.
pub const MAX_EXPANDED_TYPE_SIZE: usize = 100_000;

/// How far the type parser may recurse for each level of the type allowed.
///
/// Brackets that only group, such as those rendered in `a → (b?)`, take the
/// parser down without making the type deeper. Rendering adds at most two such
/// steps to a level. The deepest type `eu` allows takes 8,000 steps, and an
/// unoptimised build overflows [`STACK_SIZE`] at about 11,000.
pub const TYPE_PARSER_STEPS_PER_LEVEL: usize = 4;

/// The most lists and blocks a rendered value may have open at one point.
///
/// A value built at run time can nest deeper than any source expression, or
/// without end, and the exporters recurse over what they render. It also
/// bounds the memory a format that indents by depth can take.
pub const MAX_OUTPUT_DEPTH: usize = limit(10_000, 1_500, 1_500);

/// The most levels of lists, blocks and metadata a value may have to be copied
/// to or from a parallel worker, or by the sequential form of `par-map`.
///
/// Copying takes more stack for a level than rendering does. Under Node.js, a
/// release WASM build overflows at about 1,550 levels of lists, 1,030 of
/// blocks and 620 of metadata. An unoptimised one, last measured when copying
/// took more stack, overflowed between 150 and 200 levels of lists.
pub const MAX_PARALLEL_DEPTH: usize = limit(10_000, 400, 50);

/// The most evaluations that may be waiting on a `//=!`, each for the value of
/// something it needs: `f(n): f(n - 1) //=! "…"` adds one at each step. So does
/// any other built-in that evaluates what it is given while it runs.
///
/// Each takes native stack, unlike a call: a release build overflows
/// [`STACK_SIZE`] at a little over 100,000. A WASM build has 1/256 of that
/// stack, and an unoptimised one takes several times more for a level.
pub const MAX_EXPECTATION_DEPTH: usize = limit(10_000, 200, 25);

/// Stack size for a thread that parses and compiles eucalypt source
/// (256 MiB).
///
/// It has to hold every pass's recursion over an expression
/// [`MAX_EXPRESSION_DEPTH`] levels deep. A level takes up to about 5 KiB in
/// a release build and 24 KiB in a debug build. The memory is reserved, not
/// used, until the recursion reaches it.
pub const STACK_SIZE: usize = 256 * 1024 * 1024;

/// The stack size for a thread that evaluates or checks: [`STACK_SIZE`].
///
/// A test of the crash report needs an overflow, so a debug build takes a
/// smaller size, in KiB, from the environment variable `test_var`.
pub fn stack_size(test_var: &str) -> usize {
    let for_test = if cfg!(debug_assertions) {
        std::env::var(test_var).ok()
    } else {
        None
    };
    for_test
        .and_then(|kib| kib.parse::<usize>().ok())
        .map_or(STACK_SIZE, |kib| kib * 1024)
}
