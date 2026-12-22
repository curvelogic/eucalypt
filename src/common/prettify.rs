//! Basic pretty printing facilities

use pretty::{DocAllocator, DocBuilder, Pretty, RcAllocator, RcDoc};

pub trait ToPretty {
    fn pretty<'b, D, A>(&'b self, allocator: &'b D) -> DocBuilder<'b, D, A>
    where
        D: DocAllocator<'b, A>,
        D::Doc: Clone,
        A: Clone;
}

pub fn prettify<I>(expr: &I) -> String
where
    I: ToPretty,
{
    let allocator = RcAllocator;
    let doc = expr.pretty::<_, ()>(&allocator).append(allocator.line());
    let mut w = Vec::new();
    doc.1.render(80, &mut w).unwrap();
    String::from_utf8(w).unwrap()
}

/// Join `docs`, in order, as a balanced tree.
///
/// The `pretty` crate's own `concat` and `intersperse` build a left-nested
/// chain one level deep per document. Freeing a document recurses once per
/// level, so a chain of about a million overflows the stack. Concatenation is
/// associative, so a balanced tree renders identically, and its depth grows
/// only with the logarithm of the length (eu-sll1u).
pub fn concat<'a, D, A, I>(allocator: &'a D, docs: I) -> DocBuilder<'a, D, A>
where
    D: DocAllocator<'a, A>,
    I: IntoIterator,
    I::Item: Pretty<'a, D, A>,
{
    let mut level: Vec<DocBuilder<'a, D, A>> =
        docs.into_iter().map(|d| d.pretty(allocator)).collect();
    while level.len() > 1 {
        let mut next = Vec::with_capacity(level.len().div_ceil(2));
        let mut docs = level.into_iter();
        while let Some(left) = docs.next() {
            next.push(match docs.next() {
                Some(right) => left.append(right),
                None => left,
            });
        }
        level = next;
    }
    level.pop().unwrap_or_else(|| allocator.nil())
}

/// Join `docs`, in order, with `separator` between each pair, as a balanced
/// tree (see [`concat`]).
pub fn intersperse<'a, D, A, I, S>(allocator: &'a D, docs: I, separator: S) -> DocBuilder<'a, D, A>
where
    D: DocAllocator<'a, A>,
    I: IntoIterator,
    I::Item: Pretty<'a, D, A>,
    S: Pretty<'a, D, A> + Clone,
{
    let separated = docs.into_iter().enumerate().map(|(i, doc)| {
        if i == 0 {
            doc.pretty(allocator)
        } else {
            separator.clone().pretty(allocator).append(doc)
        }
    });
    concat(allocator, separated)
}

/// [`concat`] for `RcDoc`s.
pub fn concat_rc<'a>(docs: impl IntoIterator<Item = RcDoc<'a, ()>>) -> RcDoc<'a, ()> {
    concat(&RcAllocator, docs).into_doc()
}

/// [`intersperse`] for `RcDoc`s.
pub fn intersperse_rc<'a>(
    docs: impl IntoIterator<Item = RcDoc<'a, ()>>,
    separator: RcDoc<'a, ()>,
) -> RcDoc<'a, ()> {
    intersperse(&RcAllocator, docs, separator).into_doc()
}

/// Run `f` on a 1 MiB stack, so that printing or freeing a document nested
/// once per item overflows within some tens of thousands of items (eu-sll1u).
#[cfg(test)]
pub fn on_small_stack(f: impl FnOnce() + Send + 'static) {
    std::thread::Builder::new()
        .stack_size(1024 * 1024)
        .spawn(f)
        .expect("spawn the small-stack thread")
        .join()
        .expect("runs on a small stack");
}

#[cfg(test)]
mod tests {
    use super::*;

    fn items(n: usize) -> Vec<RcDoc<'static, ()>> {
        (0..n).map(|i| RcDoc::text(format!("item{i}"))).collect()
    }

    fn render(doc: RcDoc<'static, ()>, width: usize) -> String {
        let doc = RcDoc::text("[")
            .append(doc.nest(2))
            .append(RcDoc::text("]"))
            .group();
        let mut out = Vec::new();
        doc.render(width, &mut out).expect("render to memory");
        String::from_utf8(out).expect("utf-8 output")
    }

    #[test]
    fn joins_render_as_the_librarys_do() {
        let separator = || RcDoc::text(",").append(RcDoc::line());
        for n in 0..40 {
            for width in [1, 20, 80, 1000] {
                assert_eq!(
                    render(concat_rc(items(n)), width),
                    render(RcDoc::concat(items(n)), width)
                );
                assert_eq!(
                    render(intersperse_rc(items(n), separator()), width),
                    render(RcDoc::intersperse(items(n), separator()), width)
                );
            }
        }
    }

    #[test]
    fn long_joins_drop_on_a_small_stack() {
        on_small_stack(|| {
            drop(concat_rc(items(100_000)));
            drop(intersperse_rc(items(100_000), RcDoc::text(", ")));
        });
    }
}
