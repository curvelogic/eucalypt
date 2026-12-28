//! Table/object/block structured output use a common emitter state

use crate::eval::{
    emit::{Event, RenderMetadata},
    primitive::Primitive,
};
use std::collections::hash_map::{Entry, HashMap};
use std::hash::Hash;

/// Convert an object / hash value into a key
pub trait AsKey<K> {
    fn as_key(&self) -> K;
}

/// Construct a value from a primitive
pub trait FromPrimitive {
    fn from_primitive(metadata: RenderMetadata, primitive: &Primitive) -> Self;
}

/// Construct a value from a list of values
pub trait FromVec<V> {
    fn from_vec(metadata: RenderMetadata, v: Vec<V>) -> Self;
}

/// Construct a value from a list of key / value pairs
pub trait FromPairs<K, V> {
    fn from_pairs(metadata: RenderMetadata, pairs: Vec<(K, V)>) -> Self;
}

/// Keep one pair for each key: its last value, where the key came first.
///
/// `identity` gives what two keys share if they are the same key.
pub fn one_per_key<K, V, I: Eq + Hash>(
    pairs: Vec<(K, V)>,
    identity: impl Fn(&K) -> I,
) -> Vec<(K, V)> {
    let mut places = HashMap::with_capacity(pairs.len());
    let mut kept: Vec<(K, V)> = Vec::with_capacity(pairs.len());
    for (key, value) in pairs {
        match places.entry(identity(&key)) {
            Entry::Occupied(place) => {
                let i: usize = *place.get();
                kept[i].1 = value;
            }
            Entry::Vacant(place) => {
                place.insert(kept.len());
                kept.push((key, value));
            }
        }
    }
    kept
}

/// Represent core conversion state and what we're expecting next
#[derive(Debug)]
pub enum Expectation<K, V>
where
    V: AsKey<K>,
{
    /// Holding a value a ready to feed it
    Value(V),
    /// Building a list and prepared to accept another value
    ListAccumulation(RenderMetadata, Vec<V>),
    /// At a potentially complete state building a table
    EvenBlockAccumulation(RenderMetadata, Vec<(K, V)>),
    /// Holding an 'unsatisfied' key that still needs a value
    OddBlockAccumulation(RenderMetadata, Vec<(K, V)>, K),
}

impl<K, V> Expectation<K, V>
where
    V: AsKey<K>,
{
    /// Feed a value, returning the next state.
    ///
    /// Takes the state by value so the accumulated items move into the
    /// next state rather than being copied: copying them made rendering
    /// a block quadratic in its size (eu-oaz72.207).
    fn fed(self, val: V) -> Self {
        match self {
            Expectation::Value(_) => Expectation::Value(val),
            Expectation::ListAccumulation(metadata, mut items) => {
                items.push(val);
                Expectation::ListAccumulation(metadata, items)
            }
            Expectation::EvenBlockAccumulation(metadata, items) => {
                let key = val.as_key();
                Expectation::OddBlockAccumulation(metadata, items, key)
            }
            Expectation::OddBlockAccumulation(metadata, mut items, key) => {
                items.push((key, val));
                Expectation::EvenBlockAccumulation(metadata, items)
            }
        }
    }
}

/// Accumulates the document structure using a stack of Expectation
pub struct TableAccumulator<K, V>
where
    V: AsKey<K>,
    V: FromPrimitive,
    V: FromVec<V>,
    V: FromPairs<K, V>,
{
    stack: Vec<Expectation<K, V>>,
    result: Option<V>,
    /// Whether a document has been opened and not yet closed.
    ///
    /// The driver ends the output stream even when execution failed part
    /// way through rendering, so `OutputStreamEnd` can arrive with a
    /// half-built document on the stack. Flushing that would write a
    /// truncated (typically empty) document to the output alongside the
    /// error. Track completion so only a document that saw its matching
    /// `OutputDocumentEnd` becomes a result (eu-1tkk.7.20).
    document_open: bool,
}

impl<K, V> Default for TableAccumulator<K, V>
where
    V: AsKey<K>,
    V: FromPrimitive,
    V: FromVec<V>,
    V: FromPairs<K, V>,
{
    fn default() -> Self {
        Self {
            stack: vec![],
            result: None,
            document_open: false,
        }
    }
}

impl<K, V> TableAccumulator<K, V>
where
    V: AsKey<K>,
    V: FromPrimitive,
    V: FromVec<V>,
    V: FromPairs<K, V>,
{
    /// Feed a value to the top expectation on the stack, collapsing
    /// downard if it is complete
    fn feed(&mut self, val: V) {
        if let Some(top) = self.stack.pop() {
            self.stack.push(top.fed(val));
        } else {
            self.stack.push(Expectation::Value(val))
        }
    }

    /// Emit TOML events
    pub fn consume(&mut self, event: Event) {
        match event {
            Event::OutputScalar(metadata, prim) => {
                self.feed(V::from_primitive(metadata, &prim));
            }
            Event::OutputSequenceStart(metadata) => self
                .stack
                .push(Expectation::ListAccumulation(metadata, vec![])),
            Event::OutputSequenceEnd => {
                if let Some(Expectation::ListAccumulation(metadata, items)) = self.stack.pop() {
                    self.feed(V::from_vec(metadata, items))
                }
            }
            Event::OutputBlockStart(metadata) => self
                .stack
                .push(Expectation::EvenBlockAccumulation(metadata, vec![])),
            Event::OutputBlockEnd => {
                if let Some(Expectation::EvenBlockAccumulation(metadata, items)) = self.stack.pop()
                {
                    self.feed(V::from_pairs(metadata, items))
                }
            }
            Event::OutputDocumentStart => {
                self.document_open = true;
                self.stack.push(Expectation::Value(V::from_pairs(
                    RenderMetadata::empty(),
                    vec![],
                )));
            }
            Event::OutputDocumentEnd => self.document_open = false,
            Event::OutputStreamStart => {}
            Event::OutputStreamEnd => {
                // A document still open here was abandoned mid-render
                // (rendering failed); discard it rather than writing a
                // truncated document out.
                if self.document_open {
                    return;
                }
                if let Some(Expectation::Value(val)) = self.stack.pop() {
                    self.result = Some(val)
                }
            }
            _ => {}
        }
    }

    /// Return result (if complete)
    pub fn result(&self) -> Option<&V> {
        self.result.as_ref()
    }

    /// How many lists and blocks are open.
    pub fn depth(&self) -> usize {
        // Only the bottom of the stack can hold a completed value.
        let value = matches!(self.stack.first(), Some(Expectation::Value(_)));
        self.stack.len() - usize::from(value)
    }

    /// Whether the next scalar consumed will become a block key.
    ///
    /// Formats whose keys are restricted — JSON and TOML have string keys
    /// only, and eucalypt's own syntax needs a name — use this to reject a
    /// key their output cannot carry, rather than discovering it inside
    /// `AsKey::as_key` where there is no error channel (eu-1z503).
    pub fn expecting_key(&self) -> bool {
        matches!(
            self.stack.last(),
            Some(Expectation::EvenBlockAccumulation(_, _))
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::cell::Cell;

    thread_local! {
        static CLONES: Cell<usize> = const { Cell::new(0) };
    }

    /// A rendered value that counts how often it is cloned.
    #[derive(Debug, PartialEq)]
    enum Node {
        Leaf(String),
        List(Vec<Node>),
        Map(Vec<(String, Node)>),
    }

    impl Clone for Node {
        fn clone(&self) -> Self {
            CLONES.with(|c| c.set(c.get() + 1));
            match self {
                Node::Leaf(s) => Node::Leaf(s.clone()),
                Node::List(items) => Node::List(items.clone()),
                Node::Map(pairs) => Node::Map(pairs.clone()),
            }
        }
    }

    impl AsKey<String> for Node {
        fn as_key(&self) -> String {
            match self {
                Node::Leaf(s) => s.clone(),
                _ => panic!("non-scalar key"),
            }
        }
    }

    impl FromPrimitive for Node {
        fn from_primitive(_metadata: RenderMetadata, primitive: &Primitive) -> Self {
            match primitive {
                Primitive::Sym(s) | Primitive::Str(s) => Node::Leaf(s.clone()),
                _ => panic!("unexpected primitive"),
            }
        }
    }

    impl FromVec<Node> for Node {
        fn from_vec(_metadata: RenderMetadata, v: Vec<Node>) -> Self {
            Node::List(v)
        }
    }

    impl FromPairs<String, Node> for Node {
        fn from_pairs(_metadata: RenderMetadata, pairs: Vec<(String, Node)>) -> Self {
            Node::Map(pairs)
        }
    }

    fn scalar(s: &str) -> Event {
        Event::OutputScalar(RenderMetadata::empty(), Primitive::Str(s.to_string()))
    }

    /// Rendering a block moves its entries from state to state and never
    /// copies them: copying the accumulated entries on every key and value
    /// made rendering quadratic in the block's size (eu-oaz72.207).
    #[test]
    fn block_entries_are_moved_not_copied() {
        let n = 200;
        let mut acc: TableAccumulator<String, Node> = TableAccumulator::default();
        acc.consume(Event::OutputStreamStart);
        acc.consume(Event::OutputDocumentStart);
        acc.consume(Event::OutputBlockStart(RenderMetadata::empty()));
        for i in 0..n {
            acc.consume(scalar(&format!("k{i}")));
            // each value is a nested block holding a list
            acc.consume(Event::OutputBlockStart(RenderMetadata::empty()));
            acc.consume(scalar("xs"));
            acc.consume(Event::OutputSequenceStart(RenderMetadata::empty()));
            acc.consume(scalar(&format!("v{i}")));
            acc.consume(Event::OutputSequenceEnd);
            acc.consume(Event::OutputBlockEnd);
        }
        acc.consume(Event::OutputBlockEnd);
        acc.consume(Event::OutputDocumentEnd);
        acc.consume(Event::OutputStreamEnd);

        assert_eq!(CLONES.with(|c| c.get()), 0, "rendered values were cloned");

        let expected = Node::Map(
            (0..n)
                .map(|i| {
                    (
                        format!("k{i}"),
                        Node::Map(vec![(
                            "xs".to_string(),
                            Node::List(vec![Node::Leaf(format!("v{i}"))]),
                        )]),
                    )
                })
                .collect(),
        );
        assert_eq!(acc.result(), Some(&expected));
    }
}
