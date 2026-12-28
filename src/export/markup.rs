//! Some exports (XML, HTML) depend on a data model that represents
//! tags, attributes and contents.
//!
//! This module defines the canonical form, prelude functions can
//! provide shorthands and abbreviations.

use std::cell::RefCell;

use crate::{
    eval::emit::{Emitter, Event, Rejection},
    eval::primitive::Primitive,
};

use super::error::RenderError;

/// Build a markup rejection with the remediation common to all of them.
fn markup_rejection(reason: &str) -> Rejection {
    Rejection::new(reason).with_notes([
        "html output renders hiccup markup: a list of tag, attribute block \
         and contents, e.g. '[:div, { id: \"top\" }, \"hello\"]'",
        "select the markup value with a target or '-e', e.g. \
         'eu -x html -e page.eu'; rendering a whole unit gives html the \
         unit's block, which is not markup",
        "to render arbitrary data instead, choose a format that accepts any \
         shape, such as 'yaml', 'json' or 'text'",
    ])
}

/// Whether `c` may be in a tag or attribute name.
///
/// HTML cannot escape a character in a name, so one that would end the name,
/// or the tag it is in, cannot be written.
fn is_name_char(c: char) -> bool {
    !(c.is_whitespace() || c.is_control() || matches!(c, '"' | '\'' | '<' | '>' | '/' | '='))
}

/// Refuse `name` as a tag unless HTML reads it back as one.
///
/// A tag starts with an ASCII letter: `<` before anything else is text, or
/// the start of a comment.
fn check_tag(name: &str) -> Option<Rejection> {
    (!name.starts_with(|c: char| c.is_ascii_alphabetic()) || !name.chars().all(is_name_char))
        .then(|| name_rejection("a tag", name, "must start with a letter from a to z and "))
}

/// Refuse `name` as an attribute unless HTML reads it back as one.
fn check_attribute(name: &str) -> Option<Rejection> {
    (name.is_empty() || !name.chars().all(is_name_char))
        .then(|| name_rejection("an attribute", name, "must not be empty and "))
}

/// Refuse the list or block that `event` opens where `expected` is a tag, or
/// the name or value of an attribute, and describe it.
fn name_shape_rejection(event: &Event, expected: &Expectation) -> Option<Rejection> {
    let found = match event {
        Event::OutputSequenceStart(_) => "a list",
        _ => "a block",
    };
    let place = match expected {
        Expectation::EmptyElement => "the tag of an element".to_string(),
        Expectation::EvenAttrAccumulation(_) => "the name of an attribute".to_string(),
        Expectation::OddAttrAccumulation(_, name) => {
            format!("the value of the attribute {}", shown(name))
        }
        Expectation::OpenElement(_) if matches!(event, Event::OutputBlockStart(_)) => {
            return Some(
                Rejection::new("the contents of an element include a block").with_notes([
                    "an element's attributes are a block straight after its tag, \
                     e.g. '[:p, { class: \"note\" }, \"text\"]'; its contents are text \
                     and elements",
                ]),
            )
        }
        Expectation::TaggedElement(_) | Expectation::OpenElement(_) => return None,
    };
    Some(
        Rejection::new(format!("{place} is {found}")).with_notes([
            "a tag, and the name and the value of an attribute, must each be a single \
             scalar, such as text or a number"
                .to_string(),
        ]),
    )
}

/// `name` quoted, and cut short if it is long.
fn shown(name: &str) -> String {
    const SHOWN: usize = 40;
    let mut shown: String = name.chars().take(SHOWN).collect();
    if name.chars().nth(SHOWN).is_some() {
        shown.push('…');
    }
    format!("{shown:?}")
}

fn name_rejection(what: &str, name: &str, rule: &str) -> Rejection {
    let name = shown(name);
    Rejection::new(format!("{name} cannot be the name of {what}")).with_notes([
        format!(
            "the name of {what} {rule}must not contain white space, control \
             characters, quotes, '<', '>', '/' or '='"
        ),
        "html has no way to escape a character in a name, only in text and \
         attribute values"
            .to_string(),
    ])
}

/// A markup element together with its content
#[derive(PartialEq, Eq, Debug)]
pub struct Element {
    tag: String,
    attrs: Vec<(String, String)>,
    content: Vec<Item>,
}

impl Element {
    pub fn new(tag: String, attrs: Vec<(String, String)>, content: Vec<Item>) -> Self {
        Element {
            tag,
            attrs,
            content,
        }
    }

    pub fn tag(&self) -> &str {
        &self.tag
    }

    pub fn attrs(&self) -> &Vec<(String, String)> {
        &self.attrs
    }

    pub fn items(&self) -> &Vec<Item> {
        &self.content
    }
}

/// An item in the model, either an element or text content
#[derive(PartialEq, Eq, Debug)]
pub enum Item {
    Element(Element),
    Content(String),
}

/// A specific serialisation (e.g. HTML5, XML, ...)
pub trait MarkupSerialiser {
    fn serialise(&mut self, root: Element) -> Result<(), RenderError>;
}

/// A partial element in construction, still expecting completion
#[derive(Debug)]
pub enum Expectation {
    /// Expecting a tag name
    EmptyElement,
    /// Expecting attributes, or the first of the contents
    TaggedElement(String),
    /// An open element receiving content or close
    OpenElement(Element),
    /// Accumulating attributes, expecting next key or close
    EvenAttrAccumulation(Vec<(String, String)>),
    /// Accumulating attributes, expecting a value
    OddAttrAccumulation(Vec<(String, String)>, String),
}

impl Expectation {
    /// Feed a string value to the current expectation
    ///
    /// Attributes read so far are moved into the next state, not copied, so
    /// that rendering an element is linear in how many it has (eu-0r3d6).
    pub fn feed_str(&mut self, value: String) {
        *self = match std::mem::replace(self, Expectation::EmptyElement) {
            Expectation::EmptyElement => Expectation::TaggedElement(value),
            Expectation::OpenElement(mut e) => {
                e.content.push(Item::Content(value));
                Expectation::OpenElement(e)
            }
            Expectation::EvenAttrAccumulation(attrs) => {
                Expectation::OddAttrAccumulation(attrs, value)
            }
            Expectation::OddAttrAccumulation(mut attrs, k) => {
                attrs.push((k, value));
                Expectation::EvenAttrAccumulation(attrs)
            }
            // Text where the attributes could be: the element has none
            Expectation::TaggedElement(tag) => {
                Expectation::OpenElement(Element::new(tag, vec![], vec![Item::Content(value)]))
            }
        }
    }

    /// Feed an attribute block to the current expectation
    pub fn feed_block(&mut self, block: Vec<(String, String)>) {
        if let Expectation::TaggedElement(tag) = self {
            *self = Expectation::OpenElement(Element::new(std::mem::take(tag), block, vec![]))
        }
    }

    /// Feed a child element to the current expectation
    pub fn feed_element(&mut self, element: Element) {
        match self {
            Expectation::OpenElement(e) => e.content.push(Item::Element(element)),
            // An element where the attributes could be: this one has none
            Expectation::TaggedElement(tag) => {
                *self = Expectation::OpenElement(Element::new(
                    std::mem::take(tag),
                    vec![],
                    vec![Item::Element(element)],
                ))
            }
            // Refused by `name_shape_rejection`
            _ => {}
        }
    }
}

/// An internal emitter requiring mutable state
///
/// Wrapped as interior of MarkupEmitter
pub struct MarkupEmitterInternal<S: MarkupSerialiser> {
    stack: Vec<Expectation>,
    result: Option<Element>,
    markup_serialiser: S,
}

impl<S> MarkupEmitterInternal<S>
where
    S: MarkupSerialiser,
{
    pub fn new(markup_serialiser: S) -> Self {
        MarkupEmitterInternal {
            stack: Vec::new(),
            result: None,
            markup_serialiser,
        }
    }

    pub fn serialiser(&self) -> &S {
        &self.markup_serialiser
    }

    /// Describe why `event` cannot be accepted in the current state, or
    /// `None` if it can.
    ///
    /// A markup document is a hiccup element — a sequence of tag, attribute
    /// block and contents — so at the document root only a sequence start
    /// makes sense. Anything else means the value being rendered is not
    /// markup at all, which used to abort the process partway through
    /// (a block root) or emit nothing at all (a scalar root); both now
    /// become a diagnostic naming the shape that was found (eu-1tkk.7.24).
    fn unacceptable(&self, event: &Event) -> Option<Rejection> {
        // At the document root nothing has been opened yet and no element
        // has been completed.
        let at_root = self.stack.is_empty() && self.result.is_none();
        match event {
            Event::OutputBlockStart(_) if at_root => Some(markup_rejection(
                "the value to render is a block, but markup output needs a \
                 hiccup element — a list whose first item is the tag",
            )),
            Event::OutputScalar(_, _) if at_root => Some(markup_rejection(
                "the value to render is a single scalar, but markup output \
                 needs a hiccup element — a list whose first item is the tag",
            )),
            // HTML has no list or block to write as a name or an attribute's
            // value. Passed over, it would put what follows out of step, and
            // text in the program would become a name.
            Event::OutputSequenceStart(_) | Event::OutputBlockStart(_) => self
                .stack
                .last()
                .and_then(|expected| name_shape_rejection(event, expected))
                .or_else(|| super::nested_too_deeply(self.stack.len(), event)),
            Event::OutputScalar(_, name) => match self.stack.last() {
                Some(Expectation::EmptyElement) => check_tag(&as_text(name)),
                Some(Expectation::EvenAttrAccumulation(_)) => check_attribute(&as_text(name)),
                _ => None,
            },
            // Guards for the two shapes that previously reached a panic!
            // inside `emit`. Both mean an attribute block was left open
            // where an element was expected.
            Event::OutputSequenceEnd
                if matches!(
                    self.stack.last(),
                    Some(Expectation::EvenAttrAccumulation(_))
                        | Some(Expectation::OddAttrAccumulation(_, _))
                ) =>
            {
                Some(markup_rejection(
                    "an attribute block is still open where markup output \
                     expected an element to close",
                ))
            }
            Event::OutputBlockEnd
                if self
                    .stack
                    .last()
                    .is_some_and(|e| !matches!(e, Expectation::EvenAttrAccumulation(_))) =>
            {
                Some(markup_rejection(
                    "a block was closed where markup output expected an \
                     attribute block; the value being rendered is not hiccup \
                     markup",
                ))
            }
            _ => super::nested_too_deeply(self.stack.len(), event),
        }
    }

    fn emit(&mut self, event: Event) -> Result<(), RenderError> {
        match event {
            Event::OutputScalar(_, prim) => {
                if let Some(mut top) = self.stack.pop() {
                    top.feed_str(as_text(&prim));
                    self.stack.push(top);
                }
            }
            Event::OutputSequenceStart(_) => {
                self.stack.push(Expectation::EmptyElement);
            }
            Event::OutputSequenceEnd => {
                if let Some(top) = self.stack.pop() {
                    let element = match top {
                        Expectation::TaggedElement(tag) => Element::new(tag, vec![], vec![]),
                        Expectation::OpenElement(e) => Element::new(e.tag, e.attrs, e.content),
                        Expectation::EmptyElement => return Ok(()), // discard
                        // Rejected by `unacceptable` before reaching here;
                        // drop the partial element rather than aborting the
                        // process should another route arrive (eu-1tkk.7.24).
                        _ => return Ok(()),
                    };

                    if let Some(mut top) = self.stack.pop() {
                        top.feed_element(element);
                        self.stack.push(top);
                    } else {
                        // We're done
                        self.result = Some(element)
                    }
                }
            }
            Event::OutputBlockStart(_) => {
                self.stack.push(Expectation::EvenAttrAccumulation(vec![]))
            }
            Event::OutputBlockEnd => {
                if let Some(top) = self.stack.pop() {
                    let attrs = match top {
                        Expectation::EvenAttrAccumulation(attrs) => attrs,
                        // Rejected by `unacceptable` before reaching here;
                        // drop the event rather than aborting the process
                        // should another route arrive (eu-1tkk.7.24).
                        _ => return Ok(()),
                    };

                    if let Some(mut top) = self.stack.pop() {
                        top.feed_block(attrs);
                        self.stack.push(top);
                    } else {
                        // attrs with no element!
                    }
                }
            }
            Event::OutputDocumentStart => {}
            Event::OutputDocumentEnd => {} // leave for now
            Event::OutputStreamStart => {}
            Event::OutputStreamEnd => {
                if let Some(root) = self.result.take() {
                    self.markup_serialiser.serialise(root)?;
                }
            }
            _ => {}
        }
        Ok(())
    }
}

pub struct MarkupEmitter<S>
where
    S: MarkupSerialiser,
{
    internal: RefCell<MarkupEmitterInternal<S>>,
}

impl<S> MarkupEmitter<S>
where
    S: MarkupSerialiser,
{
    pub fn new(markup_serialiser: S) -> Self {
        MarkupEmitter {
            internal: RefCell::new(MarkupEmitterInternal::new(markup_serialiser)),
        }
    }
}

impl<S> Emitter for MarkupEmitter<S>
where
    S: MarkupSerialiser,
{
    fn format_name(&self) -> &'static str {
        "html"
    }

    fn emit(&mut self, event: Event) -> Result<(), RenderError> {
        self.internal.borrow_mut().emit(event)
    }

    fn unacceptable(&self, event: &Event) -> Option<Rejection> {
        self.internal.borrow().unacceptable(event)
    }
}

/// Render value as text for tag, content or attribute key / value.
fn as_text(prim: &Primitive) -> String {
    match prim {
        Primitive::Null => "".to_string(),
        Primitive::Bool(b) => {
            if *b {
                "true".to_string()
            } else {
                "false".to_string()
            }
        }
        Primitive::Sym(s) => s.clone(),
        Primitive::Str(s) => s.clone(),
        Primitive::Num(n) => format!("{n}"),
        Primitive::ZonedDateTime(dt) => super::iso8601(dt),
    }
}

#[cfg(test)]
pub mod tests {

    use crate::eval::emit::RenderMetadata;

    use super::*;

    #[derive(Default)]
    pub struct TestSerialiser {
        pub root: Option<Element>,
    }

    impl MarkupSerialiser for TestSerialiser {
        fn serialise(&mut self, root: Element) -> Result<(), RenderError> {
            self.root = Some(root);
            Ok(())
        }
    }

    #[test]
    pub fn test_single_empty_div() {
        let events = vec![
            Event::OutputStreamStart,
            Event::OutputDocumentStart,
            Event::OutputSequenceStart(RenderMetadata::empty()),
            Event::OutputScalar(RenderMetadata::empty(), Primitive::Sym("div".to_string())),
            Event::OutputBlockStart(RenderMetadata::empty()),
            Event::OutputBlockEnd,
            Event::OutputSequenceEnd,
            Event::OutputDocumentEnd,
            Event::OutputStreamEnd,
        ];

        let serialiser = TestSerialiser::default();
        let mut emitter = MarkupEmitterInternal::new(serialiser);

        for e in events {
            emitter.emit(e).expect("test sink cannot fail");
        }

        assert_eq!(
            emitter.serialiser().root,
            Some(Element::new("div".to_string(), vec![], vec![]))
        );
    }

    #[test]
    pub fn test_nested_elements() {
        let events = vec![
            Event::OutputStreamStart,
            Event::OutputDocumentStart,
            Event::OutputSequenceStart(RenderMetadata::empty()),
            Event::OutputScalar(RenderMetadata::empty(), Primitive::Sym("div".to_string())),
            Event::OutputBlockStart(RenderMetadata::empty()),
            Event::OutputBlockEnd,
            Event::OutputSequenceStart(RenderMetadata::empty()),
            Event::OutputScalar(RenderMetadata::empty(), Primitive::Sym("span".to_string())),
            Event::OutputBlockStart(RenderMetadata::empty()),
            Event::OutputBlockEnd,
            Event::OutputSequenceEnd,
            Event::OutputSequenceEnd,
            Event::OutputDocumentEnd,
            Event::OutputStreamEnd,
        ];

        let serialiser = TestSerialiser::default();
        let mut emitter = MarkupEmitterInternal::new(serialiser);

        for e in events {
            emitter.emit(e).expect("test sink cannot fail");
        }

        assert_eq!(
            emitter.serialiser().root,
            Some(Element::new(
                "div".to_string(),
                vec![],
                vec![Item::Element(Element::new(
                    "span".to_string(),
                    vec![],
                    vec![]
                ))]
            ))
        );
    }

    #[test]
    pub fn test_attrs() {
        let events = vec![
            Event::OutputStreamStart,
            Event::OutputDocumentStart,
            Event::OutputSequenceStart(RenderMetadata::empty()),
            Event::OutputScalar(RenderMetadata::empty(), Primitive::Sym("div".to_string())),
            Event::OutputBlockStart(RenderMetadata::empty()),
            Event::OutputScalar(RenderMetadata::empty(), Primitive::Sym("id".to_string())),
            Event::OutputScalar(RenderMetadata::empty(), Primitive::Str("foo".to_string())),
            Event::OutputBlockEnd,
            Event::OutputSequenceEnd,
            Event::OutputDocumentEnd,
            Event::OutputStreamEnd,
        ];

        let serialiser = TestSerialiser::default();
        let mut emitter = MarkupEmitterInternal::new(serialiser);

        for e in events {
            emitter.emit(e).expect("test sink cannot fail");
        }

        assert_eq!(
            emitter.serialiser().root,
            Some(Element::new(
                "div".to_string(),
                vec![("id".to_string(), "foo".to_string())],
                vec![],
            ))
        );
    }

    /// The rejection, if any, of `name` as a tag and as an attribute.
    fn refused(name: &str) -> (bool, bool) {
        let scalar = || Event::OutputScalar(RenderMetadata::empty(), Primitive::Str(name.into()));
        let mut emitter = MarkupEmitterInternal::new(TestSerialiser::default());
        emitter
            .emit(Event::OutputSequenceStart(RenderMetadata::empty()))
            .expect("test sink cannot fail");
        let tag = emitter.unacceptable(&scalar()).is_some();
        let mut emit = |event: Event| emitter.emit(event).expect("test sink cannot fail");
        emit(Event::OutputScalar(
            RenderMetadata::empty(),
            Primitive::Str("p".into()),
        ));
        emit(Event::OutputBlockStart(RenderMetadata::empty()));
        let attribute = emitter.unacceptable(&scalar()).is_some();
        // The same text is always fine as an attribute's value.
        emitter
            .emit(Event::OutputScalar(
                RenderMetadata::empty(),
                Primitive::Str("title".into()),
            ))
            .expect("test sink cannot fail");
        assert_eq!(emitter.unacceptable(&scalar()), None);
        (tag, attribute)
    }

    #[test]
    pub fn test_names_html_cannot_hold_are_refused() {
        for name in ["div", "h1", "my-element", "svg:rect", "x.y", "p\u{e9}"] {
            assert_eq!(refused(name), (false, false), "{name:?}");
        }
        // Names that frameworks give attributes, but that no tag can have.
        for name in ["@click", ":class", "#ref", "[value]", "(input)", "1", "!--"] {
            assert_eq!(refused(name), (true, false), "{name:?}");
        }
        for name in [
            "", "a b", "a\tb", "a\nb", "a\u{c}b", "a\0", "a/b", "a>b", "a<b", "a=b", "a\"b", "a'b",
        ] {
            assert_eq!(refused(name), (true, true), "{name:?}");
        }
    }
}
