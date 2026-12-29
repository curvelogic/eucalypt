//! `SourceError` are parse and format errors for foreign formats
//! (YAML etc.)`
use crate::{
    common::{integer::integer_too_large_message, sourcemap::SourceMap},
    core::error::CoreError,
    syntax::{error::ParserError, span::HasSpan},
};
use codespan::Span;
use codespan_reporting::{
    diagnostic::{Diagnostic, Label},
    files,
};
use thiserror::Error;

/// Parse and format errors for foreign data formats (YAML, JSON, TOML,
/// XML, EDN, CSV, …) loaded as eucalypt sources.
#[derive(Debug, Error)]
pub enum SourceError {
    #[error("invalid yaml or json syntax: {0}")]
    InvalidYaml(String, usize, Span),
    #[error("invalid jsonl: {0}")]
    InvalidJsonl(String, usize, Span),
    #[error("invalid xml syntax {0}")]
    InvalidXml(String, usize, Span),
    #[error("invalid toml syntax {0}")]
    InvalidToml(String, usize, Span),
    #[error("invalid edn: {0}")]
    InvalidEdn(Box<edn_format::ParserErrorWithContext>, usize),
    #[error("character set error after {0}")]
    CharSetError(String, usize),
    #[error("invalid key {0}")]
    InvalidBlockKey(String, usize, Span),
    #[error("could not parse number {0}")]
    InvalidNumber(String, usize, Span),
    #[error("{}", integer_too_large_message(.0))]
    IntegerTooLarge(String, usize, Span),
    #[error("bad source format: {0}")]
    InvalidSource(String, Option<usize>),
    #[error("embedded eucalypt error {0}")]
    EmbeddedCoreError(CoreError, usize, Span),
    #[error("embedded eucalypt parse error {0}")]
    EmbeddedParserError(ParserError, usize, Span),
    #[error("nested too deeply: more than {0} levels")]
    NestedTooDeeply(usize, usize, Span),
    #[error("unknown source format {0}")]
    UnknownSourceFormat(String, Option<usize>),
    #[error(transparent)]
    Files(#[from] files::Error),
}

impl HasSpan for SourceError {
    fn span(&self) -> Span {
        match *self {
            SourceError::InvalidYaml(_, _, s) => s,
            SourceError::InvalidJsonl(_, _, s) => s,
            SourceError::InvalidXml(_, _, s) => s,
            SourceError::InvalidToml(_, _, s) => s,
            SourceError::CharSetError(_, _) => Span::default(),
            SourceError::InvalidBlockKey(_, _, s) => s,
            SourceError::InvalidNumber(_, _, s) => s,
            SourceError::IntegerTooLarge(_, _, s) => s,
            SourceError::InvalidSource(_, _) => Span::default(),
            SourceError::EmbeddedCoreError(_, _, s) => s,
            SourceError::EmbeddedParserError(_, _, s) => s,
            SourceError::NestedTooDeeply(_, _, s) => s,
            SourceError::Files(_) => Span::default(),
            SourceError::UnknownSourceFormat(_, _) => Span::default(),
            SourceError::InvalidEdn(_, _) => Span::default(),
        }
    }
}

impl SourceError {
    /// The file the error is in, or `None` for an error (such as a
    /// failure to read the file list, or to fetch a git import) that belongs
    /// to no single file.
    pub fn file_id(&self) -> Option<usize> {
        match *self {
            SourceError::InvalidYaml(_, f, _) => Some(f),
            SourceError::InvalidJsonl(_, f, _) => Some(f),
            SourceError::InvalidXml(_, f, _) => Some(f),
            SourceError::InvalidToml(_, f, _) => Some(f),
            SourceError::CharSetError(_, f) => Some(f),
            SourceError::InvalidBlockKey(_, f, _) => Some(f),
            SourceError::InvalidNumber(_, f, _) => Some(f),
            SourceError::IntegerTooLarge(_, f, _) => Some(f),
            SourceError::InvalidSource(_, f) => f,
            SourceError::EmbeddedCoreError(_, f, _) => Some(f),
            SourceError::EmbeddedParserError(_, f, _) => Some(f),
            SourceError::NestedTooDeeply(_, f, _) => Some(f),
            SourceError::Files(_) => None,
            SourceError::UnknownSourceFormat(_, f) => f,
            SourceError::InvalidEdn(_, f) => Some(f),
        }
    }

    pub fn to_diagnostic(&self, source_map: &SourceMap) -> Diagnostic<usize> {
        match self {
            SourceError::EmbeddedCoreError(e, _, _) => e.to_diagnostic(source_map),
            SourceError::EmbeddedParserError(e, _, _) => e.to_diagnostic(),
            _ => Diagnostic::error()
                .with_message(format!("{self}"))
                .with_labels(
                    self.file_id()
                        .map(|f| vec![Label::primary(f, self.span())])
                        .unwrap_or_default(),
                ),
        }
    }
}
