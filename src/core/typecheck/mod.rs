//! Gradual type system for eucalypt.
//!
//! This module provides the full type-checking infrastructure:
//!
//! - [`aliases`] — type aliases and the scopes that declare them
//! - [`types`] — `Type` enum, `TypeScheme`, and `TypeVarId`
//! - [`parse`] — recursive descent parser for type annotation strings
//! - [`env`] — scoped type environment (`TypeEnv`)
//! - [`error`] — `TypeWarning` diagnostic produced by the type checker
//! - [`names`] — names in annotations that name no type
//! - [`subtype`] — subtyping (`<:`) and consistency (`~`) relations
//! - [`check`] — bidirectional type checker over core expressions
//! - [`unify`] — first-order unification and polymorphic scheme instantiation
//!
//! Type issues are always reported as warnings — they never prevent evaluation.
//! See `docs/development/gradual-typing-spec.md` for the full specification.

pub mod aliases;
pub mod check;
pub mod env;
pub mod error;
pub mod names;
pub mod parse;
pub mod resolve_typedata;
pub mod subtype;
pub mod types;
pub mod unify;
