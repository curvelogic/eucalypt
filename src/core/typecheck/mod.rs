//! Gradual type system for eucalypt.
//!
//! This module provides the full type-checking infrastructure:
//!
//! - [`aliases`] — type aliases and the scopes that declare them
//! - [`types`] — `Type` enum, `TypeScheme`, and `TypeVarId`
//! - [`parse`] — recursive descent parser for type annotation strings
//! - [`error`] — `TypeWarning` diagnostic produced by the type checker
//! - [`names`] — names in annotations that name no type
//! - [`subtype`] — subtyping (`<:`) and consistency (`~`) relations
//! - [`check`] — bidirectional type checker over core expressions
//! - [`unify`] — first-order unification and polymorphic scheme instantiation
//!
//! Type issues are always reported as warnings — they never prevent evaluation.
//! `docs/development/type-system.md` describes the type system as it is.
//!
//! Comments here cite the specs that parts were built from. "§A" and "§B"
//! codes are sections of specs that were deleted once built, and "design §2.1"
//! to "§4.3" of the prefix-list design. `internal/README.md` says how to read
//! them.

pub mod aliases;
pub mod check;
pub mod error;
pub mod names;
pub mod parse;
pub mod resolve_typedata;
pub mod subtype;
pub mod types;
pub mod unify;
