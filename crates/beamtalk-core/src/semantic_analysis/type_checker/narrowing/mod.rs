// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Narrowing subsystem.
//!
//! Type-test expressions like `x isNil`, `x class = Foo`, `x isKindOf: Bar`,
//! and Result-shape checks produce a [`NarrowingInfo`] describing how the
//! tested variable's type changes in the true / false branches of
//! `ifTrue:` / `ifFalse:` / `ifTrue:ifFalse:`. The detection table lives in
//! [`rules`]; the shared detection entry point is [`detect`].
//!
//! A detected refinement is pushed as a [`refinement::RefinementLayer`]; its scope
//! (block-local, or method-remainder for post-guard narrowing) is the env it is
//! pushed onto.
//!
//! AST visitors used by the narrowing machinery (divergence checks,
//! reassignment scans) live in [`visitors`]. Variable-name extraction
//! (including `self.field` synthetic keys) lives in [`extract`].
//!
//! Refinement — resolving a detected shape against the current `TypeEnv`
//! to compute concrete branch types — lives in [`refine`].

pub(crate) mod extract;
pub(crate) mod facts;
pub(crate) mod info;
mod refine;
pub(crate) mod refinement;
pub(crate) mod rules;
pub(crate) mod visitors;

use crate::ast::Expression;

pub(crate) use info::{ClassTestInfo, ClassTestKind, NarrowingInfo, SingletonName};
pub(crate) use rules::singleton_eq::detect_binary as detect_singleton_eq;

/// Detect a narrowing from a receiver expression.
///
/// Recursively unwraps all nested top-level parentheses, then dispatches
/// through the
/// [`rules::RULES`] table. The first rule to match wins; rules are written to
/// be mutually exclusive by shape (different expression variants or
/// selectors), so order is not semantically significant.
///
/// Returns `None` when no rule matches.
pub(crate) fn detect(receiver: &Expression) -> Option<NarrowingInfo> {
    let receiver = receiver.unwrap_parens();
    rules::RULES.iter().find_map(|rule| (rule.detect)(receiver))
}
