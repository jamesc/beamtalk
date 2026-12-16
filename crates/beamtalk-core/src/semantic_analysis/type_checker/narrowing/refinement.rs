// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Environment-level refinement layers.
//!
//! A [`RefinementLayer`] is a single narrowing pushed by a rule — it binds one
//! variable to a narrowed type. How far it survives is the caller's choice of
//! environment, not a property of the layer: a block-scoped refinement is
//! pushed onto a child env that is dropped with the block, a method-remainder
//! one (post-guard narrowing after `isNil ifTrue: [^err]`) onto the method's
//! own env.
//!
//! Extracted from `inference.rs`.

use crate::semantic_analysis::type_checker::{EnvKey, InferredType};

/// A single `variable -> type` binding pushed by a narrowing rule.
///
/// Today, the type environment stores narrowed types as plain bindings; the
/// layer gives the rule API one shape to push (`TypeEnv::push_refinement`).
/// Multiple layers are pushed as a stack, but since current rules only narrow
/// one variable at a time the stack depth matches the number of active
/// refinements.
#[derive(Debug, Clone)]
pub(crate) struct RefinementLayer {
    /// Env key being refined. `EnvKey::SelfField(..)` for synthetic
    /// `self.<field>` bindings.
    pub(crate) variable: EnvKey,
    /// The refined type.
    pub(crate) ty: InferredType,
}

impl RefinementLayer {
    /// Build a refinement of `variable` to `ty`.
    pub(crate) fn new(variable: EnvKey, ty: InferredType) -> Self {
        Self { variable, ty }
    }
}
