// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The typed value carrier of a state-threading construct (BT-5913).
//!
//! A control construct that threads state (a loop, a fold, a conditional,
//! `on:do:`/`ensure:`) answers a tuple instead of a plain value: `{Value,
//! State}` (element 1 is the value, element 2 the next `State`/`StateAcc`) or
//! `{Value, State, Self}` (a value-type method also hands back `Self`).
//!
//! * [`ThreadedCarrier`] is that tuple *expression*. Only the construct
//!   builders make one, and only [`CoreErlangGenerator::lower_expression`]'s
//!   [`Lowered::Carrier`] arm carries it, so a plain value `Document` can
//!   never be mistaken for one (and the reverse): `generate_expression` answers
//!   a value only.
//! * [`CarrierRef`] is that tuple once bound to a variable. It is the one
//!   place the slot positions (`element(1, …)`, `element(2, …)`, …) are
//!   written, so no lowering code spells a raw `element(2, …)` unpack.

use beamtalk_cerl_doc::{Document, form, leaf};

/// Position of the value in a carrier tuple.
const VALUE_SLOT: usize = 1;
/// Position of the next `State`/`StateAcc` in a carrier tuple.
const STATE_SLOT: usize = 2;
/// Position of the next `Self` in a value-type carrier tuple.
const SELF_SLOT: usize = 3;

/// A construct's answer tuple expression, not yet bound to a variable.
#[must_use = "a carrier carries state; bind it with `CarrierRef` or splice it"]
#[derive(Debug, Clone)]
pub(in crate::core_erlang) struct ThreadedCarrier {
    doc: Document<'static>,
}

impl ThreadedCarrier {
    /// Wraps the tuple expression a construct builder produced.
    pub(in crate::core_erlang) fn new(doc: Document<'static>) -> Self {
        Self { doc }
    }

    /// The tuple expression, for the one place that binds it (`let T = … in`).
    pub(in crate::core_erlang) fn into_doc(self) -> Document<'static> {
        self.doc
    }
}

/// A carrier tuple bound to the variable `var`.
#[derive(Debug, Clone)]
pub(in crate::core_erlang) struct CarrierRef {
    var: String,
}

impl CarrierRef {
    pub(in crate::core_erlang) fn new(var: impl Into<String>) -> Self {
        Self { var: var.into() }
    }

    fn slot(&self, index: usize) -> Document<'static> {
        form::element(index, leaf::var(self.var.clone()))
    }

    /// `element(1, T)`: the construct's value.
    pub(in crate::core_erlang) fn value(&self) -> Document<'static> {
        self.slot(VALUE_SLOT)
    }

    /// `element(2, T)`: the next `State`/`StateAcc`.
    pub(in crate::core_erlang) fn state(&self) -> Document<'static> {
        self.slot(STATE_SLOT)
    }

    /// `element(3, T)`: the next `Self` of a value-type carrier.
    pub(in crate::core_erlang) fn self_slot(&self) -> Document<'static> {
        self.slot(SELF_SLOT)
    }

    /// `element(index, T)` for a family slot past the value (ADR 0122).
    pub(in crate::core_erlang) fn family_slot(&self, index: usize) -> Document<'static> {
        self.slot(index)
    }
}
