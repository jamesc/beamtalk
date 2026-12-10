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
//!   builders make one, so a builder's signature says it answers a carrier
//!   and not a plain value `Document`.
//! * [`Lowered`] is what lowering one expression answers: a plain value or a
//!   carrier. `generate_expression` accepts only a value and errors on a
//!   carrier; `generate_carrier_expression` is the entry for a position that
//!   unpacks one.
//! * [`CarrierRef`] is that tuple once bound to a variable. Read a carrier's
//!   slots through it (`element(1, …)`, `element(2, …)`, …) rather than
//!   spelling a raw `element(N, leaf::var(..))`. The conversion covers the
//!   lowering code's carrier unpacks; the tuples that are not carriers (a
//!   `{reply, Result, State}` dispatch result, `ClassSelf`, the IR's own
//!   `render_carrier_read`) keep their raw reads, and a few carrier reads in
//!   `fold_driver.rs`/`gen_server/methods.rs` use a computed index. Part 2
//!   (BT-5913) adds the check that enforces it.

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

    /// `element(1, <carrier>)`: the construct's value, its state dropped.
    pub(in crate::core_erlang) fn into_value_doc(self) -> Document<'static> {
        form::element(VALUE_SLOT, self.doc)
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

/// The message of the `Internal` error a carrier read as a value raises
/// (`Lowered::into_value`). The fault-injection tests match on it.
pub(in crate::core_erlang) const CARRIER_IN_VALUE_POSITION: &str =
    "a state-threading construct answered a carrier where a value is read";

/// What lowering one expression produced: a plain value, or a threading
/// construct's carrier tuple. `generate_expression` accepts only a value;
/// a caller that expects a carrier asks `generate_carrier_expression`.
#[must_use = "a Lowered carrier carries state; unpack it with `CarrierRef`"]
#[derive(Debug, Clone)]
pub(in crate::core_erlang) enum Lowered {
    Value(Document<'static>),
    Carrier(ThreadedCarrier),
}

impl From<Document<'static>> for Lowered {
    fn from(doc: Document<'static>) -> Self {
        Self::Value(doc)
    }
}

impl From<ThreadedCarrier> for Lowered {
    fn from(carrier: ThreadedCarrier) -> Self {
        Self::Carrier(carrier)
    }
}

impl Lowered {
    /// Rewrites the document, keeping its shape: a prefix that is spliced
    /// ahead of a construct (a scrutinee's prelude) leaves a carrier a carrier.
    pub(in crate::core_erlang) fn map(
        self,
        f: impl FnOnce(Document<'static>) -> Document<'static>,
    ) -> Self {
        match self {
            Self::Value(doc) => Self::Value(f(doc)),
            Self::Carrier(carrier) => Self::Carrier(ThreadedCarrier::new(f(carrier.into_doc()))),
        }
    }

    /// The document in whichever shape lowering produced, for a caller that
    /// already decided the shape with its own predicate (an open-chain loop
    /// or a conditional arm's statement walker). Prefer [`Self::into_value`]
    /// or [`Self::into_carrier`]; each remaining caller is listed in
    /// `docs/agents/expanded.md` § State-Threading Codegen.
    pub(in crate::core_erlang) fn into_doc(self) -> Document<'static> {
        match self {
            Self::Value(doc) => doc,
            Self::Carrier(carrier) => carrier.into_doc(),
        }
    }

    /// The document of a statement whose result is thrown away. A carrier's
    /// state is dropped too: the caller's own predicate has decided that
    /// nothing the construct threads is read afterwards (a construct that
    /// threads a local of the body is a producer and never reaches here).
    pub(in crate::core_erlang) fn into_discarded(self) -> Document<'static> {
        match self {
            Self::Value(doc) => doc,
            Self::Carrier(carrier) => carrier.into_doc(),
        }
    }

    /// The value, unwrapping a carrier's value slot (BT-5974): a local bound
    /// to a construct that threads only scratch state of its own arms (an
    /// arm-local write) takes the construct's value, never the tuple.
    pub(in crate::core_erlang) fn into_unwrapped_value(self) -> Document<'static> {
        match self {
            Self::Value(doc) => doc,
            Self::Carrier(carrier) => carrier.into_value_doc(),
        }
    }

    /// The value, or an internal error when a construct answered a carrier at
    /// a position that reads a value (the state it carries would be dropped).
    pub(in crate::core_erlang) fn into_value(
        self,
        what: &str,
    ) -> super::error::Result<Document<'static>> {
        match self {
            Self::Value(doc) => Ok(doc),
            Self::Carrier(_) => Err(super::error::CodeGenError::Internal(format!(
                "{what}: {CARRIER_IN_VALUE_POSITION}"
            ))),
        }
    }

    /// The carrier, or an internal error when the construct answered a plain value.
    pub(in crate::core_erlang) fn into_carrier(
        self,
        what: &str,
    ) -> super::error::Result<ThreadedCarrier> {
        match self {
            Self::Carrier(carrier) => Ok(carrier),
            Self::Value(_) => Err(super::error::CodeGenError::Internal(format!(
                "{what}: expected a state-threading carrier, got a plain value"
            ))),
        }
    }
}
