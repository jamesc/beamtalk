// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The development check of a constructor that runs in the caller (ADR 0167 §4).
//!
//! **DDD Context:** Code Generation
//!
//! A class-side constructor runs in the caller when the compiler's allow-list
//! proves that it creates nothing tied to the process that runs it. In a build
//! that is not optimised, its body is bracketed by
//! `beamtalk_constructor_check:snapshot/0` and `check/3`, which log a warning
//! when it did leave something there. The check is part of the constructor's own
//! function, so every route to it (static, dynamic, `perform:`) is covered.
//!
//! The constructor a `Value` class gets from the compiler runs in the caller too.
//! It is checked when one of its field defaults runs code: a literal creates
//! nothing.

use super::CoreErlangGenerator;
use beamtalk_cerl_doc::form::{Layout, call, let_in, seq};
use beamtalk_cerl_doc::{Document, leaf};
use beamtalk_core::ast::ClassDefinition;

const CHECK_MODULE: &str = "beamtalk_constructor_check";

impl CoreErlangGenerator {
    /// `body`, the body of the class-side method `selector` of `class`, checked
    /// when that method is a constructor proven to run in the caller.
    pub(in crate::core_erlang) fn checked_class_method_body(
        &self,
        class: &ClassDefinition,
        selector: &str,
        body: Document<'static>,
    ) -> Document<'static> {
        // `new` is never in `own_in_caller_constructors`: its verdict is the
        // `new` entry of `direct_constructors`, which a class with a `new` of its
        // own has only when that `new` is proven.
        let in_caller = if selector == "new" {
            self.own_direct_constructors.iter().any(|own| own == "new")
        } else {
            self.own_in_caller_constructors
                .iter()
                .any(|own| own == selector)
        };
        if in_caller {
            self.checked_constructor_body(class, selector, body)
        } else {
            body
        }
    }

    /// `body`, the body of the `new/0` the compiler generates for the `Value`
    /// class `class`, checked when a default of one of its own fields runs code.
    /// An inherited field is the business of the superclass's `new/0`, which this
    /// one calls.
    pub(in crate::core_erlang) fn checked_value_new_body(
        &self,
        class: &ClassDefinition,
        body: Document<'static>,
    ) -> Document<'static> {
        let runs_code = class
            .state
            .iter()
            .filter_map(|field| field.default_value.as_ref())
            .any(|default| !Self::is_trivial_subexpr(default));
        if runs_code {
            self.checked_constructor_body(class, "new", body)
        } else {
            body
        }
    }

    fn checked_constructor_body(
        &self,
        class: &ClassDefinition,
        selector: &str,
        body: Document<'static>,
    ) -> Document<'static> {
        if !self.constructor_check {
            return body;
        }
        let before = || leaf::var("ConstructorBefore");
        let result = || leaf::var("ConstructorResult");
        let check = call(
            CHECK_MODULE,
            "check",
            [
                leaf::atom(class.name.name.to_string()),
                leaf::atom(selector.to_string()),
                before(),
            ],
        );
        let_in(
            before(),
            call(CHECK_MODULE, "snapshot", []),
            let_in(
                result(),
                body,
                seq(check, result(), Layout::Block),
                Layout::Block,
            ),
            Layout::Block,
        )
    }
}
