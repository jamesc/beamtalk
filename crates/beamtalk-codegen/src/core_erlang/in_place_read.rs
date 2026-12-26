// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Reads of a `List` or a `Tuple` that compiled code makes itself (BT-7120).
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! A send to a receiver of a known built-in class tests the receiver's
//! representation and then calls the `dispatch/3` of its module. For
//! `List>>first` that call costs several times what the read does. So behind the
//! same test the read is made in place. Where the method would do more than read
//! (`first` of an empty list, an index that is out of range) the send is made as
//! before, and raises the method's own error.
//!
//! No class can change what these selectors answer: a method is looked up in the
//! receiver's class first, there is no extension step, and the runtime refuses
//! to load a stdlib module with another source for a method that is compiled in
//! place ([`super::inlined_methods`], which asks [`classes_read_in_place`]).

use beamtalk_cerl_doc::{Document, docvec, form, leaf};

use super::CoreErlangGenerator;
use super::primitives::value_types::tuple_at_doc;

const LIST: &str = "bt@stdlib@list";
const TUPLE: &str = "bt@stdlib@tuple";

/// The classes whose `selector` is read in place when the receiver is known to be of the class.
///
/// The runtime refuses to load a stdlib module that changes one of these methods, so no other
/// method is read in place, whatever [`CoreErlangGenerator::read_in_place_doc`] has an arm for.
pub(super) fn classes_read_in_place(selector: &str) -> Option<&'static [&'static str]> {
    match selector {
        "first" | "rest" | "isEmpty" => Some(&["List"]),
        "size" => Some(&["List", "Tuple"]),
        "at:" => Some(&["Tuple"]),
        _ => None,
    }
}

impl CoreErlangGenerator {
    /// What `selector` sent to `receiver` answers, for a receiver that has passed the test for
    /// the class in `module`. `send` is the call of that module. It is all there is for a
    /// selector that is not read in place.
    pub(in crate::core_erlang) fn read_in_place_doc(
        &mut self,
        module: &str,
        selector: &str,
        receiver: &str,
        args: &[String],
        send: Document<'static>,
    ) -> Document<'static> {
        let class = match module {
            LIST => "List",
            TUPLE => "Tuple",
            _ => return send,
        };
        if !classes_read_in_place(selector).is_some_and(|classes| classes.contains(&class)) {
            return send;
        }
        let list = || leaf::var(receiver.to_string());
        match (module, selector, args) {
            (LIST, "first", []) => {
                let head = self.fresh_temp_var("Head");
                let cell = docvec!["[", leaf::var(head.clone()), "|_]"];
                read_or(list(), cell, leaf::var(head), send)
            }
            (LIST, "rest", []) => {
                let tail = self.fresh_temp_var("Tail");
                let cell = docvec!["[_|", leaf::var(tail.clone()), "]"];
                read_or(list(), cell, leaf::var(tail), send)
            }
            (LIST, "isEmpty", []) => form::call("erlang", "=:=", [list(), Document::Str("[]")]),
            (LIST, "size", []) => {
                self.annotate_current_send_call(form::call("erlang", "length", [list()]))
            }
            (TUPLE, "size", []) => form::call("erlang", "tuple_size", [list()]),
            (TUPLE, "at:", [index]) => tuple_at_doc(&leaf::var(index.clone()), &list(), send),
            _ => send,
        }
    }
}

/// `answer` when `value` matches `pattern`, else `send`.
fn read_or(
    value: Document<'static>,
    pattern: Document<'static>,
    answer: Document<'static>,
    send: Document<'static>,
) -> Document<'static> {
    let layout = form::Layout::Flat;
    form::case_of(
        value,
        [
            form::clause([pattern], None, answer, layout),
            form::clause([leaf::var("_")], None, send, layout),
        ],
        layout,
    )
}
