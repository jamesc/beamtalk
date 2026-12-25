// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! OTP `gen_server` callback code generation.
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! Generates the standard OTP callbacks: `init/1`, `handle_continue/2`,
//! `handle_cast/2`, `handle_call/3`, `handle_info/2`, `code_change/3`,
//! and `terminate/2`.

use crate::core_erlang::sentinel_tags;
use beamtalk_cerl_doc::docvec;
use beamtalk_cerl_doc::form::{self, Layout};
use beamtalk_cerl_doc::{Document, leaf};

use ecow::EcoString;

/// A Block-layout `let var = value in`, with the rest of the sequence on the
/// next line.
fn bind(
    var: Document<'static>,
    value: Document<'static>,
    body: Document<'static>,
) -> Document<'static> {
    form::let_in(var, value, body, Layout::Block)
}

/// A Block-layout `case`: one clause per line between `of` and `end`.
fn case_block(
    scrutinee: Document<'static>,
    clauses: impl IntoIterator<Item = Document<'static>>,
) -> Document<'static> {
    form::case_of(scrutinee, clauses, Layout::Block)
}

/// A Block-layout clause with the always-true guard: `<patterns> when 'true' ->`
/// with the body nested beneath.
fn arm(
    patterns: impl IntoIterator<Item = Document<'static>>,
    body: Document<'static>,
) -> Document<'static> {
    form::clause(patterns, None, body, Layout::Block)
}

/// A one-line clause: `<patterns> when 'true' -> body`.
fn arm_inline(
    patterns: impl IntoIterator<Item = Document<'static>>,
    body: Document<'static>,
) -> Document<'static> {
    form::clause(patterns, None, body, Layout::Flat)
}

/// `call 'maps':'get'('__skip_initialize__', InitArgs, 'false')`: the flag a
/// child's `init/1` sets when it calls its parent's as a state-building helper.
fn skip_initialize_flag() -> Document<'static> {
    form::call(
        "maps",
        "get",
        [
            leaf::atom(sentinel_tags::SKIP_INITIALIZE),
            leaf::var("InitArgs"),
            leaf::atom("false"),
        ],
    )
}

/// The `case` on [`skip_initialize_flag`]: `on_helper` is its `'true'` clause
/// (a parent-helper call), `on_leaf` its `'false'` one.
fn skip_initialize_case(
    on_helper: Document<'static>,
    on_leaf: Document<'static>,
) -> Document<'static> {
    case_block(skip_initialize_flag(), [on_helper, on_leaf])
}

/// `{'noreply', state}`.
fn noreply(state: Document<'static>) -> Document<'static> {
    form::tuple([leaf::atom("noreply"), state])
}

/// An internal (non-field) key every compiled actor's state map carries.
#[derive(Debug, Clone, Copy)]
enum InternalStateKey {
    /// `'__class_mod__'`: the instance's compiled class module.
    ClassMod,
    /// `'__shape_version__'`: ADR 0123's hot-reload shape version.
    ShapeVersion,
}

impl InternalStateKey {
    fn name(self) -> &'static str {
        match self {
            Self::ClassMod => sentinel_tags::CLASS_MOD,
            Self::ShapeVersion => "__shape_version__",
        }
    }
}

/// The internal keys of an actor's state map, in the order `init/1` writes
/// them. The single source for both the initial state map
/// (`internal_state_prefix_doc`) and the committed-state guard
/// (`clean_state_let`, BT-4113).
const INTERNAL_STATE_KEYS: [InternalStateKey; 2] =
    [InternalStateKey::ClassMod, InternalStateKey::ShapeVersion];

/// BT-4113: the declared fields (the class's and its ancestors') a
/// committed state map of an actor holds when it carries no codegen-internal
/// `__local__` temporaries; with [`INTERNAL_STATE_KEYS`], its whole key set.
/// Built by `committed_state_keys`.
#[derive(Debug)]
struct CommittedStateKeys(Vec<EcoString>);

/// BT-4113: `let <dest> = <src with __local__ temporaries stripped> in`.
///
/// With a known committed key set (`committed_state_keys`), a new state that
/// holds every one of those keys **and** has exactly that many keys holds
/// nothing else, so no `__local__` key: it is kept as is. Anything else (a
/// temporary present, or a field set that differs from the compile-time one,
/// e.g. after hot reload or in a stale subclass of a redefined ancestor)
/// pays for `beamtalk_actor:strip_local_temps/1`'s scan of every key. The
/// check is one map pattern match plus `map_size/1`, with no key-name
/// inspection. Without a key set, it always strips.
///
/// Checking presence as well as size keeps the fast path sound whatever the
/// runtime field set is. A size check alone would let a `__local__` key
/// through whenever the live map had one declared field fewer than the
/// compile-time count, and a stale subclass can: redefining a superclass
/// migrates its loaded subclasses' live instances
/// (`beamtalk_repl_loader_activate:hot_reload_descendants/2`) and their `init/1`
/// calls the new superclass `init/1`, but their own modules are never
/// recompiled.
fn clean_state_let(
    dest: &'static str,
    src: &'static str,
    state_keys: Option<&CommittedStateKeys>,
    body: Document<'static>,
) -> Document<'static> {
    let strip = form::call("beamtalk_actor", "strip_local_temps", [leaf::var(src)]);
    let value = match state_keys {
        None => strip,
        Some(CommittedStateKeys(fields)) => {
            let keys = INTERNAL_STATE_KEYS
                .iter()
                .map(|k| k.name().to_owned())
                .chain(fields.iter().map(ToString::to_string));
            let mut pattern: Vec<Document<'static>> = Vec::new();
            let mut size: i64 = 0;
            for (i, key) in keys.enumerate() {
                if i > 0 {
                    pattern.push(Document::Str(", "));
                }
                pattern.push(leaf::atom(key));
                pattern.push(Document::Str(" := "));
                pattern.push(leaf::var(format!("_Key{i}")));
                size += 1;
            }
            case_block(
                leaf::var(src),
                [
                    form::clause(
                        [docvec!["~{", Document::Vec(pattern), "}~"]],
                        Some(form::call(
                            "erlang",
                            "=:=",
                            [
                                form::call("erlang", "map_size", [leaf::var(src)]),
                                leaf::int_lit(size),
                            ],
                        )),
                        leaf::var(src),
                        Layout::Flat,
                    ),
                    form::clause([leaf::var("_")], None, strip, Layout::Flat),
                ],
            )
        }
    };
    bind(leaf::var(dest), value, body)
}

/// The Core Erlang variable names of one pdict install / uninstall bracket
/// around a `safe_dispatch` (BT-4888): the `State` the install replaced, the
/// uninstall's result, and the call-stack erase's result.
struct PdictVars {
    old: String,
    restore: String,
    clear: String,
}

impl PdictVars {
    /// The single bracket of a `handle_call` / `handle_cast` / continuation
    /// dispatch.
    fn reentrant() -> Self {
        Self {
            old: "_OldState".to_string(),
            restore: "_RestoreOk".to_string(),
            clear: "_ClearStack".to_string(),
        }
    }
}

mod handle_continue;
mod init;
mod lifecycle;
mod messages;
