// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Sendability validators (ADR 0103) that run outside the type checker.
//!
//! The type checker owns the message-argument, `spawnWith:`, and Announcement
//! sendability checks (it has the inferred argument types in hand). This module
//! holds the checks that need data the type checker does not carry:
//!
//! * **Block-capture check (Phase 2):** a Phase 3 validator that joins
//!   the semantic-analysis `CapturedVar` set (name-only, computed after type
//!   checking) with the type checker's `type_map` to recover each captured
//!   variable's inferred type, then applies the shared [`sendability::tier_of_recording`]
//!   core. This is genuinely new analysis — there is no closure-conversion pass
//!   and the existing capture datasets are invisible to the type checker
//!   (ADR 0103 §Checked boundaries #2).
//!
//! All findings reuse the single tier-derivation core so the tiers cannot drift
//! from the type checker's boundary checks.

use std::collections::HashMap;

use ecow::EcoString;

use crate::ast::{Block, ClassKind, Expression, Module};
use crate::ast_walker::walk_expression;
use crate::semantic_analysis::alias_registry::AliasRegistry;
use crate::semantic_analysis::type_checker::known_remote::{self, KnownRemote};
use crate::semantic_analysis::type_checker::sendability::{self, HandleScope, Tier};
use crate::semantic_analysis::type_checker::{AliasDeps, TypeMap};
use crate::semantic_analysis::{BlockInfo, ClassHierarchy};
use crate::source_analysis::{Diagnostic, DiagnosticCategory, Span};
use crate::state_threading_selectors::is_state_threading_keyword_selector;

/// ADR 0103 (Phase 2): warn when a block **sent to another process** captures a
/// process-bound handle (`HandleScoped(#process)`) — the handle is only usable
/// by its owning process, so the copy that lands in the receiver is dead.
///
/// A block crosses a process boundary when it is an argument to a postfix `!`
/// cast (the async send), a message to a `Timer` (`every:do:`, `after:do:`), or
/// a non-self, non-state-threading message to an actor. Blocks in local
/// positions (`do:`, `collect:`, `ifTrue:`, `whileTrue:`, self-sends) stay
/// silent. `#node`-scoped and `Dynamic` captures are silent in v1.
///
/// `alias_registry` (ADR 0108 follow-up) lets a captured
/// alias-typed field's tier compose through the alias's expansion instead of
/// falling back to `Tier::Unknown` for the opaque alias name. Returns the alias
/// names that tiering expanded, for the caller to merge into
/// `referenced_aliases` (ADR 0108's hot-reload re-check trigger, BT-6367).
///
/// ADR 0126 §6: also emits a **Hint** — independent of what the block
/// captures — for every block argument whose SEND crosses a process
/// boundary to a known-remote receiver (`known_remote_spans`, populated by
/// the type checker at every identifier use site — see
/// `TypeChecker::known_remote_spans`'s doc). A regular sync/cast send to an
/// actor obtained from `spawnOn:`/`spawnWith:on:`/`spawnAs:on:`/
/// `named:on:`/`scope: #global` already satisfies
/// `send_crosses_process_boundary` (it IS a message to an actor instance),
/// so no separate boundary re-derivation is needed here.
pub(crate) fn check_block_capture_sendability(
    module: &Module,
    hierarchy: &ClassHierarchy,
    type_map: &TypeMap,
    block_info: &HashMap<Span, BlockInfo>,
    alias_registry: Option<&AliasRegistry>,
    known_remote_spans: &HashMap<Span, KnownRemote>,
    diagnostics: &mut Vec<Diagnostic>,
) -> Vec<EcoString> {
    let alias_deps = AliasDeps::default();
    let mut visit = |expr: &Expression| {
        let Expression::MessageSend {
            receiver,
            selector,
            arguments,
            is_cast,
            ..
        } = expr
        else {
            return;
        };
        if !send_crosses_process_boundary(
            receiver,
            &selector.name(),
            selector.is_ordinary_send(),
            *is_cast,
            type_map,
            hierarchy,
        ) {
            return;
        }
        // ADR 0126 §6: classified once per send — every block argument on
        // this same send shares the same receiver known-remote fact.
        let receiver_known_remote =
            known_remote::classify(receiver, &|id| known_remote_spans.get(&id.span).cloned());
        for arg in arguments {
            if let Expression::Block(block) = arg {
                check_block_captures(
                    block,
                    hierarchy,
                    type_map,
                    block_info,
                    alias_registry,
                    &alias_deps,
                    diagnostics,
                );
                if let Some(remote) = &receiver_known_remote {
                    diagnostics.push(known_remote_block_hint(block.span, remote));
                }
            }
        }
    };

    for method in module.all_methods() {
        for stmt in &method.body {
            walk_expression(&stmt.expression, &mut visit);
        }
    }
    for stmt in &module.expressions {
        walk_expression(&stmt.expression, &mut visit);
    }
    alias_deps.take().into_iter().collect()
}

/// Whether a message send hands its block argument(s) to another process.
fn send_crosses_process_boundary(
    receiver: &Expression,
    selector: &str,
    ordinary_send: bool,
    is_cast: bool,
    type_map: &TypeMap,
    hierarchy: &ClassHierarchy,
) -> bool {
    // A postfix `!` cast is the async send (ADR 0104) — always cross-process.
    if is_cast {
        return true;
    }
    // Self-sends and state-threading selectors keep the block local (same
    // process; inline or Tier-2 promoted).
    let is_self_send = receiver.is_self();
    // BT-6640: an ordinary send to a user class that reuses a Block-intrinsic
    // selector keeps nothing local: its block argument is sent like any other.
    if is_self_send || (!ordinary_send && is_state_threading_keyword_selector(selector)) {
        return false;
    }
    // `Timer every:do:` / `after:do:` schedule the block to run elsewhere.
    if is_timer_receiver(receiver, hierarchy) {
        return true;
    }
    // A message to an actor instance copies the block into the actor process.
    receiver_actor_class(receiver, type_map)
        .is_some_and(|class_name| hierarchy.is_actor_subclass(&class_name))
}

/// The `Timer` class reference (`Timer every:do:` etc.).
pub(super) fn is_timer_receiver(receiver: &Expression, hierarchy: &ClassHierarchy) -> bool {
    matches!(receiver, Expression::ClassReference { name, package, .. } if name.name == "Timer"
        && hierarchy.describes_reference(&name.name, package.as_ref().map(|p| p.name.as_str())))
}

/// The receiver's inferred class name, if known.
pub(super) fn receiver_actor_class(receiver: &Expression, type_map: &TypeMap) -> Option<EcoString> {
    type_map
        .get(receiver.span())
        .and_then(|ty| ty.as_known())
        .cloned()
}

/// Warn for each `HandleScoped(#process)` value the block captures.
///
/// The authoritative *set* of captured variables comes from the semantic
/// analyser's `CapturedVar` list (name + definition span). Their **types**,
/// though, are recovered from each variable's use inside the block: the
/// captured var's definition span (a method param / outer binding) is not a
/// `type_map` key, whereas the type checker does record every identifier *use*.
fn check_block_captures(
    block: &Block,
    hierarchy: &ClassHierarchy,
    type_map: &TypeMap,
    block_info: &HashMap<Span, BlockInfo>,
    alias_registry: Option<&AliasRegistry>,
    alias_deps: &AliasDeps,
    diagnostics: &mut Vec<Diagnostic>,
) {
    let Some(info) = block_info.get(&block.span) else {
        return;
    };
    for captured in &info.captures {
        let Some(use_span) = first_use_span(block, captured.name.as_str()) else {
            continue;
        };
        let Some(ty) = type_map.get(use_span) else {
            continue;
        };
        let Tier::HandleScoped(HandleScope::Process) =
            sendability::tier_of_recording(ty, hierarchy, alias_registry, alias_deps)
        else {
            continue;
        };
        let ty_name = ty
            .as_known()
            .cloned()
            .unwrap_or_else(|| EcoString::from("handle"));
        diagnostics.push(
            Diagnostic::warning(
                format!(
                    "block captures `{}` ({ty_name} — process-bound handle) and is sent to \
                     another process; the handle is only usable by its owning process",
                    captured.name
                ),
                block.span,
            )
            .with_hint("Capture data instead, or have an Actor that owns the handle do the work")
            .with_category(DiagnosticCategory::Sendability),
        );
    }
}

/// ADR 0126 §6: the Hint for a block argument sent to a known-remote
/// receiver — deliberately **Hint**, not Warning: a block sent to a remote
/// actor fails only under version skew (`remote_code_mismatch`), and remote
/// callbacks are a normal, legitimate pattern (unlike the `#process`/`#node`
/// handle warnings above, which predict a certain runtime rejection).
/// Names the target node when the spawn/lookup call's `on:` argument was a
/// plain identifier (`node_hint`); falls back to generic wording for a
/// `scope: #global` binding (no single node) or a non-identifier node
/// expression.
fn known_remote_block_hint(span: Span, remote: &KnownRemote) -> Diagnostic {
    let location = match &remote.node_hint {
        Some(node) => format!("on `{node}`"),
        None => "there".to_string(),
    };
    Diagnostic::hint(
        format!(
            "block sent to a remote actor runs only if its class is loaded at the same \
             version {location}"
        ),
        span,
    )
    .with_hint(
        "A version mismatch raises `remote_code_mismatch` where the block runs. Remote \
         callbacks are a normal pattern — no action needed unless nodes run different releases",
    )
    .with_category(DiagnosticCategory::Sendability)
}

/// ADR 0103 (Phase 2): nudge FFI-wrapping `Object` classes to declare a
/// `handleScope:`.
///
/// Declaring `handleScope:` is what turns silence into (advisory) findings, so
/// authors of handle-wrapping classes are mildly incentivised *not* to declare
/// (ADR 0103 Negative consequences). This companion lint offsets that: an
/// `Object subclass:` constructed via the FFI-wrapping `native:` pattern
/// (ADR 0101) that has instance behaviour but **no** classification — neither a
/// builtin-table entry nor a `handleScope:` — gets an advisory hint.
///
/// Scoped to the FFI-wrapping pattern with instance methods so it does not fire
/// on ordinary Object classes (which wrap no runtime handle) or stateless
/// `native:` facades (class-method-only APIs like `Console`/`System`).
/// Suppressed under `stdlib_mode` — the builtin table already covers the stdlib.
pub(crate) fn check_undeclared_handle_class(
    module: &Module,
    hierarchy: &ClassHierarchy,
    diagnostics: &mut Vec<Diagnostic>,
) {
    for class in &module.classes {
        // FFI-wrapping construction pattern (ADR 0101 `native:` / delegate).
        if class.backing_module.is_none() {
            continue;
        }
        // Already classified — nothing to nudge. Uses the inherited accessor so
        // a subclass that inherits a scope from a parent is not nudged either.
        if hierarchy.handle_scope(&class.name.name).is_some() {
            continue;
        }
        // Only Object-kind instances can carry a scoped handle.
        if hierarchy.resolve_class_kind(&class.name.name) != ClassKind::Object {
            continue;
        }
        // Stateless facades expose only class-side methods — no per-instance
        // handle to scope. Require instance behaviour before nudging.
        if class.methods.is_empty() {
            continue;
        }
        diagnostics.push(
            Diagnostic::hint(
                format!(
                    "FFI-wrapping class `{}` declares no `handleScope:` — its instances may \
                     wrap a runtime handle whose validity is scoped",
                    class.name.name
                ),
                class.name.span,
            )
            .with_hint(
                "Add a class-side `handleScope: #process` or `handleScope: #node` so sends of \
                 this handle across a process boundary are checked (ADR 0103)",
            )
            .with_category(DiagnosticCategory::Sendability),
        );
    }
}

/// Span of the first identifier use of `name` inside the block (recursing into
/// nested expressions/blocks), for recovering the captured variable's type.
///
/// Approximation: if a nested block re-binds the same name, the inner use is
/// found first and its type is used instead of the outer capture's. This is
/// acceptable because block-capture analysis is advisory-only (ADR 0103).
fn first_use_span(block: &Block, name: &str) -> Option<Span> {
    let mut found: Option<Span> = None;
    for stmt in &block.body {
        walk_expression(&stmt.expression, &mut |e| {
            if found.is_none()
                && let Expression::Identifier(id) = e
                && id.name.as_str() == name
            {
                found = Some(id.span);
            }
        });
        if found.is_some() {
            break;
        }
    }
    found
}
