// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `match:` expression compilation and native `Pattern` lowering.
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! This module handles:
//! - `match:` expression compilation (`generate_match`), including the
//!   all-native fast path and the `Pattern::Array`/`Pattern::Type` chain
//!   fallback (`generate_match_chain`, `generate_array_match_arm`)
//! - Native `Pattern` → Core Erlang pattern lowering (`generate_pattern`),
//!   sealed-type constructor patterns, and binary segment patterns
//! - Guard expressions and pattern-variable collection
//!
//! Note: the `Pattern::Type` runtime-test strategies `generate_match_chain`
//! dispatches to live in [`super::type_tests`]; the general-purpose
//! destructuring-assignment extraction helpers live in
//! [`super::destructure`].

use super::super::control_flow::ArmFrame;
use super::super::threaded_ir::{ThreadedValue, VersionPrefix};
use super::super::{CodeGenContext, CodeGenError, CoreErlangGenerator, Result};
use super::binary_patterns::{binary_needs_segmented, nested_split_span, pattern_has_binary};
use super::optional_map_keys::pattern_has_optional_key;
use super::type_tests::{NON_SYMBOL_ATOMS, pattern_has_nested_type};
use crate::core_erlang::carrier::{Lowered, ThreadedCarrier};
use crate::core_erlang::operators::{
    OrderingKind, is_arithmetic_operator, is_ordering_comparison, proven_comparison_kind,
};
use crate::core_erlang::sentinel_tags;
use beamtalk_cerl_doc::Document;
use beamtalk_cerl_doc::docvec;
use beamtalk_cerl_doc::form::{self, Layout};
use beamtalk_cerl_doc::leaf;
use beamtalk_core::ast::{
    BinaryEndianness, BinarySegment, BinarySegmentType, BinarySignedness, Block, Expression,
    ExpressionStatement, Literal, MatchArm, MessageSelector, Pattern, guard_expression_vars,
    guard_operator_bif,
};
use beamtalk_core::ast_walker::walk_pattern;
use beamtalk_core::source_analysis::Span;
use std::collections::{HashMap, HashSet};

/// ADR 0122 Decision 4: the storage families a `match:` arm can carry
/// through [`CoreErlangGenerator::generate_match_arm_body`]'s merge —
/// data, not a hand-written per-context check. `SelfVt` is deliberately
/// excluded: a value-type INSTANCE method's `Self`/`SelfN` chain has no
/// N-arm merge to thread a field write through at all (see
/// [`CoreErlangGenerator::generate_match`]'s up-front rejection, driven by
/// this same declaration, and
/// [`CoreErlangGenerator::match_needs_state_threading`], which uses it to
/// decide whether a bare field-write arm threads). Adding `SelfVt` support
/// later is the one-line change ADR 0122's Implementation 9 "Out of Scope"
/// note describes — extend this list, nothing else.
const MATCH_ARM_FAMILIES: &[VersionPrefix] = &[VersionPrefix::Bindings];

/// How the arms of one `match:` thread state: every arm hands back
/// `{Value, StateAcc}` rooted at `base_state`. `arm` is set when the `match:` is a
/// local-threading producer (BT-3947, [`CoreErlangGenerator::generate_match_producer`]):
/// each arm is then a `BranchArm` frame carrying the construct's threaded locals,
/// lowered like a conditional's block, so a write to an outer local in an arm
/// is a `Put` into the arm's `StateAcc` that the producer's `LocalRebind`s read back.
pub(in crate::core_erlang) struct MatchThreading<'a> {
    /// The scratch map every arm starts from.
    pub(in crate::core_erlang) base_state: &'a str,
    /// The arm frame of a producer's arms; `None` for the actor `State` threading of
    /// a `match:` whose arms only write fields or send to `self`.
    pub(in crate::core_erlang) arm: Option<&'a ArmFrame>,
}

impl CoreErlangGenerator {
    /// Generates code for a match expression.
    ///
    /// `value match: [pattern -> body ...]` compiles to Core Erlang:
    /// `let _Match1 = <value> in case _Match1 of <Pattern1> when Guard1 -> Body1 ... end`
    ///
    /// When the match contains a `Pattern::Array` arm, each arm is compiled as a
    /// chain of conditional case expressions instead of a single native case, because
    /// Beamtalk arrays are opaque tagged maps that cannot be matched structurally in
    /// Core Erlang patterns. See [`Self::generate_match_chain`].
    pub(in crate::core_erlang) fn generate_match(
        &mut self,
        value: &Expression,
        arms: &[MatchArm],
    ) -> Result<Lowered> {
        if arms.is_empty() {
            return Err(CodeGenError::UnsupportedFeature {
                feature: "match expression with no arms".to_string(),
                span: Some(value.span()),
            });
        }
        let recv_tv = self.compile_match_scrutinee(value)?;
        let value_preamble = self.threaded_prelude_doc(&recv_tv.prelude);
        let value_doc = self.threaded_value_doc(&recv_tv.value);
        let inner = self.generate_match_after_scrutinee(arms, &value_doc, None)?;
        Ok(inner.map(|doc| docvec![value_preamble, doc]))
    }

    /// BT-4146: the scrutinee compiles through `threaded_expression`, like a
    /// conditional's receiver (`compile_conditional_receiver`): it may be a
    /// call that must run inside a `SyncedCall` window in an actor method
    /// (`0 + x` coerces through a user `plusFromNumber:` when `x` is not
    /// statically numeric), or thread state ahead of the `case`. An enclosing
    /// sequencing that already compiled it ahead (`single_sequenced_child`)
    /// reads the precompiled value back here instead of compiling it twice.
    /// The prelude is empty for a pure scrutinee.
    ///
    /// BT-4196: a local-threading producer calls this BEFORE reading the base
    /// `State` for its scratch seed, so the scrutinee's field writes are seen.
    pub(in crate::core_erlang) fn compile_match_scrutinee(
        &mut self,
        value: &Expression,
    ) -> Result<ThreadedValue> {
        let recv_frame = self.current_frame();
        self.threaded_expression(value, recv_frame)
    }

    /// The arms half of [`Self::generate_match`]: everything after the
    /// scrutinee has been compiled. Returns `let Match = <value> in case ...`
    /// without the scrutinee's prelude (the caller places it). `producer` is a
    /// local-threading producer's seeded scratch map and arm frame (BT-3947,
    /// [`Self::generate_match_producer`]); `None` threads the arms by the
    /// actor-`State` rule ([`Self::match_needs_state_threading`]).
    ///
    /// The answer is a carrier exactly when the arms are threaded (`producer`
    /// or the actor-`State` rule): every arm then yields `{Value, State}`.
    /// Otherwise it is a plain value.
    #[allow(clippy::too_many_lines)]
    pub(in crate::core_erlang) fn generate_match_after_scrutinee(
        &mut self,
        arms: &[MatchArm],
        value_doc: &Document<'static>,
        producer: Option<&MatchThreading<'_>>,
    ) -> Result<Lowered> {
        // BT-3489: a value-type instance-method `self.field := ...` arm body
        // has no `Self`-version merge to thread through (only
        // `ifTrue:`/`ifFalse:`/`ifTrue:ifFalse:` have one — see
        // `generate_vt_conditional_open`), so it must be rejected here rather
        // than compiled into a `Self{N}` reference that never escapes its own
        // `case` clause. The Actor form of the same shape IS supported, via
        // `generate_match_arm_body`'s branch-merge route below.
        //
        // ADR 0122: driven by the shared capability declaration
        // (`MATCH_ARM_FAMILIES`) against the shared, per-context detector
        // (`Self::eligible_families`) rather than a hand-written
        // `ValueType && !in_class_method()` check — `SelfVt` is the one
        // family `eligible_families` can report here that `MATCH_ARM_FAMILIES`
        // excludes, and `eligible_families` reports it in exactly the same
        // context the old check named (a value-type INSTANCE method), so the
        // two are equivalent by construction.
        //
        // Runs before `match_needs_state_threading` decides `base_state`
        // below, so a value-type instance method never reaches the threading
        // path at all — see that function's own context-gating note.
        //
        // Scoped to a value-type INSTANCE method: inside a value-type CLASS
        // method `self.x :=` is already a compile error (a class has no
        // slots, ADR 0153), so it needs no rejection here.
        if self.eligible_families().contains(&VersionPrefix::SelfVt)
            && !MATCH_ARM_FAMILIES.contains(&VersionPrefix::SelfVt)
        {
            for arm in arms {
                if let Some((field, span)) = self.vt_match_arm_field_write(arm) {
                    return Err(CodeGenError::ValueSelfFieldAssignmentInMatchArm {
                        field,
                        location: self.location_label(span),
                        span,
                    });
                }
            }
        }

        let value_doc = &self.current_shape_scrutinee(arms, value_doc);
        let match_var = self.fresh_temp_var("Match");

        // Guard against unsupported pattern forms reaching array-match codegen.
        for arm in arms {
            // Rest patterns in match arms are not yet supported (rest is only
            // supported in destructuring assignments).
            if let Pattern::Array {
                rest: Some(_),
                span,
                ..
            } = &arm.pattern
            {
                return Err(CodeGenError::UnsupportedFeature {
                    feature: "Rest pattern `...` in match: arm is not yet supported".to_string(),
                    span: Some(*span),
                });
            }
        }

        // BT-4096: only a top-level binary arm pattern splits; a split-needing
        // binary nested inside a composite pattern is a clean error here,
        // not invalid Core Erlang from the pattern lowering below.
        for arm in arms {
            if !matches!(arm.pattern, Pattern::Binary { .. })
                && let Some(span) = nested_split_span(&arm.pattern)
            {
                return Err(CodeGenError::UnsupportedFeature {
                        feature: "a binary segment size naming an earlier segment's variable, or a size expression, is only supported when the binary pattern is the whole match-arm pattern — match the enclosing value first, then match the binary"
                            .to_string(),
                        span: Some(span),
                    });
            }
        }

        let has_array_arm = arms
            .iter()
            .any(|arm| matches!(arm.pattern, Pattern::Array { .. }));
        // BT-4096: a top-level binary pattern with dependent sizes compiles
        // to nested matches with per-arm fallthrough, like Array/Type arms.
        let has_segmented_binary_arm = arms.iter().any(|arm| {
            matches!(&arm.pattern, Pattern::Binary { segments, .. } if binary_needs_segmented(segments))
        });
        // ADR 0107 Phase A: a `Pattern::Type` arm needs the same
        // chain-of-nested-`case`s path as `Pattern::Array` — its runtime
        // test (a guard-safe BIF, an atom-exclusion guard, or a
        // `maps:get`-based class-tag check) isn't expressible as a single
        // native Core Erlang pattern the "all-native" fast path below
        // builds. This is also what makes a `match:` mixing a primitive
        // `Type` arm and a `Constructor`/native arm compile correctly into
        // one `case`: both arm kinds flow through `generate_match_chain`,
        // which dispatches each arm (in source order) to its own strategy
        // and recurses for the rest.
        let has_type_arm = arms.iter().any(|arm| {
            matches!(arm.pattern, Pattern::Type { .. })
                || (pattern_has_nested_type(&arm.pattern) && !pattern_has_binary(&arm.pattern))
                || pattern_has_optional_key(&arm.pattern)
        });
        // BT-4173: a top-level binary arm unwraps a `String` scrutinee to
        // its bytes before the native binary match (see
        // `binary_match_scrutinee`) — a per-arm scrutinee rewrite the
        // single-scrutinee fast path below cannot express, so any binary
        // arm routes the whole `match:` through the chain. BT-4223: so does
        // a binary nested inside a composite arm pattern — it is hoisted
        // out and matched (unwrapped) after the outer pattern
        // (`generate_nested_binary_arm`).
        let has_binary_arm = arms.iter().any(|arm| pattern_has_binary(&arm.pattern));
        // The chain keeps arms that `erlc` might swap in separate `case`s.
        let has_tying_arms = (1..arms.len()).any(|i| may_tie_with_earlier(&arms[..i], &arms[i]));

        // Decide once, for the whole `match:`, whether any arm needs
        // actor state threading (e.g. an arm body that is a state-mutating
        // `[...] value` block). When it does, every arm below is compiled to a
        // uniform `{Value, State}` shape via `generate_match_arm_body`, so the
        // whole `match:` expression threads state exactly like `ifTrue:`/
        // `ifFalse:` mutations — see `match_needs_state_threading`.
        // BT-5281: in a frame with a private scratch map the arms start from a
        // scratch seeded as a conditional's is there, never from a `StateAcc`
        // the frame does not bind (`construct_base_state`).
        let (base_seed, state_threading_base) =
            if producer.is_none() && self.match_needs_state_threading(arms) {
                let frame = self.current_frame();
                let (seed, base) = self.construct_base_state(frame);
                (seed, Some(base))
            } else {
                (Document::Nil, None)
            };
        let state_threading = state_threading_base
            .as_deref()
            .map(|base_state| MatchThreading {
                base_state,
                arm: None,
            });
        let threading = producer.or(state_threading.as_ref());

        let (guard_reads, session_reads) = self.hoist_guard_session_reads(arms)?;
        let outer_reads = std::mem::replace(&mut self.guard_session_reads, session_reads);
        let lowered_arms = self.with_hoisted_guard_literals(|this| {
            Ok(
                if has_array_arm
                    || has_type_arm
                    || has_segmented_binary_arm
                    || has_binary_arm
                    || has_tying_arms
                {
                    this.generate_match_chain(&match_var, arms, threading)?
                } else {
                    // All arms use native Core Erlang patterns (literals, variables, tuples, maps).
                    let mut parts: Vec<Document<'static>> = Vec::new();
                    parts.push(docvec!["case ", leaf::var(match_var.clone()), " of "]);
                    for (i, arm) in arms.iter().enumerate() {
                        if i > 0 {
                            parts.push(Document::Str(" "));
                        }
                        let mut nested = Vec::new();
                        let pattern_doc =
                            this.generate_pattern_guarded(&arm.pattern, &mut nested)?;
                        parts.push(Document::Str("<"));
                        parts.push(pattern_doc);
                        parts.push(Document::Str(">"));
                        this.push_scope();
                        Self::collect_pattern_variables(&arm.pattern, |name, core_var| {
                            this.bind_var(name, core_var);
                        });
                        let guard_doc = this.native_arm_guard(&match_var, arm, nested)?;
                        parts.push(Document::Str(" when "));
                        parts.push(guard_doc);
                        parts.push(Document::Str(" -> "));
                        let body_doc = this.generate_match_arm_body(&arm.body, threading)?;
                        parts.push(body_doc);
                        this.pop_scope();
                    }
                    // BT-3943: no arm may match — raise a structured `#pattern_mismatch`
                    // rather than the compiler's implicit raw `case_clause`
                    // (`internal_error`). Skipped when an unguarded wildcard/variable
                    // arm already makes the `case` exhaustive (the clause would be dead).
                    if !arms.iter().any(MatchArm::matches_every_value) {
                        let no_match_var = this.fresh_temp_var("NoMatch");
                        let raise = this.pattern_mismatch_raise_doc(&match_var, "match:");
                        parts.push(docvec![
                            " <",
                            leaf::var(no_match_var),
                            "> when 'true' -> ",
                            raise
                        ]);
                    }
                    parts.push(Document::Str(" end"));
                    Document::Vec(parts)
                },
            )
        });
        self.guard_session_reads = outer_reads;
        let (guard_literals, inner_doc) = lowered_arms?;

        let doc = docvec![
            base_seed,
            "let ",
            leaf::var(match_var.clone()),
            " = ",
            value_doc.clone(),
            " in ",
            guard_reads,
            guard_literals,
            inner_doc
        ];
        Ok(if threading.is_some() {
            ThreadedCarrier::new(doc).into()
        } else {
            doc.into()
        })
    }

    /// `true` when a `match:` needs state threading — i.e. at least one arm's
    /// body either is a Tier 2 value-call (most commonly a state-mutating
    /// `[...] value` block), is itself a nested control-flow-with-mutations
    /// construct (`ifTrue:`/`ifFalse:`/a nested `match:`/etc. with no
    /// `[...] value` wrapper, e.g. `nil -> flag ifTrue: [self.x := 1]`), or
    /// is a bare `self.field := ...` write, parentheses aside (BT-3489), IN A
    /// CONTEXT where this `match:` can actually carry that write's family
    /// (`MATCH_ARM_FAMILIES`). `generate_match` checks this once per `match:`
    /// and, when true, compiles every arm's body to a uniform `{Value,
    /// State}` shape so the whole expression can be unwrapped by the same
    /// machinery as `ifTrue:`/`ifFalse:` mutations
    /// (`CoreErlangGenerator::control_flow_has_mutations`'s `Expression::Match`
    /// branch — this function is mutually recursive with it, which is what
    /// lets a nested `match:` arm body be detected too).
    ///
    /// # ADR 0122: capability as data
    ///
    /// The "does a bare field write in this context thread at all" question
    /// (formerly `threads_fields`, a hand-written `is_actor ||
    /// (ValueType && in_class_method())` check) is now answered by
    /// intersecting [`CoreErlangGenerator::eligible_families`] — the shared,
    /// Decision 1 answer to "which storage families exist in the CURRENT
    /// generator context" — with [`MATCH_ARM_FAMILIES`], this site's own
    /// declared capability. The two formulas are equivalent by construction:
    /// `eligible_families` reports at most one family per context (its own
    /// doc comment proves this), and that family is exactly the one the old
    /// formula named — `State` for an Actor instance method, `SelfVt` —
    /// excluded from `MATCH_ARM_FAMILIES` — for a value-type instance
    /// method; a class method has none (ADR 0130). A
    /// value-type instance method DOES still reach this function (a
    /// `match:` with no field-writing arm has nothing for `generate_match`'s
    /// up-front rejection to catch), but `carries_family_write` is `false`
    /// there — `eligible_families` reports only `SelfVt`, which
    /// `MATCH_ARM_FAMILIES` excludes — so the field-write disjunct never
    /// fires for it either; the two checks agree on every arm shape, not
    /// just the rejected one (BT-3489).
    ///
    /// The remaining three disjuncts (Tier 2 value-calls, nested
    /// control-flow-with-mutations, hoistable self-sends) answer a strictly
    /// wider question than "does a family's own bare mutation shape appear"
    /// — [`super::super::control_flow::analysis::body_threaded_families`]'s
    /// `State`-is-trivially-true rule (correct for a loop/conditional's own
    /// always-threaded `StateAcc`) does not apply here without changing what
    /// this function decides — so they stay their own Actor-only checks,
    /// unmigrated by ADR 0122.
    pub(in crate::core_erlang) fn match_needs_state_threading(&self, arms: &[MatchArm]) -> bool {
        let is_actor = self.context == super::super::CodeGenContext::Actor;
        // A field write in a `match:` arm can only be merged back where
        // there is an N-arm-capable version chain to merge it into — exactly
        // the families this site declares it can carry.
        let carries_family_write = self
            .eligible_families()
            .iter()
            .any(|family| MATCH_ARM_FAMILIES.contains(family));
        arms.iter().any(|arm| {
            // BT-3947 (closes BT-3875): at the REPL an arm that writes a binding
            // threads the bindings map, like a REPL conditional's arm.
            let repl_binding_write = self.repl_expression_writes_bindings(&arm.body);
            // BT-3489: a `self.field := ...` arm body. Before this, nothing
            // here matched it, so `generate_match` left `base_state` as
            // `None` and the arm compiled through plain `expression_doc`,
            // whose field-write binding (`State1`) is scoped to
            // that one `case` arm — yet the code after the `match:` referenced
            // it unconditionally, so `erlc` rejected the module outright.
            repl_binding_write
                || (carries_family_write && self.is_field_assignment(arm.body.unwrap_parens()))
                || (is_actor
                    && (self.is_tier2_value_call(&arm.body)
                        || self.control_flow_has_mutations(&arm.body)
                        // (ADR 0118 phase 4): an arm body that is
                        // neither a Tier 2 block-value call nor itself a nested
                        // control-flow-with-mutations construct, but DOES
                        // contain a (possibly nested, hoistable) actor
                        // self-send — `1 -> 1 + (self bumpCount)` — still needs
                        // this `match:` threaded, so `generate_match_arm_body`'s
                        // plain-wrap arm gets a chance to hoist it instead of
                        // silently dropping the mutation via a bare
                        // `expression_doc` compile.
                        || self.conditional_receiver_needs_threading(&arm.body)
                        || self.match_arm_has_producer_site(&arm.body)))
        })
    }

    /// BT-3949: whether the `match:` arm body `body` holds a producer at one of
    /// its arm-frame producer sites (the rule `generate_plain_arm` registers,
    /// [`Self::frame_producer_sites`] with `arm`): a fold that threads `State`
    /// in a map-literal value, an array element or a keyword argument. Such an arm
    /// is threaded and lowered as a plain arm frame (the synthetic-block route
    /// of [`Self::generate_match_arm_body`]); compiled in place, its
    /// construct's `{Value, State}` carrier became the operand. The one
    /// predicate both the threading gate and the arm lowering read.
    fn match_arm_has_producer_site(&self, body: &Expression) -> bool {
        !self.frame_producer_sites(body, false, true).is_empty()
    }

    /// BT-3947: whether `body` (a REPL `match:`'s arm, a construct's operand)
    /// writes a REPL binding, a nested construct's included: the arm is then
    /// inlined over the bindings map (`generate_repl_arm_inline`). Never outside
    /// the REPL.
    pub(in crate::core_erlang) fn repl_expression_writes_bindings(
        &self,
        body: &Expression,
    ) -> bool {
        if !self.is_repl_mode() {
            return false;
        }
        let block = Block::new(
            Vec::new(),
            vec![ExpressionStatement::bare(body.unwrap_parens().clone())],
            body.span(),
        );
        self.repl_blocks_write_bindings(&[&block])
    }

    /// [`Self::generate_match`]'s value-type-instance rejection detector:
    /// the assigned field's name and span when `arm`'s body is a
    /// `self.field := ...` write with no `Self`-version merge to thread
    /// through — either bare (BT-3489, `1 -> (self.x := 1)`, paren-stripped)
    /// or wrapped one level deeper in a local assignment (BT-3493, `1 -> r
    /// := (self.x := ...)`) — or `None` for every other arm-body shape.
    ///
    /// Scoped to exactly the two shapes `generate_match`'s caller already
    /// gates on (a value-type INSTANCE method): a `[...] value`-wrapped
    /// field write is a separate, pre-existing gap this detector does not
    /// (yet) cover — see BT-3493's own follow-up notes.
    fn vt_match_arm_field_write(&self, arm: &MatchArm) -> Option<(String, Span)> {
        let bare = arm.body.unwrap_parens();
        // BT-3495: a field write nested inside a `[...] value` block's own
        // statements (bare, or local-assign-wrapped) — `arm.body` alone is
        // a `MessageSend` (`value`, `value:`, …) here, not the field write
        // itself, so the checks below never see it; `match_needs_state_threading`
        // is unconditionally `false` for a value-type instance method (this
        // function's only caller), so nothing downstream catches this shape
        // either. Every statement is checked, not just the block's last one —
        // a field write buried earlier in the block is still a state
        // mutation with no way to thread through this context.
        if let Some((block, _)) =
            beamtalk_core::semantic_analysis::block_facts::literal_block_value_send(bare)
        {
            return block
                .body
                .iter()
                .find_map(|stmt| self.field_write_shape(&stmt.expression))
                .map(Self::field_write_name_and_span)
                .map(|(field, span)| (field.to_string(), span));
        }
        if let Some((field, span)) = self
            .field_write_shape(bare)
            .map(Self::field_write_name_and_span)
        {
            return Some((field.to_string(), span));
        }
        self.vt_match_arm_producer_field_write(bare)
    }

    /// BT-3949: a field write inside a loop or fold that threads the value-type
    /// `Self` family (`vt_loop_threaded_families`) at one of the arm body's
    /// arm-frame producer sites ([`Self::body_producer_site_exprs`] with `arm`: the
    /// body itself, a map-literal value, an array element, a keyword argument).
    /// Such a construct compiles to a `{Value, Self}` carrier whose `Self` a
    /// `match:` arm has no merge for (`MATCH_ARM_FAMILIES` excludes `SelfVt`),
    /// so it is rejected here with the `match:`-arm diagnostic, like a bare
    /// field-write arm, rather than left to a generic closed-block rejection
    /// further down (or, at worst, compiled in place with its carrier as the
    /// operand: `ConstructCarrierInPlace`).
    fn vt_match_arm_producer_field_write(&self, body: &Expression) -> Option<(String, Span)> {
        self.body_producer_site_exprs(body, false, true)
            .into_iter()
            .filter(|site| {
                self.vt_loop_threaded_families(site)
                    .contains(&VersionPrefix::SelfVt)
            })
            .find_map(|site| {
                let mut found = None;
                beamtalk_core::ast_walker::walk_expression(site, &mut |e| {
                    if found.is_none()
                        && let Some(field) = self.field_assignment_name(e)
                    {
                        found = Some((field.to_string(), e.span()));
                    }
                });
                found
            })
    }

    /// The field write nested in `expr` for exactly the two shapes
    /// [`Self::vt_match_arm_field_write`] and [`Self::generate_match`]'s
    /// bare-arm check need to recognize: `expr` itself is a `self.field :=
    /// ...` write (paren-stripped so `(self.x := 1)` matches too — it
    /// crashes `erlc` identically), or `expr` is a local assignment (`var :=
    /// ...`) whose own RHS is one (BT-3493's `local_assign_field_write`
    /// shape). `None` for every other shape.
    fn field_write_shape<'e>(&self, expr: &'e Expression) -> Option<&'e Expression> {
        let bare = expr.unwrap_parens();
        if self.is_field_assignment(bare) {
            return Some(bare);
        }
        if let Expression::Assignment { target, value, .. } = bare
            && matches!(target.as_ref(), Expression::Identifier(_))
        {
            return self.local_assign_field_write(value);
        }
        None
    }

    /// Destructures a [`Self::field_write_shape`] result into the
    /// `(field name, span)` pair [`Self::vt_match_arm_field_write`] returns.
    fn field_write_name_and_span(field_write: &Expression) -> (&str, Span) {
        let Expression::Assignment { target, span, .. } = field_write else {
            unreachable!("field_write is always an Assignment, set only via is_field_assignment");
        };
        let Expression::FieldAccess { field, .. } = target.as_ref() else {
            unreachable!("is_field_assignment guarantees a FieldAccess target");
        };
        (field.name.as_str(), *span)
    }

    /// BT-4147: whether the legacy arm body `body` holds a value-position
    /// assignment to a local nothing binds yet — the one shape the legacy
    /// path must not compile as an expression (the write would drop). A
    /// block literal's own statements bind themselves, so only assignments
    /// outside one count.
    fn match_arm_first_binds_local(&self, body: &Expression) -> bool {
        beamtalk_core::semantic_analysis::block_facts::assignments_outside_blocks(body)
            .iter()
            .filter(|(_, span)| self.value_assign_sites.contains(span))
            .any(|(name, _)| !self.binds_threadable_local(name))
    }

    /// Compiles a `match:` arm body.
    ///
    /// When `base_state` is `None` (no arm in this `match:` needs actor state
    /// threading — the common case), this is exactly `expression_doc`,
    /// except an arm body that first-binds a local (BT-4147), which
    /// compiles through `threaded_expression` so the write binds.
    ///
    /// When `base_state` is `Some` (`match_needs_state_threading` found at
    /// least one arm that does), every arm must yield a `{Value, State}` tuple
    /// so the whole `match:` expression has one consistent shape that the
    /// caller (`generate_match`) can return as-is, letting the existing
    /// `ifTrue:`/`ifFalse:`-style tuple-unwrap machinery
    /// (`control_flow_has_mutations`'s `Expression::Match` branch) consume it:
    /// - An arm body that is itself a state-mutating `[...] value` block
    ///   (`is_tier2_value_call` with a block-literal receiver) is inlined via
    ///   `generate_conditional_branch_inline` — the same mechanism `ifTrue:`/
    ///   `ifFalse:` branches use — so `self.<field> :=` assignments inside it
    ///   thread state correctly instead of leaking their raw internal tuple
    ///   as the match's value.
    /// - An arm body that is itself a nested control-flow-with-mutations
    ///   construct — `ifTrue:`/`ifFalse:`/a nested `match:`/etc., e.g. `nil ->
    ///   flag ifTrue: [self.x := 1]` with no `[...] value` wrapper — already
    ///   compiles to `{Value, State}` rooted at the same `base_state` (both
    ///   derive from the `self.current_state_var()` snapshot taken before
    ///   this `match:` began, and every intermediate arm's own state-version
    ///   bookkeeping is saved/restored via `with_branch_context`, so it never
    ///   leaks into that snapshot). Passed through via `expression_doc`
    ///   unchanged — no extra wrapping needed.
    /// - Any other arm body — including the remaining `is_tier2_value_call`
    ///   shapes this function doesn't special-case (`self.<field> value`, a
    ///   named `tier2_local_vars` identifier receiver,
    ///   or a `Cascade` of safe `value:` sends, e.g. `blk value: a; value:
    ///   b`), for which `expression_doc` already unwraps/discards that
    ///   call's own state via `close_tier2_value_subexpr_doc` (a
    ///   sub-expression-position limitation) — is wrapped unchanged as
    ///   `{<value>, <base_state>}`.
    pub(super) fn generate_match_arm_body(
        &mut self,
        body: &Expression,
        threading: Option<&MatchThreading<'_>>,
    ) -> Result<Document<'static>> {
        let Some(threading) = threading else {
            // BT-4147: an arm body that first-binds a local (`1 -> (u :=
            // 11)` with `u` bound nowhere else) compiles through
            // `threaded_expression`, like the scrutinee (BT-4146): the
            // assignment is a producer (BT-3910), so its prelude binds the
            // local and answers the value — bare `expression_doc` would
            // drop the write and report it. The `match:` itself is not a
            // producer for such a write (producers thread outer-bound
            // locals only), and anything else keeps the legacy path
            // byte-identically. A bound write stays loud: analysis rejects
            // it as MatchArmWrite. (Not the synthetic-block arm lowering
            // below: that answers a `{Value, StateAcc}` tuple, which has
            // no `StateAcc` to close over on this path.)
            if self.match_arm_first_binds_local(body) {
                let frame = self.current_frame();
                let tv = self.threaded_expression(body, frame)?;
                let preamble = self.threaded_prelude_doc(&tv.prelude);
                let value_doc = self.threaded_value_doc(&tv.value);
                return Ok(docvec![preamble, value_doc]);
            }
            // BT-7177: a construct that is the arm can still answer a carrier, for
            // a write to a variable of its own arms. Nothing after the arm reads
            // that state (a write to an outer local or a field threads the
            // `match:`), so the arm's value is the construct's.
            if !self.is_repl_mode() {
                return self
                    .lower_dropping_state(body)
                    .map(Lowered::into_unwrapped_value);
            }
            return self.expression_doc(body);
        };
        // BT-3947: an arm of a producer is a `BranchArm` frame, lowered as the
        // one-statement block a conditional's arm is: the statements of the arm
        // (its body) are classified, threaded and closed with `{Value, StateAcc}`
        // by the one arm lowering, whatever the body is.
        if let Some(arm) = threading.arm {
            let block = Block::new(
                Vec::new(),
                vec![ExpressionStatement::bare(body.clone())],
                body.span(),
            );
            return self.conditional_arm_clause(&block, None, Some(arm), threading.base_state);
        }
        let base_state = threading.base_state;
        let base_state_var = leaf::var(base_state.to_string());
        if self.is_tier2_value_call(body)
            && let Expression::MessageSend { receiver, .. } = body
            && let Expression::Block(block) = receiver.as_ref()
        {
            // ADR 0111 Addendum 5: tier2 conditional-branch
            // inlining inside a `match:` arm — reaches the SAME
            // `generate_conditional_branch_inline` single-arm helper
            // conditionals.rs's ifTrue:/ifFalse: use, which builds,
            // `verify()`s, and `render()`s this arm's real per-frame
            // ThreadedIr internally.
            let (branch_doc, _branch_final) =
                self.with_branch_context(|this| this.generate_conditional_branch_inline(block))?;
            return Ok(docvec![
                "let StateAcc = ",
                base_state_var,
                " in ",
                branch_doc
            ]);
        }
        // Any other is_tier2_value_call receiver (self.<field> value,
        // a named tier2_local_vars identifier, or
        // a Cascade of safe value: sends) isn't a literal block, so
        // there's no block to inline here — fall through to
        // expression_doc below, which already unwraps/discards that
        // call's own state via close_tier2_value_subexpr_doc.
        // BT-3982: an evaluated block that is a producer takes the
        // synthetic-block route below, never the raw tuple. BT-4310: so does a
        // conditional whose receiver (BT-5289: or a `match:` whose scrutinee)
        // is sequenced ahead (a loop or fold
        // threading only `State` in it, a producer site of the arm): the arm
        // statement's lowering splices the receiver's prelude
        // (`conditional_receiver_operand`); the conditional's own tuple
        // builder would compile the receiver, carrier and all, in place.
        if self.control_flow_has_mutations(body)
            && !self.evaluated_block_is_producer(body)
            && !self.is_construct_with_sequenced_operand(body)
        {
            // BT-7162: every arm of a threaded `match:` answers a pair. Handed on
            // as it is, a plain value would be taken apart as one.
            return self
                .lower_expression(body)?
                .into_carrier("a match: arm that threads")
                .map(ThreadedCarrier::into_doc);
        }
        // ADR 0118 phase 4: an arm body that is plain AST-directed
        // code but contains a (possibly nested, hoistable) actor self-send —
        // `1 -> 1 + (self bumpCount)` — must not compile through a bare
        // `expression_doc` call, which has no hoisting of its own and
        // silently drops the self-send's mutation. Route it through
        // `generate_conditional_branch_inline` instead — the SAME per-frame
        // `ThreadedIr` machinery `ifTrue:`/`ifFalse:` branches use, wrapped
        // in a synthetic single-statement `Block` — so its full C1-C13
        // statement classification (field/local assignment, a nested
        // self-send anywhere `thread_ahead` reaches) applies here too,
        // rather than re-deriving a narrower hoist by hand.
        // BT-3489: an arm body that writes `self.field := ...` on its own
        // evaluation path takes the same route, and for the same reason —
        // `expression_doc` would emit the field write's `State1`/`Self1`
        // binding scoped inside this one `case` arm, leaving every reference
        // after the `match:` unbound (`erlc: unbound variable 'State1'`).
        // `generate_conditional_branch_inline` classifies it as ADR 0111
        // Addendum 5 §C1 and merges the mutated state into this arm's
        // `{Value, State}` tuple, exactly as an `ifTrue:` branch's own field
        // write already does.
        //
        // Matched on the paren-stripped body, and the synthetic block is built
        // from that same stripped expression, so `1 -> (self.total := 1)` takes
        // this route too — parentheses are pure grouping, but without the strip
        // the arm fell through to `expression_doc` and crashed `erlc` exactly
        // like the unparenthesized form did. (`subexpr_needs_prelude` already
        // strips parens internally, so the first disjunct is unaffected.)
        //
        // Deliberately matches only a field write that IS the arm body, not one
        // nested inside a local assignment (`1 -> r := (self.total := 1)`).
        // That wrapped shape is a separate, pre-existing gap in the shared
        // ADR 0111 Addendum 5 statement classifier — it fails the SAME
        // `ThreadedIr` verify (`UnboundVersion State1`) inside a plain
        // `ifTrue:` branch and a loop body, with no `match:` involved — so
        // widening the detector here would only convert this arm's `erlc`
        // crash into a verifier panic without fixing anything. Tracked as
        // BT-3493, which fixes it in the classifier (covering all three
        // constructs at once) and can then widen this condition.
        let bare_body = body.unwrap_parens();
        if self.conditional_receiver_needs_threading(body)
            || self.is_field_assignment(bare_body)
            || self.repl_expression_writes_bindings(body)
            || self.match_arm_has_producer_site(body)
            // BT-3982: an evaluated literal block that is a producer is the
            // arm's one statement, lowered by the producer.
            || self.evaluated_block_is_producer(body)
        {
            let synthetic_block = Block::new(
                Vec::new(),
                vec![ExpressionStatement::bare(bare_body.clone())],
                body.span(),
            );
            let (branch_doc, _branch_final) = self.with_branch_context(|this| {
                this.generate_conditional_branch_inline(&synthetic_block)
            })?;
            return Ok(docvec![
                "let StateAcc = ",
                base_state_var,
                " in ",
                branch_doc
            ]);
        }
        let body_doc = self.expression_doc(body)?;
        Ok(docvec!["{", body_doc, ", ", base_state_var, "}"])
    }

    /// Compiles match arms as a chain of nested case expressions.
    ///
    /// Used when any arm contains a `Pattern::Array` (opaque tagged map — cannot be
    /// matched natively in Core Erlang). Each such arm becomes its own case expression
    /// with a wildcard fallthrough to the next arm.
    ///
    /// For `Pattern::Array` arms the generated structure is:
    /// ```text
    /// case is_map(_Match) of
    ///   <'true'> when 'true' ->
    ///     case maps:get('$beamtalk_class', _Match, 'undefined') of
    ///       <'Array'> when 'true' ->
    ///         case beamtalk_array:size(_Match) of
    ///           <N> when 'true' ->
    ///             let Elem1 = at(_Match, 1) in ... body
    ///           <_NoMatch> when 'true' -> [rest]
    ///         end
    ///       <_NoMatch> when 'true' -> [rest]
    ///     end
    ///   <'false'> when 'true' -> [rest]
    /// end
    /// ```
    ///
    /// Neighbouring arms that one clause each can match share one `case`
    /// ([`Self::generate_native_arm_run`]).
    pub(super) fn generate_match_chain(
        &mut self,
        match_var: &str,
        arms: &[MatchArm],
        threading: Option<&MatchThreading<'_>>,
    ) -> Result<Document<'static>> {
        if arms.is_empty() {
            // BT-3943: user-visible no-arm failure is a structured
            // `#pattern_mismatch`, not a raw `case_clause` (`internal_error`).
            return Ok(self.pattern_mismatch_raise_doc(match_var, "match:"));
        }

        let arm = &arms[0];
        let rest = &arms[1..];

        if let Pattern::Array { elements, .. } = &arm.pattern {
            // Generate current arm body FIRST so that state_version and temp-var counters
            // are not advanced by later arms before we codegen the current one.
            return self.generate_array_match_arm(match_var, arm, elements, rest, threading);
        }

        // ADR 0107 Phase A: `Pattern::Type` (`binding :: ClassName`)
        // dispatches to a per-class runtime test (BIF test, atom-exclusion
        // guard, or map-tag check) — see `generate_type_pattern`. Like
        // `Pattern::Array` above, this can't reuse the plain native-arm path
        // below because at least one class (`Dictionary`, or an exact tagged
        // `Value`/sealed class) needs a `maps:get` test in case-scrutinee
        // position, which is not expressible as a single Core Erlang guard.
        if let Pattern::Type { binding, class, .. } = &arm.pattern {
            return self.generate_type_pattern(match_var, arm, binding, class, rest, threading);
        }

        // ADR 0155: an optional map key is read after the native match, so
        // its binding is a `let` the clause guard could not see.
        if let Pattern::Map { pairs, .. } = &arm.pattern
            && pattern_has_optional_key(&arm.pattern)
        {
            return self.generate_optional_map_arm(match_var, arm, pairs, rest, threading);
        }

        // BT-4096: a top-level binary pattern with dependent sizes compiles
        // to nested matches (Core sizes must be bound before the pattern),
        // which needs per-arm fallthrough like the Array/Type arms above.
        if let Pattern::Binary { segments, .. } = &arm.pattern {
            if binary_needs_segmented(segments) {
                return self
                    .generate_segmented_binary_arm(match_var, arm, segments, rest, threading);
            }
        } else {
            // BT-4223: a binary nested inside a composite pattern can't
            // unwrap a `String` element in native pattern position, so it
            // is hoisted out to a fresh variable and matched afterwards.
            // BT-5294: a type test nested in a composite pattern is hoisted
            // the same way and tested after the outer pattern matches.
            if pattern_has_nested_type(&arm.pattern) && !pattern_has_binary(&arm.pattern) {
                let mut outer = arm.pattern.clone();
                let mut hoisted = Vec::new();
                self.hoist_nested_types(&mut outer, &mut hoisted);
                return self
                    .generate_nested_type_arm(match_var, arm, &outer, &hoisted, rest, threading);
            }
            let mut outer = arm.pattern.clone();
            let mut hoisted = Vec::new();
            self.hoist_nested_binaries(&mut outer, &mut hoisted);
            if !hoisted.is_empty() {
                return self
                    .generate_nested_binary_arm(match_var, arm, &outer, &hoisted, rest, threading);
            }
        }

        self.generate_native_arm_run(match_var, arms, threading)
    }

    /// Compiles the arm at the head of `arms`, a native one, together with the
    /// native arms right after it that match the same scrutinee, as one `case`
    /// (BT-7110):
    ///
    /// ```text
    /// case _Match of
    ///   <pattern1> when guard1 -> body1
    ///   <pattern2> when guard2 -> body2
    ///   <_NoMatch> when 'true' -> [later arms]
    /// end
    /// ```
    ///
    /// The clauses are tried in source order, and a clause whose pattern or
    /// guard fails goes to the next, so this answers what one `case` per arm,
    /// each in the last clause of the one before, answers. With all patterns
    /// in one `case` `erlc` tests what they have in common once and selects on
    /// the rest (the first byte of a scanner's arms), instead of trying one
    /// arm after the other.
    ///
    /// `erlc` itself may swap two clauses that match the same bytes, so such arms
    /// do not share a `case` ([`may_tie_with_earlier`]).
    ///
    /// A run ends with an arm that matches every value
    /// ([`MatchArm::matches_every_value`]). The `case` then has no `_NoMatch`
    /// clause, which nothing could reach, and `erlc` would warn about it where it
    /// knows the value. No code is generated for arms after such an arm.
    ///
    /// When the match is the method's answer, binary arms that bind the rest of
    /// the bytes match the value first and unwrap a `String` only after that
    /// ([`StringRetry`]).
    fn generate_native_arm_run(
        &mut self,
        match_var: &str,
        arms: &[MatchArm],
        threading: Option<&MatchThreading<'_>>,
    ) -> Result<Document<'static>> {
        let scrutinee = native_scrutinee(&arms[0].pattern);
        let run_len = arms
            .iter()
            .enumerate()
            .take_while(|(i, arm)| {
                scrutinee.is_some()
                    && native_scrutinee(&arm.pattern) == scrutinee
                    && !may_tie_with_earlier(&arms[..*i], arm)
            })
            .count()
            .max(1);
        let catch_all = arms[..run_len]
            .iter()
            .position(MatchArm::matches_every_value);
        let (run, rest) = arms.split_at(catch_all.map_or(run_len, |i| i + 1));

        let retries = threading.is_none()
            && self.answer_match_arms.contains(&arms[0].span)
            && run.iter().any(|arm| binds_rest_of_binary(&arm.pattern));
        let retry = retries.then(|| StringRetry {
            label: self.fresh_temp_var("MatchBytes"),
            value: self.fresh_temp_var("BinMatch"),
            string: self.fresh_temp_var("BinString"),
        });
        let mut scrutinee_doc = None;
        let mut clauses = Vec::with_capacity(run.len() + 2);
        // In source order: a body's codegen must not see state advanced by
        // later arms.
        for arm in run {
            let mut nested = Vec::new();
            let pattern_doc = self.generate_pattern_guarded(&arm.pattern, &mut nested)?;
            // BT-4173: binary arms match against unwrapped bytes (a `String`
            // subject matches like the `Binary` it encodes); every other arm
            // keeps the raw scrutinee.
            if scrutinee_doc.is_none() {
                scrutinee_doc = Some(match (&retry, scrutinee) {
                    (Some(retry), _) => (Document::Nil, retry.value.clone()),
                    (None, Some(NativeScrutinee::Bytes)) => self.binary_match_scrutinee(match_var),
                    (None, _) => (Document::Nil, match_var.to_string()),
                });
            }

            self.push_scope();
            Self::collect_pattern_variables(&arm.pattern, |name, core_var| {
                self.bind_var(name, core_var);
            });
            let guard_doc = self.native_arm_guard(match_var, arm, nested)?;
            let body_doc = self.generate_match_arm_body(&arm.body, threading)?;
            self.pop_scope();
            clauses.push(docvec![
                "<",
                pattern_doc,
                "> when ",
                guard_doc,
                " -> ",
                body_doc,
                " "
            ]);
        }
        let (scrutinee_prefix, scrutinee_var) =
            scrutinee_doc.unwrap_or_else(|| (Document::Nil, match_var.to_string()));

        // Rest is generated AFTER the run to prevent state leakage.
        if catch_all.is_none() {
            let fallthrough_var = self.fresh_temp_var("NoMatch");
            let rest_doc = match &retry {
                None => self.generate_match_chain(match_var, rest, threading)?,
                Some(retry) => {
                    let original = self.fresh_temp_var("Match");
                    let rest = self.generate_match_chain(&original, rest, threading)?;
                    clauses.push(docvec![retry.string_clause(self), " "]);
                    retry.restore_original(self, &original, rest)
                }
            };
            clauses.push(docvec![
                "<",
                leaf::var(fallthrough_var),
                "> when 'true' -> ",
                rest_doc,
                " "
            ]);
        }

        let case = docvec![
            scrutinee_prefix,
            "case ",
            leaf::var(scrutinee_var),
            " of ",
            Document::Vec(clauses),
            "end"
        ];
        Ok(match retry {
            Some(retry) => retry.bind_around(match_var, case),
            None => case,
        })
    }

    /// The `when` guard of a native arm over `match_var`: the arm's own
    /// `when:` guard, `and`ed with the unreserved-tuple guard when its whole
    /// pattern is a tuple (BT-5853: a tuple pattern must not match an actor
    /// reference, `String` or supervisor handle of its size), and with
    /// the guards of its nested tuple patterns (BT-5855,
    /// `nested_tuple_guards`, from `generate_pattern_guarded`). Call with the
    /// arm's pattern variables in scope.
    pub(super) fn native_arm_guard(
        &mut self,
        match_var: &str,
        arm: &MatchArm,
        nested_tuple_guards: Vec<Document<'static>>,
    ) -> Result<Document<'static>> {
        let tuple_guard =
            super::type_tests::pattern_shape_guard(match_var, &arm.pattern, nested_tuple_guards);
        let user_guard = match &arm.guard {
            Some(guard) => Some(self.generate_guard_expression(guard)?),
            None => None,
        };
        Ok(super::type_tests::native_arm_guard_doc(
            tuple_guard,
            user_guard,
        ))
    }

    /// Compiles the later arms of a match chain once and binds them to a
    /// zero-arity `letrec` label, for an arm that falls through from several
    /// sites (BT-4141). The caller places [`SharedRest::apply`] at every miss
    /// site in place of a copy of the later arms, then wraps the finished
    /// arm with [`SharedRest::bind_around`].
    ///
    /// Without it each such arm embedded a full copy of the rest of the
    /// chain at every miss site, so N consecutive Array/Type/binary arms
    /// emitted O(k^N) Core. `erlc` shares a fallthrough the same way. The
    /// label is defined outside the arm's own `case`s, so the later arms'
    /// free variables resolve exactly as before: the arm's pattern bindings
    /// are popped before the rest is generated, and threading state
    /// (`StateAcc`, the producer's base map) is bound outside the whole
    /// chain.
    ///
    /// BT-4242: the label is a `letrec_goto` label, so each miss is a jump
    /// rather than a local call. This is decided here, once per label, and
    /// it holds for every label because every miss site the match lowering
    /// emits is a clause tail (see [`SharedRest`] for the valid-site rule).
    pub(super) fn generate_shared_rest(
        &mut self,
        match_var: &str,
        rest_arms: &[MatchArm],
        threading: Option<&MatchThreading<'_>>,
    ) -> Result<SharedRest> {
        let rest = self.generate_match_chain(match_var, rest_arms, threading)?;
        let label = self.fresh_temp_var("Fallthrough");
        Ok(SharedRest { label, rest })
    }

    /// Generates a Core Erlang pattern from a Pattern AST node that holds no
    /// nested tuple pattern that could match a reserved tagged tuple. A
    /// pattern that does needs its guard (BT-5855): use
    /// [`Self::generate_pattern_guarded`]; this raises rather than drop it.
    pub(in crate::core_erlang) fn generate_pattern(
        &mut self,
        pattern: &Pattern,
    ) -> Result<Document<'static>> {
        let mut guards = Vec::new();
        let doc = self.generate_pattern_guarded(pattern, &mut guards)?;
        if guards.is_empty() {
            Ok(doc)
        } else {
            Err(CodeGenError::UnsupportedFeature {
                feature: "a tuple pattern nested in this pattern needs a clause guard here"
                    .to_string(),
                span: Some(pattern.span()),
            })
        }
    }

    /// Generates a Core Erlang pattern, aliasing every *nested* tuple pattern
    /// that could match a reserved tagged tuple (an actor reference, a
    /// `String`, a supervisor handle) to a fresh variable and
    /// pushing its `not is_record(V, Tag, N)` guard onto `guards` (BT-5855).
    /// A nested map pattern that needs a guard is treated the same
    /// (`type_tests::map_pattern_guard`, BT-7403).
    /// The caller `and`s `guards` into the clause guard (see
    /// `type_tests::pattern_shape_guard`); the whole-pattern guard
    /// stays [`own_pattern_guard`](super::type_tests::own_pattern_guard)'s.
    pub(in crate::core_erlang) fn generate_pattern_guarded(
        &mut self,
        pattern: &Pattern,
        guards: &mut Vec<Document<'static>>,
    ) -> Result<Document<'static>> {
        self.generate_pattern_at(pattern, true, guards)
    }

    fn generate_pattern_at(
        &mut self,
        pattern: &Pattern,
        root: bool,
        guards: &mut Vec<Document<'static>>,
    ) -> Result<Document<'static>> {
        match pattern {
            // BT-4098: in Core Erlang `_` is an ordinary variable name, so
            // two of them in one pattern are a duplicate binding. Freshen
            // every occurrence (underscore-prefixed: no unused warnings).
            Pattern::Wildcard(_) => Ok(leaf::var(self.fresh_temp_var("Wildcard"))),
            // Reuses the existing atom-literal codegen path verbatim
            // (ADR 0107 Phase A) — `nil` has one canonical runtime
            // representation, no new mechanism needed.
            Pattern::Nil(_) => Ok(Document::Str("'nil'")),
            // BT-5294: a type sub-pattern is hoisted out of its composite
            // pattern and class-tested after the shape matches
            // (`generate_nested_type_arm`), so only one that is left in
            // place — an arm that also nests a binary pattern — reaches
            // here.
            Pattern::Type { span, .. } => Err(CodeGenError::UnsupportedFeature {
                feature: "Type pattern (`binding :: ClassName`) nested inside a composite \
                          pattern that also nests a binary pattern is not supported — split \
                          the match in two"
                    .to_string(),
                span: Some(*span),
            }),
            Pattern::Variable(id) => {
                let var_name = Self::to_core_erlang_var(&id.name);
                Ok(leaf::var(var_name))
            }
            Pattern::Literal(lit, _) => Ok(Self::literal_doc(lit)),
            Pattern::Tuple { elements, .. } => {
                let mut parts = vec![Document::Str("{")];
                for (i, elem) in elements.iter().enumerate() {
                    if i > 0 {
                        parts.push(Document::Str(", "));
                    }
                    parts.push(self.generate_pattern_at(elem, false, guards)?);
                }
                parts.push(Document::Str("}"));
                let tuple = Document::Vec(parts);
                if !root && super::type_tests::nested_tuple_needs_guard(pattern) {
                    // BT-5855: name the nested tuple so the clause guard can
                    // reject a reserved tagged tuple of its size.
                    let alias = self.fresh_temp_var("Tuple");
                    if let Some(guard) =
                        super::type_tests::top_level_tuple_arm_guard(&alias, pattern)
                    {
                        guards.push(guard);
                    }
                    return Ok(docvec![leaf::var(alias), " = ", tuple]);
                }
                Ok(tuple)
            }
            Pattern::Array { .. } => {
                // Beamtalk arrays are opaque tagged maps — they cannot appear as a
                // native Core Erlang sub-pattern (inside tuples, lists, binary segments, etc.).
                // Top-level array patterns in `match:` arms are handled by
                // `generate_array_match_arm` and never reach this path.
                Err(CodeGenError::UnsupportedFeature {
                    feature: "Array pattern nested inside a composite native pattern (tuple/list) is not supported".to_string(),
                    span: Some(pattern.span()),
                })
            }
            Pattern::List { elements, tail, .. } => {
                if elements.is_empty() && tail.is_none() {
                    return Ok(Document::Str("[]"));
                }
                let mut parts = vec![Document::Str("[")];
                for (i, elem) in elements.iter().enumerate() {
                    if i > 0 {
                        parts.push(Document::Str(", "));
                    }
                    parts.push(self.generate_pattern_at(elem, false, guards)?);
                }
                if let Some(tail_pat) = tail {
                    parts.push(Document::Str(" | "));
                    parts.push(self.generate_pattern_at(tail_pat, false, guards)?);
                }
                parts.push(Document::Str("]"));
                Ok(Document::Vec(parts))
            }
            Pattern::Binary { segments, .. } => self.generate_binary_pattern(segments),
            Pattern::Map { pairs, .. } => {
                // Beamtalk Dictionaries are plain Erlang maps — emit a Core Erlang map pattern.
                // `#{#k => v}` compiles to `~{ 'k' := V }~`   (symbol key → atom)
                // `#{"k" => v}` compiles to `~{ <binary literal for "k"> := V }~` (string key → binary)
                // `:=` is the Core Erlang match-binding form.
                // BT-7403: name a nested map whose clause needs a guard.
                let alias = if root {
                    Document::Nil
                } else {
                    let alias = self.fresh_temp_var("Map");
                    match super::type_tests::map_pattern_guard(&alias, pairs) {
                        Some(guard) => {
                            guards.push(guard);
                            docvec![leaf::var(alias), " = "]
                        }
                        None => Document::Nil,
                    }
                };
                if pairs.is_empty() {
                    return Ok(docvec![alias, "~{}~"]);
                }
                let mut parts: Vec<Document<'static>> = vec![alias, Document::Str("~{ ")];
                for (i, pair) in pairs.iter().enumerate() {
                    if i > 0 {
                        parts.push(Document::Str(", "));
                    }
                    let key_doc = super::map_pattern_key_doc(&pair.key);
                    parts.push(key_doc);
                    parts.push(Document::Str(" := "));
                    parts.push(self.generate_pattern_at(&pair.value, false, guards)?);
                }
                parts.push(Document::Str(" }~"));
                Ok(Document::Vec(parts))
            }
            Pattern::Constructor {
                class,
                keywords,
                span,
            } => self.generate_constructor_pattern(class, keywords, *span, guards),
        }
    }

    /// Generates a Core Erlang map pattern for a sealed-type constructor pattern.
    ///
    /// Maps `Result ok: v` to:
    /// ```text
    /// ~{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := V}~
    /// ```
    ///
    /// The field mapping is looked up from [`sealed_constructor_fields`].
    fn generate_constructor_pattern(
        &mut self,
        class: &beamtalk_core::ast::Identifier,
        keywords: &[(beamtalk_core::ast::Identifier, Pattern)],
        span: beamtalk_core::source_analysis::Span,
        guards: &mut Vec<Document<'static>>,
    ) -> Result<Document<'static>> {
        // Build the full selector from keyword parts (e.g. "ok:" or "attempt:identifier:")
        let selector: String = keywords.iter().map(|(kw, _)| kw.name.as_str()).collect();

        let fields = sealed_constructor_fields(&class.name, &selector).ok_or_else(|| {
            CodeGenError::UnsupportedFeature {
                feature: format!(
                    "Constructor pattern `{} {}` — '{}' is not a known sealed type or \
                     '{}' is not a recognised constructor. \
                     Only stdlib sealed types (e.g. Result) support constructor patterns in this release.",
                    class.name, selector, class.name, selector
                ),
                span: Some(span),
            }
        })?;

        // Validate arity
        if keywords.len() != fields.binding_fields.len() {
            return Err(CodeGenError::UnsupportedFeature {
                feature: format!(
                    "Constructor pattern `{} {}` has {} argument(s) but constructor expects {}",
                    class.name,
                    selector,
                    keywords.len(),
                    fields.binding_fields.len()
                ),
                span: Some(span),
            });
        }

        // ~{'$beamtalk_class' := 'ClassName', 'discriminator' := Value, ..., 'field' := Binding}~
        let mut parts: Vec<Document<'static>> = vec![Document::Str("~{")];

        // Class tag
        parts.push(leaf::atom(sentinel_tags::CLASS_TAG));
        parts.push(Document::Str(" := "));
        parts.push(leaf::atom(class.name.to_string()));

        // Discriminator fields (fixed values distinguishing variants)
        for (field_name, field_value) in &fields.discriminators {
            parts.push(Document::Str(", "));
            parts.push(leaf::atom(*field_name));
            parts.push(Document::Str(" := "));
            // field_value is a compile-time-constant Core Erlang term (e.g. `'true'`).
            parts.push(Document::Str(field_value));
        }

        // Binding fields — one per keyword argument. Wildcards still emit the
        // field key (requiring the key to exist in the map) but bind to `_`.
        for ((_, binding_pattern), field_name) in keywords.iter().zip(fields.binding_fields.iter())
        {
            parts.push(Document::Str(", "));
            parts.push(leaf::atom(*field_name));
            parts.push(Document::Str(" := "));
            parts.push(self.generate_pattern_at(binding_pattern, false, guards)?);
        }

        parts.push(Document::Str("}~"));
        Ok(Document::Vec(parts))
    }

    /// Runs `lower`, the lowering of a `match:`'s arms, and answers the `let`s
    /// of the large literals in their guards ahead of its result. The caller
    /// puts them before the arms.
    ///
    /// A large string is written as one Core Erlang string, which is a call
    /// until erlc folds it (`leaf::embedded_text`), and a guard allows no such
    /// call. A variable bound to it is allowed, and erlc puts the literal back
    /// into the guard (BT-6895).
    fn with_hoisted_guard_literals<T>(
        &mut self,
        lower: impl FnOnce(&mut Self) -> Result<T>,
    ) -> Result<(Document<'static>, T)> {
        let outer = self.hoisted_guard_literals.replace(Vec::new());
        let result = lower(self);
        let hoisted = std::mem::replace(&mut self.hoisted_guard_literals, outer);
        Ok((Document::Vec(hoisted.unwrap_or_default()), result?))
    }

    /// BT-7135: the `let`s that read, ahead of a `match:`'s arms, each session
    /// variable the arms' guards and binary segment sizes name, and the Core
    /// variable each is held in.
    ///
    /// At the prompt a session variable has no Core variable: it is read from
    /// the bindings map by a call, which a guard does not allow. The reads are
    /// one per name and before every arm, so an arm that writes the variable
    /// changes nothing for the guards. A name an arm's own pattern binds is
    /// that arm's variable; if no other guard reads it from the session, it
    /// is not read here. Both answers are empty outside the REPL.
    fn hoist_guard_session_reads(
        &mut self,
        arms: &[MatchArm],
    ) -> Result<(Document<'static>, HashMap<String, String>)> {
        let mut lets = Vec::new();
        let mut reads = HashMap::new();
        if self.context != CodeGenContext::Repl {
            return Ok((Document::Nil, reads));
        }
        for arm in arms {
            let mut read_vars = Vec::new();
            walk_pattern(&arm.pattern, &mut |size| {
                read_vars.extend(guard_expression_vars(size).into_iter().cloned());
            });
            if let Some(guard) = &arm.guard {
                read_vars.extend(guard_expression_vars(guard).into_iter().cloned());
            }
            let mut bound = HashSet::new();
            Self::collect_pattern_variables(&arm.pattern, |name, _| {
                bound.insert(name.to_string());
            });
            for id in read_vars {
                let name = id.name.as_str();
                if bound.contains(name)
                    || reads.contains_key(name)
                    || Self::pseudo_variable_doc(name).is_some()
                    || self.lookup_var(name).is_some()
                {
                    continue;
                }
                let read = self.generate_identifier(&id)?;
                let var = self.fresh_temp_var("GuardRead");
                lets.push(form::let_prefix(leaf::var(var.clone()), read));
                reads.insert(name.to_string(), var);
            }
        }
        Ok((Document::Vec(lets), reads))
    }

    /// A literal in a guard: a variable bound ahead of the `match:` for one
    /// that holds a large string, the literal itself for any other.
    fn guard_literal_doc(&mut self, lit: &Literal) -> Document<'static> {
        if self.hoisted_guard_literals.is_none() || !Self::literal_holds_large_text(lit) {
            return Self::literal_doc(lit);
        }
        let var = self.fresh_temp_var("GuardText");
        let binding = form::let_prefix(leaf::var(var.clone()), Self::expression_literal_doc(lit));
        if let Some(hoisted) = &mut self.hoisted_guard_literals {
            hoisted.push(binding);
        }
        leaf::var(var)
    }

    /// Generates a Core Erlang guard expression.
    ///
    /// Core Erlang guards only allow a restricted set of BIFs:
    /// comparisons, arithmetic, and type checks.
    pub(super) fn generate_guard_expression(
        &mut self,
        expr: &Expression,
    ) -> Result<Document<'static>> {
        match expr {
            Expression::Literal(lit, _) => Ok(self.guard_literal_doc(lit)),
            // Parentheses are transparent in guards (and in segment sizes,
            // which lower through this function): `when: [(x + 1) > 2]`.
            Expression::Parenthesized { expression, .. } => {
                self.generate_guard_expression(expression)
            }
            Expression::Identifier(id) => match id.name.as_str() {
                name if let Some(doc) = Self::pseudo_variable_doc(name) => Ok(doc),
                name if self.lookup_var(name).is_none()
                    && let Some(var) = self.guard_session_reads.get(name) =>
                {
                    Ok(leaf::var(var.clone()))
                }
                "self" => Ok(leaf::var(self.receiver_var())),
                _ => {
                    if let Some(var_name) = self.lookup_var(&id.name) {
                        Ok(leaf::var(var_name.clone()))
                    } else {
                        let var_name = Self::to_core_erlang_var(&id.name);
                        Ok(leaf::var(var_name))
                    }
                }
            },
            Expression::MessageSend {
                receiver,
                selector: MessageSelector::Binary(op),
                arguments,
                ..
            } => {
                let left = self.generate_guard_expression(receiver)?;
                let right = self.generate_guard_expression(&arguments[0])?;
                let Some(erlang_op) = guard_operator_bif(op) else {
                    return Err(CodeGenError::UnsupportedFeature {
                        feature: format!("operator '{op}' in guard expression"),
                        span: Some(expr.span()),
                    });
                };
                let comparison = docvec![
                    "call 'erlang':",
                    leaf::atom(erlang_op),
                    "(",
                    left.clone(),
                    ", ",
                    right.clone(),
                    ")",
                ];
                if !is_ordering_comparison(op) {
                    return Ok(comparison);
                }
                Ok(self.kind_checked_ordering(
                    comparison,
                    (receiver, &left),
                    (&arguments[0], &right),
                ))
            }
            _ => Err(CodeGenError::UnsupportedFeature {
                feature: "complex guard expression (only comparisons and arithmetic allowed)"
                    .to_string(),
                span: Some(expr.span()),
            }),
        }
    }

    /// BT-5355: an ordering guard (`<`, `>`, `<=`, `>=`) answers only where
    /// the same comparison outside a guard answers. The BIF orders any two
    /// terms by Erlang term order and never raises, so `nil > 5` would hold.
    /// Outside a guard a number, a `String` or a `Symbol` orders only against
    /// its own kind, and anything else raises (`does_not_understand` or a
    /// `type_error`). A guard cannot send a message, and a guard that raises
    /// fails, so the comparison runs only when both operands are of one
    /// [`OrderingKind`], and the arm falls through otherwise. A value type's
    /// own `<` is never sent from a guard, as its `+` is not.
    ///
    /// An operand whose kind the syntax proves ([`guard_operand_kind`]) is not
    /// tested, and fixes the kind the other operand is tested for.
    fn kind_checked_ordering(
        &self,
        comparison: Document<'static>,
        (left_expr, left): (&Expression, &Document<'static>),
        (right_expr, right): (&Expression, &Document<'static>),
    ) -> Document<'static> {
        let and = |a, b| form::call("erlang", "and", [a, b]);
        let class = self.self_instance_class();
        let kind = |expr| guard_operand_kind(expr, class.as_deref());
        let kind_test = match (kind(left_expr), kind(right_expr)) {
            (OperandKind::Orderable(l), OperandKind::Orderable(r)) if l == r => {
                return comparison;
            }
            // Two proven kinds that differ, or a Boolean operand: the
            // comparison raises outside a guard, so the guard is false.
            (OperandKind::Orderable(_), OperandKind::Orderable(_))
            | (OperandKind::Boolean, _)
            | (_, OperandKind::Boolean) => return leaf::atom("false"),
            (OperandKind::Orderable(kind), OperandKind::Unknown) => kind.test_of(right),
            (OperandKind::Unknown, OperandKind::Orderable(kind)) => kind.test_of(left),
            (OperandKind::Unknown, OperandKind::Unknown) => OrderingKind::ALL
                .iter()
                .map(|kind| and(kind.test_of(left), kind.test_of(right)))
                .reduce(|a, b| form::call("erlang", "or", [a, b]))
                .unwrap_or_else(|| unreachable!("OrderingKind::ALL is not empty")),
        };
        and(kind_test, comparison)
    }

    /// Collects all variable names from a pattern and calls the callback
    /// with the Beamtalk name and the corresponding Core Erlang variable name.
    pub(super) fn collect_pattern_variables(pattern: &Pattern, mut bind: impl FnMut(&str, &str)) {
        Self::collect_pattern_variables_inner(pattern, &mut bind);
    }

    fn collect_pattern_variables_inner(pattern: &Pattern, bind: &mut impl FnMut(&str, &str)) {
        match pattern {
            Pattern::Variable(id) => {
                let core_var = Self::to_core_erlang_var(&id.name);
                bind(&id.name, &core_var);
            }
            Pattern::Tuple { elements, .. } | Pattern::List { elements, .. } => {
                for elem in elements {
                    Self::collect_pattern_variables_inner(elem, bind);
                }
                if let Pattern::List { tail: Some(t), .. } = pattern {
                    Self::collect_pattern_variables_inner(t, bind);
                }
            }
            Pattern::Array { elements, rest, .. } => {
                for elem in elements {
                    Self::collect_pattern_variables_inner(elem, bind);
                }
                if let Some(rest_pat) = rest {
                    Self::collect_pattern_variables_inner(rest_pat, bind);
                }
            }
            Pattern::Binary { segments, .. } => {
                for seg in segments {
                    Self::collect_pattern_variables_inner(&seg.value, bind);
                }
            }
            Pattern::Map { pairs, .. } => {
                for pair in pairs {
                    Self::collect_pattern_variables_inner(&pair.value, bind);
                }
            }
            Pattern::Constructor { keywords, .. } => {
                for (_, binding) in keywords {
                    Self::collect_pattern_variables_inner(binding, bind);
                }
            }
            // A type pattern binds its name (not the discard `_`, BT-5294).
            Pattern::Type { binding, .. } => {
                if binding.name != "_" {
                    let core_var = Self::to_core_erlang_var(&binding.name);
                    bind(&binding.name, &core_var);
                }
            }
            Pattern::Wildcard(_) | Pattern::Literal(_, _) | Pattern::Nil(_) => {}
        }
    }
}

/// A match arm's shared fallthrough label
/// ([`CoreErlangGenerator::generate_shared_rest`]): the later arms, compiled
/// once, bound as a `letrec_goto` label (BT-4242).
///
/// `erlc` lowers a `letrec` annotated `letrec_goto` (`beam_core_to_ssa`,
/// which replaced `v3_kernel`/`beam_kernel_to_ssa` in OTP 27, the oldest
/// supported major) into a block label, and every `apply` of it into an
/// unconditional branch, so a miss costs a jump instead of a local call
/// with the label's free variables passed as arguments. It does not check
/// where the `apply` sits, so the annotation is only sound when every apply
/// is in tail position of the `letrec` body: a clause body of a tail
/// `case`, the body of a tail `let`/`do`, the `of` body or the catch
/// handler of a tail `try` (the handler runs after the protected region
/// has ended). An apply anywhere else is silently miscompiled: one under a
/// `let` argument makes the label's value the value of the whole `letrec`,
/// skipping the rest of the `let`. Inside a `fun` it is a different
/// function, and inside a `try` argument it is still in the protected
/// region. The match lowering only ever places [`Self::apply`] as a clause
/// body or a catch handler, so every label qualifies; the test suite checks
/// the tail-position rule over the emitted Core of the match shapes and of
/// the whole stdlib/examples corpus (`tests::match_fallthrough_goto`).
pub(super) struct SharedRest {
    label: String,
    rest: Document<'static>,
}

impl SharedRest {
    /// The miss-site jump to the later arms. Only valid in tail position of
    /// the arm passed to [`Self::bind_around`] (see [`SharedRest`]).
    pub(super) fn apply(&self) -> Document<'static> {
        docvec!["apply ", leaf::fname(self.label.clone(), 0), " ()"]
    }

    /// Binds the label around the finished arm:
    /// `( letrec 'L'/0 = fun () -> <rest> in <arm> -| ['letrec_goto','no_inline'] )`,
    /// the annotation `erlc`'s own `v3_core` emits for its labels.
    pub(super) fn bind_around(self, arm: Document<'static>) -> Document<'static> {
        docvec![
            "( ",
            form::letrec(
                leaf::fname(self.label, 0),
                form::fun_of([], self.rest, Layout::Flat),
                arm,
                Layout::Flat,
            ),
            " -| ['letrec_goto', 'no_inline'] )"
        ]
    }
}

/// The local function around a run of binary arms (BT-7110):
///
/// ```text
/// letrec 'MatchBytes'/2 = fun (Value, String) ->
///   case Value of
///     <binary pattern> when guard -> body
///     <{'beamtalk_string', Bytes}> when 'true' -> apply 'MatchBytes'/2(Bytes, Value)
///     <_NoMatch> when 'true' -> [later arms, on the original value]
///   end
/// in apply 'MatchBytes'/2(_Match, 'false')
/// ```
///
/// A `Binary` parameter can receive a `String`, so the arms need both. With the
/// unwrap in front of the `case`, the matched value was no longer the method's
/// argument, and `erlc` made a binary of the rest of the bytes for every
/// recursive call. As the first thing done to the argument, the match keeps the
/// callers' match context.
///
/// `erlc` cannot keep a context that is passed twice in one call, or that two
/// paths join, which decides the rest of the shape: the bodies are not shared by
/// a label both paths jump to, and the original value is passed only for a
/// `String` (`'false'` stands for "`Value` itself").
///
/// Only for a match that is the method's answer
/// ([`CoreErlangGenerator::answer_match_arms`]). There the call replaces the
/// method's stack frame, and `beamtalk_stack_frame` shows the function's own
/// frame as the method's, knowing it by the `_MatchBytes@` in its name. Anywhere
/// else a trace would have both, and lose the line of an arm that ends in a send.
struct StringRetry {
    label: String,
    /// The value the arms match against.
    value: String,
    /// The `String` that `value` is the bytes of, or `'false'`.
    string: String,
}

impl StringRetry {
    fn call(&self, value: Document<'static>, string: Document<'static>) -> Document<'static> {
        form::apply(leaf::fname(self.label.clone(), 2), [value, string])
    }

    /// The clause that retries the arms with a `String`'s bytes.
    fn string_clause(&self, generator: &mut CoreErlangGenerator) -> Document<'static> {
        let bytes = generator.fresh_temp_var("BinInner");
        form::clause(
            [docvec![
                "{'beamtalk_string', ",
                leaf::var(bytes.clone()),
                "}"
            ]],
            None,
            self.call(leaf::var(bytes), leaf::var(self.value.clone())),
            Layout::Flat,
        )
    }

    /// `rest` with `original` bound to the value the match was given.
    fn restore_original(
        &self,
        generator: &mut CoreErlangGenerator,
        original: &str,
        rest: Document<'static>,
    ) -> Document<'static> {
        let string = generator.fresh_temp_var("BinOther");
        form::let_in(
            leaf::var(original.to_string()),
            form::case_of(
                leaf::var(self.string.clone()),
                [
                    form::clause(
                        [leaf::atom("false")],
                        None,
                        leaf::var(self.value.clone()),
                        Layout::Flat,
                    ),
                    form::clause(
                        [leaf::var(string.clone())],
                        None,
                        leaf::var(string),
                        Layout::Flat,
                    ),
                ],
                Layout::Flat,
            ),
            rest,
            Layout::Flat,
        )
    }

    fn bind_around(self, match_var: &str, case: Document<'static>) -> Document<'static> {
        let start = self.call(leaf::var(match_var.to_string()), leaf::atom("false"));
        form::letrec(
            leaf::fname(self.label, 2),
            form::fun_of(
                [leaf::var(self.value), leaf::var(self.string)],
                case,
                Layout::Flat,
            ),
            start,
            Layout::Flat,
        )
    }
}

/// The variable or wildcard for all the bytes after the other segments of a
/// binary pattern (`rest` in `<<$a, rest/binary>>`).
fn rest_of_binary(pattern: &Pattern) -> Option<&Pattern> {
    let Pattern::Binary { segments, .. } = pattern else {
        return None;
    };
    let last = segments.last()?;
    (last.size.is_none()
        && matches!(last.value, Pattern::Variable(_) | Pattern::Wildcard(_))
        && matches!(
            last.segment_type,
            Some(BinarySegmentType::Binary | BinarySegmentType::Bitstring)
        ))
    .then_some(&last.value)
}

/// Whether `pattern` is a binary pattern that binds all the bytes after its
/// other segments.
fn binds_rest_of_binary(pattern: &Pattern) -> bool {
    matches!(rest_of_binary(pattern), Some(Pattern::Variable(_)))
}

/// Whether `erlc` may try `arm` before one of the arms `earlier`, all of which
/// come before it in the source, if they are clauses of one `case`. An arm for
/// which this holds gets a `case` of its own, in the last clause of the one
/// before, whose order `erlc` keeps.
///
/// `reorder_bin_ints` in OTP's `beam_core_to_ssa` sorts neighbouring clauses that
/// match the same bytes first, taking them for disjoint, when every segment has a
/// fixed size and the guards have folded to `true`. That is so for
/// `"list" when: [limit > 3]` and `"list"` with `limit := 5` (a string is a
/// pattern of fixed size, BT-7135) and for `<<$a, c>>` and `<<$a, $b>>`
/// (BT-7110): the later arm could win. A pattern that ends in all the remaining
/// bytes is never sorted, and the order of disjoint patterns doesn't matter.
fn may_tie_with_earlier(earlier: &[MatchArm], arm: &MatchArm) -> bool {
    has_fixed_size_bytes(&arm.pattern)
        && !fault!(TyingArmsShareCase)
        && earlier.iter().any(|earlier| {
            has_fixed_size_bytes(&earlier.pattern)
                && !patterns_are_disjoint(&earlier.pattern, &arm.pattern)
        })
}

/// Whether `pattern` is or nests a string literal, or a binary pattern that does
/// not end in all the remaining bytes.
fn has_fixed_size_bytes(pattern: &Pattern) -> bool {
    match pattern {
        Pattern::Literal(literal, _) => matches!(literal, Literal::String(_)),
        Pattern::Binary { .. } => rest_of_binary(pattern).is_none(),
        Pattern::Tuple { elements, .. } => elements.iter().any(has_fixed_size_bytes),
        Pattern::Array { elements, rest, .. } => {
            elements.iter().any(has_fixed_size_bytes)
                || rest.as_deref().is_some_and(has_fixed_size_bytes)
        }
        Pattern::List { elements, tail, .. } => {
            elements.iter().any(has_fixed_size_bytes)
                || tail.as_deref().is_some_and(has_fixed_size_bytes)
        }
        Pattern::Map { pairs, .. } => pairs.iter().any(|pair| has_fixed_size_bytes(&pair.value)),
        Pattern::Constructor { keywords, .. } => keywords
            .iter()
            .any(|(_, field)| has_fixed_size_bytes(field)),
        Pattern::Wildcard(_) | Pattern::Variable(_) | Pattern::Nil(_) | Pattern::Type { .. } => {
            false
        }
    }
}

/// Whether no value matches both patterns: they have different literals at the
/// same place. `false` where this does not know.
fn patterns_are_disjoint(a: &Pattern, b: &Pattern) -> bool {
    let any_disjoint =
        |a: &[Pattern], b: &[Pattern]| a.iter().zip(b).any(|(a, b)| patterns_are_disjoint(a, b));
    match (a, b) {
        (Pattern::Literal(a, _), Pattern::Literal(b, _)) => {
            matches!((FixedValue::of(a), FixedValue::of(b)), (Some(a), Some(b)) if a != b)
        }
        (Pattern::Tuple { elements: a, .. }, Pattern::Tuple { elements: b, .. }) => {
            a.len() != b.len() || any_disjoint(a, b)
        }
        (Pattern::List { elements: a, .. }, Pattern::List { elements: b, .. }) => {
            any_disjoint(a, b)
        }
        (Pattern::Map { pairs: a, .. }, Pattern::Map { pairs: b, .. }) => a.iter().any(|a| {
            b.iter()
                .any(|b| a.key == b.key && patterns_are_disjoint(&a.value, &b.value))
        }),
        (
            Pattern::Constructor {
                class: a_class,
                keywords: a,
                ..
            },
            Pattern::Constructor {
                class: b_class,
                keywords: b,
                ..
            },
        ) => {
            a_class.name == b_class.name
                && a.iter().zip(b).any(|((a_name, a), (b_name, b))| {
                    a_name.name == b_name.name && patterns_are_disjoint(a, b)
                })
        }
        (Pattern::Binary { segments: a, .. }, Pattern::Binary { segments: b, .. }) => {
            segments_are_disjoint(a, b)
        }
        _ => false,
    }
}

/// [`patterns_are_disjoint`] for the segments of two binary patterns.
fn segments_are_disjoint(a: &[BinarySegment], b: &[BinarySegment]) -> bool {
    for (a, b) in a.iter().zip(b) {
        let (Some(a), Some(b)) = (FixedSegment::of(a), FixedSegment::of(b)) else {
            return false;
        };
        if a.layout != b.layout {
            return false;
        }
        if matches!((a.value, b.value), (Some(a), Some(b)) if a != b) {
            return true;
        }
    }
    false
}

/// An integer or text segment of a binary pattern, for [`segments_are_disjoint`].
struct FixedSegment<'p> {
    layout: SegmentLayout,
    /// The literal the segment has to equal.
    value: Option<FixedValue<'p>>,
}

/// Segments with equal layouts at the same place read the same bits the same way.
#[derive(PartialEq, Eq)]
struct SegmentLayout {
    size: Option<i64>,
    unit: Option<usize>,
    signedness: Option<BinarySignedness>,
    endianness: Option<BinaryEndianness>,
    /// How many bytes a text has.
    text_len: Option<usize>,
}

/// The value of a literal, as far as [`patterns_are_disjoint`] compares them;
/// `$a` and `97` are the same.
#[derive(Clone, Copy, PartialEq, Eq)]
enum FixedValue<'p> {
    Int(i64),
    Text(&'p str),
    Symbol(&'p str),
}

impl<'p> FixedValue<'p> {
    fn of(literal: &'p Literal) -> Option<Self> {
        match literal {
            Literal::Integer(n) => Some(Self::Int(*n)),
            Literal::Character(c) => Some(Self::Int(i64::from(u32::from(*c)))),
            Literal::String(text) => Some(Self::Text(text)),
            Literal::Symbol(name) => Some(Self::Symbol(name)),
            _ => None,
        }
    }
}

impl<'p> FixedSegment<'p> {
    /// `None` for a segment whose size or value this does not know.
    fn of(segment: &'p BinarySegment) -> Option<Self> {
        if !matches!(
            segment.segment_type,
            None | Some(BinarySegmentType::Integer)
        ) {
            return None;
        }
        let size = match segment.size.as_deref() {
            None => None,
            Some(Expression::Literal(Literal::Integer(bits), _)) => Some(*bits),
            Some(_) => return None,
        };
        let value = match &segment.value {
            Pattern::Literal(literal, _) => match FixedValue::of(literal)? {
                FixedValue::Symbol(_) => return None,
                value => Some(value),
            },
            Pattern::Variable(_) | Pattern::Wildcard(_) => None,
            _ => return None,
        };
        let text_len = match value {
            Some(FixedValue::Text(text)) => Some(text.len()),
            _ => None,
        };
        Some(Self {
            layout: SegmentLayout {
                size,
                unit: segment.unit,
                signedness: segment.signedness,
                endianness: segment.endianness,
                text_len,
            },
            value,
        })
    }
}

/// Field layout for a sealed-type constructor pattern (Phase 1: stdlib types only).
///
/// `discriminators` — fixed field values that distinguish variants of the same sealed type
///   (e.g. `isOk => true` for `Result ok:`).
/// `binding_fields` — ordered list of map keys that receive the constructor arguments.
struct ConstructorPatternFields {
    discriminators: Vec<(&'static str, &'static str)>,
    binding_fields: Vec<&'static str>,
}

/// Returns the Core Erlang field layout for a known sealed-type constructor.
///
/// Returns `None` for unknown classes or unknown selectors (caller emits a compile error).
///
/// # Phase 1 scope
/// Only stdlib sealed types are supported. User-defined sealed types require the
/// Phase 2 `[pattern: ...]` annotation (tracked separately).
fn sealed_constructor_fields(class: &str, selector: &str) -> Option<ConstructorPatternFields> {
    match (class, selector) {
        ("Result", "ok:") => Some(ConstructorPatternFields {
            discriminators: vec![("isOk", "'true'")],
            binding_fields: vec!["okValue"],
        }),
        ("Result", "error:") => Some(ConstructorPatternFields {
            discriminators: vec![("isOk", "'false'")],
            binding_fields: vec!["errReason"],
        }),
        _ => None,
    }
}

/// What the syntax of a `when:` guard operand proves about its kind
/// ([`guard_operand_kind`], BT-5355).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum OperandKind {
    /// A number, `String` or `Symbol`.
    Orderable(OrderingKind),
    /// A comparison's `true` or `false`, which orders against nothing.
    Boolean,
    /// Only a run-time test can tell.
    Unknown,
}

/// What the clause of a native `match:` arm matches against.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum NativeScrutinee {
    /// The value itself.
    Value,
    /// The value with a `String` unwrapped to its bytes
    /// ([`CoreErlangGenerator::binary_match_scrutinee`]).
    Bytes,
}

/// What a clause for an arm with this pattern matches against, or `None` when
/// the arm takes more than one `case` clause (a class test, an `Array`, an
/// optional map key, a binary whose segment sizes need a match of their own,
/// or a composite pattern that nests one of these). The one place that says
/// which arms [`CoreErlangGenerator::generate_match_chain`] may put into a
/// single `case` (BT-7110).
fn native_scrutinee(pattern: &Pattern) -> Option<NativeScrutinee> {
    match pattern {
        Pattern::Array { .. } | Pattern::Type { .. } => None,
        Pattern::Binary { segments, .. } => {
            (!binary_needs_segmented(segments)).then_some(NativeScrutinee::Bytes)
        }
        _ => (!pattern_has_optional_key(pattern)
            && !pattern_has_nested_type(pattern)
            && !pattern_has_binary(pattern))
        .then_some(NativeScrutinee::Value),
    }
}

/// The kind a `when:` guard operand has by its syntax alone (BT-5355): a
/// number, character, `String` or `Symbol` literal, `self` in `Integer`,
/// `Float`, `Character` or `String` (`class` is the class whose instance
/// `self` is), the result of guard arithmetic (`+ - * /` answer a number or
/// raise, and a raise fails the guard), or a comparison (a Boolean).
fn guard_operand_kind(expr: &Expression, class: Option<&str>) -> OperandKind {
    use beamtalk_core::ast::Literal;
    match expr {
        Expression::Parenthesized { expression, .. } => guard_operand_kind(expression, class),
        // `#nil`, `#true` and `#false` are not `Symbol`s at run time.
        Expression::Literal(Literal::Symbol(name), _) => {
            if NON_SYMBOL_ATOMS.contains(&name.as_str()) {
                OperandKind::Unknown
            } else {
                OperandKind::Orderable(OrderingKind::Symbol)
            }
        }
        Expression::MessageSend {
            selector: MessageSelector::Binary(op),
            ..
        } => match guard_operator_bif(op) {
            Some(_) if is_arithmetic_operator(op) => OperandKind::Orderable(OrderingKind::Number),
            Some(_) => OperandKind::Boolean,
            None => OperandKind::Unknown,
        },
        _ => proven_comparison_kind(expr, class).map_or(OperandKind::Unknown, |kind| {
            OperandKind::Orderable(kind.into())
        }),
    }
}
