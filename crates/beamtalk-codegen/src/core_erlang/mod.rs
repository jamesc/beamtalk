// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Core Erlang code generation for Beamtalk.
//!
//! This module transforms Beamtalk AST into Core Erlang, which is then
//! compiled to BEAM bytecode by `erlc`. The generated code follows the
//! actor runtime model using OTP's `gen_server` behaviour.
//!
//! # Architecture
//!
//! Each Beamtalk module becomes an Erlang module implementing `gen_server`:
//!
//! - **Actor State**: A map containing `$beamtalk_class`, `__class_mod__`, and actor fields
//! - **Message Dispatch**: Messages route through `handle_cast` or `handle_call`
//! - **Hot Code Reload**: The `code_change/3` callback handles state migration
//!
//! # Example
//!
//! Beamtalk source:
//! ```beamtalk
//! value := 0.
//! increment := [ self.value := self.value + 1. ^self.value ].
//! ```
//!
//! Generated Core Erlang:
//! ```erlang
//! module 'counter' ['init'/1, 'handle_cast'/2, 'handle_call'/3,
//!                   'code_change'/3, 'dispatch'/3, 'method_table'/0, 'spawn'/0]
//!   attributes ['behaviour' = ['gen_server']]
//!
//! 'init'/1 = fun (_Args) ->
//!     let InitialState = ~{
//!       '$beamtalk_class' => 'Counter',
//!       '__class_mod__' => 'counter',
//!       'value' => 0
//!     }~
//!     in {'ok', InitialState}
//!
//! 'handle_call'/3 = fun (Msg, _From, State) ->
//!     case Msg of
//!       <{Selector, Args}> when 'true' ->
//!         case call 'counter':'dispatch'(Selector, Args, State) of
//!           <{'reply', Result, NewState}> when 'true' ->
//!             {'reply', {'ok', Result}, NewState}
//!         end
//!     end
//! ```
//!
//! # Core Erlang Syntax
//!
//! Core Erlang is a simplified functional IR for Erlang:
//!
//! - **Atoms**: `'atom_name'` (always quoted)
//! - **Variables**: `VariableName` (starts with uppercase)
//! - **Function calls**: `call 'module':'function'(args)`
//! - **Let bindings**: `let Var = Expr in Body`
//! - **Case expressions**: `case Expr of Pattern -> Body end`
//! - **Maps**: `~{'key' => value}~`
//! - **Tuples**: `{'tuple', 'elements'}`
//! - **Lists**: `[1, 2, 3]` or `[Head | Tail]`
//!
//! # Module Organization (Domain-Driven Design)
//!
//! The code generator is organized around **bounded contexts** following DDD:
//!
//! ## Core Domain Modules
//!
//! - [`control_flow`] - Control flow compilation (iteration, loops, mutation analysis)
//! - [`dispatch_codegen`] - Message sending and dispatch (the core Beamtalk operation)
//! - [`dispatch_spec`] - `DispatchSpec`, the shared `has_method/1` emitter
//!   for both actor (`gen_server`) and value-type classes (ADR 0006)
//! - [`variable_context`] - Variable binding and scope management aggregate
//! - [`threaded_ir`] - `VersionCounter`, the single implementation behind
//!   the state/self-type-threaded version counters (formerly `state_codegen`)
//!
//! ## Supporting Modules
//!
//! - [`expressions`] - Expression code generation (literals, identifiers, maps, cascades)
//! - [`blocks`] - block (closure) compilation — Tier 1/Tier 2 codegen,
//!   the Erlang-interop wrapper, and block-body statement sequencing
//! - [`patterns`] - `match:` compilation, native `Pattern` lowering,
//!   `Pattern::Type` runtime-test strategies, and destructuring extraction
//! - [`gen_server`] - OTP `gen_server` scaffolding (spawn, init, callbacks)
//! - [`intrinsics`] - Compiler intrinsics (block evaluation, `ProtoObject`, `Object`)
//! - [`operators`] - Binary operator compilation (arithmetic, comparison, string concat)
//! - [`block_analysis`] - Block mutation analysis for control flow
//! - [`sequencing`] - sub-expression sequencing primitives shared across
//!   dispatch, operator, and expression codegen (ADR 0118)
//! - [`expr_shape`] - expression-shape predicates (`is_field_assignment`,
//!   `is_actor_self_send`, …) shared across the whole crate
//! - [`util`] - Utility functions (indentation, name conversions)
//!
//! ## Structural Split
//!
//! `mod.rs` shrinks to re-exports plus [`CoreErlangGenerator::generate_expression`]
//! and its tightly-coupled `ClassReference` helpers. The rest is organized by kind:
//!
//! - [`error`] - [`CodeGenError`] and the [`Result`] alias
//! - [`options`] - [`CodegenOptions`] and [`GeneratedModule`]
//! - [`driver`] - [`generate_module`], [`generate_module_with_warnings`], [`generate`]
//! - [`nlr`] - non-local-return try/catch scaffolding (`wrap_*_with_nlr_catch`)
//! - [`threading_analysis`] - control-flow threaded-variable analysis predicates
//! - [`generator`] - the [`CoreErlangGenerator`] struct, its context structs,
//!   [`generator::branch_guard::BranchContextGuard`], accessors, and version helpers
//! - [`primitives::intrinsic_bodies`] - `@primitive`/Logger `@intrinsic` body lowering
//!
//! # References
//!
//! - [Core Erlang Specification](https://www.it.uu.se/research/group/hipe/cerl/)
//! - [Gleam Erlang Codegen](https://github.com/gleam-lang/gleam/blob/main/compiler-core/src/erlang.rs)

// BT-4688: first, so `fault!` is in textual scope for every module below.
#[macro_use]
pub mod fault;
mod actor_codegen;
mod actor_state_access;
mod argument_guard;
mod binary_construction;
mod binary_segments;
mod block_analysis;
mod blocks;
mod call_site_arg_checks;
mod carrier;
mod class_assumptions;
mod class_builder_source;
mod class_meta;
mod class_method_codegen;
mod class_registry;
mod constructor_check;
mod control_flow;
#[cfg(test)]
mod cross_language_contract_tests;
mod dispatch_codegen;
mod dispatch_spec;
mod driver;
#[cfg(any(test, feature = "test"))]
pub mod dropped_assignment_probe;
mod dynamic_site_report;
pub mod ensure_nlr_relay;
pub mod erlang_types;
mod error;
mod errors;
mod exception_forms;
mod expr_shape;
mod expressions;
mod field_types;
mod gen_server;
pub(in crate::core_erlang) mod generator;
mod guard_returns;
mod guard_types;
mod in_place_read;
pub mod inlined_methods;
mod intrinsics;
mod late_assigned;
mod later_sends;
mod method_frame;
pub mod module_shell;
mod nlr;
mod operand_order_check;
mod operators;
mod options;
mod patterns;
pub mod primitive_bindings;
mod primitives;
mod protocol_codegen;
mod reach;
mod refusal;
pub mod repl_nlr;
mod routing;
#[cfg(test)]
mod runtime_export_contract_tests;
pub mod selector_mangler;
pub mod sentinel_tags;
mod sequencing;
mod source_text;
mod spec_codegen;
mod statement_kinds;
mod superclass_module;
mod supervisor_codegen;
mod threaded_expr;
mod threaded_ir;
mod threaded_prelude;
mod threaded_producers;
mod threaded_rebind;
mod threaded_rebind_sites;
mod threading_analysis;
mod util;
mod value_accessors;
mod value_type_codegen;
mod variable_context;
mod xref;

// Re-export utility functions for IDE queries
pub use beamtalk_cerl_doc::escape::{escape_atom_chars, escape_erlang_string};

// Re-exports preserving every `core_erlang::X` / `super::X` path these
// items had before moving into sibling modules — used throughout this crate
// and, for the fully `pub` items, by `beamtalk-repl`/`beamtalk-cli`/
// `beamtalk-compiler-port` — so no call site elsewhere needs to change.
pub use driver::{
    generate, generate_analysed_module, generate_analysed_module_surfacing_verifier,
    generate_analysed_module_with_warnings, generate_module, generate_module_surfacing_verifier,
    generate_module_with_warnings, refusal_of_analysed_module,
};
pub use error::CodeGenError;
pub use error::Result;
pub(in crate::core_erlang) use generator::version::render_state_prefix;
pub use generator::{CodeGenContext, CoreErlangGenerator};
pub(in crate::core_erlang) use generator::{DirectCallClassInfo, DirectCallTable};
pub(in crate::core_erlang) use nlr::NlrBoundary;
pub use options::{CodegenOptions, GeneratedModule};
pub use threaded_expr::ReplProducerDoc;

use beamtalk_cerl_doc::Document;
use beamtalk_cerl_doc::docvec;
use beamtalk_cerl_doc::form;
use beamtalk_cerl_doc::leaf;
use beamtalk_core::ast::Expression;

impl CoreErlangGenerator {
    ///
    /// Generates code for an expression by dispatching to the appropriate handler.
    ///
    /// This is the main expression dispatcher that routes each AST node type
    /// to its specialized code generation method.
    ///
    /// ADR 0018 Phase 3: Returns `Document<'static>` directly for composable
    /// code generation without string buffer intermediaries.
    pub(in crate::core_erlang) fn generate_expression(
        &mut self,
        expr: &Expression,
    ) -> Result<Document<'static>> {
        self.lower_value(expr, "generate_expression")
    }

    /// `expr` lowered as a value: in a method an internal error naming `what`
    /// when it answers a carrier, at the prompt
    /// [`Self::repl_value_expression`].
    pub(in crate::core_erlang) fn lower_value(
        &mut self,
        expr: &Expression,
        what: &str,
    ) -> Result<Document<'static>> {
        if self.is_repl_mode() {
            return self.repl_value_expression(expr);
        }
        let lowered = self.lower_closed(expr)?;
        // The user's error, when there is one, before the internal one.
        if matches!(lowered, carrier::Lowered::Carrier(_)) {
            self.reject_unthreadable_value_self_field_write(expr, false)?;
        }
        lowered.into_value(what)
    }

    /// `expr` lowered to a document of its own, whose state nobody after it reads.
    /// A state version that a construct in it binds (`self ap: (c ifTrue: [w :=
    /// 1])` inside an arm) is bound inside the document, so the statement after it
    /// goes on from the version before.
    fn lower_closed(&mut self, expr: &Expression) -> Result<carrier::Lowered> {
        let version = self.state_version();
        let lowered = self.lower_expression(expr);
        if !fault!(ClosedDocumentKeepsVersion) {
            self.set_state_version(version);
        }
        lowered
    }

    /// `expr` lowered where the state a construct hands on is dropped: its value
    /// is all that is read ([`Lowered::into_unwrapped_value`](carrier::Lowered)),
    /// or nothing is ([`into_discarded`](carrier::Lowered)). The state may then
    /// only hold variables of the construct's own blocks. Semantic analysis
    /// rejects one that holds an outer local; a field of a value-type object is
    /// checked here, where it is dropped, for every shape and nesting (BT-7162).
    /// A write that was sequenced ahead of `expr` is not part of its state.
    pub(in crate::core_erlang) fn lower_dropping_state(
        &mut self,
        expr: &Expression,
    ) -> Result<carrier::Lowered> {
        let sequenced: Vec<_> = self.precompiled_subexprs.keys().copied().collect();
        let checked = self.reject_value_self_field_write_outside(expr, false, &sequenced);
        let lowered = self.lower_closed(expr);
        if fault!(FieldWriteDroppedWithState) {
            return lowered;
        }
        CodeGenError::refusing(lowered, checked)
    }

    /// The document of `expr`, an operand or a segment whose value is read
    /// where it stands: [`Self::repl_value_expression`] at the prompt, and in a
    /// method the value of whatever its lowering answers (BT-7135).
    pub(in crate::core_erlang) fn operand_doc(
        &mut self,
        expr: &Expression,
    ) -> Result<Document<'static>> {
        if self.is_repl_mode() {
            return self.repl_value_expression(expr);
        }
        self.lower_dropping_state(expr)
            .map(carrier::Lowered::into_unwrapped_value)
    }

    /// `expr` where the REPL reads its value (BT-7135). Every name a block of
    /// `expr` assigns is a key of the bindings map there, so a construct answers
    /// its `{Value, Bindings}` tuple even when all it writes is its own
    /// (`"{[w := 1. 3] value}"`); semantic analysis rejects one that writes a
    /// binding from outside where no producer adopts the map. The tuple is taken
    /// apart here. A write to a name that an earlier
    /// statement of the input assigned would be dropped, so that is an error.
    /// Semantic analysis rejects most of them first, and alone knows the names of
    /// earlier inputs.
    pub(in crate::core_erlang) fn repl_value_expression(
        &mut self,
        expr: &Expression,
    ) -> Result<Document<'static>> {
        let version = self.state_version();
        let lowered = self.lower_expression(expr);
        // A bindings map bound inside `expr` is out of scope after it.
        self.set_state_version(version);
        let carrier = match lowered? {
            carrier::Lowered::Value(doc) => return Ok(doc),
            carrier::Lowered::Carrier(carrier) => carrier,
        };
        if let Some(name) = self.repl_assigned_name_written_by(expr) {
            return Err(CodeGenError::UnsupportedFeature {
                feature: format!(
                    "assigning `{name}`, a variable of this input, in a block whose value is \
                     read here; assign the value to a variable first ({})",
                    carrier::CARRIER_IN_VALUE_POSITION
                ),
                span: Some(expr.span()),
            });
        }
        if fault!(ReplValueKeepsTuple) {
            self.report_threaded_ir_verify_errors(
                &[threaded_ir::VerifyError::ConstructCarrierInPlace { at: expr.span() }],
                "a REPL expression read as a value answers a construct's tuple",
                expr.span(),
            );
            return Ok(carrier.into_doc());
        }
        Ok(carrier.into_value_doc())
    }

    /// [`Self::generate_expression`] for a position that unpacks a threading
    /// construct's carrier (BT-5913): errors when `expr` answers a plain value.
    pub(in crate::core_erlang) fn generate_carrier_expression(
        &mut self,
        expr: &Expression,
    ) -> Result<carrier::ThreadedCarrier> {
        self.lower_expression(expr)?
            .into_carrier("generate_carrier_expression")
    }

    /// Lowers an expression to a value or, for a threading construct, its
    /// carrier. The only entry that can answer a carrier.
    pub(in crate::core_erlang) fn lower_expression(
        &mut self,
        expr: &Expression,
    ) -> Result<carrier::Lowered> {
        // BT-4366: the innermost expression being lowered names the line of
        // the call nodes it nests inside a `let`/`case` (see
        // `current_send_span`); a `MessageSend` sets its own below.
        let outer_span = self.current_send_span.replace(expr.span());
        let result = self.lower_expression_inner(expr);
        self.current_send_span = outer_span;
        if let Err(error) = &result {
            self.note_refusal(error, expr.span());
        }
        result
    }

    fn lower_expression_inner(&mut self, expr: &Expression) -> Result<carrier::Lowered> {
        // ADR 0118 phase 1a: a sub-expression the sequencing rule already compiled
        // ahead of this parent is substituted here, see `precompiled_subexprs`.
        if let Some(lowered) = self.take_precompiled_subexpr(expr) {
            return Ok(lowered);
        }
        match expr {
            Expression::Parenthesized { expression, .. } => self.lower_expression(expression),
            Expression::MessageSend {
                receiver,
                selector,
                arguments,
                span,
                is_cast,
                ..
            } => {
                let repl_try_do = if *is_cast {
                    None
                } else {
                    self.repl_try_do_tier2_send(expr)?
                };
                let lowered = if let Some(carrier) = repl_try_do {
                    carrier.into()
                } else if *is_cast {
                    // A cast is a statement, not an expression (BT-6186): it
                    // evaluates to `nil` wherever its value can be seen (the
                    // REPL top level, the last statement of a block or a
                    // method). The parser rejects a cast anywhere its value
                    // would be used. The line goes on the `call` node (the
                    // OTP compiler reads a frame's location from it, BT-4356),
                    // then the runtime's `ok` is discarded.
                    let call = self.generate_cast_send(receiver, selector, arguments)?;
                    let call = self.annotate_send_with_line(call, *span);
                    return Ok(form::let_in(
                        leaf::var("_"),
                        call,
                        leaf::atom("nil"),
                        form::Layout::Flat,
                    )
                    .into());
                } else {
                    self.lower_message_send(receiver, selector, arguments)?
                };
                Ok(match lowered {
                    carrier::Lowered::Value(doc) => self.annotate_send_with_line(doc, *span).into(),
                    carrier::Lowered::Carrier(c) => carrier::ThreadedCarrier::new(
                        self.annotate_send_with_line(c.into_doc(), *span),
                    )
                    .into(),
                })
            }
            // BT-7177: a `match:` whose arms are threaded answers a carrier, as a
            // conditional does.
            Expression::Match { value, arms, .. } => self.generate_match(value, arms),
            Expression::Assignment { target, value, .. } => {
                self.lower_assignment(expr, target, value)
            }
            _ => self.generate_expression_inner(expr).map(Into::into),
        }
    }

    /// An assignment as a statement: a field write, or the value of an identifier
    /// assignment whose binding the enclosing body lowering makes. The latter
    /// answers whatever its value answers, a construct's tuple included.
    fn lower_assignment(
        &mut self,
        expr: &Expression,
        target: &Expression,
        value: &Expression,
    ) -> Result<carrier::Lowered> {
        // Tier 2 only ever supported captured-local mutations, not
        // field writes — a stored block with `self.field :=` is rejected by
        // generate_block()'s validate_stored_closure call, not silently
        // accepted. No validation needed *here* only because that check
        // already lives inside generate_block() itself.

        // Check if this is a field assignment (self.field := value)
        if let Expression::FieldAccess {
            receiver, field, ..
        } = target
        {
            // Verify the receiver is 'self'
            if receiver.is_self() {
                // Field assignment: self.field := value
                // Generate state-threaded update:
                // let _Val = <value> in let State{n} = maps:put('field', _Val, State{n-1}) in _Val
                return self
                    .generate_field_assignment(&field.name, value)
                    .map(Into::into);
            }
            // Field assignment to non-self receiver (e.g., other.field := value)
            // This is not supported in the current implementation - actors can
            // only mutate their own state, not the state of other objects.
            return Err(CodeGenError::UnsupportedFeature {
                feature: "field assignment to non-self receiver".to_string(),
                span: Some(target.span()),
            });
        }
        // An identifier assignment reaches here only as a statement the
        // enclosing body lowering binds itself (the REPL's bindings,
        // a block body's `let`), where only its value is compiled. A
        // value-position one is a producer (BT-3910): it is lowered by
        // `threaded_expression` as a `LocalRebind` of the enclosing
        // frame, so reaching here with one drops the write — reported,
        // never silent (ADR 0131 §4, `UnthreadedLocalAssignment`).
        if let Expression::Identifier(id) = target
            && self.value_assign_sites.contains(&expr.span())
        {
            let errors = [threaded_ir::VerifyError::UnthreadedLocalAssignment {
                local: id.name.to_string(),
                span: expr.span(),
            }];
            self.report_threaded_ir_verify_errors(
                &errors,
                "a value-position local assignment must be lowered as a producer",
                expr.span(),
            );
        }
        #[cfg(any(test, feature = "test"))]
        dropped_assignment_probe::record(expr.span());
        self.lower_expression(value)
    }

    #[allow(clippy::too_many_lines)]
    fn generate_expression_inner(&mut self, expr: &Expression) -> Result<Document<'static>> {
        match expr {
            Expression::Literal(lit, _) => Ok(Self::expression_literal_doc(lit)),
            Expression::Identifier(id) => self.generate_identifier(id),
            // BT-4074: the class is registered under the bare name, so
            // `pkg@Foo` yields the same canonical class object as `Foo`, once
            // `Foo` is known to be `pkg`'s (BT-7121).
            Expression::ClassReference { name, .. } => {
                let check = self.package_check_doc(expr, None);
                let reference = self.generate_class_reference(&name.name);
                Ok(Self::after_package_check(check, reference))
            }
            Expression::Super(_) => {
                // Super by itself is not a valid expression - it must be used
                // as a message receiver (e.g., `super increment`). Semantic
                // analysis rejects every shape that reaches here (`super`
                // outside a method, a cascade on `super` (BT-4251), and
                // `super` in any position but a send's receiver (BT-4258)),
                // so this is an internal-error backstop.
                Err(CodeGenError::UnsupportedFeature {
                    feature: "'super' must be used with a message send".to_string(),
                    span: Some(expr.span()),
                })
            }
            Expression::Block(block) => self.generate_block(block),
            Expression::MessageSend { .. } => self
                .lower_expression_inner(expr)?
                .into_value("message send"),
            Expression::Assignment { target, value, .. } => self
                .lower_assignment(expr, target, value)?
                .into_value("assignment"),
            Expression::Return { value, span, .. } => {
                // If inside a block with NLR infrastructure active, generate a throw
                // so the return escapes from the block closure back to the enclosing method.
                // Otherwise (at method body level, or no NLR), just emit the value.
                // BT-4288 / BT-4312: a REPL `^` run in place throws to the
                // eval's boundary (`repl_nlr`); a closure's `^` and one that
                // is the input's whole last statement have none.
                let nlr_token = match self.current_nlr_token().cloned() {
                    Some(token) => Some(token),
                    None => self.repl_return_token(*span),
                };
                if let Some(nlr_token) = nlr_token {
                    // Emit diagnostic for NLR throw/catch generation.
                    self.emit_codegen_diagnostic(
                        {
                            let line_info = self
                                .span_to_line(*span)
                                .map_or(String::new(), |l| format!(" at line {l}"));
                            format!(
                                "Non-local return{line_info}: compiled via throw/catch, \
                                 may inhibit JIT optimization"
                            )
                        },
                        *span,
                    );
                    // Generalized by ADR 0118 phase 1b
                    // and phase 5b: `value` may itself dispatch a
                    // self-send that threads new state (Actor `State`) —
                    // nested anywhere inside it
                    // (`^ self.items at: (self bump)`), not just at its own
                    // top level. `state` below must be computed AFTER
                    // `value` threads, so it reflects whatever `Bind` that
                    // dispatch just produced — `threaded_expression` is the
                    // one mechanism that threads it correctly for whichever
                    // context this `^` runs in.
                    //
                    // ADR 0118 phase 2a: when THIS `Return` node
                    // is itself the sole child `threaded_expression`'s own
                    // `single_sequenced_child` branch is sequencing (e.g.
                    // `thread_ahead`'s C12-catch-all reaching `^self.items
                    // at: (self bump)` nested in a conditional branch —
                    // `single_sequenced_child` already ran
                    // `sequence_children` on `value` and is about to compile
                    // THIS WHOLE node via `generate_expression`), `value`'s
                    // span already carries a live `precompiled_subexprs`
                    // registration from that outer call. Re-threading it
                    // here via `threaded_expression` would dispatch any
                    // nested self-send a SECOND time and leave the outer
                    // registration's `finish_precompiled_scope` check
                    // failing with "never substituted" (confirmed by a
                    // `just test-bunit` failure on this exact shape during
                    // this migration) — so the "already sequenced" case
                    // instead just reads that registration back via the
                    // ordinary `expression_doc` (`generate_expression`'s
                    // `take_precompiled_subexpr` entry), with no prelude of
                    // its own to add here (it already ran in the outer
                    // frame).
                    let value_already_sequenced = self
                        .precompiled_subexprs
                        .contains_key(&value.unwrap_parens().span());
                    let (val_preamble, value_doc) = if value_already_sequenced {
                        (Document::Nil, self.expression_doc(value)?)
                    } else if let Some(tv) = self.nlr_return_construct_value(value)? {
                        // BT-3813: a loop or fold `^` value in a class or
                        // value-type method answers its construct tuple; the
                        // throw carries its value (element 1), never the
                        // carrier, wherever the `^` sits.
                        let prelude_doc = self.verified_root_prelude_doc(&tv.prelude, *span);
                        (prelude_doc, self.threaded_value_doc(&tv.value))
                    } else if self.threads_no_actor_state() {
                        // A class method threads nothing (ADR 0130 §3): the
                        // value is compiled as an ordinary expression, with
                        // no prelude of its own.
                        (Document::Nil, self.expression_doc(value)?)
                    } else {
                        // ADR 0118 phase 2a: `current_frame()` —
                        // this generic `Return` handler fires for a `^`
                        // reached from any nesting, not only the flat
                        // method body, now that branch/exception/
                        // stateful-block arms have their own `threaded_expression`
                        // consumers too.
                        //
                        // At the prompt the value may be a construct that is no
                        // operand site: its bindings are in the state thrown.
                        let frame = self.current_frame();
                        let tv = self.lower_held_value(value, frame)?;
                        let dispatch_doc = self.threaded_prelude_doc(&tv.prelude);
                        let result_doc = self.threaded_value_doc(&tv.value);
                        (dispatch_doc, result_doc)
                    };
                    // All NLR throws carry state as a 4-tuple (`nlr_throw_state_doc`).
                    let state_doc = self.nlr_throw_state_doc(*span);
                    let throw_doc = docvec![
                        "call 'erlang':'throw'({",
                        leaf::atom(sentinel_tags::NLR),
                        ", ",
                        leaf::var(nlr_token),
                        ", ",
                        value_doc,
                        ", ",
                        state_doc.clone(),
                        "})"
                    ];
                    Ok(docvec![val_preamble, throw_doc])
                } else {
                    // Return in Core Erlang is just the value: a construct that
                    // threads under `^` is lowered as a producer by the body walker
                    // (`classify_*_body_expr`'s early-return handling,
                    // `generate_class_method_return`), so a carrier reaching this
                    // arm is a codegen error, not a tuple value
                    // (`return_threading_construct` pins it per frame). At the
                    // prompt's root the value is compiled in place of the `^`
                    // (`repl_answered_expr`); here the names it writes are lost.
                    if self.is_repl_unpack_site(*span)
                        && self.producer_locals_at_site(value).is_some()
                    {
                        self.report_threaded_ir_verify_errors(
                            &[threaded_ir::VerifyError::ConstructCarrierInPlace { at: *span }],
                            "a construct under the `^` of a REPL input's last statement",
                            *span,
                        );
                    }
                    self.generate_expression(value)
                }
            }
            Expression::FieldAccess {
                receiver, field, ..
            } => self.generate_field_access(receiver, field),
            Expression::Parenthesized { expression, .. } => self.generate_expression(expression),
            Expression::MapLiteral { pairs, .. } => self.generate_map_literal(pairs),
            Expression::ListLiteral { elements, tail, .. } => {
                self.generate_list_literal(elements, tail.as_deref())
            }
            Expression::ArrayLiteral { elements, .. } => self.generate_array_literal(elements),
            Expression::TupleLiteral { elements, .. } => self.generate_tuple_literal(elements),
            Expression::Cascade {
                receiver, messages, ..
            } => self.generate_cascade(receiver, messages),
            Expression::Primitive {
                name,
                is_quoted,
                span,
                ..
            } => self.generate_primitive(name, *is_quoted, *span),
            // BT-7177: `lower_expression_inner` lowers a `match:` itself, so that a
            // threaded one answers a carrier; a carrier read here is an error.
            Expression::Match { .. } => self.lower_expression_inner(expr)?.into_value("match:"),
            Expression::StringInterpolation { segments, .. } => {
                self.generate_string_interpolation(segments)
            }
            // ADR 0143: `<<...>>` in expression position builds a binary.
            Expression::BinaryConstruction { segments, .. } => {
                self.generate_binary_construction(segments)
            }
            Expression::DestructureAssignment { span, .. } => {
                // DestructureAssignment is only valid as a statement in a body context.
                // All statement-body generators handle it explicitly. Reaching here means
                // it appeared in a pure expression position, which is not supported.
                Err(CodeGenError::UnsupportedFeature {
                    feature: "destructuring assignment in expression position".to_string(),
                    span: Some(*span),
                })
            }
            Expression::Error { message, span, .. } => Err(CodeGenError::UnsupportedFeature {
                feature: format!("expression error: {message}"),
                span: Some(*span),
            }),
            Expression::ExpectDirective { .. } => Ok(Document::Nil),
            Expression::Spread { name, .. } => Err(CodeGenError::UnsupportedFeature {
                feature: format!("spread expression: {}", name.name),
                span: Some(name.span),
            }),
        }
    }

    /// Generates code for a standalone `ClassReference`.
    ///
    /// The class object is its tag and name, so the reference is the literal
    /// `{'$beamtalk_class', 'Foo'}` (ADR 0167 §2): no process, table or
    /// `persistent_term` is read, and a class that is missing, or was renamed,
    /// fails where a message is sent to it (`class_not_found`), as a class held
    /// in a variable does.
    ///
    /// A REPL top-level expression resolves the name first: the session map
    /// (locals and `bind:as:` entries, ADR 0129 §7), then the class registry,
    /// so typing the name of a class that is not there raises
    /// `class_not_found` at the prompt.
    ///
    /// A package-qualified reference (`pkg@Foo`, ADR 0070) has the same value
    /// as `Foo`: the class object carries the bare name, so it compares equal
    /// to every other class object for the same class (BT-4074). The caller
    /// puts the check that `Foo` is `pkg`'s in front of it
    /// ([`Self::package_check_doc`]).
    pub(in crate::core_erlang) fn generate_class_reference(
        &mut self,
        class_name: &str,
    ) -> Document<'static> {
        if self.context != CodeGenContext::Repl {
            return Self::class_object_tuple_doc(class_name);
        }
        let state_var = self.current_state_var();
        let error_doc = self.class_not_found_error_doc(class_name);
        docvec![
            "case call 'maps':'find'(",
            leaf::atom(class_name.to_string()),
            ", ",
            leaf::var(state_var),
            ") of ",
            "<{'ok', _BindingVal}> when 'true' -> _BindingVal ",
            "<'error'> when 'true' -> ",
            "case ",
            Self::class_exists_doc(class_name),
            " of ",
            error_doc,
            "<_> when 'true' -> ",
            Self::class_object_tuple_doc(class_name),
            " end end",
        ]
    }

    /// `call 'beamtalk_class_registry':'class_exists'('<Name>')`: whether a class
    /// has the name now, `'true'` or `'false'`. Asked on every use, never baked in.
    ///
    /// A class literal does not use it (ADR 0167 §2). Its users are the sites
    /// that ask whether the class is there: a REPL prompt's class name, an
    /// `on:do:` filter, the `isKindOf:` fast paths and a typed `class` send.
    ///
    /// A `case` on it ends in a `<_>` clause: with `'true'` and `'false'` alone
    /// `erlc` adds an `if_end`, which its own validator refuses inside some
    /// `try` bodies (`ambiguous_catch_try_state`).
    pub(in crate::core_erlang) fn class_exists_doc(class_name: &str) -> Document<'static> {
        form::call(
            "beamtalk_class_registry",
            "class_exists",
            [leaf::atom(class_name.to_string())],
        )
    }

    /// BT-6689: `call 'persistent_term':'get'({'beamtalk_inlined_method',
    /// 'replaced', '<Family>'}, 'false')`: whether a stdlib method that an
    /// inlined lowering of `family` stands in for has been replaced on this node
    /// since the stdlib was loaded (`beamtalk_inlined_method:is_replaced/1`).
    /// Read on every execution, so a hot load takes effect at the next one. The
    /// key shape is pinned to `beamtalk_inlined_method:flag_key/1` by the shared
    /// fixture `inlined_method_flag_key_conformance.json`.
    pub(in crate::core_erlang) fn inlined_method_replaced_doc(family: &str) -> Document<'static> {
        form::call(
            "persistent_term",
            "get",
            [
                form::tuple([
                    leaf::atom("beamtalk_inlined_method"),
                    leaf::atom("replaced"),
                    leaf::atom(family.to_string()),
                ]),
                leaf::atom("false"),
            ],
        )
    }

    /// BT-4295: a class literal used only for its name, such as an `on:do:`
    /// filter (`beamtalk_exception_handler:matches_class/2` takes the class
    /// name atom as well as the class object, and reads only the name):
    ///
    /// ```erlang
    /// case call 'beamtalk_class_registry':'class_exists'('Error') of
    ///   <'false'> when 'true' -> <class_not_found raise>
    ///   <_> when 'true' -> 'Error'
    /// end
    /// ```
    ///
    /// The registry check stays, so an undefined class raises
    /// `class_not_found` when the `on:do:` is reached, not only when an
    /// exception has to be matched against it. Returns `None` for a REPL
    /// top-level expression, where a session binding may shadow the name
    /// (ADR 0129 §7; [`Self::generate_class_reference`]). A package-qualified
    /// reference resolves by its bare name (BT-4074), after the check that the
    /// class is that package's ([`Self::package_check_doc`]).
    pub(in crate::core_erlang) fn class_name_only_reference(
        &mut self,
        expr: &Expression,
    ) -> Option<Document<'static>> {
        let Expression::ClassReference { name, .. } = expr else {
            return None;
        };
        if self.context == CodeGenContext::Repl {
            return None;
        }
        let class_name = name.name.as_str();
        let error_doc = self.class_not_found_error_doc(class_name);
        let reference = docvec![
            "case ",
            Self::class_exists_doc(class_name),
            " of ",
            error_doc,
            "<_> when 'true' -> ",
            leaf::atom(class_name.to_string()),
            " end",
        ];
        let check = self.package_check_doc(expr, None);
        Some(Self::after_package_check(check, reference))
    }

    /// The run-time check that the class `pkg@Name` names is `pkg`'s, for a
    /// send of `selector` or a plain reference (BT-7121):
    ///
    /// ```erlang
    /// call 'beamtalk_class_dispatch':'require_class_of_package'(#{…json…}#, 'Ctr', 'k')
    /// ```
    ///
    /// The runtime has one class per name, so without it `json@Ctr` is the
    /// app's `Ctr` when `json` has none. `None`, and no cost, for a name
    /// without a package and for a class the compiler knows to be `pkg`'s.
    pub(in crate::core_erlang) fn package_check_doc(
        &self,
        expr: &Expression,
        selector: Option<&str>,
    ) -> Option<Document<'static>> {
        let Expression::ClassReference {
            name,
            package: Some(package),
            ..
        } = expr
        else {
            return None;
        };
        let class_name = name.name.as_str();
        if self.is_known_class_of_package(class_name, &package.name) {
            return None;
        }
        let call = form::call(
            "beamtalk_class_dispatch",
            "require_class_of_package",
            [
                leaf::binary_lit(&package.name),
                leaf::atom(class_name.to_string()),
                leaf::atom(selector.unwrap_or("undefined").to_string()),
            ],
        );
        Some(self.annotate_call_node_with_line(call, expr.span()))
    }

    /// Whether the compiler knows the class `class_name` to be `package`'s, so
    /// that a name written `package@class_name` needs no check at run time.
    pub(in crate::core_erlang) fn is_known_class_of_package(
        &self,
        class_name: &str,
        package: &str,
    ) -> bool {
        self.class_hierarchy
            .as_ref()
            .is_some_and(|hierarchy| hierarchy.is_class_of_package(class_name, package))
            && !self.is_shadowed_class(class_name)
    }

    /// `reference` behind its [`Self::package_check_doc`], if it needs one.
    fn after_package_check(
        check: Option<Document<'static>>,
        reference: Document<'static>,
    ) -> Document<'static> {
        match check {
            Some(check) => form::seq(check, reference, form::Layout::Flat),
            None => reference,
        }
    }

    /// `{'$beamtalk_class', 'Name'}`: the class object for `class_name`
    /// (ADR 0158 D2, ADR 0167 §2), the shape `beamtalk_class_object` builds at
    /// run time (tag and class name atom; no pid, no module slot, no `" class"`
    /// suffix). Every codegen site that builds a class object uses this, so
    /// the field order lives in one place: the class
    /// literal ([`Self::generate_class_reference`]), the typed `class` send
    /// (`generate_typed_class_of`) and the guarded class direct call
    /// (`guarded_class_direct_call_doc`).
    pub(in crate::core_erlang) fn class_object_tuple_doc(class_name: &str) -> Document<'static> {
        form::tuple([
            leaf::atom(sentinel_tags::CLASS_OBJECT),
            leaf::atom(class_name.to_string()),
        ])
    }

    /// `{'$beamtalk_metaclass', 'Name'}`: the metaclass object of `class_name`,
    /// what `Name class` answers (ADR 0167 §2). See
    /// [`Self::class_object_tuple_doc`].
    pub(in crate::core_erlang) fn metaclass_object_tuple_doc(
        class_name: &str,
    ) -> Document<'static> {
        form::tuple([
            leaf::atom(sentinel_tags::METACLASS_OBJECT),
            leaf::atom(class_name.to_string()),
        ])
    }

    /// Generates Core Erlang code that raises a `class_not_found` error for undefined classes.
    ///
    /// Returns the document fragment for the `<'false'>` branch of a
    /// `case` on [`Self::class_exists_doc`]. The runtime writes the hint: it knows whether the
    /// class's module was refused at load.
    pub(in crate::core_erlang) fn class_not_found_error_doc(
        &self,
        class_name: &str,
    ) -> Document<'static> {
        docvec![
            "<'false'> when 'true' -> ",
            self.annotate_current_send_call(form::call(
                "beamtalk_class_dispatch",
                "raise_undefined_class",
                [leaf::atom(class_name.to_string())]
            )),
            " ",
        ]
    }
}

#[cfg(test)]
mod tests;
