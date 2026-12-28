// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! [`CoreErlangGenerator`]: the code generator struct that coordinates
//! compilation of Beamtalk AST nodes to Core Erlang.
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! Holds the generator's own identity/config, field declarations, and
//! constructor; its methods are spread across sibling modules by kind:
//! - [`context`] — the `ReplContext`/`ClassContext`/`ValueTypeContext`/
//!   `SavedClassMethodCtx`/`DirectCallClassInfo` context structs
//! - [`body_state`] — [`BodyState`](body_state::BodyState), the per-body
//!   generator state a method frame (or any nested body) owns, and the
//!   [`BodyScope`](body_state::BodyScope) that parks the enclosing body's
//!   state while a nested body is lowered
//! - [`branch_guard`] — [`BranchContextGuard`](branch_guard::BranchContextGuard)
//!   and the `with_branch_context`/`enter_branch_context` pair
//! - [`accessors`] — small field getters/setters and context-default wrappers
//! - [`version`] — `State{N}`/`Self{N}` version-counter helpers

pub(in crate::core_erlang) mod accessors;
pub(in crate::core_erlang) mod body_state;
pub(in crate::core_erlang) mod branch_guard;
pub(in crate::core_erlang) mod context;
pub(in crate::core_erlang) mod version;

pub(in crate::core_erlang) use context::{
    ClassContext, DirectCallClassInfo, DirectCallTable, ReplContext, ValueTypeContext,
};

use crate::core_erlang::control_flow::LoopMode;
use crate::core_erlang::erlang_types::ModuleName;
use crate::core_erlang::primitive_bindings::PrimitiveBindingTable;
use crate::core_erlang::sequencing;
use crate::core_erlang::threaded_ir::VersionCounter;
use crate::core_erlang::variable_context::VariableContext;
use beamtalk_cerl_doc::{Document, INDENT, docvec, form, leaf, line, nest};
use beamtalk_core::source_analysis::Diagnostic;
use ecow::EcoString;

/// Code generation context.
///
/// Determines how expressions are compiled based on the execution environment:
/// - **Actor**: Process-based with mutable state, async messaging
/// - **`ValueType`**: Plain maps with immutable semantics, sync function calls
/// - **Repl**: Interactive evaluation with bindings map
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
// widened from `pub(crate)` — `beamtalk-repl` sets `context` to
// `CodeGenContext::Repl` on the generator it owns.
pub enum CodeGenContext {
    /// Generating code for an actor class (`gen_server` with async messaging).
    ///
    /// - Field access: `call 'maps':'get'('field', State)`
    /// - Method calls: Sync via `beamtalk_actor:sync_send` (ADR-0043)
    /// - State threading: Use State, State1, State2... for mutations
    Actor,

    /// Generating code for a value type class (plain Erlang functions).
    ///
    /// - Field access: `call 'maps':'get'('field', Self)`
    /// - Method calls: Synchronous function calls
    /// - No state threading: Value types are immutable
    ValueType,

    /// Generating code for REPL evaluation.
    ///
    /// - Variable access: `call 'maps':'get'('var', Bindings)`
    /// - Field access: Via maps:get from State (if in actor context)
    /// - Special handling for variable persistence across expressions
    Repl,
}

/// `super` inside a `ClassBuilder` instance-method block: it starts above
/// `class` (the built class) and passes `receiver` (the Core variable of the
/// block's first parameter).
#[derive(Debug, Clone)]
pub(in crate::core_erlang) struct BuilderInstanceSuper {
    pub class: String,
    pub receiver: String,
}

/// The generator delegates to specialized submodules:
/// - [`control_flow`] - Iteration and loop compilation
/// - [`dispatch_codegen`] - Message sending and dispatch
/// - [`expressions`] - Expression code generation
/// - [`gen_server`] - OTP `gen_server` scaffolding
/// - [`intrinsics`] - Compiler intrinsics (block, `ProtoObject`, `Object`, list iteration)
/// - [`operators`] - Binary operator code generation
///
/// # Context Structs
///
/// Fields are organized into context-specific groups to reduce the cognitive
/// load of the god object:
/// - [`ReplContext`] — REPL-specific state (`is_repl_mode`, etc.)
/// - [`ClassContext`] — Class/actor-specific state (`class_identity`, etc.)
/// - [`ValueTypeContext`] — Value-type-specific state (`self_version`, `current_nlr_token`)
///
/// Each context is `Option<T>` on the generator, set only when relevant.
/// Accessor methods provide safe defaults when the context is absent.
#[expect(
    clippy::struct_excessive_bools,
    reason = "Generator flags are context switches, not configuration"
)]
// widened from `pub(crate)` to `pub` (ADR 0117 Decision step 2),
// which brought this struct under the `missing_debug_implementations` lint
// (public-only). Not deriving `Debug`: several fields (e.g.
// `PrimitiveBindingTable`) are internal codegen state with no existing
// `Debug` impl, and this struct was never meant to be inspected/printed —
// only constructed and driven through its own methods.
#[allow(missing_debug_implementations)]
// widened from `pub(crate)` — the standalone `beamtalk-repl` crate
// (ADR 0117 Decision step 2) builds `CoreErlangGenerator` directly and reads
// its REPL-relevant state. Its many other fields stay module-private; only
// this struct and the specific members `beamtalk-repl` touches are `pub`.
pub struct CoreErlangGenerator {
    /// The module name being generated (ref-counted for O(1) clone).
    pub module_name: EcoString,
    /// Variable binding and scope management.
    pub(in crate::core_erlang) var_context: VariableContext,
    /// State threading for field assignments. `VersionCounter` is the
    /// single implementation shared with
    /// `ValueTypeContext::self_version` (formerly `StateThreading`).
    pub(in crate::core_erlang) state_threading: VersionCounter,
    /// Whether we're inside a loop body (use `StateAcc` instead of `State`)
    pub(in crate::core_erlang) in_loop_body: bool,
    /// While the non-Boolean fallback closures of a pure-inline conditional
    /// lower (`boolean_fallback_send`), the pure-boolean gate declines (see
    /// `try_generate_pure_boolean_conditional`): inlining inside them would
    /// duplicate nested blocks exponentially. Set and restored synchronously
    /// around that lowering only; never persists across methods. (BT-4202:
    /// stateful `whileTrue:` condition tails no longer set it — the erlc
    /// `beam_clean` crash they worked around is fixed by
    /// `case_clause_fallback` on the loop's boolean `case`.)
    pub(in crate::core_erlang) decline_pure_boolean_inline: bool,
    /// ADR 0111 Addendum 5, §Branch-context version discipline:
    /// monotonic counter minting a fresh [`threaded_ir::FrameId`] per
    /// [`Self::enter_branch_context`] call — every `with_branch_context` arm
    /// (conditional branch, `on:do:`/`ensure:` body, loop body) gets its own
    /// distinct frame identity, never reused, so sibling arms that legitimately
    /// reach the same `State` version in disjoint scopes are modeled as
    /// distinct producer/consumer identities rather than colliding as a false
    /// [`threaded_ir::VerifyError::NonLinearVersion`]. `0` is reserved for
    /// [`threaded_ir::FrameId::ROOT`] (the method's own entry frame, never
    /// allocated by this counter); the first `enter_branch_context` call
    /// mints frame `1`. Never reset — frame identity must stay unique across
    /// an entire module compile, not just within one method.
    pub(in crate::core_erlang) branch_frame_counter: u32,
    /// The [`threaded_ir::FrameId`] of the innermost currently-active branch
    /// context — distinct from `branch_frame_counter`, which only mints
    /// fresh, never-reused frame identities and must NOT be read back as
    /// "the frame I am logically inside right now". A sibling branch that
    /// opens and closes (e.g. a second `ifTrue:` in the same loop body)
    /// bumps `branch_frame_counter` without restoring it, so reading it
    /// directly after such a sibling closes yields that now-closed
    /// sibling's frame instead of the enclosing scope's own frame (BT-3623).
    /// `enter_branch_context` saves/sets/restores this field the same way it
    /// does `state_version`/`self_version`; `0` means
    /// [`threaded_ir::FrameId::ROOT`] (no branch context currently active).
    pub(in crate::core_erlang) active_branch_frame: u32,
    /// BT-3912 (ADR 0133 Phase 3, BT-3947 cell 2): the frame of the plain
    /// (Tier 1) closure body being lowered, when no branch context has been
    /// entered inside it since. A closure body is a separate Core Erlang scope
    /// whose statements are a sequence of their own, so it is a frame of its own
    /// (a `MethodBody`-kind one: every local it rebinds is a plain `let`),
    /// decoupled from `in_loop_body` / `active_branch_frame` (which name the
    /// loop or arm the closure is *written* in). [`Self::current_frame`] answers
    /// it first; entering a branch context hides it until that context exits.
    pub(in crate::core_erlang) closure_frame: Option<super::threaded_ir::FrameId>,
    /// BT-7135: at the prompt, the frame around the plain closure body being
    /// lowered, which such a body keeps
    /// ([`Self::with_closure_body_frame`]). An assignment in that frame is to a
    /// local of the closure.
    pub(in crate::core_erlang) repl_closure_frame: Option<super::threaded_ir::FrameId>,
    /// BT-7135: the producer sites of the statement of that body being lowered,
    /// with the closure's locals each must thread, until the statement's
    /// prelude is checked against them.
    pub(in crate::core_erlang) repl_closure_sites:
        Vec<(beamtalk_core::source_analysis::Span, Vec<String>)>,
    /// The generator's loop-body context — the fields (direct-params
    /// mode flags and side channels) that only have meaning while compiling a loop body,
    /// grouped into one `control_flow`-owned value. See [`LoopMode`].
    pub(in crate::core_erlang) loop_mode: LoopMode,
    /// Code generation context (`Actor`, `ValueType`, or `Repl`).
    /// Determines variable naming and method dispatch strategy.
    // widened from `pub(crate)` — `beamtalk-repl` sets this to
    // `CodeGenContext::Repl` around its own generation calls.
    pub context: CodeGenContext,
    /// Nesting depth of block (closure) bodies.
    /// When > 0, self-cast sends in Actor context must route through the
    /// actor mailbox (`beamtalk_message_dispatch:cast/3`) instead of calling
    /// `safe_dispatch` directly, because the block may execute in a different
    /// process (e.g. Timer callback, cross-actor callback).
    pub(in crate::core_erlang) block_depth: usize,
    /// ADR 0137 Phase 2a (BT-4020): the cell bracket's mode and bookkeeping
    /// (`synced_call.rs`). Inert outside an actor instance method.
    /// ADR 0137 Phase 2b: the innermost enclosing actor closure being lowered
    /// (`None` at method level). Inside one, field access and self-sends go
    /// through the actor-state cell (`actor_state_access.rs`), not a threaded
    /// `State`.
    pub(in crate::core_erlang) actor_closure: Option<super::actor_state_access::ActorClosure>,
    /// Original source text for extracting method source.
    pub(in crate::core_erlang) source_text: Option<String>,
    /// Source identity of each provision-bearing protocol (ADR 0127 §3);
    /// `MethodFrame::enter` swaps `source_text`/`source_path` to a flattened
    /// method's protocol's for the method's body.
    pub(in crate::core_erlang) protocol_sources:
        beamtalk_core::semantic_analysis::ProtocolSourceMap,
    /// Names of the protocols declared in the module being compiled. A
    /// provision flattened from one of these has spans that are offsets into
    /// the module's own text, so it needs no `protocol_sources` entry.
    pub(in crate::core_erlang) local_protocol_names: std::collections::HashSet<EcoString>,
    /// `(class, protocol)` pairs whose `uses:` resolved to the stdlib's own
    /// protocol (BT-3915); those classes' provisions map through the stdlib
    /// file rather than `protocol_sources`. See `set_stdlib_protocol_uses`.
    pub(in crate::core_erlang) stdlib_protocol_uses:
        std::collections::HashSet<(EcoString, EcoString)>,
    /// Primitive binding table from compiled stdlib (ADR 0007).
    /// Used by `generate_primitive()` for method body compilation via static methods.
    pub(in crate::core_erlang) primitive_bindings: PrimitiveBindingTable,
    /// Parameters of the current method being compiled (if any).
    /// Used by `Expression::Primitive` to generate dispatch argument lists.
    pub(in crate::core_erlang) current_method_params: Vec<String>,
    /// Declared types of the current method's parameters, keyed by
    /// **source** parameter name → simple type name (e.g. `"other" -> "Number"`).
    /// Used by the arithmetic fast-path classifier
    /// (`receiver_is_statically_numeric`) to drop the runtime `is_number` guard
    /// when a receiver is a `:: Integer/Float/Number`-annotated parameter. Only
    /// `Simple` annotations are recorded; absence falls back to the guard, which
    /// is always correct. Cleared at every method-body entry so a prior method's
    /// annotations never leak into the next.
    pub(in crate::core_erlang) current_method_param_types:
        std::collections::HashMap<String, String>,
    /// Maps an instance field's source name → what codegen knows about its
    /// runtime type ([`FieldTypeFact`](crate::core_erlang::field_types::FieldTypeFact)),
    /// for the operator fast-path classifiers. A `self.<field>` read stays on
    /// the bare BIF only when its fact says so: a declared primitive type (a
    /// union counts when every non-`Nil` member is primitive). Untyped
    /// fields, and any name absent from the map, route through the runtime
    /// guard so an object value dispatches (BT-3892, BT-3925). Populated at
    /// value-type / actor / supervisor class entry and for extension targets.
    pub(in crate::core_erlang) current_class_field_types:
        std::collections::HashMap<String, crate::core_erlang::field_types::FieldTypeFact>,
    /// The bindings of the large literals in the `when:` guards of the `match:`
    /// being lowered ([`Self::with_hoisted_guard_literals`]); `None` outside one.
    pub(in crate::core_erlang) hoisted_guard_literals: Option<Vec<Document<'static>>>,
    /// The Core variables holding the session variables that the `when:` guards
    /// of the `match:` being lowered read (`hoist_guard_session_reads`).
    /// Empty outside the REPL.
    pub(in crate::core_erlang) guard_session_reads: std::collections::HashMap<String, String>,
    /// Whether the module being generated has a cell-mode self-send, so needs the
    /// function its error path calls ([`Self::take_self_send_failed_function`]).
    pub(in crate::core_erlang) uses_self_send_failed: bool,
    /// ADR 0118 phase 1a: sub-expressions `threaded_expression`'s
    /// sequencing rule (`threaded_prelude.rs`) has already compiled — each one's value
    /// (a sequencing temp, or a state-effecting producer's pure result
    /// reference) keyed by the sub-expression's paren-unwrapped `Span`.
    /// `generate_expression` consults this FIRST, for every node, so when
    /// the enclosing parent is compiled through its ordinary AST-directed
    /// path it substitutes the already-sequenced value instead of
    /// compiling (and, for a self-send, dispatching) the child a second
    /// time. Entries are scoped by [`PrecompiledScope`]: registered by the
    /// sequencing helper, removed by `finish_precompiled_scope` right after
    /// the parent's compile, which also fails loudly if any entry was never
    /// consulted — the parent's compile path bypassed `generate_expression`
    /// for that child, so its prelude ran without its value being used
    /// (a double dispatch or a dropped operand, never silently).
    ///
    /// This started as the phase-1a substitution mechanism for the one
    /// parent kind the sequencing rule covered (message sends, incl. binary
    /// operators); ADR 0118 phase 2b deleted the planner-driven
    /// consumers this used to run alongside (`hoisted_self_send_results`/
    /// `hoisted_field_reads`), so this is now the ONLY substitution
    /// mechanism a `threaded_expression`/`thread_ahead` caller relies on.
    pub(in crate::core_erlang) precompiled_subexprs: std::collections::HashMap<
        beamtalk_core::source_analysis::Span,
        sequencing::PrecompiledSubexpr,
    >,
    /// BT-4366: the span of the innermost expression being lowered, set by
    /// `generate_expression` (and by `threaded_expression` for a send lowered
    /// as a producer), saved and restored around each, so a nested argument
    /// never leaks its span outward. Lowerings that nest their
    /// control-transferring `call`/`apply` inside a `let`/`case` annotate that
    /// node with this line through `annotate_current_send_call`.
    pub(in crate::core_erlang) current_send_span: Option<beamtalk_core::source_analysis::Span>,
    /// ADR 0131 Phase 2 (BT-3749): the paren-unwrapped spans of the
    /// current method body's sequenced operand sites
    /// (`beamtalk_core`'s `sequenced_operand_sites` over each statement) —
    /// where a loop or fold is a local-threading producer whose prelude
    /// the method body splices. Set by the method-body lowerings
    /// (`with_local_producer_sites`) and empty everywhere else.
    pub(in crate::core_erlang) local_producer_sites:
        std::collections::HashSet<beamtalk_core::source_analysis::Span>,
    /// BT-4461: the Core variables that hold a REPL binding as written into
    /// its frame's bindings map (a slot `Put`, or a `LocalRebind` stepping or
    /// held in the map). A REPL frame's variable that is not one (a block
    /// parameter, a handler's `:e`, a `match:` pattern variable) has no key in
    /// the map, so a producer never re-reads it from there
    /// (`repl_cached_bindings_written_by`). Variable names are fresh, so the
    /// set needs no scoping.
    pub(in crate::core_erlang) repl_map_vars: std::collections::HashSet<String>,
    /// BT-4499: the block-parameter seeds live at this point of the REPL
    /// lowering (`seed_repl_params`), undone in a `^` throw's state.
    pub(in crate::core_erlang) repl_active_seeds:
        Vec<crate::core_erlang::threaded_expr::ReplParamSeed>,
    /// BT-3910 (ADR 0131 §1): the spans of the value-position local
    /// assignments of the body being lowered (`beamtalk_core`'s
    /// `value_position_assignment_spans`), the producers `threaded_expression`
    /// lowers as a `LocalRebind` of the enclosing frame. Per body, not per
    /// module: a `Span` has no file id, and a `uses:` provision keeps the spans
    /// of the protocol's file, so spans of two bodies may coincide. Installed by
    /// `with_local_producer_sites` at a method body (restored after), and set
    /// once for a REPL input; empty elsewhere.
    pub(in crate::core_erlang) value_assign_sites:
        std::collections::HashSet<beamtalk_core::source_analysis::Span>,
    /// BT-3982: the block-literal spans of the evaluated blocks a body
    /// sequencer is compiling right now as a Tier 2 statement
    /// (`generate_tier2_value_call_doc`), which unpacks the raw
    /// `{Value, State}` tuple of `generate_block_value_inline_with_mutations`.
    /// That lowering reached for any other site reports
    /// `VerifyError::UnthreadedEvaluatedBlock`.
    pub(in crate::core_erlang) tier2_evaluated_block_sites:
        std::collections::HashSet<beamtalk_core::source_analysis::Span>,
    /// BT-3827: the body-block span of the one fold a value-type consumer is
    /// compiling right now AND will unpack the `Self` slot of
    /// (`with_fold_self_slot_consumer`); `None` everywhere else. A fold that
    /// writes a field ([`CoreErlangGenerator::fold_threads_value_self`]) hands
    /// its `Self` back as a trailing result-tuple slot, so lowering it where
    /// nothing reads that slot (a stored block, an evaluated block's body, a
    /// receiver) would drop the write: the fold emitters refuse it instead
    /// (`CoreErlangGenerator::value_self_fold_slot`).
    pub(in crate::core_erlang) fold_self_slot_consumer:
        Option<beamtalk_core::source_analysis::Span>,
    /// ADR 0131 Phase 2c (BT-3796): whether any loop or fold frame whose body
    /// is being lowered (`with_body_producer_sites`) is a fold's — the
    /// `outer_fold` input of `beamtalk_core`'s `LoopBodyContext` for the body
    /// of the frame nested in them. Deliberately crosses arm and closure
    /// boundaries between frames, the same way `local_producer_sites` is
    /// inherited by a nested body; the validator's `frame_sites` skip those
    /// boundaries when counting outer folds too, and a nested loop behind an
    /// arm or closure is judged by the rows there, not as a frame site. The
    /// agreement test's arm, closure and protected-body (`ensure:`, `on:do:`
    /// body and handler) two-level FRAMES pin that the two sides agree.
    pub(in crate::core_erlang) in_fold_frame: bool,
    /// ADR 0131 Phase 2b (BT-3793): the frame a local-threading producer's
    /// `LocalRebind`s are lowered by (§2's table), for every loop or fold
    /// body frame currently being lowered, keyed by that body's
    /// [`FrameId`](super::threaded_ir::FrameId). A body's statements are
    /// lowered before the loop node that encloses them exists, so the frame
    /// is registered here from the same `ThreadingPlan` the node is built
    /// from (`with_rebind_frame`) and the verifier's
    /// `LocalRebindModeMismatch` re-derives it from the finished node. The
    /// method root ([`FrameId::ROOT`](super::threaded_ir::FrameId::ROOT))
    /// is never registered: it is `RebindFrame::implicit_root`.
    pub(in crate::core_erlang) rebind_frames:
        std::collections::HashMap<super::threaded_ir::FrameId, super::threaded_ir::RebindFrame>,
    /// Whether the body being lowered runs inside a frame whose `StateAcc`
    /// scratch map is not the actor's whole `State`: a direct-params or
    /// tuple-acc loop frame, or an arm frame nested in one (its scratch map
    /// is seeded fresh from the loop's locals, BT-4194). Maintained by
    /// `with_rebind_frame`, the one place frames are entered; read by
    /// `loop_holds_no_whole_state`.
    pub(in crate::core_erlang) in_private_scratch: bool,
    /// BT-4318: set by `super_send_producer` for the one `generate_super_send`
    /// call it makes. A `State`-threading `super` send compiled without it
    /// would leak its `{reply, Result, NewState}` tuple and drop the state
    /// change, so `generate_super_send` reports it
    /// (`VerifyError::StateEffectEscapesExpression`).
    pub(in crate::core_erlang) in_super_send_producer: bool,
    /// BT-6689: set while the listed loop of an `(a to: b) do:` lowers its
    /// body, so an interval `do:` nested in it is a listed loop too
    /// (`with_listed_intervals`).
    pub(in crate::core_erlang) listed_intervals: bool,
    /// The literal instance-method blocks of the `ClassBuilder` cascade being
    /// lowered, by block span, with the built class's name (ADR 0084).
    pub(in crate::core_erlang) builder_instance_blocks:
        std::collections::HashMap<beamtalk_core::source_analysis::Span, String>,
    /// Set while lowering the body of one of `builder_instance_blocks`: where a
    /// `super` send in it starts, and on whom.
    pub(in crate::core_erlang) builder_instance_super: Option<BuilderInstanceSuper>,
    /// Source file path to embed as `beamtalk_source` module attribute.
    /// Set from `CodegenOptions::source_path` before generation begins.
    pub(in crate::core_erlang) source_path: Option<String>,
    /// `CodegenOptions::with_package_root`.
    pub(in crate::core_erlang) package_root: Option<std::path::PathBuf>,
    /// Diagnostic warnings emitted during code generation.
    ///
    /// Collected during generation and returned to callers via
    /// [`generate_module_with_warnings`]. Examples include stateful blocks
    /// passed to Erlang call sites where mutations will be silently dropped.
    pub(crate) codegen_warnings: Vec<Diagnostic>,
    /// Pre-computed semantic facts from the pre-codegen analysis pass.
    /// Used for block profile lookups and dispatch classification.
    pub(in crate::core_erlang) semantic_facts: beamtalk_core::semantic_analysis::SemanticFacts,
    /// Whether codegen diagnostics are enabled (`BEAMTALK_CODEGEN_DIAGNOSTICS=1`).
    /// When true, emits `Diagnostic::hint` for calling convention choices, dynamic dispatch
    /// fallbacks, non-local returns, and other codegen decisions.
    pub(in crate::core_erlang) codegen_diagnostics_enabled: bool,
    /// Whether `StateAcc` fallback should be promoted to warning (`BEAMTALK_WARN_STATEACC=1`).
    pub(in crate::core_erlang) warn_stateacc: bool,
    /// Selector name of the method currently being compiled.
    /// Used by Logger intrinsics to inject `beamtalk_selector` metadata.
    pub(in crate::core_erlang) current_method_selector: Option<String>,
    /// Whether the method currently being compiled is abstract: its body is
    /// exactly `self subclassResponsibility`
    /// ([`MethodDefinition::is_abstract_body`](beamtalk_core::ast::MethodDefinition::is_abstract_body),
    /// BT-6635). That send then raises naming the method
    /// (`beamtalk_error:raise_subclass_responsibility/4`). Set by
    /// `MethodFrame::enter`, restored on drop.
    pub(in crate::core_erlang) current_method_is_abstract: bool,
    /// BT-5352: `field` spans of the `self.f` reads in the current method
    /// body that an earlier top-level `self.f := …` definitely assigned
    /// (`late_assigned`). Set by `MethodFrame::enter`; empty outside a method.
    pub(in crate::core_erlang) definitely_assigned_reads:
        std::collections::HashSet<beamtalk_core::source_analysis::Span>,
    /// BT-6773: the fields the current `Value` method's head matched, and the
    /// variables it bound them to; a `self.x` read is that variable. Empty
    /// outside a `Value` instance method.
    pub(in crate::core_erlang) method_slots: Vec<super::value_type_codegen::slot_reads::SlotVar>,
    /// BT-7110: the spans of the arms of the `match:` whose value is the method
    /// being generated's answer, with nothing left to do after it. Empty when the
    /// method does not end in one.
    pub(in crate::core_erlang) answer_match_arms: Vec<beamtalk_core::source_analysis::Span>,
    /// ADR 0065: Whether the current class is a Server subclass.
    /// When true, `generate_handle_info` dispatches to `handleInfo:` with
    /// crash-on-error semantics (ADR 0134) instead of the default ignore-all stub.
    pub(in crate::core_erlang) is_server_subclass: bool,
    /// Pre-computed direct-call eligible class methods.
    ///
    /// Maps class name → `DirectCallClassInfo` for sealed classes whose class methods
    /// can be called directly (without `gen_server` dispatch). Computed from the class
    /// hierarchy in `generate_module_with_warnings`.
    pub(in crate::core_erlang) direct_call_eligible: DirectCallTable,
    /// ADR 0135 §1: names of `Supervisor` / `DynamicSupervisor` subclasses, for
    /// REPL expression codegen, which has no `class_hierarchy`. Set by
    /// `set_supervisor_classes_from_hierarchy`; module codegen asks
    /// `class_hierarchy` instead.
    pub(in crate::core_erlang) supervisor_classes: std::collections::HashSet<String>,
    /// the class being compiled's own directly-callable
    /// constructors (`new` and/or `new:`, in that order) — a view of
    /// `direct_call_eligible`, baked into `__beamtalk_meta/0` as
    /// `direct_constructors` for dynamic sends. Keyword constructors are
    /// ordinary class methods there (the in-caller path of ADR 0142 runs
    /// them); `new`/`new:` need arity-specific handling, hence the key.
    pub(in crate::core_erlang) own_direct_constructors: Vec<String>,
    /// BT-3916: the class being compiled's instance-side methods that are
    /// provisions of a *stdlib* protocol (`uses: Enumerable`), sorted, baked
    /// into `__beamtalk_meta/0` as `stdlib_trait_methods`. `uses:` flattens a
    /// provision into the using class's own module, so the module alone cannot
    /// tell the runtime "the stdlib's method" from "this class's own".
    pub(in crate::core_erlang) own_stdlib_trait_methods: Vec<String>,
    /// BT-3916: whether the class being compiled defines, outside the stdlib, a
    /// collection message the stdlib's own collection methods run through
    /// (`state_threading_selectors::overridable_collection_selectors`). Baked
    /// into `__beamtalk_meta/0` as `overrides_collection_selector`.
    pub(in crate::core_erlang) own_overrides_collection_selector: bool,
    /// Whether the class defines `species` or a class-side `withAll:` outside
    /// the stdlib (BT-3951). Baked into `__beamtalk_meta/0` as
    /// `overrides_species_construction`.
    pub(in crate::core_erlang) own_overrides_species_construction: bool,
    /// The constructors of the class being compiled that run in the caller
    /// (`ClassHierarchy::in_caller_constructors_of`; BT-4475, ADR 0167 §4),
    /// baked into `__beamtalk_meta/0` by leaving them out of
    /// `process_bound_class_selectors`.
    pub(in crate::core_erlang) own_in_caller_constructors: Vec<ecow::EcoString>,
    /// Whether to emit the check of `constructor_check.rs` (ADR 0167 §4).
    pub(in crate::core_erlang) constructor_check: bool,
    /// REPL-specific codegen state. `Some` when in REPL mode.
    pub(in crate::core_erlang) repl_context: Option<ReplContext>,
    /// Class/actor-specific codegen state. `Some` when compiling a class.
    pub(in crate::core_erlang) class_context: Option<ClassContext>,
    /// BT-6037: `true` while a legacy top-level `name := [block]` clause body
    /// lowers (`generate_block_method`). Such a clause lowers in cell
    /// mode like an actor instance method (BT-6023), so it is in
    /// `synced_calls_scope` whether or not a `class_context` exists.
    pub(in crate::core_erlang) in_legacy_clause: bool,
    /// BT-6639: spans whose value a discarded statement never reads
    /// (`generate_block_expr`'s `SideEffect`): the literal blocks of a boolean
    /// conditional, lowered by `generate_block_body_discarded`, and the value
    /// of a field write, whose cell write then answers its `put` result. So
    /// no arm or write yields a literal that erlc reports as "a term is
    /// constructed, but never used".
    pub(in crate::core_erlang) discarded_spans: Vec<beamtalk_core::source_analysis::Span>,
    /// Value-type-specific codegen state. `Some` when compiling value types.
    pub(in crate::core_erlang) value_type_context: Option<ValueTypeContext>,
    /// Snapshot of the class hierarchy for this generation (ADR 0078).
    ///
    /// Populated by `generate_module_with_warnings` before codegen begins. Used by
    /// actor `handle_continue` generation to walk the superclass chain and emit
    /// parent-first `initialize` dispatches, and by the post-initialize validation
    /// check to collect inherited typed-no-default fields.
    pub(in crate::core_erlang) class_hierarchy:
        Option<beamtalk_core::semantic_analysis::class_hierarchy::ClassHierarchy>,
    /// The hierarchy REPL expression codegen answers `Pattern::Type` class
    /// queries from (BT-6213). Kept apart from `class_hierarchy` because that
    /// field also switches class-method sends and other lowering that the REPL
    /// deliberately lowers differently. Read through
    /// [`Self::pattern_class_hierarchy`].
    pub(in crate::core_erlang) repl_pattern_hierarchy:
        Option<beamtalk_core::semantic_analysis::class_hierarchy::ClassHierarchy>,
    /// BT-7097: the `match:` scrutinees whose class is decided once for all their
    /// class arms, by the variable that holds the scrutinee.
    pub(in crate::core_erlang) known_classes:
        std::collections::HashMap<String, super::patterns::known_class::KnownClass>,
    /// BT-7120: the facts about other classes that the module gives to the runtime when it loads.
    /// `None` when it gives none, and so may rely on none (`class_assumptions`).
    pub(in crate::core_erlang) class_assumptions: Option<
        std::cell::RefCell<std::collections::BTreeSet<super::class_assumptions::ClassAssumption>>,
    >,
    /// `CodegenOptions::with_unsettled_classes`.
    pub(in crate::core_erlang) unsettled_classes: std::collections::HashSet<String>,
    /// BT-4486: the protocols in scope. Filled only on the pre-analysed path;
    /// `None` otherwise, so protocol-typed sends stay dynamic. Conformers are
    /// derived per protocol on demand ([`Self::protocol_conformers_of`]).
    pub(in crate::core_erlang) protocol_registry: Option<
        std::sync::Arc<beamtalk_core::semantic_analysis::protocol_registry::ProtocolRegistry>,
    >,
    /// BT-4630: memo for [`Self::protocol_conformers_of`], keyed by protocol
    /// name, so a module without a protocol-typed send never pays the
    /// protocol × class conformance scan.
    pub(in crate::core_erlang) protocol_conformers_memo:
        std::cell::RefCell<std::collections::HashMap<EcoString, std::rc::Rc<Vec<EcoString>>>>,
    /// ADR 0098 Phase 3: producing `BEAMTALK_VERSION`, baked into `__beamtalk_meta`.
    /// Supplied by the CLI; `None` for REPL/test codegen (key omitted).
    pub(in crate::core_erlang) beamtalk_version: Option<EcoString>,
    /// ADR 0098 Phase 3: producing compound OTP version (`<release>-<erts>`),
    /// baked into `__beamtalk_meta`. Supplied by the CLI; `None` omits the key.
    pub(in crate::core_erlang) otp_release: Option<EcoString>,
    /// cross-module-aware alias registry for this generation —
    /// this module's own `type_aliases` merged with any pre-loaded aliases
    /// from other modules in the same compilation unit
    /// (`CodegenOptions::pre_loaded_aliases`). Populated by
    /// `generate_module_with_warnings` before codegen begins; consumed by
    /// the `generate_class_specs`/`generate_method_spec`/
    /// `generate_type_alias`/`generate_alias_type_attrs` call sites in
    /// `actor_codegen.rs`, `value_type_codegen.rs`, `supervisor_codegen.rs`,
    /// and `gen_server/native_facade.rs` so an alias-typed annotation
    /// resolves to a `user_type` reference regardless of which module
    /// declared the alias. Empty (not `None`) when the module has no
    /// `type_aliases` and no pre-loaded aliases were supplied — mirrors
    /// `AliasRegistry::from_module_declarations`'s empty-registry default,
    /// so every downstream `Some(&self.alias_registry)` call site is a
    /// no-op for the common case.
    pub(in crate::core_erlang) alias_registry:
        beamtalk_core::semantic_analysis::alias_registry::AliasRegistry,
    /// ADR 0115 Phase 2: per-expression inferred types (keyed by
    /// file-absolute `Span`), sourced from the driver's handed-off
    /// `AnalysisResult::type_map` when `CodegenOptions::with_analysis` was
    /// used, or from `infer_types_and_returns` in the self-sufficient path
    /// (`generate_module_with_warnings`, `mod.rs:944`). Consumed by
    /// `gen_server/methods.rs::build_method_xref_entry` to project each
    /// send's receiver type onto the xref `recv_type` field — see
    /// `docs/internal/adr-0115-phase1-spike-findings.md` §1 for why this
    /// field previously had no plumbing path into codegen. Empty (not
    /// populated) for codegen contexts that never ran type inference (rare
    /// unit-test-only paths); `recv_type` degrades safely to `dynamic` in
    /// that case, matching the runtime live-patch path's precedent.
    pub(in crate::core_erlang) type_map: beamtalk_core::semantic_analysis::TypeMap,
    /// The FFI type registry (ADR 0075) the checker used, when the driver had
    /// one. Inline FFI lowering asks it whether a call needs the proxy's
    /// coercion (BT-4485); `None` keeps every call on the proxy.
    pub(in crate::core_erlang) native_type_registry:
        Option<std::sync::Arc<beamtalk_core::semantic_analysis::type_checker::NativeTypeRegistry>>,
    /// keys of methods whose `return_type` was set by the return-type
    /// writeback pass (`apply_return_type_writeback_from_map`) rather than
    /// typed by the user — the same map used to build `module`/`module_owned`
    /// (whichever this generation's `generate_module_with_warnings` ended up
    /// using), populated once before codegen begins. Consulted by
    /// `gen_server/methods.rs::extract_method_source` so the image-resident
    /// `__source__` text it bakes never carries an inferred `-> Type`
    /// annotation the user never wrote, while the method's real
    /// `return_type` (used for `method_return_types` metadata, specs, etc.)
    /// stays untouched. Empty for codegen contexts that never ran writeback.
    pub(in crate::core_erlang) method_return_types_written_back: std::collections::HashMap<
        beamtalk_core::semantic_analysis::MethodReturnKey,
        beamtalk_core::semantic_analysis::InferredType,
    >,
    /// The redundant send-operand parentheses removed from the tree this
    /// generator compiles (BT-4059): codegen compiles the peeled tree, but a
    /// method's reflected source is its text as written, so
    /// [`Self::as_written_method_source`] puts these back on a clone before
    /// unparsing. Recorded by `generate_module_with_warnings` (and the REPL
    /// entries via [`Self::set_peeled_parens`]); empty when nothing was
    /// peeled.
    pub(in crate::core_erlang) peeled_parens: beamtalk_core::ast::normalize::PeeledParens,
    /// The span of the method whose body is being generated (set by
    /// `MethodFrame::enter`, restored on drop); `None` outside any method.
    /// The [`PeelScope`](beamtalk_core::ast::normalize::PeelScope) a
    /// `ClassBuilder` block method's operands were recorded under (BT-4059).
    pub(in crate::core_erlang) current_method_span: Option<beamtalk_core::source_analysis::Span>,
    /// The `|>` record (ADR 0145) of the code being generated: the current
    /// method's (swapped in by `MethodFrame::enter`, restored on drop), or
    /// the module's outside any method (set by `generate_module_with_warnings`
    /// and the REPL entries via [`Self::set_pipeline_sends`]). A
    /// `ClassBuilder` block method's reflected source takes the entries that
    /// fall inside its block, so it keeps `|>` as written.
    pub(in crate::core_erlang) current_pipeline_sends: beamtalk_core::ast::PipelineSends,
    /// The comments inside collection literals (BT-3983) of the code being
    /// generated, scoped like [`Self::current_pipeline_sends`] (swapped in by
    /// `MethodFrame::enter`; set per module by the driver and per expression
    /// batch by the REPL entries via [`Self::set_literal_comments`]). A
    /// `ClassBuilder` block method's reflected source takes the entries inside
    /// its block (BT-4708).
    pub(in crate::core_erlang) current_literal_comments: beamtalk_core::ast::LiteralComments,
    /// What codegen's guard-return rewrite changed (BT-4415,
    /// `guard_returns`): the bodies as written, which
    /// [`Self::as_written_method_source`] reflects in place of the rewritten
    /// ones, and the guard receivers [`Self::guard_condition_doc`] decides.
    /// Empty when nothing was rewritten.
    pub(in crate::core_erlang) guard_rewrite: super::guard_returns::GuardRewrite,
    /// The recorded guard conditions a conditional has consumed (see
    /// [`Self::unconsumed_guard_conditions`]).
    pub(in crate::core_erlang) guard_conditions_used:
        std::collections::HashSet<super::guard_returns::GuardConditionKey>,
    /// How codegen lowered each recorded typed comparison (BT-4452): `true`
    /// while every lowering was a bare comparison BIF, `false` once any
    /// dispatched (see [`Self::unconfirmed_boolean_comparisons`]).
    pub(in crate::core_erlang) boolean_comparison_lowerings:
        std::collections::HashMap<super::guard_returns::GuardConditionKey, bool>,
    /// The identity of the method whose body is being generated (set by
    /// `MethodFrame::enter` with [`Self::current_method_span`]): the method
    /// half of a [`super::guard_returns::GuardConditionKey`].
    pub(in crate::core_erlang) current_guard_method: Option<super::guard_returns::MethodKey>,
}

/// `method`'s reflected source: its text as written, with the operand
/// parentheses `peeled` recorded removing in `scope` (BT-4059) and the
/// canonicalised unary loops (BT-4313) put back.
///
/// The one place reflected method source is produced from codegen's
/// (peeled) tree; [`CoreErlangGenerator::as_written_method_source`] is this
/// with the generator's own record and the method's own scope.
pub(in crate::core_erlang) fn as_written_method_source(
    method: &beamtalk_core::ast::MethodDefinition,
    peeled: &beamtalk_core::ast::normalize::PeeledParens,
    scope: beamtalk_core::ast::normalize::PeelScope,
) -> String {
    if peeled.is_empty() && !beamtalk_core::ast::normalize::method_has_desugared_send(method) {
        return beamtalk_core::unparse::unparse_method(method);
    }
    let mut written = method.clone();
    beamtalk_core::ast::normalize::restore_operand_parens_in_scope(&mut written, peeled, scope);
    beamtalk_core::unparse::unparse_method(&written)
}

impl CoreErlangGenerator {
    /// `method`'s reflected source, as written: see the free
    /// [`as_written_method_source`].
    pub(in crate::core_erlang) fn as_written_method_source(
        &self,
        method: &beamtalk_core::ast::MethodDefinition,
    ) -> String {
        let written = self.as_written_method(method);
        as_written_method_source(
            &written,
            &self.peeled_parens,
            beamtalk_core::ast::normalize::PeelScope::of_method(method),
        )
    }

    /// `method` with its body as written: the body codegen's guard-return
    /// rewrite (BT-4415) replaced, else `method` itself. Its operands are
    /// still peeled (BT-4059), like every other method codegen reads.
    pub(in crate::core_erlang) fn as_written_method<'m>(
        &self,
        method: &'m beamtalk_core::ast::MethodDefinition,
    ) -> std::borrow::Cow<'m, beamtalk_core::ast::MethodDefinition> {
        match self
            .guard_rewrite
            .bodies
            .get(&super::guard_returns::MethodKey::of(method))
        {
            Some(body) => {
                let mut written = method.clone();
                written.body.clone_from(body);
                std::borrow::Cow::Owned(written)
            }
            None => std::borrow::Cow::Borrowed(method),
        }
    }

    /// The [`PeelScope`](beamtalk_core::ast::normalize::PeelScope) of the
    /// code being generated: the current method's, or the module level.
    pub(in crate::core_erlang) fn current_peel_scope(
        &self,
    ) -> beamtalk_core::ast::normalize::PeelScope {
        self.current_method_span
            .map_or(beamtalk_core::ast::normalize::PeelScope::Module, |span| {
                beamtalk_core::ast::normalize::PeelScope::Method(span)
            })
    }

    /// Records the operand parentheses peeled from the tree this generator
    /// compiles, so reflected method source keeps them as written (BT-4059).
    // `pub` — `beamtalk-repl` peels its expressions before building a generator.
    pub fn set_peeled_parens(&mut self, peeled: beamtalk_core::ast::normalize::PeeledParens) {
        self.peeled_parens = peeled;
    }

    /// Records the `|>` record (ADR 0145) of the code outside any method this
    /// generator compiles, so a `ClassBuilder` block method's reflected
    /// source keeps `|>` as written.
    // `pub` — `beamtalk-repl` compiles a module's expressions without the
    // module, so it passes the module's record here.
    pub fn set_pipeline_sends(&mut self, pipeline_sends: beamtalk_core::ast::PipelineSends) {
        self.current_pipeline_sends = pipeline_sends;
    }

    /// Records the collection-literal comments (BT-3983) of the code outside
    /// any method this generator compiles, so a `ClassBuilder` block method's
    /// reflected source keeps them (BT-4708).
    // `pub` — `beamtalk-repl` compiles a module's expressions without the
    // module, so it passes the module's record here.
    pub fn set_literal_comments(&mut self, literal_comments: beamtalk_core::ast::LiteralComments) {
        self.current_literal_comments = literal_comments;
    }

    /// Creates a new code generator for the given module name.
    // widened from `pub(crate)` — `beamtalk-repl` constructs its
    // own generator.
    pub fn new(module_name: &str) -> Self {
        Self {
            module_name: EcoString::from(module_name),
            var_context: VariableContext::new(),
            state_threading: VersionCounter::new(),
            in_loop_body: false,
            decline_pure_boolean_inline: false,
            branch_frame_counter: 0,
            active_branch_frame: 0,
            closure_frame: None,
            repl_closure_frame: None,
            repl_closure_sites: Vec::new(),
            loop_mode: LoopMode::new(),
            context: CodeGenContext::Actor, // Default to Actor for backward compatibility
            block_depth: 0,
            actor_closure: None,
            source_text: None,
            protocol_sources: std::collections::HashMap::new(),
            local_protocol_names: std::collections::HashSet::new(),
            stdlib_protocol_uses: std::collections::HashSet::new(),
            primitive_bindings: PrimitiveBindingTable::new(),
            current_method_params: Vec::new(),
            current_method_param_types: std::collections::HashMap::new(),
            current_class_field_types: std::collections::HashMap::new(),
            precompiled_subexprs: std::collections::HashMap::new(),
            hoisted_guard_literals: None,
            guard_session_reads: std::collections::HashMap::new(),
            uses_self_send_failed: false,
            current_send_span: None,
            local_producer_sites: std::collections::HashSet::new(),
            repl_map_vars: std::collections::HashSet::new(),
            repl_active_seeds: Vec::new(),
            value_assign_sites: std::collections::HashSet::new(),
            tier2_evaluated_block_sites: std::collections::HashSet::new(),
            fold_self_slot_consumer: None,
            in_fold_frame: false,
            rebind_frames: std::collections::HashMap::new(),
            in_private_scratch: false,
            in_super_send_producer: false,
            listed_intervals: false,
            builder_instance_blocks: std::collections::HashMap::new(),
            builder_instance_super: None,
            source_path: None,
            package_root: None,
            codegen_warnings: Vec::new(),
            semantic_facts: beamtalk_core::semantic_analysis::SemanticFacts::default(),
            codegen_diagnostics_enabled: std::env::var("BEAMTALK_CODEGEN_DIAGNOSTICS")
                .is_ok_and(|v| v == "1"),
            warn_stateacc: std::env::var("BEAMTALK_WARN_STATEACC").is_ok_and(|v| v == "1"),
            current_method_selector: None,
            current_method_is_abstract: false,
            definitely_assigned_reads: std::collections::HashSet::new(),
            method_slots: Vec::new(),
            answer_match_arms: Vec::new(),
            is_server_subclass: false,
            direct_call_eligible: DirectCallTable::default(),
            supervisor_classes: std::collections::HashSet::new(),
            own_direct_constructors: Vec::new(),
            own_stdlib_trait_methods: Vec::new(),
            own_overrides_collection_selector: false,
            own_overrides_species_construction: false,
            own_in_caller_constructors: Vec::new(),
            constructor_check: false,
            repl_context: Some(ReplContext::new()),
            class_context: Some(ClassContext::new()),
            in_legacy_clause: false,
            discarded_spans: Vec::new(),
            value_type_context: Some(ValueTypeContext::new()),
            class_hierarchy: None,
            repl_pattern_hierarchy: None,
            known_classes: std::collections::HashMap::new(),
            class_assumptions: None,
            unsettled_classes: std::collections::HashSet::new(),
            protocol_registry: None,
            protocol_conformers_memo: std::cell::RefCell::default(),
            beamtalk_version: None,
            otp_release: None,
            alias_registry: beamtalk_core::semantic_analysis::alias_registry::AliasRegistry::new(),
            type_map: beamtalk_core::semantic_analysis::TypeMap::new(),
            native_type_registry: None,
            method_return_types_written_back: std::collections::HashMap::new(),
            peeled_parens: beamtalk_core::ast::normalize::PeeledParens::default(),
            current_method_span: None,
            current_pipeline_sends: beamtalk_core::ast::PipelineSends::default(),
            current_literal_comments: beamtalk_core::ast::LiteralComments::default(),
            guard_rewrite: super::guard_returns::GuardRewrite::default(),
            guard_conditions_used: std::collections::HashSet::new(),
            boolean_comparison_lowerings: std::collections::HashMap::new(),
            current_guard_method: None,
        }
    }

    /// Creates a new code generator with a primitive binding table.
    pub(in crate::core_erlang) fn with_bindings(
        module_name: &str,
        bindings: PrimitiveBindingTable,
    ) -> Self {
        let mut generator = Self::new(module_name);
        generator.primitive_bindings = bindings;
        generator
    }

    /// The `gen_server` start options this module's class asks for with
    /// `class hibernateAfter`, read by the runtime at each start (BT-6858).
    fn hibernate_options_doc(&self) -> Document<'static> {
        form::call(
            "beamtalk_actor",
            "hibernate_options",
            [leaf::atom(self.module_name.to_string())],
        )
    }

    /// Generates the `start_link/1` function for supervised `gen_server` startup.
    ///
    /// This is the standard OTP entry point for starting a supervised `gen_server`.
    /// It calls `gen_server:start_link/3` directly with the provided init args and the
    /// options the class asks for (`class hibernateAfter`, BT-6858).
    ///
    /// # Generated Code
    ///
    /// ```erlang
    /// 'start_link'/1 = fun (InitArgs) ->
    ///     call 'gen_server':'start_link'('module_name', InitArgs,
    ///         call 'beamtalk_actor':'hibernate_options'('module_name'))
    /// ```
    pub(in crate::core_erlang) fn generate_start_link_doc(&self) -> Document<'static> {
        docvec![
            "'start_link'/1 = fun (InitArgs) ->",
            nest(
                INDENT,
                docvec![
                    line(),
                    form::call(
                        "gen_server",
                        "start_link",
                        [
                            leaf::atom(self.module_name.to_string()),
                            leaf::var("InitArgs"),
                            self.hibernate_options_doc(),
                        ],
                    ),
                ]
            ),
            "\n\n",
        ]
    }

    /// Generates the `start_link/2` function for named `gen_server` startup.
    ///
    /// This is the OTP entry point for starting a supervised `gen_server` with
    /// a registered name (e.g. `{local, 'Transcript'}`). Used by workspace
    /// supervisors to start singleton actors under their binding name.
    ///
    /// # Generated Code
    ///
    /// ```erlang
    /// 'start_link'/2 = fun (ServerName, InitArgs) ->
    ///     call 'gen_server':'start_link'(ServerName, 'module_name', InitArgs,
    ///         call 'beamtalk_actor':'hibernate_options'('module_name'))
    /// ```
    pub(in crate::core_erlang) fn generate_start_link_named_doc(&self) -> Document<'static> {
        docvec![
            "'start_link'/2 = fun (ServerName, InitArgs) ->",
            nest(
                INDENT,
                docvec![
                    line(),
                    form::call(
                        "gen_server",
                        "start_link",
                        [
                            leaf::var("ServerName"),
                            leaf::atom(self.module_name.to_string()),
                            leaf::var("InitArgs"),
                            self.hibernate_options_doc(),
                        ],
                    ),
                ]
            ),
            "\n\n",
        ]
    }

    /// Generates the `dispatch/3` function that delegates to the actor's own Erlang module.
    ///
    /// For actor classes with `@primitive` methods, the compiled dispatch/4 calls
    /// `Module:dispatch(Selector, Args, Self)` (3-arity) for primitive method bodies.
    /// This function provides that 3-arity entry point, delegating to the actor's
    /// main Erlang module (e.g. `beamtalk_subprocess`) which exports `dispatch/3`.
    ///
    /// # Generated Code
    ///
    /// ```erlang
    /// 'dispatch'/3 = fun (Selector, Args, Self) ->
    ///     call 'beamtalk_subprocess':'dispatch'(Selector, Args, Self)
    /// ```
    pub(in crate::core_erlang) fn generate_primitive_dispatch_3_doc(&self) -> Document<'static> {
        // Call dispatch/3 on the actor's own Erlang module (same name as the backing
        // gen_server, e.g. `beamtalk_subprocess`). The actor module is responsible
        // for exporting `dispatch/3` to handle class-side @primitive methods.
        let actor_module = ModuleName::instance(&self.class_name());
        docvec![
            "'dispatch'/3 = fun (Selector, Args, Self) ->",
            nest(
                INDENT,
                docvec![
                    line(),
                    docvec![
                        "call ",
                        leaf::atom(actor_module.name()),
                        ":'dispatch'(Selector, Args, Self)",
                    ],
                ]
            ),
            "\n\n",
        ]
    }
}
