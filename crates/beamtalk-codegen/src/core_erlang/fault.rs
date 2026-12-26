// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Test-only fault injection for the code generator (BT-4688).
//!
//! A *fault* switches one lowering back to a shape it had before a fix (or to
//! a deliberately wrong one), so a verifier check or a corpus test can be
//! shown to fire on a real compile rather than only on hand-built IR. Every
//! fault is named by a [`Fault`] variant and consulted at its production call
//! site with one macro, `fault!(Variant)`.
//!
//! # Release vs test builds
//!
//! The registry exists only under `#[cfg(any(test, feature = "test"))]`:
//!
//! * this crate's own unit tests (`cfg(test)`);
//! * dependent crates' tests, which enable the `test` cargo feature in their
//!   `[dev-dependencies]` (`cfg(test)` does not cross crate boundaries), e.g.
//!   `beamtalk-repl`'s `repl_loop_body_return` test.
//!
//! In any other build `fault!(Variant)` expands to the constant `false` (`disabled()`), so
//! the call site is dead code the compiler removes and no registry, enum,
//! thread-local or setter is compiled at all.
//!
//! Test-only *observation* probes (producer recorders, the synced-call site
//! log, ...) are gated the same way, but are not faults and live beside the
//! code they observe.

/// `true` while `Fault::$variant` is switched on for the current thread;
/// the constant `false` in a build without the test configuration.
#[cfg(any(test, feature = "test"))]
macro_rules! fault {
    ($variant:ident) => {
        $crate::core_erlang::fault::is_active($crate::core_erlang::fault::Fault::$variant)
    };
}

/// `true` while `Fault::$variant` is switched on for the current thread;
/// the constant `false` in a build without the test configuration.
#[cfg(not(any(test, feature = "test")))]
macro_rules! fault {
    ($variant:ident) => {
        $crate::core_erlang::fault::disabled()
    };
}

/// What `fault!` answers without the test configuration: always `false`. A
/// function rather than the literal so call sites that combine several faults
/// (`a || b`, `if .. else if ..`) do not trip clippy's constant-expression
/// lints; it inlines to nothing.
#[cfg(not(any(test, feature = "test")))]
#[inline]
#[must_use]
pub const fn disabled() -> bool {
    false
}

#[cfg(any(test, feature = "test"))]
pub(super) use registry::argument_guard_classes_override;
#[cfg(any(test, feature = "test"))]
pub use registry::{Fault, is_active, set, with, with_argument_guard_classes};
#[cfg(any(test, feature = "test"))]
#[cfg_attr(not(test), allow(unused_imports))]
pub(super) use registry::{record_producer, recording_producers};

#[cfg(any(test, feature = "test"))]
mod registry {
    use beamtalk_core::source_analysis::Span;
    use std::cell::{Cell, RefCell};

    /// One producer lowering: the construct's span and its threaded locals.
    pub(in crate::core_erlang) type ProducerRecord = (Span, Vec<String>);

    /// A deliberately wrong (or pre-fix) lowering. Switch one on with
    /// [`with`] or [`set`]; production code reads it with `fault!(Variant)`.
    #[derive(Debug, Clone, Copy, PartialEq, Eq)]
    pub enum Fault {
        // ── Non-local return (`nlr.rs`) ─────────────────────────────────
        /// An actor `^` as it was before ADR 0146: the catch arm commits the
        /// state the throw carries, `{'reply', Value, State}`, instead of
        /// the actor's cell (`VerifyError::ActorNlrCommitBypassesCell`).
        NlrCommitCarried,

        // ── `ensure:` relay (`ensure_nlr_relay.rs`) ─────────────────────
        /// No relay: the catch re-raises the scope's own throw after the
        /// cleanup, as every `ensure:` did before BT-4312
        /// (`VerifyError::EnsureCleanupLostOnNlr`).
        RelayNoRelay,
        /// A cell-carried throw resumes with the state a `^` at the
        /// `ensure:` site would carry, rebuilt from the site's bindings, as
        /// the first BT-4312 relay did. Builds the test-only
        /// [`RethrowSlot::SiteState`](crate::core_erlang::threaded_ir::RethrowSlot::SiteState).
        RelayRebuildAtSite,

        // ── REPL eval boundary (`repl_nlr.rs`) ──────────────────────────
        /// REPL inputs compile without their eval boundary, as before
        /// BT-4288 (`VerifyError::ReplReturnWithoutBoundary`).
        ReplBoundaryOff,

        // ── Synced-call brackets and loop modes (`synced_call.rs`) ──────

        // ── Guard-return rewrite (`guard_returns.rs`) ───────────────────
        /// BT-5210: the rewrite takes a literal-receiver comparison for a
        /// Boolean by construction whatever its right operand, as before ADR
        /// 0116 § Addendum, so the BT-4452 backstop
        /// (`unconfirmed_boolean_comparisons`) can be shown to refuse it.
        LiteralComparisonTrustsRightOperand,

        // ── Local-rebind producers (ADR 0131; `threaded_expr.rs` & co) ──
        /// `sequence_children` reads a plain-variable sibling in place even
        /// though a later sibling rebinds it (`LocalReadAfterSiblingRebind`).
        SkipSiblingSnapshot,
        /// The producer omits its last `LocalRebind` (`ThreadedLocalDropped`).
        DropRebind,
        /// The producer lowers a `LocalRebind` as a map `Put` at the method
        /// root, which threads nothing (`LocalRebindModeMismatch`).
        WrongLowering,
        /// The producer records a frame other than the one enclosing it
        /// (`LocalRebindFrameMismatch`).
        WrongFrame,
        /// BT-3821: a value-type conditional producer omits the merge `Bind` of
        /// the `Self` family its arms advanced (`ConstructFamilyDropped`).
        DropFamilyBind,
        /// BT-3827: a value-type fold lambda omits the `Return` that carries the
        /// `Self` family its body advanced out through the accumulator
        /// (`FoldFamilyNotCarried`).
        DropFoldFamilySlot,
        /// BT-5097: a keyed fold call (`collect:` / `select:` / `reject:`
        /// over a non-list receiver) walks to the result list as if the fold
        /// had no `{Acc, Family..}` wrapper, though it has one
        /// (`KeyedFoldPathMismatch`).
        KeyedFoldPathIgnoresFamilies,
        /// BT-5097: a fold lambda's accumulator does not declare the result
        /// list its kind extends (`FoldResultListUndeclared`).
        FoldAccumulatorOmitsResultList,
        /// BT-5117: a `select:`/`reject:` accumulator conses the included item
        /// onto the result list twice (`FoldResultListConsMismatch`).
        FilterConsTwice,
        /// BT-5190: a `select:`/`reject:` accumulator conses in neither arm
        /// (`FoldResultListUndeclared`).
        FilterConsNothing,
        /// BT-5190: a `select:`/`reject:` accumulator conses in both arms
        /// (`FoldResultListUndeclared`).
        FilterConsBothArms,
        /// BT-5190: a `select:`/`reject:` accumulator conses on the arm taken
        /// when the block answers the other boolean
        /// (`FoldResultListUndeclared`).
        FilterArmsSwapped,
        /// BT-5190: a `select:`/`reject:` accumulator conses the predicate's
        /// answer instead of the lambda's element
        /// (`FoldResultListWrongItem`).
        FilterConsWrongItem,
        /// BT-3857: the producer's last `MapPut` rebind is rewritten into a
        /// `MapHeld` over the version that rebind would have produced, read
        /// through it. That version is never produced (a held rebind steps
        /// nothing), so the elided write is not an identity
        /// (`HeldRebindNotIdentity`).
        StaleHeld,
        /// BT-3863: a fold body's statement classifier recognises none of
        /// its statements as a local-threading producer or a construct with
        /// carried mutations, while the fold's own gate still threads the
        /// locals they write: the gate split BT-3839 removed. A fold whose
        /// last statement is such a construct then ends in its raw value
        /// instead of its accumulator (`FoldLocalsNotCarried`).
        SplitFoldStatementGate,
        /// BT-7181: a `do:` body on a map accumulator that advances nothing ends
        /// in its raw value instead of the map (`FoldLocalsNotCarried`).
        FoldValueAsStateMap,
        /// BT-3911: an assignment to a local its arm frame does not carry is
        /// lowered with the scratch-map `Put` every assignment used to get,
        /// whatever the frame carries (`ArmLocalPutNotCarried`).
        PutUncarriedLocal,
        /// BT-4499: a REPL producer does not seed a block parameter it writes
        /// into the bindings map, so the frame keeps reading the parameter's
        /// variable (`ReplCachedBindingStale`).
        ReplParamsNotSeeded,
        /// BT-3910: the producer gate for a value-position local assignment
        /// answers `false`, so the assignment reaches the value-only lowering
        /// (`UnthreadedLocalAssignment`).
        NotAProducer,
        /// BT-4002: a `Letrec` loop takes its families from its body only, as
        /// before BT-4002, so the `Self` a `whileTrue:`/`whileFalse:` condition
        /// writes is not carried (`ConditionFamilyNotCarried`).
        BodyOnlyLoopFamilies,
        /// BT-4015: a `whileTrue:`/`whileFalse:` condition's outer-local (in
        /// the REPL, binding) write is not a carried effect, as before BT-4015,
        /// so the condition closure answers only its boolean and the write
        /// dies with it (`ConditionFamilyNotCarried` over a `Local` family).
        ConditionWritesNotCarried,
        /// BT-4584: a destructuring statement of a carried
        /// `whileTrue:`/`whileFalse:` condition binds its names with plain
        /// `let`s, as before BT-4584, so the map the condition hands back
        /// lacks the write (`ConditionWriteNotInMap`).
        ConditionDestructurePlain,
        /// BT-4014: a class-side self-send's arguments are not sequenced, as
        /// before BT-4014, so a producer in one is compiled inside the send's
        /// closed argument list and its `LocalRebind`s are scoped there
        /// (`ProducerSiteNotThreaded` at the method root).
        ClassSendOperandsInPlace,
        /// BT-7135: a loop or fold that is a method-root statement itself is not
        /// a producer site when an assignment in one of its operands sends the
        /// statement through the producer path, as before BT-7135, so the
        /// locals its block writes are dropped (`ProducerSiteNotThreaded`).
        StatementConstructNotASite,
        /// BT-7135: at the prompt a construct that is the value of a
        /// value-position assignment is not a producer site, as before BT-7135,
        /// so the binding holds its tuple (`ConstructCarrierInPlace`).
        ReplAssignedConstructNotASite,
        /// BT-7162: a conditional, `on:do:` or `ensure:` with a block that is a
        /// variable counts as a construct that hands on state, and lowers to a
        /// plain value.
        ConstructOnBlockVariableThreads,
        /// BT-7162: a state version bound inside a closed document stays the
        /// current one after it, where it is not bound.
        ClosedDocumentKeepsVersion,
        /// BT-7162: a construct whose value alone is read, or nothing of it, may
        /// write a field of a value-type object: the write is dropped with the
        /// construct's state.
        FieldWriteDroppedWithState,
        /// BT-7135: at the prompt a construct read as a value answers its
        /// `{Value, Bindings}` tuple, as before BT-7135
        /// (`ConstructCarrierInPlace`).
        ReplValueKeepsTuple,
        /// BT-7135: the constructs of a block kept at the prompt are not producer
        /// sites, so they drop their writes to the block's locals.
        ReplClosureSitesNotRegistered,
        /// The value of an assignment that is a statement of a stored block, in
        /// a class method or an actor's method, as it was before BT-7135:
        /// compiled closed, so `m := n := 5` drops the write to `n`.
        KeptBlockAssignedValueClosed,
        /// The step that adopts a conditional's `State` starts from the version
        /// minted last, one its receiver's construct bound inside the
        /// conditional's own document, as before BT-7135: the frame's chain ends
        /// before it, so a loop hands on the state from before the conditional.
        ConstructStepFromLastVersion,
        /// BT-7152: a prompt statement that is no construct and whose operand
        /// needs a prelude outside the operand sites (a cascade's receiver) is
        /// compiled as one closed document.
        ReplCascadeClosed,
        /// BT-7152: the `^` of the prompt's last statement is compiled as a `^`
        /// and not as its value, so a construct under it loses its bindings map.
        ReplReturnKept,
        /// BT-7162: a lookup's receiver and key are rendered into its tuple's
        /// document, where the versions they mint end (`StateEffectEscapesExpression`).
        LookupOperandsInTuple,
        /// BT-7135, BT-7110: `match:` arms that match the same bytes share a
        /// `case`, where erlc may let the later arm win over an earlier one that
        /// always matches.
        TyingArmsShareCase,
        /// BT-7153: a block at the prompt closes over the whole bindings map, as
        /// before BT-7153, so each stored block keeps all the earlier ones.
        ReplBlockKeepsAllBindings,
        /// BT-4089: a tuple-acc fold's post-fold repack seeds from the
        /// ambient actor `State`, as before BT-4089, whatever the scope
        /// (`ActorStateInClassMethod` in a scope whose frame has none).
        TupleAccRepackFromAmbientState,
        /// BT-4116: no fold selects a tuple/bare accumulator — every fold
        /// threads its locals through the `StateAcc` map, as before BT-4116.
        /// The agreement corpus's oracle build (`fold_acc_shape_agreement`).
        ForceStateAccFold,
        /// BT-6096: a `DirectParams` letrec loop that advances the value-type
        /// `Self` drops the family's `produces` entry (its trailing fun
        /// parameter), the shape the planner guard used to hide
        /// (`DirectParamsFamilyNotCarried`).
        DropLetrecFamilyParam,
        /// BT-6094: the condition and body of a loop a cell-mode method runs in
        /// place lower as actor closures, as before BT-6094 (a `take()` capture
        /// and the runtime API path on every iteration;
        /// `InlinedLoopBlockOnApiPath`).
        InlinedLoopBlockAsClosure,
        /// BT-4116: a gate-slot-free single-local `do:` fold repacks its
        /// accumulator as a one-element tuple while its mode unpacks a bare
        /// value (`FoldAccShapeMismatch`).
        BareFoldTupleRepack,
        /// BT-4263: an evaluated block with arguments that is a
        /// local-threading producer leaves its `LocalRebind`s bound only in
        /// the parameter scope it pops (`generate_evaluated_block_producer`
        /// skips binding them again), so the frame reads the pre-construct
        /// local (`RebindNotVisible`).
        EvaluatedBlockRebindsScoped,
        /// BT-4461: a REPL producer adopts the bindings map whole and
        /// rethreads none of the bindings its frame holds in Core variables,
        /// as before BT-4461, so the frame reads the value from before the
        /// construct (`ReplCachedBindingStale`).
        ReplCachedBindingsNotRethreaded,
        /// BT-4591: `thread_subexprs` leaves operands in place even when two or
        /// more may run code — the in-place list builder BT-4296 removed — so a
        /// list cell or map literal evaluates its later operand first
        /// (`operand_order_check`'s `RacingOperands`).
        OperandsInPlace,
        // ── Facts about other classes (`class_assumptions.rs`) ──────────
        /// The module's `-on_load` doesn't record the facts that its code relies on (BT-7120).
        /// The check of the finished module must refuse it.
        DropRecordedAssumptions,
    }

    thread_local! {
        static ACTIVE: Cell<u64> = const { Cell::new(0) };
        static PRODUCERS: RefCell<Option<Vec<ProducerRecord>>> = const { RefCell::new(None) };
        static GUARD_CLASSES: RefCell<Option<Vec<String>>> = const { RefCell::new(None) };
    }

    /// The test allowlist of ADR 0160 decision 8, when one is installed on
    /// this thread by [`with_argument_guard_classes`]; `None` means the
    /// compiled-in `argument_guard_classes.txt` governs.
    pub(in crate::core_erlang) fn argument_guard_classes_override() -> Option<Vec<String>> {
        GUARD_CLASSES.with(|c| c.borrow().clone())
    }

    /// Runs `body` with `classes` standing in for the compiled-in
    /// `argument_guard_classes.txt`, restoring the previous list afterwards.
    ///
    /// No real class may be put on the shipped allowlist by
    /// a test, so the prologue's shape and behaviour are proved on a test
    /// class named here. Only this thread sees it.
    pub fn with_argument_guard_classes<T>(classes: &[&str], body: impl FnOnce() -> T) -> T {
        struct Restore(Option<Vec<String>>);
        impl Drop for Restore {
            fn drop(&mut self) {
                GUARD_CLASSES.with(|c| *c.borrow_mut() = self.0.take());
            }
        }
        let previous = GUARD_CLASSES.with(|c| {
            c.borrow_mut()
                .replace(classes.iter().map(|c| (*c).to_string()).collect())
        });
        let _restore = Restore(previous);
        body()
    }

    /// The `ACTIVE` bit of `fault`: one load per `fault!` on the hot lowering
    /// paths of test builds.
    /// `ACTIVE` is a `u64` mask: the shift overflows (and panics in debug,
    /// i.e. in every test) on a 65th variant, which then needs a wider mask.
    fn bit(fault: Fault) -> u64 {
        1u64 << (fault as u32)
    }

    // Compile-time guard for the `u64` mask. It is anchored on the last
    // variant, so a new fault must go before `OperandsInPlace` (or this
    // anchor must move to the new last variant); the assert cannot see a
    // variant added after it.
    const _: () = assert!(
        (Fault::OperandsInPlace as u32) < u64::BITS,
        "Fault has more than 64 variants; widen the ACTIVE mask"
    );

    /// Whether `fault` is switched on on this thread. Read through the
    /// `fault!` macro, not directly.
    pub fn is_active(fault: Fault) -> bool {
        ACTIVE.with(|active| active.get() & bit(fault) != 0)
    }

    /// Switches `fault` on or off on this thread. Prefer [`with`], which
    /// restores the fault even if the body panics; this exists for tests that
    /// hold a fault across several compiles.
    pub fn set(fault: Fault, on: bool) {
        ACTIVE.with(|active| {
            let bits = active.get();
            active.set(if on {
                bits | bit(fault)
            } else {
                bits & !bit(fault)
            });
        });
    }

    /// Runs `body` with `fault` switched on, restoring its previous state
    /// afterwards even if `body` panics.
    pub fn with<T>(fault: Fault, body: impl FnOnce() -> T) -> T {
        struct Restore(Fault, bool);
        impl Drop for Restore {
            fn drop(&mut self) {
                set(self.0, self.1);
            }
        }
        let _restore = Restore(fault, is_active(fault));
        set(fault, true);
        body()
    }

    /// Records a producer lowering of the construct at `span` threading
    /// `locals`, when [`recording_producers`] is collecting.
    pub(in crate::core_erlang) fn record_producer(span: Span, locals: &[String]) {
        PRODUCERS.with(|p| {
            if let Some(records) = p.borrow_mut().as_mut() {
                records.push((span, locals.to_vec()));
            }
        });
    }

    /// Runs `body`, returning its result and every local-threading producer
    /// lowering it performed (the construct's span and threaded locals).
    #[cfg_attr(not(test), allow(dead_code))]
    pub(in crate::core_erlang) fn recording_producers<T>(
        body: impl FnOnce() -> T,
    ) -> (T, Vec<ProducerRecord>) {
        PRODUCERS.with(|p| *p.borrow_mut() = Some(Vec::new()));
        let result = body();
        let records = PRODUCERS
            .with(|p| p.borrow_mut().take())
            .unwrap_or_default();
        (result, records)
    }
}
