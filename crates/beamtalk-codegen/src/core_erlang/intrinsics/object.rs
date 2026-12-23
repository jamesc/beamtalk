// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `ProtoObject`, `Object`, nil and reflection intrinsics.
//!
//! Lowers `class`, `isKindOf:`, the nil-testing protocol, `error:`
//! signalling, `yourself`/`hash` identity, and runtime reflection
//! (`respondsTo:`, `fieldNames`, `fieldAt:`, `fieldAt:put:`).
//!
//! **DDD Context:** Compilation — Code Generation

use super::{
    ClassHierarchy, CodeGenContext, CoreErlangGenerator, Document, ErrorSignalReceiver, Expression,
    MessageSelector, PERFORM_WITH_ARGS_TIMEOUT, Result, WellKnownSelector, docvec, leaf,
    nil_test_case, not_nil_apply, primitives, validate_if_not_nil_block,
};
use crate::core_erlang::carrier::{Lowered, ThreadedCarrier};
use crate::core_erlang::dispatch_codegen::{runtime_send_args, runtime_send_doc};
use crate::core_erlang::errors::{BeamtalkErrorChain, ErrorBinding};
use crate::core_erlang::sentinel_tags;
use beamtalk_cerl_doc::form::{self, Layout};

/// The `beamtalk_behaviour_intrinsics` functions the `isKindOf:` lowerings
/// call. A typed set, so the runtime export contract
/// (`runtime_export_contract_tests`) checks every name codegen can emit.
#[derive(Debug, Clone, Copy)]
pub(in crate::core_erlang) enum KindOfFn {
    /// `isKindOfBuiltin/3`: a sealed built-in literal and its type test.
    Builtin,
    /// `isKindOfNamed/3`: a user class literal, answered by name (BT-4757),
    /// given the liveness probe's pid so the class is looked up once (BT-4754);
    /// `undecided` means the caller takes the send (BT-4769).
    Named,
}

impl KindOfFn {
    pub(in crate::core_erlang) const fn name(self) -> &'static str {
        match self {
            Self::Builtin => "isKindOfBuiltin",
            Self::Named => "isKindOfNamed",
        }
    }

    /// The arity the lowering calls it with, for the export contract.
    #[cfg(test)]
    pub(in crate::core_erlang) const fn arity(self) -> usize {
        match self {
            Self::Builtin | Self::Named => 3,
        }
    }

    /// Every function above, for the export contract.
    #[cfg(test)]
    pub(in crate::core_erlang) const ALL: &[Self] = &[Self::Builtin, Self::Named];
}

/// Which call [`CoreErlangGenerator::class_side_error_guard`] sends `error:`
/// through: a class-method self-send stays in the method's own process, anything
/// else goes through the runtime `send`.
#[derive(Clone, Copy)]
enum ClassSideErrorSend {
    ClassSelfSend,
    RuntimeSend,
}

impl CoreErlangGenerator {
    /// Tries to generate code for `ProtoObject` methods.
    ///
    /// `ProtoObject` methods are fundamental operations available on all objects:
    ///
    /// - `class` - Returns the class name (atom) of the receiver
    /// - `perform:withArguments:` - Dynamic message dispatch
    ///
    /// This function:
    /// - Returns `Ok(Some(doc))` if the message was a `ProtoObject` method and code was generated
    /// - Returns `Ok(None)` if the message is NOT a `ProtoObject` method (caller should continue)
    /// - Returns `Err(...)` on error
    ///
    /// # `ProtoObject` Methods
    ///
    /// ## class
    ///
    /// Returns the class name of any object. For primitives (Integer, String, Boolean),
    /// uses pattern matching. For actors, extracts the class from the object record.
    ///
    /// ```core-erlang
    /// % For primitives (BT-4170: class is construction type — tagged
    /// % `String`s vs bare `Binary` binaries, no UTF-8 sniffing):
    /// case Receiver of
    ///   <I> when call 'erlang':'is_integer'(I) -> 'Integer'
    ///   <{'beamtalk_string', _}> when 'true' -> 'String'
    ///   <S> when call 'erlang':'is_binary'(S) -> 'Binary'
    ///   <'true'> when 'true' -> 'True'
    ///   <'false'> when 'true' -> 'False'
    ///   <'nil'> when 'true' -> 'Nil'
    ///   <Obj> when 'true' -> call 'erlang':'element'(2, Obj)  % Extract from record
    /// end
    /// ```
    ///
    /// ## perform:withArguments:
    ///
    /// Performs dynamic message dispatch - sends a message to an object at runtime.
    /// This is used by doesNotUnderstand handlers to forward messages.
    ///
    /// ```core-erlang
    /// % For actors (objects):
    /// let Pid = call 'erlang':'element'(4, Receiver) in
    /// call 'beamtalk_actor':'sync_send'(Pid, Selector, Arguments)
    /// ```
    #[allow(clippy::too_many_lines)] // one arm per ProtoObject intrinsic message
    pub(in crate::core_erlang) fn try_generate_protoobject_message(
        &mut self,
        receiver: &Expression,
        selector: &MessageSelector,
        arguments: &[Expression],
    ) -> Result<Option<Document<'static>>> {
        // `class` (unary, well-known) returns class as first-class object.
        if matches!(selector.well_known(), Some(WellKnownSelector::Class)) {
            // BT-4127: a receiver typed as a tagged-map class gets the class
            // object inline, behind the BT-4069 tag guard.
            if let Ok(super::super::dispatch_codegen::TypedSendTarget::Tagged(target)) =
                self.typed_send_target(receiver, selector)
            {
                return self.generate_typed_class_of(receiver, &target).map(Some);
            }
            // Hoist open-scope receiver (e.g. class method self-send).
            let mut seq = self.sequence_call(&[receiver], "Obj")?;
            let recv_doc = seq.next();
            let call_doc = Self::class_of_object_call_doc(recv_doc);
            return Ok(Some(seq.close(self, call_doc, "ClassRes")));
        }

        // BT-3968: `perform:withArguments:timeout:` lowers like
        // `perform:withArguments:` below, straight to the call-site entry
        // point `send/4` (which applies the timeout to an actor's
        // gen_server:call and ignores it for value types) — the same thing
        // `send/3` already does when it intercepts the selector at runtime.
        // Without this an actor's own `self perform:withArguments:timeout:`
        // self-dispatched into `ProtoObject`'s method body instead. Matched
        // by name, like `asType:`: it is not a `WellKnownSelector`.
        if selector.name() == PERFORM_WITH_ARGS_TIMEOUT && arguments.len() == 3 {
            return Ok(Some(self.sequenced_runtime_send(
                &[receiver, &arguments[0], &arguments[1], &arguments[2]],
                "PerfTo",
                |operands| operands,
            )?));
        }

        // `perform:` family routes through the `WellKnownSelector` enum;
        // the classifier guarantees arity, so explicit `arguments.len()` guards
        // become `debug_assert_eq!` for parser-shape invariants.
        match selector.well_known() {
            Some(WellKnownSelector::PerformWithArgs) => {
                debug_assert_eq!(arguments.len(), 2);
                // Hoist open-scope receiver + args (e.g. class method self-sends).
                // ADR 0160 §2a: the check is keyed on `Object`'s declaration of
                // `perform:withArguments:` for every receiver, including a
                // `ProtoObject`-only one such as `Erlang` (a sealed `Object`
                // method overrides `ProtoObject`'s, which that receiver would
                // otherwise reach). Both declare the same parameter names and
                // types, pinned by a test, so the error reads alike whichever
                // declaration a path reads. A symbol literal selector is
                // statically a `Symbol`.
                let checked: Vec<usize> = [0, 1]
                    .into_iter()
                    .filter(|&i| i != 0 || !is_symbol_literal(&arguments[0]))
                    .collect();
                self.sequenced_checked_runtime_send(
                    &[receiver, &arguments[0], &arguments[1]],
                    "Perf",
                    ("Object", "perform:withArguments:", &checked),
                    |operands| operands,
                )
                .map(Some)
            }
            Some(WellKnownSelector::Perform) => {
                debug_assert_eq!(arguments.len(), 1);
                // Hoist open-scope receiver + selector arg.
                // ADR 0160 §2a: `perform:` is an `Object` method.
                let checked: &[usize] = if is_symbol_literal(&arguments[0]) {
                    &[]
                } else {
                    &[0]
                };
                self.sequenced_checked_runtime_send(
                    &[receiver, &arguments[0]],
                    "Perf",
                    ("Object", "perform:", checked),
                    |mut operands| {
                        operands.push(Document::Str("[]"));
                        operands
                    },
                )
                .map(Some)
            }
            _ => Ok(None),
        }
    }

    /// Tries to generate code for Object protocol methods.
    ///
    /// **DDD Context:** Object Protocol — Orchestrator
    ///
    /// Delegates to domain-aligned intrinsic groups:
    /// - Nil protocol (`isNil`, `notNil`, `ifNil:`, `ifNotNil:`, `ifNil:ifNotNil:`, `ifNotNil:ifNil:`)
    /// - Error signaling (`error:`)
    /// - Object identity (`yourself`, `hash`)
    /// - Object reflection (`respondsTo:`, `fieldNames`, `fieldAt:`, `fieldAt:put:`)
    ///
    /// - Returns `Ok(Some(doc))` if the message was an Object method and code was generated
    /// - Returns `Ok(None)` if the message is NOT an Object method (caller should continue)
    /// - Returns `Err(...)` on error
    pub(in crate::core_erlang) fn try_generate_object_message(
        &mut self,
        receiver: &Expression,
        selector: &MessageSelector,
        arguments: &[Expression],
    ) -> Result<Option<Lowered>> {
        if let Some(doc) = self.try_generate_nil_protocol(receiver, selector, arguments)? {
            return Ok(Some(doc));
        }
        if let Some(doc) = self.try_generate_abstract_method_raise(receiver, selector, arguments)? {
            return Ok(Some(Lowered::Value(doc)));
        }
        if let Some(doc) = self.try_generate_error_signaling(receiver, selector, arguments)? {
            return Ok(Some(Lowered::Value(doc)));
        }
        if let Some(doc) = self.try_generate_object_identity(receiver, selector, arguments)? {
            return Ok(Some(Lowered::Value(doc)));
        }
        if let Some(doc) = self.try_generate_object_reflection(receiver, selector, arguments)? {
            return Ok(Some(Lowered::Value(doc)));
        }
        if let Some(doc) = self.try_generate_builtin_is_kind_of(receiver, selector, arguments)? {
            return Ok(Some(Lowered::Value(doc)));
        }
        Ok(None)
    }

    /// BT-4473 / BT-4764: `x isKindOf: C` where `C` is a class literal naming a
    /// sealed built-in whose instances (with its subclasses') are exactly the
    /// values passing its routing-fixture type test — the test a
    /// `binding :: C` match arm uses ([`routing::type_test`], rendered by the
    /// same [`Self::render_type_test`], so the two cannot disagree). The test
    /// is applied to `x` inline behind the node-wide override check; see
    /// [`Self::emit_builtin_kind_of`] for the emitted shape and why each exit
    /// is sound. Anything the test cannot answer for a plain value takes
    /// `beamtalk_behaviour_intrinsics:isKindOfBuiltin/3` or the ordinary send.
    ///
    /// Sound because a plain value's class is a stdlib built-in, and no
    /// built-in below `Object` defines `isKindOf:` — checked here against the
    /// class hierarchy, so a stdlib override would turn this lowering off.
    ///
    /// `self`/`super` and class-literal receivers keep their own lowering
    /// (the same exclusion as [`Self::try_generate_pure_boolean_conditional`]):
    /// an actor's `self`, or a class literal inside a class method, may make
    /// the fallback send a call back into the process the method is running
    /// in.
    fn try_generate_builtin_is_kind_of(
        &mut self,
        receiver: &Expression,
        selector: &MessageSelector,
        arguments: &[Expression],
    ) -> Result<Option<Document<'static>>> {
        if !matches!(selector.well_known(), Some(WellKnownSelector::IsKindOf)) {
            return Ok(None);
        }
        let [class_arg] = arguments else {
            return Ok(None);
        };
        if matches!(
            receiver,
            Expression::Super(_) | Expression::ClassReference { .. }
        ) || super::super::expr_shape::is_self_identifier(receiver)
        {
            return Ok(None);
        }
        let Some(test) = self.builtin_kind_test(class_arg) else {
            // BT-4757: a user class literal takes the name-only lowering. The
            // built-in lowering above stays first (BT-4764 compiles a built-in
            // class literal to the inline type test) and both carry the same
            // override guard in the runtime.
            //
            // Not in the REPL: a capitalised name there resolves through the
            // session map (`Workspace bind:as:`, ADR 0129 §7) before the class
            // registry, so the evaluated class need not be the one the
            // spelling names.
            if self.context != CodeGenContext::Repl
                && let Some(class_name) = Self::user_class_literal_name(class_arg)
            {
                return self.emit_named_kind_of(receiver, class_arg, &class_name);
            }
            return Ok(None);
        };
        let Expression::ClassReference { name, .. } = class_arg else {
            return Ok(None);
        };
        self.emit_builtin_kind_of(receiver, class_arg, &name.name, test)
    }

    /// BT-4764: the inline lowering of `x isKindOf: C` for a sealed built-in
    /// `C` whose type test is `test`:
    ///
    /// ```erlang
    /// let R = <x> in
    /// case is_pid(whereis('beamtalk_class_C')) and not overridden_anywhere('isKindOf:') of
    ///   'true'  -> case <C's test on R> of
    ///                'true'  -> 'true'  % or isKindOfBuiltin(R, K, 'true'), see below
    ///                'false' -> 'false' % for a non-tuple, non-map R, else the call below
    ///              end
    ///   'false' -> let K = <C> in send(R, 'isKindOf:', [K])  % override, or dead class
    /// end
    /// ```
    ///
    /// The fast path builds no class reference, sends nothing and makes no
    /// runtime call besides the one `persistent_term` read and a `whereis`
    /// that keeps today's `class_not_found` for a dead class process (the
    /// literal used to be evaluated first; no new behaviour difference). The node-wide
    /// override flag is read on every execution (never cached: a later
    /// override must take effect, ADR 0142 §2).
    ///
    /// Everything the runtime's `plain_value/1` screens out is a tuple or a
    /// map, so:
    ///
    /// - a **hit** is `'true'` outright when [`Self::kind_test_hit_proves_plain`]
    ///   holds for the strategy (the value passing the test cannot be an actor,
    ///   supervisor, future or tagged map); otherwise the hit takes
    ///   `isKindOfBuiltin(R, K, 'true')`, which still runs `plain_value/1`;
    /// - a **miss** is `'false'` outright for any receiver that is neither a
    ///   tuple nor a map; a tuple or map takes `isKindOfBuiltin(R, K, 'false')`,
    ///   which answers `'false'` for a plain value and sends otherwise.
    fn emit_builtin_kind_of(
        &mut self,
        receiver: &Expression,
        class_arg: &Expression,
        class_name: &str,
        test: super::super::routing::Guard,
    ) -> Result<Option<Document<'static>>> {
        let mut seq = self.sequence_call(&[receiver, class_arg], "KindOf")?;
        let recv_doc = seq.next();
        let class_doc = seq.next();
        let recv_var = self.fresh_temp_var("KindOfRecv");

        let runtime_answer = |this: &mut Self, answer: &'static str| {
            let class_term = this.fresh_temp_var("KindOfClass");
            docvec![
                "let ",
                leaf::var(class_term.clone()),
                " = ",
                class_doc.clone(),
                " in call 'beamtalk_behaviour_intrinsics':",
                leaf::atom(KindOfFn::Builtin.name().to_string()),
                "(",
                leaf::var(recv_var.clone()),
                ", ",
                leaf::var(class_term),
                ", ",
                Document::Str(answer),
                ")"
            ]
        };
        let hit = if Self::kind_test_hit_proves_plain(test) {
            Document::Str("'true'")
        } else {
            runtime_answer(self, "'true'")
        };
        let miss_slow = runtime_answer(self, "'false'");
        let miss = docvec![
            "case call 'erlang':'or'(call 'erlang':'is_tuple'(",
            leaf::var(recv_var.clone()),
            "), call 'erlang':'is_map'(",
            leaf::var(recv_var.clone()),
            ")) of <'true'> when 'true' -> ",
            miss_slow,
            " <'false'> when 'true' -> 'false' end"
        ];
        // The test as a boolean, then the hit/miss split: the miss path is
        // written once however many exits the strategy's test has.
        let test_doc = self.render_type_test(
            test,
            &recv_var,
            Document::Str("'true'"),
            &Document::Str("'false'"),
        );
        let fast = docvec![
            "case ",
            test_doc,
            " of <'true'> when 'true' -> ",
            hit,
            " <'false'> when 'true' -> ",
            miss,
            " end"
        ];

        // The plain send, behind the class literal's own evaluation: used when
        // an override exists, and when the class process is dead, where the
        // literal raises `class_not_found` exactly as it always did.
        let send = self.kind_of_plain_send_doc(&recv_var, class_doc);
        let call_doc = docvec![
            "let ",
            leaf::var(recv_var),
            " = ",
            recv_doc,
            " in case ",
            Self::kind_of_fast_guard_doc(Self::registered_class_pid_doc(class_name)),
            " of ",
            "<'true'> when 'true' -> ",
            fast,
            " <'false'> when 'true' -> ",
            send,
            " end"
        ];
        Ok(Some(seq.close(self, call_doc, "KindOfRes")))
    }

    /// Whether a value passing `test` is certainly one the runtime's
    /// `plain_value/1` accepts, so a hit may be answered without the call.
    /// Exhaustive on purpose: a new strategy must decide.
    ///
    /// - `Bif` (integer, float, list, binary, boolean, function…), the
    ///   bitstring test, `Symbol` and `ExactAtom`: the value is not a tuple
    ///   or map, which `plain_value/1` accepts unconditionally.
    /// - `StringTag`, `BinaryOrStringTag`: the only tuple admitted is the
    ///   `String` tag, the one reserved head `plain_value/1` accepts.
    /// - `UntaggedMap`: a map with neither `'$beamtalk_class'` nor
    ///   `'__class_mod__'`, i.e. exactly `not is_tagged/1`.
    /// - `UnreservedTuple` does not prove it: its test rejects a reserved tag
    ///   only at the tag's own tuple size, while `plain_value/1` rejects it at
    ///   every size.
    const fn kind_test_hit_proves_plain(test: super::super::routing::Guard) -> bool {
        use super::super::routing::Guard;
        match test {
            Guard::Bif(_)
            | Guard::StringTag
            | Guard::BinaryOrStringTag
            | Guard::UnalignedBitstring
            | Guard::Symbol
            | Guard::ExactAtom(_)
            | Guard::UntaggedMap => true,
            Guard::UnreservedTuple => false,
        }
    }

    /// `call 'erlang':'is_pid'(whereis('beamtalk_class_<Name>'))`: whether the
    /// class literal's process is registered and alive. The one liveness probe
    /// of both `isKindOf:` fast paths (BT-4764 built-in, BT-4757 name-only,
    /// BT-4768): a dead class takes the plain send, which evaluates the
    /// literal and raises `class_not_found` exactly as it always did.
    fn class_process_alive_doc(pid: Document<'static>) -> Document<'static> {
        docvec!["call 'erlang':'is_pid'(", pid, ")"]
    }

    /// The plain `isKindOf:` send behind the class literal's own evaluation
    /// (`let K = <class> in send(R, 'isKindOf:', [K])`), shared by both
    /// fast-path lowerings for their dead-class / override exit.
    fn kind_of_plain_send_doc(
        &mut self,
        recv_var: &str,
        class_doc: Document<'static>,
    ) -> Document<'static> {
        let send_class = self.fresh_temp_var("KindOfClass");
        // The call node carries the send's source line, as every dispatch
        // call does (`call_site_lines`).
        let send_call = self.runtime_send_call(
            leaf::var(recv_var.to_string()),
            "isKindOf:",
            vec![leaf::var(send_class.clone())],
        );
        docvec![
            "let ",
            leaf::var(send_class),
            " = ",
            class_doc,
            " in ",
            send_call
        ]
    }

    /// The guard of both fast paths: the literal's class process is alive
    /// ([`Self::class_process_alive_doc`]) and nothing but `Object` has
    /// defined `isKindOf:` ([`Self::override_flag_read_doc`], read on every
    /// execution).
    fn kind_of_fast_guard_doc(pid: Document<'static>) -> Document<'static> {
        docvec![
            "call 'erlang':'and'(",
            Self::class_process_alive_doc(pid),
            ", call 'erlang':'not'(",
            Self::override_flag_read_doc("isKindOf:"),
            "))"
        ]
    }

    /// BT-4757 / BT-4768 / BT-4769: the name-only lowering of
    /// `x isKindOf: UserClass`:
    ///
    /// ```erlang
    /// let R = <x> in
    /// let A = let P = whereis('beamtalk_class_C') in case <guard on P> of
    ///           'true'  -> isKindOfNamed(R, 'C', P)   % true | false | undecided
    ///           'false' -> 'undecided'
    ///         end in
    /// case A of
    ///   'true' -> 'true'
    ///   'false' -> 'false'
    ///   _ -> let K = <C> in send(R, 'isKindOf:', [K])  % override, dead class, anything else
    /// end
    /// ```
    ///
    /// The class reference is built only on the send exit, where the literal
    /// is evaluated and raises `class_not_found` for an unregistered class
    /// exactly as before; the fast path builds no reference, sends nothing and
    /// makes the one runtime call. The guard is the one the built-in lowering
    /// uses, so a dead class process raises as it did before the name-only
    /// path existed.
    fn emit_named_kind_of(
        &mut self,
        receiver: &Expression,
        class_arg: &Expression,
        class_name: &str,
    ) -> Result<Option<Document<'static>>> {
        let mut seq = self.sequence_call(&[receiver, class_arg], "KindOf")?;
        let recv_doc = seq.next();
        let class_doc = seq.next();
        let recv_var = self.fresh_temp_var("KindOfRecv");
        let answer_var = self.fresh_temp_var("KindOfAnswer");
        let pid_var = self.fresh_temp_var("KindOfPid");
        let send = self.kind_of_plain_send_doc(&recv_var, class_doc);
        let call_doc = docvec![
            "let ",
            leaf::var(recv_var.clone()),
            " = ",
            recv_doc,
            " in let ",
            leaf::var(answer_var.clone()),
            " = let ",
            leaf::var(pid_var.clone()),
            " = ",
            Self::registered_class_pid_doc(class_name),
            " in case ",
            Self::kind_of_fast_guard_doc(leaf::var(pid_var.clone())),
            " of <'true'> when 'true' -> call 'beamtalk_behaviour_intrinsics':",
            leaf::atom(KindOfFn::Named.name().to_string()),
            "(",
            leaf::var(recv_var),
            ", ",
            leaf::atom(class_name.to_string()),
            ", ",
            leaf::var(pid_var),
            ") <'false'> when 'true' -> 'undecided' end in case ",
            leaf::var(answer_var),
            " of <'true'> when 'true' -> 'true' <'false'> when 'true' -> 'false' ",
            "<_> when 'true' -> ",
            send,
            " end"
        ];
        Ok(Some(seq.close(self, call_doc, "KindOfRes")))
    }

    /// BT-4757: the class name when `class_arg` is an unqualified literal
    /// naming a user class (not a stdlib built-in).
    fn user_class_literal_name(class_arg: &Expression) -> Option<String> {
        let Expression::ClassReference {
            name,
            package: None,
            ..
        } = class_arg
        else {
            return None;
        };
        let class_name = name.name.as_str();
        (!ClassHierarchy::is_builtin_class(class_name)).then(|| class_name.to_string())
    }

    /// BT-4473: the routing-fixture type test of `class_arg` when it is an
    /// unqualified class literal naming a sealed built-in that has one, and
    /// no built-in class other than `Object` defines `isKindOf:` — the
    /// conditions [`Self::try_generate_builtin_is_kind_of`] relies on.
    fn builtin_kind_test(&self, class_arg: &Expression) -> Option<super::super::routing::Guard> {
        let Expression::ClassReference {
            name,
            package: None,
            ..
        } = class_arg
        else {
            return None;
        };
        let class_name = name.name.as_str();
        if !ClassHierarchy::is_builtin_class(class_name) || self.is_shadowed_class(class_name) {
            return None;
        }
        let hierarchy = self.class_hierarchy.as_ref()?;
        if !hierarchy.get_class(class_name)?.is_sealed {
            return None;
        }
        let overridden = hierarchy.builtin_other_than_object_defines("isKindOf:");
        if overridden {
            return None;
        }
        super::super::routing::type_test(class_name)
    }

    /// Generates code for nil-testing protocol methods.
    ///
    /// **DDD Context:** Object Protocol — Nil Testing
    ///
    /// - `isNil` — Returns true only for nil, false for everything else
    /// - `notNil` — Returns false only for nil, true for everything else
    /// - `ifNil:` — Conditional execution if nil
    /// - `ifNotNil:` — Conditional execution if not nil
    /// - `ifNil:ifNotNil:` / `ifNotNil:ifNil:` — Two-way conditional
    fn try_generate_nil_protocol(
        &mut self,
        receiver: &Expression,
        selector: &MessageSelector,
        arguments: &[Expression],
    ) -> Result<Option<Lowered>> {
        // Dispatch nil-protocol intrinsics via the `WellKnownSelector`
        // enum. The classifier guarantees arity (e.g. `ifNil:ifNotNil:` requires
        // exactly two keyword parts), so explicit `arguments.len()` guards become
        // redundant — we keep one `debug_assert` per arm for paranoia.
        match selector.well_known() {
            Some(WellKnownSelector::IsNil) => {
                debug_assert!(arguments.is_empty());
                self.nil_test_expr(receiver, "isNil", "Obj", &[], "IsNilRes", |_, _| {
                    (leaf::atom("true"), leaf::atom("false"))
                })
                .map(|doc| Some(Lowered::Value(doc)))
            }
            Some(WellKnownSelector::NotNil) => {
                debug_assert!(arguments.is_empty());
                self.nil_test_expr(receiver, "notNil", "Obj", &[], "NotNilRes", |_, _| {
                    (leaf::atom("false"), leaf::atom("true"))
                })
                .map(|doc| Some(Lowered::Value(doc)))
            }
            Some(WellKnownSelector::IfNil) => {
                debug_assert_eq!(arguments.len(), 1);
                if let Some(doc) = self.try_inline_nil_conditional(
                    receiver,
                    arguments,
                    Some(0),
                    None,
                    WellKnownSelector::IfNil.as_str(),
                )? {
                    return Ok(Some(doc.into()));
                }
                self.nil_test_expr(
                    receiver,
                    WellKnownSelector::IfNil.as_str(),
                    "IfNil",
                    &[(&arguments[0], "NilBlk")],
                    "IfNilRes",
                    |this, vars| {
                        let [recv_var, nil_var] = vars else {
                            unreachable!("ifNil: binds the receiver and one block");
                        };
                        // BT-4366: nested in the nil-test `case`, so the apply carries the
                        // send's line itself.
                        let nil_branch = this.annotate_current_send_call(docvec![
                            "apply ",
                            leaf::var(nil_var.clone()),
                            " ()"
                        ]);
                        (nil_branch, leaf::var(recv_var.clone()))
                    },
                )
                .map(|doc| Some(Lowered::Value(doc)))
            }
            Some(WellKnownSelector::IfNotNil) => {
                debug_assert_eq!(arguments.len(), 1);
                let selector_name = WellKnownSelector::IfNotNil.as_str();
                // When in actor context or loop body, a block with field
                // mutations is inlined state-threaded instead of a closure so
                // the mutations persist.
                if let Some(doc) = self.try_inline_nil_conditional(
                    receiver,
                    arguments,
                    None,
                    Some(0),
                    selector_name,
                )? {
                    return Ok(Some(doc.into()));
                }
                // If the block has 0 parameters, don't pass the receiver (avoids badarity)
                let block_takes_arg = validate_if_not_nil_block(&arguments[0], selector_name)?;
                self.nil_test_expr(
                    receiver,
                    selector_name,
                    "IfNotNil",
                    &[(&arguments[0], "NotNilBlk")],
                    "IfNotNilRes",
                    |this, vars| {
                        let [recv_var, not_nil_var] = vars else {
                            unreachable!("ifNotNil: binds the receiver and one block");
                        };
                        let apply = this.annotate_current_send_call(not_nil_apply(
                            not_nil_var,
                            recv_var,
                            block_takes_arg,
                        ));
                        (leaf::atom("nil"), apply)
                    },
                )
                .map(|doc| Some(Lowered::Value(doc)))
            }
            Some(WellKnownSelector::IfNilIfNotNil) => {
                self.nil_two_way(receiver, arguments, WellKnownSelector::IfNilIfNotNil, true)
            }
            Some(WellKnownSelector::IfNotNilIfNil) => {
                self.nil_two_way(receiver, arguments, WellKnownSelector::IfNotNilIfNil, false)
            }
            // Not a nil-protocol intrinsic — let the caller continue.
            _ => Ok(None),
        }
    }

    /// `ifNil:ifNotNil:` (`nil_first`) and `ifNotNil:ifNil:`: the inline
    /// form when a block needs the state threaded, else the closure form
    /// with the two blocks bound in selector order.
    fn nil_two_way(
        &mut self,
        receiver: &Expression,
        arguments: &[Expression],
        selector: WellKnownSelector,
        nil_first: bool,
    ) -> Result<Option<Lowered>> {
        debug_assert_eq!(arguments.len(), 2);
        let selector_name = selector.as_str();
        let (nil_idx, not_nil_idx) = if nil_first { (0, 1) } else { (1, 0) };
        if let Some(doc) = self.try_inline_nil_conditional(
            receiver,
            arguments,
            Some(nil_idx),
            Some(not_nil_idx),
            selector_name,
        )? {
            return Ok(Some(doc.into()));
        }
        // If the notNil block has 0 parameters, don't pass the receiver
        let block_takes_arg = validate_if_not_nil_block(&arguments[not_nil_idx], selector_name)?;
        let (seq_prefix, result_prefix, blocks) = if nil_first {
            (
                "IfNilNotNil",
                "IfNilNotNilRes",
                [(&arguments[0], "NilBlk"), (&arguments[1], "NotNilBlk")],
            )
        } else {
            (
                "IfNotNilNil",
                "IfNotNilNilRes",
                [(&arguments[0], "NotNilBlk"), (&arguments[1], "NilBlk")],
            )
        };
        self.nil_test_expr(
            receiver,
            selector_name,
            seq_prefix,
            &blocks,
            result_prefix,
            |this, vars| {
                let [recv_var, first_var, second_var] = vars else {
                    unreachable!("the two-block nil conditionals bind the receiver and two blocks");
                };
                let (nil_var, not_nil_var) = if nil_first {
                    (first_var, second_var)
                } else {
                    (second_var, first_var)
                };
                this.two_way_nil_branches(recv_var, nil_var, not_nil_var, block_takes_arg)
            },
        )
        .map(|doc| Some(Lowered::Value(doc)))
    }

    /// The inline mutation-threading check shared by the four nil
    /// conditionals (ADR 0118 phase 4): when every argument is a literal
    /// block and a self-send or field mutation inside one (or the receiver)
    /// needs the state threaded, lowers the whole send inline instead of
    /// through closures, which would lose the mutation. `nil_idx` /
    /// `not_nil_idx` say which argument is the `ifNil:` / `ifNotNil:` block;
    /// the `ifNotNil:` block's arity is validated first so a block with more
    /// than one parameter still raises `BlockArityMismatch` rather than
    /// producing invalid Core Erlang.
    fn try_inline_nil_conditional(
        &mut self,
        receiver: &Expression,
        arguments: &[Expression],
        nil_idx: Option<usize>,
        not_nil_idx: Option<usize>,
        selector_name: &str,
    ) -> Result<Option<ThreadedCarrier>> {
        if !self.nil_conditional_inlines() {
            return Ok(None);
        }
        let mut blocks = Vec::with_capacity(arguments.len());
        for argument in arguments {
            let Expression::Block(block) = argument else {
                return Ok(None);
            };
            blocks.push(block);
        }
        if !self.conditional_needs_mutation_threading(receiver, &blocks) {
            return Ok(None);
        }
        if let Some(idx) = not_nil_idx {
            validate_if_not_nil_block(&arguments[idx], selector_name)?;
        }
        let doc = self.generate_nil_conditional_with_mutations_tuple(
            receiver,
            nil_idx.map(|idx| blocks[idx]),
            not_nil_idx.map(|idx| blocks[idx]),
            self.conditional_scratch(self.current_frame()),
            false,
        )?;
        Ok(Some(doc))
    }

    /// `let Obj = recv in <let Blk = arg in …> case Obj of <'nil'> -> … <_> -> … end`
    /// — the closure form of a nil test. Hoists open-scope sub-expressions
    /// (e.g. class method self-sends) through `sequence_call`, binds the
    /// receiver and each `(argument, temp prefix)` block, and lets `branches`
    /// build the `(nil, not-nil)` arms from the receiver/block variable names
    /// (in binding order) once they exist.
    fn nil_test_expr(
        &mut self,
        receiver: &Expression,
        selector: &str,
        seq_prefix: &str,
        blocks: &[(&Expression, &str)],
        result_prefix: &str,
        branches: impl FnOnce(&mut Self, &[String]) -> (Document<'static>, Document<'static>),
    ) -> Result<Document<'static>> {
        let operands: Vec<&Expression> = std::iter::once(receiver)
            .chain(blocks.iter().map(|(arg, _)| *arg))
            .collect();
        let mut seq = self.sequence_call(&operands, seq_prefix)?;
        let mut docs = Vec::with_capacity(operands.len());
        for _ in &operands {
            docs.push(seq.next());
        }
        let mut vars = vec![self.fresh_temp_var("Obj")];
        for (_, prefix) in blocks {
            vars.push(self.fresh_temp_var(prefix));
        }
        let (nil_branch, not_nil_branch) = branches(self, &vars);
        // ADR 0160 §2a: the nil test proves the arm's class. The `nil` arm is
        // an `UndefinedObject`; any other receiver is an `Object`. Each arm
        // checks the block parameters its own class evaluates (the unused ones
        // are `_`-prefixed there, Rule A). A literal block is statically a
        // `Block`.
        let run_time_blocks: Vec<(usize, &str)> = blocks
            .iter()
            .enumerate()
            .filter(|(_, (arg, _))| Self::extract_block_literal(arg).is_none())
            .map(|(i, _)| (i, vars[i + 1].as_str()))
            .collect();
        let nil_branch = self.with_call_site_arg_checks(
            "UndefinedObject",
            selector,
            None,
            &run_time_blocks,
            nil_branch,
        );
        let not_nil_branch = self.with_call_site_arg_checks(
            "Object",
            selector,
            Some(&vars[0]),
            &run_time_blocks,
            not_nil_branch,
        );
        let case = nil_test_case(&vars[0], nil_branch, not_nil_branch);
        let call_doc = vars.iter().zip(docs).rev().fold(case, |body, (var, doc)| {
            form::let_in(leaf::var(var.clone()), doc, body, Layout::Flat)
        });
        Ok(seq.close(self, call_doc, result_prefix))
    }

    /// The `(nil, not-nil)` arms of the two-block nil conditionals: the nil
    /// arm applies the `ifNil:` block, the not-nil arm the `ifNotNil:` block
    /// (passing the receiver only when it takes a parameter).
    fn two_way_nil_branches(
        &mut self,
        recv_var: &str,
        nil_var: &str,
        not_nil_var: &str,
        block_takes_arg: bool,
    ) -> (Document<'static>, Document<'static>) {
        let apply =
            self.annotate_current_send_call(not_nil_apply(not_nil_var, recv_var, block_takes_arg));
        // BT-4366: nested in the nil-test `case`, so the apply carries the
        // send's line itself.
        let nil_branch = self.annotate_current_send_call(docvec![
            "apply ",
            leaf::var(nil_var.to_string()),
            " ()"
        ]);
        (nil_branch, apply)
    }

    /// Generates code for error signaling methods.
    ///
    /// **DDD Context:** Object Protocol — Error Signaling
    ///
    /// - `error:` — Smalltalk-style error signaling with receiver's class
    fn try_generate_error_signaling(
        &mut self,
        receiver: &Expression,
        selector: &MessageSelector,
        arguments: &[Expression],
    ) -> Result<Option<Document<'static>>> {
        // `error:` on a ClassReference is a class method call (e.g. `Result error: reason`),
        // not the Object#error: error-signaling intrinsic. Skip so class method dispatch handles it.
        // Also covers `Logger error: "msg"` — see `WellKnownSelector::Error` rustdoc
        // for the dual-use caveat (Object >> error: vs Logger class >> error:).
        if matches!(receiver, Expression::ClassReference { .. }) {
            return Ok(None);
        }
        // `(Erlang mod) error: arg` / `error:metadata:` is an Erlang FFI call to a
        // function named `error` (e.g. `Console error:` delegating to `beamtalk_console:error/1`),
        // not the Object#error: error-signaling intrinsic. Skip so the FFI proxy handles it.
        if Self::is_erlang_ffi_receiver(receiver) {
            return Ok(None);
        }
        // `error:` is well-known; dispatch via the enum.
        if !matches!(selector.well_known(), Some(WellKnownSelector::Error)) {
            return Ok(None);
        }
        debug_assert_eq!(arguments.len(), 1);
        // BT-4075: the raise is `Object>>error:`, an *instance*-side method. A
        // class object (`cls := Result. cls error: #nope`) with its own
        // class-side `error:` (`Result class>>error:`, `Logger class>>error:`)
        // must receive the send instead, so only a receiver known to be an
        // instance raises unconditionally.
        let receiver_kind = self.error_signal_receiver_kind(receiver);
        // Hoist open-scope receiver + message (e.g. class method self-sends).
        let mut seq = self.sequence_call(&[receiver, &arguments[0]], "Err")?;
        let recv_doc = seq.next();
        let msg_doc = seq.next();
        let recv_var = self.fresh_temp_var("Obj");
        let msg_var = self.fresh_temp_var("Msg");
        let raise_doc = self.object_error_raise_doc(&recv_var, &msg_var);
        // ADR 0160 §2a: `error:` is an `Object` method; its message is checked
        // in the arm that raises (a class object that answers `error:` itself
        // receives the send and its own callee check instead).
        // A string literal or an interpolation is statically a `String`, so its
        // check would be a no-op.
        let checked: &[(usize, &str)] = if is_string_expression(&arguments[0]) {
            &[]
        } else {
            &[(0, &msg_var)]
        };
        let raise_doc =
            self.with_call_site_arg_checks("Object", "error:", Some(&recv_var), checked, raise_doc);
        // Possibly a class object: one whose class side understands `error:`
        // receives the send; anything else (an instance, or a class object
        // without a class-side `error:`) raises in place, exactly as the
        // intrinsic always has.
        let body_doc = match receiver_kind {
            ErrorSignalReceiver::Instance => raise_doc,
            // A class-method self-send runs where its method runs (ADR 0142),
            // never back through the class process.
            ErrorSignalReceiver::ClassSelf => self.class_side_error_guard(
                ClassSideErrorSend::ClassSelfSend,
                &recv_var,
                &msg_var,
                receiver,
                raise_doc,
            ),
            ErrorSignalReceiver::Unknown => self.class_side_error_guard(
                ClassSideErrorSend::RuntimeSend,
                &recv_var,
                &msg_var,
                receiver,
                raise_doc,
            ),
        };

        let call_doc = docvec![
            "let ",
            leaf::var(recv_var),
            " = ",
            recv_doc,
            " in let ",
            leaf::var(msg_var),
            " = ",
            msg_doc,
            " in ",
            body_doc,
        ];
        Ok(Some(seq.close(self, call_doc, "ErrRes")))
    }

    /// BT-6635: `self subclassResponsibility` as the whole body of an abstract
    /// method ([`MethodDefinition::is_abstract_body`](beamtalk_core::ast::MethodDefinition::is_abstract_body))
    /// raises naming that method: `beamtalk_error:raise_subclass_responsibility(Self,
    /// DeclaringClass, ClassSide, Selector)` sets the error's `selector` and
    /// says which class must define it. Anywhere else the send is the ordinary
    /// `Object>>subclassResponsibility`, which cannot know its caller's selector.
    fn try_generate_abstract_method_raise(
        &mut self,
        receiver: &Expression,
        selector: &MessageSelector,
        arguments: &[Expression],
    ) -> Result<Option<Document<'static>>> {
        let is_subclass_responsibility = matches!(
            selector,
            MessageSelector::Unary(name) if name.as_str() == "subclassResponsibility"
        );
        if !is_subclass_responsibility
            || !arguments.is_empty()
            || !receiver.is_self()
            || !self.current_method_is_abstract
        {
            return Ok(None);
        }
        let Some(method_selector) = self.current_method_selector.clone() else {
            return Ok(None);
        };
        let recv_doc = self.expression_doc(receiver)?;
        let class_side = self.in_class_method();
        Ok(Some(form::call(
            "beamtalk_error",
            "raise_subclass_responsibility",
            [
                recv_doc,
                leaf::atom(self.class_name()),
                leaf::atom(if class_side { "true" } else { "false" }),
                leaf::atom(method_selector),
            ],
        )))
    }

    /// The `Object>>error:` raise: a `user_error` naming the receiver's class,
    /// carrying `msg_var` as its message. The one lowering of the raise, shared
    /// by the call-site intrinsic above and by the compiled `Object>>error:`
    /// method body (`IntrinsicBody::Error`), which generic dispatch reaches
    /// (`perform:`, and a class object without a class-side `error:` through
    /// the class-object protocol fallthrough, BT-4417).
    pub(in crate::core_erlang) fn object_error_raise_doc(
        &mut self,
        recv_var: &str,
        msg_var: &str,
    ) -> Document<'static> {
        self.raise_error_chain_doc(recv_var, msg_var, |class| {
            BeamtalkErrorChain::new("user_error", class)
        })
    }

    /// The raise of `object_error_raise_doc` as a `type_error` (BT-5136: a
    /// non-number counted-loop step or limit).
    pub(in crate::core_erlang) fn type_error_raise_doc(
        &mut self,
        recv_var: &str,
        msg_var: &str,
    ) -> Document<'static> {
        self.raise_error_chain_doc(recv_var, msg_var, |class| {
            BeamtalkErrorChain::new("type_error", class)
        })
    }

    /// The shared body of the two raises above: bind the receiver's class, build
    /// the error with `start(class)` plus the message, and raise it. The kind is
    /// spelled as a literal at each caller so the error-kind drift scan can read it.
    fn raise_error_chain_doc(
        &mut self,
        recv_var: &str,
        msg_var: &str,
        start: impl FnOnce(Document<'static>) -> BeamtalkErrorChain,
    ) -> Document<'static> {
        let class_term = self.fresh_temp_var("Class");
        let err0 = self.fresh_temp_var("Err");
        let err1 = self.fresh_temp_var("Err");
        docvec![
            "let ",
            leaf::var(class_term.clone()),
            " = call 'beamtalk_primitive':'class_of'(",
            leaf::var(recv_var.to_string()),
            ") in ",
            start(leaf::var(class_term))
                .message(leaf::var(msg_var.to_string()))
                .build(
                    vec![ErrorBinding::plain(err0), ErrorBinding::plain(err1.clone()),],
                    Document::Str(" "),
                ),
            "call 'beamtalk_error':'raise'(",
            leaf::var(err1),
            ")",
        ]
    }

    /// BT-4075: `case class_object_understands(Recv, 'error:') of 'true' ->
    /// <send>(Recv, 'error:', [Msg]) 'false' -> <raise_doc> end` — the
    /// class-side `error:` send when the receiver is a class object that
    /// defines one, the `Object>>error:` raise otherwise.
    fn class_side_error_guard(
        &mut self,
        send_fn: ClassSideErrorSend,
        recv_var: &str,
        msg_var: &str,
        receiver: &Expression,
        raise_doc: Document<'static>,
    ) -> Document<'static> {
        let args = [
            leaf::var(recv_var.to_string()),
            leaf::atom("error:"),
            docvec!["[", leaf::var(msg_var.to_string()), "]"],
        ];
        let send_call = match send_fn {
            ClassSideErrorSend::ClassSelfSend => {
                form::call("beamtalk_class_dispatch", "class_self_send", args)
            }
            ClassSideErrorSend::RuntimeSend => {
                let [receiver, selector, arg_list] = args;
                runtime_send_doc(receiver, selector, arg_list, None)
            }
        };
        let send_doc = self.annotate_call_node_with_line(send_call, receiver.span());
        docvec![
            "case call 'beamtalk_class_dispatch':'class_object_understands'(",
            leaf::var(recv_var.to_string()),
            ", ",
            leaf::atom("error:"),
            ") of 'true' when 'true' -> ",
            send_doc,
            " 'false' when 'true' -> ",
            raise_doc,
            " end",
        ]
    }

    /// BT-4075: what `receiver` is statically known to be for an `error:`
    /// send — see [`ErrorSignalReceiver`]. Starts from the shared syntactic
    /// rule ([`beamtalk_core::ast::is_error_signal_instance_receiver`]: only
    /// `self` can be an instance) and refines it with the method context.
    /// Every codegen consumer that treats `error:` as never returning (the
    /// actor method-body `ErrorSend` classification) asks this.
    pub(in crate::core_erlang) fn error_signal_receiver_kind(
        &self,
        receiver: &Expression,
    ) -> ErrorSignalReceiver {
        if !beamtalk_core::ast::is_error_signal_instance_receiver(receiver) {
            return ErrorSignalReceiver::Unknown;
        }
        // Same paren-transparent test as the shared rule above, so the two
        // halves cannot disagree on `(self)`.
        if !receiver.is_self() {
            // A literal: never a class object.
            return ErrorSignalReceiver::Instance;
        }
        // A top-level REPL `self` is whatever the eval binds it to (the
        // Inspector's `evaluate:` binds the inspected value, possibly a class).
        if self.lookup_var("self").is_none() && self.context == CodeGenContext::Repl {
            return ErrorSignalReceiver::Unknown;
        }
        // `self` is the class object in a class method (including a
        // `ClassBuilder` class-method block), an instance everywhere else.
        if self.in_class_method() || self.builder_class_method_class().is_some() {
            ErrorSignalReceiver::ClassSelf
        } else {
            ErrorSignalReceiver::Instance
        }
    }

    /// Generates code for object identity and representation methods.
    ///
    /// **DDD Context:** Object Protocol — Object Identity
    ///
    /// - `yourself` — Identity: returns the receiver unchanged
    /// - `hash` — Hash using `erlang:phash2/1`
    fn try_generate_object_identity(
        &mut self,
        receiver: &Expression,
        selector: &MessageSelector,
        arguments: &[Expression],
    ) -> Result<Option<Document<'static>>> {
        // `hash` (well-known) — dispatch via the enum so the
        // classifier validates kind/arity.
        if matches!(selector.well_known(), Some(WellKnownSelector::Hash)) {
            debug_assert!(arguments.is_empty());
            // Hoist open-scope receiver (e.g. class method self-send).
            let mut seq = self.sequence_call(&[receiver], "Obj")?;
            let recv_doc = seq.next();
            let recv_var = self.fresh_temp_var("Obj");
            let call_doc = docvec![
                "let ",
                leaf::var(recv_var.clone()),
                " = ",
                recv_doc,
                " in ",
                primitives::phash2_doc(recv_var),
            ];
            return Ok(Some(seq.close(self, call_doc, "HashRes")));
        }
        match selector {
            MessageSelector::Unary(name) => match name.as_str() {
                "yourself" if arguments.is_empty() => {
                    // Identity: just return the receiver. It is bound rather
                    // than returned bare: the receiver's own document is
                    // already line-annotated (`( X -| [Line, File] )`), and
                    // the enclosing send annotates this result again, which
                    // Core Erlang rejects as a directly nested annotation.
                    let mut seq = self.sequence_call(&[receiver], "Yourself")?;
                    let recv_doc = seq.next();
                    let recv_var = self.fresh_temp_var("Yourself");
                    let identity_doc = docvec![
                        "let ",
                        leaf::var(recv_var.clone()),
                        " = ",
                        recv_doc,
                        " in ",
                        leaf::var(recv_var),
                    ];
                    Ok(Some(seq.close(self, identity_doc, "YourselfRes")))
                }
                // printString removed as intrinsic — now uses polymorphic
                // dispatch via Object >> printString and per-class overrides.
                _ => Ok(None),
            },
            _ => Ok(None),
        }
    }

    /// Generates code for object reflection and introspection methods.
    ///
    /// **DDD Context:** Object Protocol — Object Reflection
    ///
    /// - `respondsTo:` — Check if object responds to a selector
    /// - `fieldNames` — Get list of instance variable names (empty for primitive values)
    /// - `fieldAt:` — Read instance variable by name
    /// - `fieldAt:put:` — Write instance variable by name
    /// - `hasField:` — Presence test for a named field (ADR 0124 §1/B4); never raises
    /// - `clearField:` — Return a `late` field to unassigned (ADR 0124 §1/B4)
    fn try_generate_object_reflection(
        &mut self,
        receiver: &Expression,
        selector: &MessageSelector,
        arguments: &[Expression],
    ) -> Result<Option<Document<'static>>> {
        // `fieldNames` (well-known unary). The classifier validates
        // kind/arity, so explicit `arguments.is_empty()` becomes a `debug_assert!`.
        if matches!(selector.well_known(), Some(WellKnownSelector::FieldNames)) {
            return self.object_field_names(receiver, arguments);
        }
        match selector {
            MessageSelector::Keyword(_) => {
                // `respondsTo:` is well-known; dispatch via the enum first so arity
                // correctness is guaranteed by the classifier.
                if matches!(selector.well_known(), Some(WellKnownSelector::RespondsTo)) {
                    return self.object_responds_to(receiver, arguments);
                }

                // `fieldAt:` and `fieldAt:put:` route via the enum so
                // the classifier validates kind/arity (`fieldAt:put:` requires
                // exactly two keyword parts, not a flattened single part).
                match selector.well_known() {
                    Some(WellKnownSelector::FieldAt) => self.object_field_at(receiver, arguments),
                    Some(WellKnownSelector::FieldAtPut) => {
                        self.object_field_at_put(receiver, arguments)
                    }
                    // ADR 0124 §1/§9/B4: `hasField:` — a presence test that
                    // never raises. Routed via the enum so the classifier
                    // validates arity.
                    Some(WellKnownSelector::HasField) => self.object_has_field(receiver, arguments),
                    // ADR 0124 §1/§4f/B4: `clearField:` — returns a `late`
                    // slot to unassigned. A write; same shape as `fieldAt:put:`.
                    Some(WellKnownSelector::ClearField) => {
                        self.object_clear_field(receiver, arguments)
                    }
                    _ => Ok(None),
                }
            }
            MessageSelector::Unary(_) | MessageSelector::Binary(_) => Ok(None),
        }
    }

    /// `fieldNames` (well-known unary): the reflected field list of any receiver.
    fn object_field_names(
        &mut self,
        receiver: &Expression,
        arguments: &[Expression],
    ) -> Result<Option<Document<'static>>> {
        debug_assert!(arguments.is_empty());
        // Fast-path for `self` receiver in actor context.
        // `Self` is a `#beamtalk_object{..., pid: self()}` tuple, so the
        // normal is_tuple branch would call sync_send(self()) which is
        // gen_server:call(self(), ...) → deadlock.
        // Use beamtalk_primitive:send(State, ...) directly instead.
        if receiver.is_self()
            && self.context == super::super::CodeGenContext::Actor
            && self.lookup_var("self").is_none()
        {
            let doc = docvec![
                "call 'beamtalk_primitive':'send'(",
                leaf::var(self.current_state_var()),
                ", 'fieldNames', [])",
            ];
            return Ok(Some(doc));
        }

        // Hoist open-scope receiver (e.g. class method self-send).
        let mut seq = self.sequence_call(&[receiver], "FNames")?;
        let recv_doc = seq.next();
        let receiver_var = self.fresh_var("Receiver");

        // Every receiver kind goes through
        // `beamtalk_message_dispatch:send/3`, the same router the dynamic
        // `perform: #fieldNames` path uses, so the two cannot disagree:
        // its `classify_receiver` sends an actor `sync_send` (ADR 0043),
        // a class object `class_send` (BT-4470), and every other value —
        // maps (value objects, tagged stdlib maps) and raw BEAM terms
        // (Integer, Binary, Bitstring, List, ...) — `beamtalk_primitive:send`.
        // Guessing "not a map ⇒ actor" here sent `element(4, R)` a
        // non-tuple and raised `badarg` (BT-4264). The call is nested in
        // a `let`, so it carries its own line annotation (BT-4356).
        let dispatch_call =
            self.runtime_send_call(leaf::var(receiver_var.clone()), "fieldNames", vec![]);
        let call_doc = docvec![
            "let ",
            leaf::var(receiver_var),
            " = ",
            recv_doc,
            " in ",
            dispatch_call,
        ];
        Ok(Some(seq.close(self, call_doc, "FNamesRes")))
    }

    /// `respondsTo:` — dispatches through the runtime for any receiver.
    fn object_responds_to(
        &mut self,
        receiver: &Expression,
        arguments: &[Expression],
    ) -> Result<Option<Document<'static>>> {
        debug_assert_eq!(arguments.len(), 1);
        // Hoist open-scope receiver + selector (e.g. class method self-sends).
        let mut seq = self.sequence_call(&[receiver, &arguments[0]], "RespTo")?;
        let recv_doc = seq.next();
        let sel_doc = seq.next();
        let receiver_var = self.fresh_var("Receiver");
        let selector_var = self.fresh_var("Selector");

        let call_doc = docvec![
            "let ",
            leaf::var(receiver_var.clone()),
            " = ",
            recv_doc,
            " in let ",
            leaf::var(selector_var.clone()),
            " = ",
            sel_doc,
            " in call 'beamtalk_primitive':'responds_to'(",
            leaf::var(receiver_var),
            ", ",
            leaf::var(selector_var),
            ")",
        ];
        Ok(Some(seq.close(self, call_doc, "RespToRes")))
    }

    /// `fieldAt:` — read an instance variable by name.
    fn object_field_at(
        &mut self,
        receiver: &Expression,
        arguments: &[Expression],
    ) -> Result<Option<Document<'static>>> {
        debug_assert_eq!(arguments.len(), 1);
        if let Some(doc) = self.cell_self_slot_reflection_doc(receiver, "fieldAt:", arguments)? {
            return Ok(Some(doc));
        }
        // Fast-path for `self` receiver in actor context.
        // Avoids sync_send(self()) → gen_server:call(self(), ...) → deadlock.
        if receiver.is_self()
            && self.context == super::super::CodeGenContext::Actor
            && !self.in_class_method()
            && self.lookup_var("self").is_none()
        {
            let name_var = self.fresh_var("Name");
            let name_code = self.expression_doc(&arguments[0])?;
            let doc = docvec![
                "let ",
                leaf::var(name_var.clone()),
                " = ",
                name_code,
                " in call 'beamtalk_primitive':'send'(",
                leaf::var(self.current_state_var()),
                ", 'fieldAt:', [",
                leaf::var(name_var),
                "])",
            ];
            return Ok(Some(doc));
        }

        // Hoist open-scope receiver + name (e.g. class method self-sends).
        let mut seq = self.sequence_call(&[receiver, &arguments[0]], "FAt")?;
        let recv_doc = seq.next();
        let name_doc = seq.next();
        let receiver_var = self.fresh_var("Receiver");
        let name_var = self.fresh_var("Name");
        let (receiver_check_var, name_check_var) = (receiver_var.clone(), name_var.clone());
        let class_term = self.fresh_var("Class");
        let error_base = self.fresh_var("Err");
        let error_sel = self.fresh_var("Err");
        let error_hint = self.fresh_var("Err");
        // primitive value types (Integer, String, etc.) have no slots;
        // user-defined value objects are maps and use beamtalk_reflection.
        let hint = leaf::binary_lit("Value types have no instance variables");

        // A `#beamtalk_object{}` receiver — an actor instance OR a
        // class object, which share that shape — goes through
        // `beamtalk_message_dispatch:send/3`, whose
        // `classify_receiver` tells them apart (actor →
        // `sync_send`; class object → `class_send`, which raises
        // `does_not_understand` unless the class defines a `fieldAt:`
        // class method; ADR 0153 decision 7).
        // Sending a class object the actor message shape
        // instead crashed the class gen_server.
        //
        // The non-object branch is split:
        //   - map receiver → delegate to beamtalk_primitive:send (routes
        //     through dispatch/3 which respects ClassKind::Value vs Object)
        //   - other (primitive literal) → raise immutable_value inline,
        //     keeping this intrinsic's own hint (the dynamic path's
        //     primitive `fieldAt:` arm words it differently).
        // The dispatch call is nested in a `case`, so it carries its
        // own line annotation (BT-4356).
        let dispatch_call = self.runtime_send_call(
            leaf::var(receiver_var.clone()),
            "fieldAt:",
            vec![leaf::var(name_var.clone())],
        );
        let reflected = docvec![
            "case ",
            object_reference_test_doc(&receiver_var),
            " of ",
            "<'true'> when 'true' -> ",
            dispatch_call,
            // Non-actor: delegate map receivers to beamtalk_primitive:send
            // which routes through dispatch/3 (respects ClassKind)
            " <_> when 'true' -> case call 'erlang':'is_map'(",
            leaf::var(receiver_var.clone()),
            ") of <'true'> when 'true' -> call 'beamtalk_primitive':'send'(",
            leaf::var(receiver_var.clone()),
            ", 'fieldAt:', [",
            leaf::var(name_var),
            "]) <_> when 'true' -> let ",
            leaf::var(class_term.clone()),
            " = call 'beamtalk_primitive':'class_of'(",
            leaf::var(receiver_var),
            ") in ",
            super::super::errors::BeamtalkErrorChain::new("immutable_value", leaf::var(class_term))
                .selector(Document::Str("'fieldAt:'"))
                .hint(hint)
                .build(
                    vec![
                        super::super::errors::ErrorBinding::plain(error_base),
                        super::super::errors::ErrorBinding::plain(error_sel),
                        super::super::errors::ErrorBinding::plain(error_hint.clone())
                    ],
                    Document::Str(" ")
                ),
            "call 'beamtalk_error':'raise'(",
            leaf::var(error_hint),
            ") end end",
        ];
        let reflected = self.with_field_name_check(
            "fieldAt:",
            &arguments[0],
            (&receiver_check_var, &name_check_var),
            reflected,
        );
        let call_doc = docvec![
            "let ",
            leaf::var(receiver_check_var),
            " = ",
            recv_doc,
            " in let ",
            leaf::var(name_check_var),
            " = ",
            name_doc,
            " in ",
            reflected,
        ];
        Ok(Some(seq.close(self, call_doc, "FAtRes")))
    }

    /// ADR 0160 §2a: `fieldAt:` and `fieldAt:put:` are `Object` methods lowered
    /// at the call site, so the `name` check (parameter 0) wraps the reflected
    /// `case` once both operands are bound, before the receiver is classified
    /// (BT-6211 for `fieldAt:put:`; its `value` is `Object` and has no check).
    /// A `#name` literal is statically a `Symbol`. `vars` are the variables the
    /// receiver and the name are bound to.
    fn with_field_name_check(
        &self,
        selector: &str,
        name: &Expression,
        (receiver_var, name_var): (&str, &str),
        reflected: Document<'static>,
    ) -> Document<'static> {
        let checked: &[(usize, &str)] = if is_symbol_literal(name) {
            &[]
        } else {
            &[(0, name_var)]
        };
        self.with_call_site_arg_checks("Object", selector, Some(receiver_var), checked, reflected)
    }

    /// `fieldAt:put:` on an actor's own `self`: delegates to
    /// `beamtalk_primitive:send(State, 'fieldAt:put:', ...)` (see the caller).
    fn self_field_at_put_doc(&mut self, arguments: &[Expression]) -> Result<Document<'static>> {
        let name_var = self.fresh_var("Name");
        let value_var = self.fresh_var("Value");
        let name_code = self.expression_doc(&arguments[0])?;
        let value_code = self.expression_doc(&arguments[1])?;
        Ok(docvec![
            "let ",
            leaf::var(name_var.clone()),
            " = ",
            name_code,
            " in let ",
            leaf::var(value_var.clone()),
            " = ",
            value_code,
            " in call 'beamtalk_primitive':'send'(",
            leaf::var(self.current_state_var()),
            ", 'fieldAt:put:', [",
            leaf::var(name_var),
            ", ",
            leaf::var(value_var),
            "])",
        ])
    }

    /// `fieldAt:put:` — write an instance variable by name.
    fn object_field_at_put(
        &mut self,
        receiver: &Expression,
        arguments: &[Expression],
    ) -> Result<Option<Document<'static>>> {
        debug_assert_eq!(arguments.len(), 2);
        if let Some(doc) =
            self.cell_self_slot_reflection_doc(receiver, "fieldAt:put:", arguments)?
        {
            return Ok(Some(doc));
        }
        // Fast-path for `self` receiver in actor context.
        // Avoids sync_send(self()) → gen_server:call(self(), ...) → deadlock.
        //
        // Method-body-level writes lower through the actor-state cell
        // (ADR 0156), before this intrinsic is reached. This path is a
        // deadlock-avoidance fallback for contexts where method-body
        // threading is unavailable (e.g., inside blocks) of a method that keeps
        // the threaded lowering. A cell-mode method (and its closures) never
        // reaches it: `cell_self_slot_reflection_doc` answers first (BT-5979).
        // It delegates
        // to beamtalk_primitive:send(State, 'fieldAt:put:', ...) which
        // returns the assigned value but does NOT thread the updated
        // state back into the actor's State variable.
        if receiver.is_self()
            && self.context == super::super::CodeGenContext::Actor
            && !self.in_class_method()
            && self.lookup_var("self").is_none()
        {
            return Ok(Some(self.self_field_at_put_doc(arguments)?));
        }

        // Hoist open-scope receiver + name + value (e.g. class method self-sends).
        let mut seq = self.sequence_call(&[receiver, &arguments[0], &arguments[1]], "FAtPut")?;
        let recv_doc = seq.next();
        let name_doc = seq.next();
        let value_doc = seq.next();
        let receiver_var = self.fresh_var("Receiver");
        let name_var = self.fresh_var("Name");
        let value_var = self.fresh_var("Value");
        let class_term = self.fresh_var("Class");
        let error_base = self.fresh_var("Err");
        let error_sel = self.fresh_var("Err");
        let error_hint = self.fresh_var("Err");
        let hint = leaf::binary_lit(super::super::errors::VALUE_IMMUTABLE_SLOT_HINT);

        // As `fieldAt:` above: a `#beamtalk_object{}` receiver
        // (actor instance or class object) goes through
        // `beamtalk_message_dispatch:send/3` (BT-4148); anything
        // else raises `immutable_value` inline. The dispatch call
        // carries its own line annotation (BT-4356).
        let dispatch_call = self.runtime_send_call(
            leaf::var(receiver_var.clone()),
            "fieldAt:put:",
            vec![leaf::var(name_var.clone()), leaf::var(value_var.clone())],
        );
        let (receiver_check_var, name_check_var) = (receiver_var.clone(), name_var.clone());
        let reflected = docvec![
            "case ",
            object_reference_test_doc(&receiver_var),
            " of ",
            "<'true'> when 'true' -> ",
            dispatch_call,
            " <_> when 'true' -> let ",
            leaf::var(class_term.clone()),
            " = call 'beamtalk_primitive':'class_of'(",
            leaf::var(receiver_var),
            ") in ",
            super::super::errors::BeamtalkErrorChain::new("immutable_value", leaf::var(class_term))
                .selector(Document::Str("'fieldAt:put:'"))
                .hint(hint)
                .build(
                    vec![
                        super::super::errors::ErrorBinding::plain(error_base),
                        super::super::errors::ErrorBinding::plain(error_sel),
                        super::super::errors::ErrorBinding::plain(error_hint.clone())
                    ],
                    Document::Str(" ")
                ),
            "call 'beamtalk_error':'raise'(",
            leaf::var(error_hint),
            ") end",
        ];
        let reflected = self.with_field_name_check(
            "fieldAt:put:",
            &arguments[0],
            (&receiver_check_var, &name_check_var),
            reflected,
        );
        let call_doc = docvec![
            "let ",
            leaf::var(receiver_check_var),
            " = ",
            recv_doc,
            " in let ",
            leaf::var(name_check_var),
            " = ",
            name_doc,
            " in let ",
            leaf::var(value_var),
            " = ",
            value_doc,
            " in ",
            reflected,
        ];
        Ok(Some(seq.close(self, call_doc, "FAtPutRes")))
    }

    /// `hasField:` — presence test for a named field (ADR 0124 §1/§9/B4); never raises.
    fn object_has_field(
        &mut self,
        receiver: &Expression,
        arguments: &[Expression],
    ) -> Result<Option<Document<'static>>> {
        debug_assert_eq!(arguments.len(), 1);
        if let Some(doc) = self.cell_self_slot_reflection_doc(receiver, "hasField:", arguments)? {
            return Ok(Some(doc));
        }
        // Fast-path for `self` receiver in actor instance
        // context. Avoids sync_send(self()) → deadlock.
        if receiver.is_self()
            && self.context == super::super::CodeGenContext::Actor
            && !self.in_class_method()
            && self.lookup_var("self").is_none()
        {
            let name_var = self.fresh_var("Name");
            let name_code = self.expression_doc(&arguments[0])?;
            let doc = docvec![
                "let ",
                leaf::var(name_var.clone()),
                " = ",
                name_code,
                " in call 'beamtalk_primitive':'send'(",
                leaf::var(self.current_state_var()),
                ", 'hasField:', [",
                leaf::var(name_var),
                "])",
            ];
            return Ok(Some(doc));
        }

        // General dispatch: delegate to
        // `beamtalk_message_dispatch:send/3`, which already
        // classifies the receiver correctly (actor instance
        // → `sync_send`; class object → `beamtalk_object_class:class_send`,
        // which raises `does_not_understand` unless the class defines a
        // `hasField:` class method (ADR 0153 decision 7); value/tagged-map/primitive
        // → `beamtalk_primitive:send`, reaching the
        // `hasField:` arm every class's `dispatch/3` now
        // carries). A class object is also
        // `#beamtalk_object{}`-shaped, so treating it as an
        // actor instance would send it the wrong message
        // shape and crash the class gen_server;
        // `hasField:`/`clearField:` reuse the SAME general
        // dispatcher `perform:` already does (as
        // `fieldAt:`/`fieldAt:put:` do for their
        // `#beamtalk_object{}` receivers, BT-4148), so
        // `classify_receiver`'s actor/class/value
        // distinction lives in exactly one place.
        self.sequenced_runtime_send(&[receiver, &arguments[0]], "HasF", |operands| {
            runtime_send_args("hasField:", operands)
        })
        .map(Some)
    }

    /// `clearField:` — return a `late` field to unassigned (ADR 0124 §1/§4f/B4).
    /// A write; same shape as `fieldAt:put:` (class-side in-place path, actor-`self` fast path).
    fn object_clear_field(
        &mut self,
        receiver: &Expression,
        arguments: &[Expression],
    ) -> Result<Option<Document<'static>>> {
        debug_assert_eq!(arguments.len(), 1);
        if let Some(doc) = self.cell_self_slot_reflection_doc(receiver, "clearField:", arguments)? {
            return Ok(Some(doc));
        }
        // Fast-path for `self` receiver in actor instance
        // context. Avoids sync_send(self()) → deadlock.
        // Method-body-level writes lower through the actor-state cell
        // (ADR 0156), before this intrinsic is reached. This path is a deadlock-avoidance fallback for contexts
        // where method-body threading is unavailable (e.g.,
        // inside blocks) of a method that keeps the threaded lowering; a
        // cell-mode method is answered by `cell_self_slot_reflection_doc`
        // (BT-5979), so the gap below does not apply there — mirrors
        // `fieldAt:put:` above. It
        // delegates to `beamtalk_primitive:send(State,
        // 'clearField:', ...)`, the same pre-existing
        // state-threading gap fieldAt:put: has (BT-1324):
        // it does NOT thread the updated state back into the
        // actor's `State` variable.
        if receiver.is_self()
            && self.context == super::super::CodeGenContext::Actor
            && !self.in_class_method()
            && self.lookup_var("self").is_none()
        {
            let name_var = self.fresh_var("Name");
            let name_code = self.expression_doc(&arguments[0])?;
            let doc = docvec![
                "let ",
                leaf::var(name_var.clone()),
                " = ",
                name_code,
                " in call 'beamtalk_primitive':'send'(",
                leaf::var(self.current_state_var()),
                ", 'clearField:', [",
                leaf::var(name_var),
                "])",
            ];
            return Ok(Some(doc));
        }

        // General dispatch: delegate to
        // `beamtalk_message_dispatch:send/3`, exactly like
        // `hasField:` above and for the identical reason —
        // a hand-rolled receiver check cannot tell a
        // class-object `#beamtalk_object{}` apart from an
        // actor-instance one, so it would send a live class
        // gen_server the wrong message shape and crash it.
        // A value/primitive receiver reaches the class's
        // own `dispatch/3`, whose `clearField:`
        // arm always raises `immutable_value` (added
        // unconditionally, not only for `ClassKind::Value`
        // — see `generate_primitive_dispatch`), so no
        // hand-rolled error construction is needed here
        // either.
        // ADR 0160 §2a: `clearField:` is an `Object` method.
        let checked: &[usize] = if is_symbol_literal(&arguments[0]) {
            &[]
        } else {
            &[0]
        };
        self.sequenced_checked_runtime_send(
            &[receiver, &arguments[0]],
            "ClrF",
            ("Object", "clearField:", checked),
            |operands| runtime_send_args("clearField:", operands),
        )
        .map(Some)
    }
}

/// A `#symbol` literal: statically a `Symbol`, so a call-site check of a
/// `Symbol` parameter would be a no-op.
fn is_symbol_literal(expr: &Expression) -> bool {
    matches!(
        expr,
        Expression::Literal(beamtalk_core::ast::Literal::Symbol(_), _)
    )
}

/// A string literal or an interpolated string: statically a `String`, so a
/// call-site check of a `String` parameter would be a no-op.
fn is_string_expression(expr: &Expression) -> bool {
    matches!(
        expr,
        Expression::Literal(beamtalk_core::ast::Literal::String(_), _)
            | Expression::StringInterpolation { .. }
    )
}

/// `'true'` when the receiver is a `#beamtalk_object{}` actor reference
/// (`{'beamtalk_object', _, _, _}`) or a class / metaclass object
/// (`{'$beamtalk_class' | '$beamtalk_metaclass', Name}`, ADR 0158 D2, or the
/// older shape with a pid behind the name, ADR 0167 §2): the
/// shapes `fieldAt:` / `fieldAt:put:` hand to the runtime send, whose
/// `classify_receiver` tells an actor from a class object (a class object
/// answers `does_not_understand`, not `immutable_value`).
fn object_reference_test_doc(receiver_var: &str) -> Document<'static> {
    let var = || leaf::var(receiver_var.to_string());
    let tag_is = |tags: &[&'static str]| {
        let mut arms: Vec<Document<'static>> = tags
            .iter()
            .map(|tag| docvec!["<", leaf::atom(*tag), "> when 'true' -> 'true' "])
            .collect();
        arms.push(docvec!["<_> when 'true' -> 'false' "]);
        docvec![
            "case ",
            form::element(1, var()),
            " of ",
            Document::Vec(arms),
            "end"
        ]
    };
    docvec![
        "case call 'erlang':'is_tuple'(",
        var(),
        ") of <'true'> when 'true' -> case call 'erlang':'tuple_size'(",
        var(),
        ") of <",
        leaf::int_lit(2),
        "> when 'true' -> ",
        tag_is(&[sentinel_tags::CLASS_OBJECT, sentinel_tags::METACLASS_OBJECT]),
        " <",
        leaf::int_lit(3),
        "> when 'true' -> ",
        tag_is(&[sentinel_tags::CLASS_OBJECT, sentinel_tags::METACLASS_OBJECT]),
        " <",
        leaf::int_lit(4),
        "> when 'true' -> ",
        tag_is(&["beamtalk_object"]),
        " <_> when 'true' -> 'false' end <_> when 'true' -> 'false' end",
    ]
}
