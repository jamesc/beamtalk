// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Self-dispatch and sealed dispatch.
//!
//! Lowers a send to `self` inside an instance method: the normal
//! `safe_dispatch`/`dispatch` call, the statically-bound sealed-class form, and
//! the shared error clauses and result threading.
//!
//! **DDD Context:** Compilation — Code Generation

use super::send_arg_list_doc;
use crate::core_erlang::CoreErlangGenerator;
use crate::core_erlang::sentinel_tags;

use beamtalk_cerl_doc::Document;
use beamtalk_cerl_doc::docvec;
use beamtalk_cerl_doc::form;
use beamtalk_cerl_doc::leaf;

/// The module's function for a failed cell-mode self-send. `$` keeps it apart
/// from every function a selector compiles to.
const SELF_SEND_FAILED: &str = "$self_send_failed";

impl CoreErlangGenerator {
    /// ADR 0156: a `self` send from a cell-mode method, as
    ///
    /// ```text
    /// case call 'beamtalk_actor_send':'self_dispatch_cell'(Self, 'sel', [Args]) of
    ///   <{'ok', V}> when 'true' -> V
    ///   <Failed> when 'true' -> apply '$self_send_failed'/2('sel', Failed)
    /// end
    /// ```
    ///
    /// with the error path in one function of the module
    /// ([`Self::take_self_send_failed_function`]). It is called at the send's own
    /// annotated line, which keeps the frame of the sending method
    /// (`Class>>selector (file.bt:N)`) in the trace, as the threaded self-send
    /// does (BT-4850).
    pub(in crate::core_erlang) fn cell_self_send_doc(
        &mut self,
        receiver: Document<'static>,
        selector_atom: &str,
        args: Document<'static>,
    ) -> Document<'static> {
        let call = self.annotate_current_send_call(form::call(
            "beamtalk_actor_send",
            "self_dispatch_cell",
            [receiver, leaf::atom(selector_atom), args],
        ));
        self.cell_self_send_case_doc(call, selector_atom)
    }

    /// The `{ok, V}` / `{error, Type, Reason, Raw}` answer match shared by every
    /// cell-mode self-send: `call` answers one of those two shapes, and an error
    /// is re-raised by the module's `'$self_send_failed'/2`.
    fn cell_self_send_case_doc(
        &mut self,
        call: Document<'static>,
        selector_atom: &str,
    ) -> Document<'static> {
        self.uses_self_send_failed = true;
        let value_var = self.fresh_var("CellValue");
        let failed_var = self.fresh_var("CellFailed");
        let failed = self.annotate_current_send_call(form::apply(
            leaf::fname(SELF_SEND_FAILED, 2),
            [leaf::atom(selector_atom), leaf::var(failed_var.clone())],
        ));
        let layout = form::Layout::Flat;
        form::case_of(
            call,
            [
                form::clause(
                    [form::tuple([
                        leaf::atom("ok"),
                        leaf::var(value_var.clone()),
                    ])],
                    None,
                    leaf::var(value_var),
                    layout,
                ),
                form::clause([leaf::var(failed_var)], None, failed, layout),
            ],
            layout,
        )
    }

    /// BT-7056: the error path of every cell-mode self-send of the module being
    /// generated, once per module; empty when it has no such send.
    ///
    /// ```text
    /// '$self_send_failed'/2 = fun (Selector, Answer) ->
    ///   case Answer of
    ///     <{'error', Type, Reason, Raw}> when 'true' ->
    ///       let Built = primop 'build_stacktrace'(Raw) in
    ///       let Class = call 'beamtalk_actor':'lookup_class'(call 'erlang':'self'()) in
    ///       call 'beamtalk_exception_handler':'reraise'(Type, Reason, Built, ~{'selector' => Selector, 'class' => Class}~)
    ///     <Other> when 'true' -> call 'erlang':'error'({'case_clause', Other})
    ///   end
    /// ```
    ///
    /// It is generated, not a function of the runtime, because the raw trace of a
    /// caught exception is opaque to Erlang code: only the primop turns it into
    /// frames. The re-raise is a tail call, so the function leaves no frame of
    /// its own in a trace.
    pub(in crate::core_erlang) fn take_self_send_failed_function(&mut self) -> Document<'static> {
        if !std::mem::take(&mut self.uses_self_send_failed) {
            return Document::Nil;
        }
        let layout = form::Layout::Flat;
        let reraise = form::call(
            "beamtalk_exception_handler",
            "reraise",
            [
                leaf::var("Type"),
                leaf::var("Reason"),
                leaf::var("Built"),
                form::map_literal([
                    (leaf::atom("selector"), leaf::var("Selector")),
                    (leaf::atom("class"), leaf::var("Class")),
                ]),
            ],
        );
        let raise_clause = form::clause(
            [form::tuple([
                leaf::atom("error"),
                leaf::var("Type"),
                leaf::var("Reason"),
                leaf::var("Raw"),
            ])],
            None,
            form::let_in(
                leaf::var("Built"),
                form::primop("build_stacktrace", [leaf::var("Raw")]),
                form::let_in(
                    leaf::var("Class"),
                    form::call(
                        "beamtalk_actor",
                        "lookup_class",
                        [form::call("erlang", "self", [])],
                    ),
                    reraise,
                    layout,
                ),
                layout,
            ),
            layout,
        );
        docvec![
            "\n",
            leaf::fname(SELF_SEND_FAILED, 2),
            " = fun (Selector, Answer) ->\n    ",
            form::case_of(
                leaf::var("Answer"),
                [
                    raise_clause,
                    Self::case_clause_fallback_clause("Other".to_string()),
                ],
                layout,
            ),
            "\n",
        ]
    }

    /// BT-5994: a `self` send from a cell-mode method body of a **sealed** actor,
    /// bound statically, as the threaded lowering bound it (BT-3666 context).
    ///
    /// A sealed class cannot be subclassed, so `self` is the compiling class: a
    /// selector the class defines calls its standalone `__sealed_<selector>/N`
    /// directly; an inherited one calls `dispatch/4` on the compiling module.
    /// Neither goes through `self_dispatch_cell/3`'s `safe_dispatch/3` or its
    /// run-time `'__class_mod__'` lookup. The cell stays the one home of the
    /// fields: the callee runs against the cell as it stands (`take/0`, which it
    /// stores on entry), answers its state, and the answer is stored back
    /// (`sealed_self_reply/2`); a raise keeps the callee's writes in the cell, as
    /// `self_dispatch_cell/3` does, and is re-raised by the same shared case with
    /// the `'selector'`/`'class'` breadcrumb. A `^` unwinding the callee is
    /// re-raised unchanged.
    ///
    /// ```text
    /// let A1 = <arg1> in …            %% arguments first, outside the try
    /// let St = call 'beamtalk_actor_state':'take'() in
    /// case try call 'm':'__sealed_sel'(Args…, Self, St)       %% or 'dispatch'('sel', [Args], Self, St)
    ///      of <Reply> -> {'ok', call 'beamtalk_actor_send':'sealed_self_reply'('sel', Reply)}
    ///      catch <T, E, Raw> -> case {T, E} of
    ///          <{'throw', {'$bt_nlr', _, _, _}}> -> primop 'raw_raise'(T, E, Raw)
    ///          <_> -> {'error', T, E, Raw} end
    /// of <{'ok', V}> -> V  <{'error', …}> -> …reraise… end
    /// ```
    #[allow(clippy::too_many_lines)] // one Core Erlang shape: bind, take, try/catch, answer
    pub(in crate::core_erlang) fn cell_sealed_self_send_doc(
        &mut self,
        receiver: Document<'static>,
        selector_name: &str,
        args: Vec<Document<'static>>,
    ) -> Document<'static> {
        let state_var = self.fresh_var("CellSealedState");
        let reply_var = self.fresh_var("CellSealedReply");
        let type_var = self.fresh_var("CellSealedType");
        let reason_var = self.fresh_var("CellSealedReason");
        let raw_var = self.fresh_var("CellSealedRaw");
        let nlr_fields = [
            self.fresh_var("CellSealedNlrTok"),
            self.fresh_var("CellSealedNlrVal"),
            self.fresh_var("CellSealedNlrSt"),
        ];
        let arg_binds: Vec<(String, Document<'static>)> = args
            .into_iter()
            .map(|doc| (self.fresh_var("CellSealedArg"), doc))
            .collect();
        let args: Vec<Document<'static>> = arg_binds
            .iter()
            .map(|(var, _)| leaf::var(var.clone()))
            .collect();
        let module = self.module_name.clone();
        let self_arg = receiver;
        let direct = if self.sealed_method_selectors().contains(selector_name) {
            let mut call_args = args;
            call_args.push(self_arg);
            call_args.push(leaf::var(state_var.clone()));
            form::call(
                module,
                crate::core_erlang::selector_mangler::sealed_fn_name(selector_name),
                call_args,
            )
        } else {
            form::call(
                module,
                "dispatch",
                [
                    leaf::atom(selector_name),
                    send_arg_list_doc(args),
                    self_arg,
                    leaf::var(state_var.clone()),
                ],
            )
        };
        let direct = self.annotate_current_send_call(direct);
        let layout = form::Layout::Flat;
        let nlr_clause = form::clause(
            [form::tuple([
                leaf::atom("throw"),
                form::tuple([
                    leaf::atom(sentinel_tags::NLR),
                    leaf::var(nlr_fields[0].clone()),
                    leaf::var(nlr_fields[1].clone()),
                    leaf::var(nlr_fields[2].clone()),
                ]),
            ])],
            None,
            form::primop(
                "raw_raise",
                [
                    leaf::var(type_var.clone()),
                    leaf::var(reason_var.clone()),
                    leaf::var(raw_var.clone()),
                ],
            ),
            layout,
        );
        let other_var = self.fresh_var("CellSealedOther");
        let error_clause = form::clause(
            [leaf::var(other_var)],
            None,
            form::tuple([
                leaf::atom("error"),
                leaf::var(type_var.clone()),
                leaf::var(reason_var.clone()),
                leaf::var(raw_var.clone()),
            ]),
            layout,
        );
        let handler = form::case_of(
            form::tuple([leaf::var(type_var.clone()), leaf::var(reason_var.clone())]),
            [nlr_clause, error_clause],
            layout,
        );
        let answered = form::try_of_catch(
            direct,
            [leaf::var(reply_var.clone())],
            form::tuple([
                leaf::atom("ok"),
                form::call(
                    "beamtalk_actor_send",
                    "sealed_self_reply",
                    [leaf::atom(selector_name), leaf::var(reply_var)],
                ),
            ]),
            [
                leaf::var(type_var),
                leaf::var(reason_var),
                leaf::var(raw_var),
            ],
            handler,
            layout,
        );
        let mut call = form::let_in(
            leaf::var(state_var),
            form::call("beamtalk_actor_state", "take", []),
            answered,
            layout,
        );
        // The arguments run before `take/0` and outside the `try`: an argument
        // that writes the cell (`self push: self pop`) is seen by the callee,
        // and a raise while evaluating one is not attributed to this send.
        for (arg_var, arg_doc) in arg_binds.into_iter().rev() {
            call = form::let_in(leaf::var(arg_var), arg_doc, call, layout);
        }
        self.cell_self_send_case_doc(call, selector_name)
    }
}
