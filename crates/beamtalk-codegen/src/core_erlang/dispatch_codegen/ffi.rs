// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Erlang interop sends.
//!
//! Lowers sends to the `Erlang` FFI proxy to direct `call 'module':'function'`
//! expressions, including the proved-direct and runtime-guarded forms.
//!
//! **DDD Context:** Compilation — Code Generation

use crate::core_erlang::exception_forms::{CatchVars, try_catch_doc};
use crate::core_erlang::sentinel_tags;
use crate::core_erlang::{CoreErlangGenerator, Result};

use beamtalk_cerl_doc::Document;
use beamtalk_cerl_doc::docvec;
use beamtalk_cerl_doc::form::{self, Layout};
use beamtalk_cerl_doc::leaf;
use beamtalk_core::ast::{Expression, MessageSelector};
use beamtalk_core::semantic_analysis::InferredType;
use beamtalk_core::semantic_analysis::type_checker::{
    FFI_ARG_RUNTIME_GUARDS, FFI_RAW_ARG_REJECT_GUARD, FfiArgKinds, NativeTypeRegistry,
    ffi_arg_is_block, ffi_arg_kinds, ffi_arg_passes_unchanged,
};

/// BT-4485: the Core Erlang guard that holds when every one of `args` passes
/// one of the FFI type table's [`FFI_ARG_RUNTIME_GUARDS`]. An argument whose
/// static type may be a `String`/`Binary` (BT-4759) or a `Dictionary`
/// (BT-4770) also passes the table's extra guard for it
/// ([`FfiArgKinds::extra_guards`]); a scalar-typed argument is checked exactly
/// as before. An argument of a raw-results module fails it only when it is a
/// fun (BT-7108).
fn ffi_arg_runtime_guard(args: &[(String, FfiArgGuard)]) -> Document<'static> {
    let bif_test =
        |bif: &'static str, name: &str| form::call("erlang", bif, [leaf::var(name.to_string())]);
    args.iter()
        .map(|(name, guard)| {
            let kinds = match guard {
                FfiArgGuard::Accept(kinds) => kinds,
                FfiArgGuard::RejectFun => {
                    return form::call("erlang", "not", [bif_test(FFI_RAW_ARG_REJECT_GUARD, name)]);
                }
            };
            let bifs = FFI_ARG_RUNTIME_GUARDS
                .iter()
                .copied()
                .chain(kinds.extra_guards());
            bifs.map(|bif| bif_test(bif, name))
                .reduce(|acc, test| docvec!["call 'erlang':'or'(", acc, ", ", test, ")"])
                .unwrap_or(Document::Str("'true'"))
        })
        .reduce(|acc, test| docvec!["call 'erlang':'and'(", acc, ", ", test, ")"])
        .unwrap_or(Document::Str("'true'"))
}

/// What a proved direct FFI call does with the value the function hands back.
#[derive(Clone, Copy, PartialEq, Eq)]
enum FfiResultForm {
    /// The spec proves that nothing needs to be done (BT-4485), and the value is
    /// checked, as the module may be another version by the time of the call
    /// ([`CoreErlangGenerator::unchanged_result_doc`], BT-7296).
    Unchanged,
    /// A stock-mode `{ok, V}` / `ok` spec: the call site builds the `Result`
    /// ([`CoreErlangGenerator::inline_result_doc`], BT-4762).
    InlineResult,
    /// Any value of a raw-results module: only a class object of an earlier
    /// release is rewritten ([`CoreErlangGenerator::raw_result_doc`], BT-7108).
    Raw,
}

/// How a proved direct FFI call checks its arguments at run time.
#[derive(Clone)]
enum FfiArgGuard {
    /// The argument has a proved type: one of the table's guards accepts it.
    Accept(FfiArgKinds),
    /// The argument of a raw-results module: anything but
    /// [`FFI_RAW_ARG_REJECT_GUARD`] (BT-7108).
    RejectFun,
}

/// What the shared FFI proof table says about a direct call of
/// `module:function/arity` (BT-4485, BT-4762, BT-7108): what to do with its
/// result, and whether the module takes any argument but a block (`true`, a
/// raw-results module) or only arguments of proved types. `None` when the call
/// must keep the proxy. The one rule shared by inline sends and `self
/// delegate` bodies.
struct FfiProof {
    result: FfiResultForm,
    raw_args: bool,
}

fn ffi_proof(
    registry: &NativeTypeRegistry,
    module: &str,
    function: &str,
    arity: u8,
) -> Option<FfiProof> {
    // A function the specs don't name may be missing: the proxy reports it.
    let raw_args =
        registry.returns_raw_results(module) && registry.lookup(module, function, arity).is_some();
    let result = if registry.proves_no_result_coercion(module, function, arity) {
        FfiResultForm::Unchanged
    } else if raw_args {
        FfiResultForm::Raw
    } else if crate::core_erlang::util::ffi_coercion_mode(module) == "stock"
        && registry.proves_inline_result(module, function, arity)
    {
        FfiResultForm::InlineResult
    } else {
        return None;
    };
    Some(FfiProof { result, raw_args })
}

impl FfiProof {
    /// The run-time check an argument of static type `ty` needs for the direct
    /// call, or `None` when such an argument keeps the proxy.
    fn arg_guard(&self, ty: Option<&InferredType>) -> Option<FfiArgGuard> {
        if self.raw_args {
            return (!ty.is_some_and(ffi_arg_is_block)).then_some(FfiArgGuard::RejectFun);
        }
        ty.filter(|ty| ffi_arg_passes_unchanged(ty))
            .map(|ty| FfiArgGuard::Accept(ffi_arg_kinds(ty)))
    }
}

impl CoreErlangGenerator {
    /// ADR 0028: Handles `Erlang` class reference for BEAM interop.
    ///
    /// Two cases are handled:
    ///
    /// 1. **Direct call optimization (ADR 0028 Phase 4):** When the
    ///    receiver is `MessageSend(ClassReference("Erlang"), Unary(module))` and
    ///    the outer selector is a function call, emits a direct BEAM call:
    ///    ```erlang
    ///    call 'lists':'reverse'(Xs)
    ///    ```
    ///    This eliminates proxy map allocation entirely.
    ///
    /// 2. **Proxy construction:** When the receiver is
    ///    `ClassReference("Erlang")` and the message is a unary module name,
    ///    generates an inline `ErlangModule` proxy map:
    ///    ```erlang
    ///    ~{'$beamtalk_class' => 'ErlangModule', 'module' => 'lists'}~
    ///    ```
    ///    This fallback handles `proxy := Erlang lists` (standalone proxy).
    ///
    /// Standard class-protocol selectors (e.g. `class`, `new`, `superclass`)
    /// fall through to normal class dispatch so that `Erlang class` returns the
    /// metaclass rather than a proxy for module `'class'`.
    ///
    /// FFI receiver recognition (the class-protocol filter, the
    /// package-qualification check, and parenthesized-receiver peeling) is
    /// centralized in [`beamtalk_core::ffi_receiver`] — this is the only place those
    /// rules are implemented.
    pub(super) fn try_handle_erlang_interop(
        &mut self,
        receiver: &Expression,
        selector: &MessageSelector,
        arguments: &[Expression],
    ) -> Result<Option<Document<'static>>> {
        // Direct call optimization — `Erlang lists reverse: xs` (and the
        // parenthesized `(Erlang lists) reverse: xs`) → `call 'lists':'reverse'(Xs)`
        // with no proxy map allocation. Only when the module name is a
        // compile-time literal (ClassReference path).
        if let Some(module_name) = beamtalk_core::ffi_receiver::erlang_module_of_receiver(receiver)
        {
            return self.generate_direct_erlang_call(module_name, selector, arguments);
        }

        // Proxy construction — `Erlang lists` → inline proxy map
        if let Expression::ClassReference { name, package, .. } = receiver {
            if package.is_some() || name.name != "Erlang" {
                return Ok(None);
            }
            match selector {
                MessageSelector::Unary(module_name)
                    if !beamtalk_core::ffi_receiver::is_class_protocol_selector(module_name) =>
                {
                    let doc = form::map_literal([
                        (
                            leaf::atom(sentinel_tags::CLASS_TAG),
                            leaf::atom("ErlangModule"),
                        ),
                        (leaf::atom("module"), leaf::atom(module_name.clone())),
                    ]);
                    Ok(Some(doc))
                }
                _ => {
                    // Keyword/binary on Erlang class itself, or a class-protocol
                    // selector, falls through to normal class dispatch.
                    Ok(None)
                }
            }
        } else {
            Ok(None)
        }
    }

    /// Generates a proxy-routed call for Erlang interop.
    ///
    /// Converts Beamtalk selectors to Erlang function names and routes through
    /// `beamtalk_erlang_proxy:direct_call/4` for automatic binary→charlist coercion:
    /// - Unary: `node` → `call 'beamtalk_erlang_proxy':'direct_call'('erlang', 'node', [], 'stock')` (zero-arg)
    /// - Keyword single: `reverse:` → `call 'beamtalk_erlang_proxy':'direct_call'('lists', 'reverse', [Xs], 'stock')`
    /// - Keyword multi: `seq:with:` → `call 'beamtalk_erlang_proxy':'direct_call'('lists', 'seq', [1, 10], 'stock')`
    ///
    /// The trailing mode atom is the `stock`/`beamtalk` coercion mode,
    /// precomputed from the statically-known module (BT-4153).
    ///
    /// Returns `None` for selectors that are Object/ProtoObject protocol methods
    /// (e.g. `printString`, `asString`) — these must go through runtime dispatch
    /// so the proxy's inherited protocol methods are called, not a non-existent
    /// Erlang function.
    ///
    /// Block literal arguments are generated by
    /// [`Self::generate_erlang_interop_block`]: always Tier 1, since a block
    /// that writes a captured local is a compile error (ADR 0133, BT-3917).
    fn generate_direct_erlang_call(
        &mut self,
        module_name: &str,
        selector: &MessageSelector,
        arguments: &[Expression],
    ) -> Result<Option<Document<'static>>> {
        /// Object protocol selectors that must NOT be optimized as direct Erlang
        /// calls. These are inherited from ProtoObject/Object and handled by
        /// runtime dispatch. Selectors already handled as compiler intrinsics
        /// (class, isNil, notNil, hash, yourself, respondsTo:, error:) never
        /// reach here — they're intercepted earlier in the dispatch chain.
        const OBJECT_PROTOCOL_SELECTORS: &[&str] = &["printString", "asString", "inspect"];

        match selector {
            MessageSelector::Unary(function_name) => {
                if OBJECT_PROTOCOL_SELECTORS.contains(&function_name.as_str()) {
                    return Ok(None);
                }
                if let Some(doc) = self.proved_direct_ffi_call(module_name, function_name, &[])? {
                    return Ok(Some(doc));
                }
                // Route zero-arg calls through proxy (consistent with keyword sends).
                // `Erlang erlang node` → `call 'beamtalk_erlang_proxy':'direct_call'('erlang', 'node', [], 'stock')`
                let mode = crate::core_erlang::util::ffi_coercion_mode(module_name);
                let doc = docvec![
                    "call 'beamtalk_erlang_proxy':'direct_call'(",
                    leaf::atom(module_name.to_string()),
                    ", ",
                    leaf::atom(function_name.to_string()),
                    ", [], ",
                    leaf::atom(mode),
                    ")"
                ];
                Ok(Some(doc))
            }
            MessageSelector::Keyword(parts) => {
                // Extract function name from first keyword (before the colon)
                let function_name = parts[0].keyword.trim_end_matches(':');

                if let Some(doc) =
                    self.proved_direct_ffi_call(module_name, function_name, arguments)?
                {
                    return Ok(Some(doc));
                }

                // Process arguments individually so Block arguments can be
                // generated as Tier 1 funs (generate_erlang_interop_block) before crossing the
                // Erlang boundary. Non-block arguments pass through unchanged.
                let mut preamble_docs: Vec<Document<'static>> = Vec::new();
                let mut arg_parts: Vec<Document<'static>> = Vec::with_capacity(arguments.len());
                // BT-4296: the arguments land in a list, which erlc evaluates
                // last-first, so every argument before the last one that may
                // run code is bound to a temp in source order.
                let arg_exprs: Vec<&Expression> = arguments.iter().collect();
                let racing_last = self.last_racing_operand(&arg_exprs);

                for (i, arg) in arguments.iter().enumerate() {
                    if i > 0 {
                        arg_parts.push(Document::Str(", "));
                    }
                    if let Some(block) = Self::extract_block_literal(arg) {
                        let wrapped_doc = self.generate_erlang_interop_block(block)?;
                        // Bind the wrapper to a temp var to avoid repeating complex exprs.
                        let wrapper_var = self.fresh_temp_var("ErlWrapper");
                        preamble_docs.push(docvec![
                            "let ",
                            leaf::var(wrapper_var.clone()),
                            " = ",
                            wrapped_doc,
                            " in "
                        ]);
                        arg_parts.push(leaf::var(wrapper_var));
                    } else if racing_last.is_some_and(|last| i < last)
                        && !Self::is_trivial_subexpr(arg)
                    {
                        let doc = self.expression_doc(arg)?;
                        let (binding, var) = self.bind_subexpr_to_temp("ErlArg", doc);
                        preamble_docs.push(binding);
                        arg_parts.push(leaf::var(var));
                    } else {
                        arg_parts.push(self.expression_doc(arg)?);
                    }
                }

                // Route through beamtalk_erlang_proxy:direct_call/4 to
                // enable binary→charlist coercion for functions like os:cmd/1.
                // Args are wrapped in a list: call 'proxy':'direct_call'('M','F',[args],Mode)
                let mode = crate::core_erlang::util::ffi_coercion_mode(module_name);
                let call_doc = docvec![
                    "call 'beamtalk_erlang_proxy':'direct_call'(",
                    leaf::atom(module_name.to_string()),
                    ", ",
                    leaf::atom(function_name.to_string()),
                    ", [",
                    Document::Vec(arg_parts),
                    "], ",
                    leaf::atom(mode),
                    ")"
                ];

                let doc = if preamble_docs.is_empty() {
                    call_doc
                } else {
                    docvec![Document::Vec(preamble_docs), call_doc]
                };

                Ok(Some(doc))
            }
            MessageSelector::Binary(_) => {
                // Binary operators on Erlang module proxy — fall through to runtime
                Ok(None)
            }
        }
    }

    /// BT-4485: the direct remote call for an inline FFI send whose result the
    /// imported spec proves needs no coercion and whose arguments are proved
    /// to reach the callee unchanged — `None` keeps the proxy.
    ///
    /// A module that returns raw results
    /// ([`NativeTypeRegistry::returns_raw_results`], BT-7108) needs neither
    /// proof: its result is handed back as is ([`Self::raw_result_doc`]) and
    /// every argument reaches it untouched; only a block keeps the proxy.
    ///
    /// [`NativeTypeRegistry::returns_raw_results`]: beamtalk_core::semantic_analysis::type_checker::NativeTypeRegistry::returns_raw_results
    ///
    /// Otherwise, both proofs are the FFI type table's
    /// ([`NativeTypeRegistry::proves_no_result_coercion`] and
    /// [`ffi_arg_passes_unchanged`] on each argument's checked type); this
    /// only asks them. Static types are not enforced at run time, so each
    /// argument is also checked with the table's
    /// [`FFI_ARG_RUNTIME_GUARDS`] and the call falls back to
    /// `direct_call/4` when one fails. The call keeps the proxy's error
    /// translation: a raise is handed, with the arguments and the call
    /// site's frame (read only on that path), to
    /// `beamtalk_erlang_proxy:ffi_call_raised/8`, which runs the same
    /// classifier (and `badarg` charlist retry) as `direct_call/4`.
    /// Arguments are bound before the `try`, so a raise while evaluating one
    /// is not translated, as on the proxy path.
    ///
    /// ```text
    /// let <A1> = <arg1> in
    /// case <> of
    ///   <> when is_number(A1) or is_atom(A1) or is_pid(A1) ->
    ///     try <call 'M':'F'(A1), its result checked: `unchanged_result_doc`>
    ///     of <R> -> R
    ///     catch <C, E, Raw> ->
    ///       let S = primop 'build_stacktrace'(Raw) in
    ///       let Site = call 'erlang':'process_info'(self(), 'current_stacktrace') in
    ///       call 'beamtalk_erlang_proxy':'ffi_call_raised'(C, E, S, 'M', 'F', [A1], Mode, Site)
    ///       (a `String`/`Binary`-typed argument adds `is_binary` to its guard, a
    ///       `Dictionary`-typed one `is_map` (BT-4770))
    ///   <> when 'true' -> call 'beamtalk_erlang_proxy':'direct_call'('M', 'F', [A1], Mode)
    /// end
    /// ```
    ///
    /// [`NativeTypeRegistry::proves_no_result_coercion`]: beamtalk_core::semantic_analysis::type_checker::NativeTypeRegistry::proves_no_result_coercion
    /// [`ffi_arg_passes_unchanged`]: beamtalk_core::semantic_analysis::type_checker::ffi_arg_passes_unchanged
    /// [`FFI_ARG_RUNTIME_GUARDS`]: beamtalk_core::semantic_analysis::type_checker::FFI_ARG_RUNTIME_GUARDS
    fn proved_direct_ffi_call(
        &mut self,
        module_name: &str,
        function_name: &str,
        arguments: &[Expression],
    ) -> Result<Option<Document<'static>>> {
        let Some(registry) = self.native_type_registry.as_ref() else {
            return Ok(None);
        };
        let Ok(arity) = u8::try_from(arguments.len()) else {
            return Ok(None);
        };
        let Some(proof) = ffi_proof(registry, module_name, function_name, arity) else {
            return Ok(None);
        };
        let Some(guards) = arguments
            .iter()
            .map(|arg| {
                // A block literal is compiled for the Erlang side on the proxy path.
                if Self::extract_block_literal(arg).is_some() {
                    return None;
                }
                proof.arg_guard(self.type_map.get(arg.span()))
            })
            .collect::<Option<Vec<FfiArgGuard>>>()
        else {
            return Ok(None);
        };

        let mut bindings: Vec<Document<'static>> = Vec::with_capacity(arguments.len());
        let mut arg_names: Vec<(String, FfiArgGuard)> = Vec::with_capacity(arguments.len());
        for (arg, guard) in arguments.iter().zip(guards) {
            let var = self.fresh_temp_var("FfiArg");
            bindings.push(docvec![
                "let ",
                leaf::var(var.clone()),
                " = ",
                self.expression_doc(arg)?,
                " in "
            ]);
            arg_names.push((var, guard));
        }
        Ok(Some(docvec![
            Document::Vec(bindings),
            self.guarded_direct_ffi_doc(module_name, function_name, &arg_names, None, proof.result),
        ]))
    }

    /// BT-4765: a `self delegate` body on a `native:` class — the call
    /// `native_call/5` would make — as a direct remote call when the backing
    /// function's spec proves the result needs no coercion and every argument
    /// (the receiver included, for an instance method) is proved to reach it
    /// unchanged, by the same table as [`Self::proved_direct_ffi_call`]. `None`
    /// keeps `native_call/5`.
    ///
    /// `arg_vars` are the method's parameter variables (the receiver first for
    /// an instance method) and `arg_types` their declared types, one each; an
    /// untyped parameter proves nothing. The call carries the `{Class,
    /// Selector}` context the proxy would, so a raise reads `Class>>selector`,
    /// and the guard's fallback is the `native_call/5` the delegate emitted
    /// before.
    pub(in crate::core_erlang) fn proved_native_delegate_call(
        &mut self,
        backing_module: &str,
        class_name: &str,
        selector: &MessageSelector,
        arg_vars: &[String],
        arg_types: &[Option<InferredType>],
    ) -> Option<Document<'static>> {
        debug_assert_eq!(arg_vars.len(), arg_types.len());
        let registry = self.native_type_registry.as_ref()?;
        let arity = u8::try_from(arg_vars.len()).ok()?;
        let function_name = selector.leading_word();
        // BT-4770: a spec that states an `{ok, V}` / `ok` / `{error, R}` return
        // lets a delegate build the `Result` at the call site too.
        let proof = ffi_proof(registry, backing_module, function_name, arity)?;
        let args = arg_vars
            .iter()
            .zip(arg_types)
            .map(|(var, ty)| Some((var.clone(), proof.arg_guard(ty.as_ref())?)))
            .collect::<Option<Vec<(String, FfiArgGuard)>>>()?;
        Some(self.guarded_direct_ffi_doc(
            backing_module,
            function_name,
            &args,
            Some((class_name, selector.name().as_ref())),
            proof.result,
        ))
    }

    /// The direct call of a proved FFI call: each of `args` (a bound variable
    /// and the check it needs, [`FfiArgGuard`]) is checked at run time, and anything else takes the proxy — `direct_call/4` for
    /// an inline send, `native_call/5` when `context` (a delegate's `{Class,
    /// Selector}`) is given.
    fn guarded_direct_ffi_doc(
        &mut self,
        module_name: &str,
        function_name: &str,
        args: &[(String, FfiArgGuard)],
        context: Option<(&str, &str)>,
        result_form: FfiResultForm,
    ) -> Document<'static> {
        let arg_vars: Vec<Document<'static>> = args
            .iter()
            .enumerate()
            .flat_map(|(i, (var, _))| {
                let sep = (i > 0).then_some(Document::Str(", "));
                sep.into_iter().chain([leaf::var(var.clone())])
            })
            .collect();
        let module_atom = leaf::atom(module_name.to_string());
        let function_atom = leaf::atom(function_name.to_string());
        let mode_atom = leaf::atom(crate::core_erlang::util::ffi_coercion_mode(module_name));
        let context_doc = context.map(|(class, selector)| {
            docvec![
                "{",
                leaf::atom(class.to_string()),
                ", ",
                leaf::atom(selector.to_string()),
                "}"
            ]
        });
        let direct = self.ffi_try_direct_doc(
            &module_atom,
            &function_atom,
            &mode_atom,
            &arg_vars,
            context_doc.as_ref(),
            result_form,
        );
        if args.is_empty() {
            return direct;
        }
        // Static types are not enforced at run time: check each argument with
        // the table's runtime guards and keep the proxy for anything else.
        let guard = ffi_arg_runtime_guard(args);
        // BT-6410: the proxy fallback carries the send's line as well; a
        // guard that fails at run time must not drop the frame's line.
        let fallback = match &context_doc {
            None => docvec![
                "call 'beamtalk_erlang_proxy':'direct_call'(",
                module_atom,
                ", ",
                function_atom,
                ", [",
                Document::Vec(arg_vars),
                "], ",
                mode_atom,
                ")"
            ],
            Some(context) => docvec![
                "call 'beamtalk_erlang_proxy':'native_call'(",
                module_atom,
                ", ",
                function_atom,
                ", [",
                Document::Vec(arg_vars),
                "], ",
                context.clone(),
                ", ",
                mode_atom,
                ")"
            ],
        };
        let fallback = self.annotate_current_send_call(fallback);
        docvec![
            "case <> of <> when ",
            guard,
            " -> ",
            direct,
            " <> when 'true' -> ",
            fallback,
            " end",
        ]
    }

    /// The `try` of a direct FFI call (see [`Self::proved_direct_ffi_call`]):
    /// the remote call, and on any exception the hand-off to
    /// `beamtalk_erlang_proxy:ffi_call_raised/8` (`/9` with a delegate's
    /// context) with the built stacktrace and the call site's frame.
    #[allow(clippy::too_many_arguments)] // the call's atoms and arguments plus its optional shapes
    fn ffi_try_direct_doc(
        &mut self,
        module_atom: &Document<'static>,
        function_atom: &Document<'static>,
        mode_atom: &Document<'static>,
        arg_vars: &[Document<'static>],
        context: Option<&Document<'static>>,
        result_form: FfiResultForm,
    ) -> Document<'static> {
        let result_var = self.fresh_temp_var("FfiRes");
        let cls_var = self.fresh_temp_var("FfiCls");
        let err_var = self.fresh_temp_var("FfiErr");
        let stk_var = self.fresh_temp_var("FfiStk");
        let built_var = self.fresh_temp_var("FfiBuiltStk");
        let self_var = self.fresh_temp_var("FfiSelf");
        let site_var = self.fresh_temp_var("FfiSite");
        let catch = CatchVars {
            class: leaf::var(cls_var.clone()),
            reason: leaf::var(err_var.clone()),
            stack: leaf::var(stk_var.clone()),
        };
        let mut raised_args = vec![
            leaf::var(cls_var),
            leaf::var(err_var),
            leaf::var(built_var.clone()),
            module_atom.clone(),
            function_atom.clone(),
            docvec!["[", Document::Vec(arg_vars.to_vec()), "]"],
            mode_atom.clone(),
            leaf::var(site_var.clone()),
        ];
        // `/8` without a context; `/9` adds the `{Class, Selector}` context of
        // a delegate (BT-4765).
        raised_args.extend(context.cloned());
        // BT-6410: an error raised below `ffi_call_raised` (the badarg retry
        // fails inside it) names the method's frame by this call's location, so
        // the call carries the send's line itself (BT-4356), as the proxy
        // form's `direct_call` does. Bare, the frame answered no line.
        let raised = self.annotate_current_send_call(form::call(
            "beamtalk_erlang_proxy",
            "ffi_call_raised",
            raised_args,
        ));
        let handler = form::let_in(
            leaf::var(built_var),
            form::primop("build_stacktrace", [leaf::var(stk_var)]),
            form::let_in(
                leaf::var(self_var.clone()),
                form::call("erlang", "self", []),
                form::let_in(
                    leaf::var(site_var),
                    form::call(
                        "erlang",
                        "process_info",
                        [leaf::var(self_var), leaf::atom("current_stacktrace")],
                    ),
                    raised,
                    Layout::Flat,
                ),
                Layout::Flat,
            ),
            Layout::Flat,
        );
        let remote_call = form::call_atoms(
            module_atom.clone(),
            function_atom.clone(),
            [Document::Vec(arg_vars.to_vec())],
        );
        // BT-4762: the `Result` is built inside the `try`, as the proxy's
        // `apply_with_coercion/6` coerces inside its own.
        let call_expr = match result_form {
            FfiResultForm::Unchanged => {
                let raw_var = self.fresh_temp_var("FfiRaw");
                Self::unchanged_result_doc(&raw_var, remote_call, module_atom, mode_atom)
            }
            FfiResultForm::InlineResult => {
                let vars = [
                    self.fresh_temp_var("FfiRaw"),
                    self.fresh_temp_var("FfiPayload"),
                    self.fresh_temp_var("FfiOther"),
                ];
                Self::inline_result_doc(&vars, remote_call, module_atom, mode_atom)
            }
            FfiResultForm::Raw => {
                let raw_var = self.fresh_temp_var("FfiRaw");
                let other_var = self.fresh_temp_var("FfiOther");
                let elements = std::array::from_fn(|_| self.fresh_temp_var("FfiElem"));
                Self::raw_result_doc(&raw_var, &other_var, elements, remote_call)
            }
        };
        try_catch_doc(
            call_expr,
            leaf::var(result_var),
            catch,
            handler,
            Layout::Flat,
        )
    }

    /// BT-7296: the call of a function whose spec says that its result needs no
    /// coercion.
    ///
    /// ```text
    /// let <Raw> = call 'M':'F'(Args) in
    /// case <> of
    ///   <> when is_tuple(Raw) or is_list(Raw) or Raw =:= 'ok' or Raw =:= 'error' ->
    ///     call 'beamtalk_erlang_proxy':'coerce_ffi_result'('M', Raw, Mode)
    ///   <> when 'true' -> Raw
    /// end
    /// ```
    ///
    /// The spec is the one of the module as it was when this call was compiled.
    /// A hot load can replace the module without this code: a function that
    /// answered an `Integer` then answers `{ok, V}`, and must give a `Result`. So
    /// a value of a shape that `coerce_ffi_result/3` may change goes there,
    /// already returned, and every other one skips it.
    fn unchanged_result_doc(
        raw_var: &str,
        remote_call: Document<'static>,
        module_atom: &Document<'static>,
        mode_atom: &Document<'static>,
    ) -> Document<'static> {
        let raw = || leaf::var(raw_var.to_string());
        let may_change = [
            form::call("erlang", "is_tuple", [raw()]),
            form::call("erlang", "is_list", [raw()]),
            form::call("erlang", "=:=", [raw(), leaf::atom("ok")]),
            form::call("erlang", "=:=", [raw(), leaf::atom("error")]),
        ]
        .into_iter()
        .reduce(|acc, test| form::call("erlang", "or", [acc, test]));
        let clauses = [
            form::clause(
                [],
                may_change,
                form::call(
                    "beamtalk_erlang_proxy",
                    "coerce_ffi_result",
                    [module_atom.clone(), raw(), mode_atom.clone()],
                ),
                Layout::Flat,
            ),
            form::clause([], None, raw(), Layout::Flat),
        ];
        form::let_in(
            raw(),
            remote_call,
            form::case_of(Document::Str("<>"), clauses, Layout::Flat),
            Layout::Flat,
        )
    }

    /// BT-7108: the call of a raw-results module's function whose spec does not
    /// say what comes back.
    ///
    /// ```text
    /// let <Raw> = call 'M':'F'(Args) in
    /// case Raw of
    ///   <{E1, E2, E3}> when 'true' -> call 'beamtalk_class_object':'normalise'(Raw)
    ///   <Other> when 'true' -> Other
    /// end
    /// ```
    ///
    /// `beamtalk_erlang_proxy:coerce_ffi_result/3` hands every value of such a
    /// module back as is but one: a class object with three elements, which a
    /// node on an earlier release may have sent and an `Ets` table or the
    /// process dictionary may hold. `normalise/1` owns that shape; the `case`
    /// only keeps every other value away from the call.
    fn raw_result_doc(
        raw_var: &str,
        other_var: &str,
        [e1, e2, e3]: [String; 3],
        remote_call: Document<'static>,
    ) -> Document<'static> {
        let raw = || leaf::var(raw_var.to_string());
        let other = || leaf::var(other_var.to_string());
        let clauses = [
            form::clause(
                [docvec![
                    "{",
                    leaf::var(e1),
                    ", ",
                    leaf::var(e2),
                    ", ",
                    leaf::var(e3),
                    "}"
                ]],
                None,
                form::call("beamtalk_class_object", "normalise", [raw()]),
                Layout::Flat,
            ),
            form::clause([other()], None, other(), Layout::Flat),
        ];
        form::let_in(
            raw(),
            remote_call,
            form::case_of(raw(), clauses, Layout::Flat),
            Layout::Flat,
        )
    }

    /// BT-4762: the call and the `Result` it builds, for a call whose spec
    /// states an `{ok, V}` / `ok` / `{error, R}` return (stock mode only).
    ///
    /// ```text
    /// let <Raw> = call 'M':'F'(Args) in
    /// case Raw of
    ///   <{'ok', V}> when not is_list(V) -> call 'beamtalk_result':'from_tagged_tuple'(Raw)
    ///   <{'error', R}> when not is_list(R) -> call 'beamtalk_result':'from_tagged_tuple'(Raw)
    ///   <'ok'> when 'true' -> call 'beamtalk_result':'from_tagged_tuple'({'ok', 'nil'})
    ///   <Other> when 'true' -> call 'beamtalk_erlang_proxy':'coerce_ffi_result'('M', Other, Mode)
    /// end
    /// ```
    ///
    /// The only coercion stock mode applies to the payload of an
    /// `{ok, _}` / `{error, _}` is the charlist-to-`String` conversion of a
    /// list, so a list payload (and every other shape, a bare `error`
    /// included) is handed — already returned, never re-called — to the proxy's
    /// own `coerce_ffi_result/3`. The built `Result` is
    /// `beamtalk_result:from_tagged_tuple/1`'s, the function the proxy ends in,
    /// so the error arm keeps its `ensure_wrapped`.
    fn inline_result_doc(
        [raw_var, payload, other]: &[String; 3],
        remote_call: Document<'static>,
        module_atom: &Document<'static>,
        mode_atom: &Document<'static>,
    ) -> Document<'static> {
        let raw = || leaf::var(raw_var.clone());
        let not_list = |var: &str| {
            form::call(
                "erlang",
                "not",
                [form::call(
                    "erlang",
                    "is_list",
                    [leaf::var(var.to_string())],
                )],
            )
        };
        let build =
            |arg: Document<'static>| form::call("beamtalk_result", "from_tagged_tuple", [arg]);
        let tagged =
            |tag: &str| docvec!["{", leaf::atom(tag), ", ", leaf::var(payload.clone()), "}"];
        let clauses = [
            form::clause(
                [tagged("ok")],
                Some(not_list(payload)),
                build(raw()),
                Layout::Flat,
            ),
            form::clause(
                [tagged("error")],
                Some(not_list(payload)),
                build(raw()),
                Layout::Flat,
            ),
            form::clause(
                [leaf::atom("ok")],
                None,
                build(docvec!["{", leaf::atom("ok"), ", ", leaf::atom("nil"), "}"]),
                Layout::Flat,
            ),
            form::clause(
                [leaf::var(other.clone())],
                None,
                form::call(
                    "beamtalk_erlang_proxy",
                    "coerce_ffi_result",
                    [module_atom.clone(), leaf::var(other), mode_atom.clone()],
                ),
                Layout::Flat,
            ),
        ];
        form::let_in(
            raw(),
            remote_call,
            form::case_of(raw(), clauses, Layout::Flat),
            Layout::Flat,
        )
    }
}
