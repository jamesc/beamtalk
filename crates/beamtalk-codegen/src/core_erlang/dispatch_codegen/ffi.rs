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
    FFI_ARG_RUNTIME_GUARDS, FfiArgKinds, NativeTypeRegistry, ffi_arg_kinds,
    ffi_arg_passes_unchanged,
};

/// BT-4485: the Core Erlang guard that holds when every one of `args` passes
/// one of the FFI type table's [`FFI_ARG_RUNTIME_GUARDS`]. An argument whose
/// static type may be a `String`/`Binary` (BT-4759) or a `Dictionary`
/// (BT-4770) also passes the table's extra guard for it
/// ([`FfiArgKinds::extra_guards`]); a scalar-typed argument is checked exactly
/// as before.
fn ffi_arg_runtime_guard(args: &[(String, ArgPass)], stock: bool) -> Document<'static> {
    args.iter()
        .map(|(name, pass)| {
            let kinds = match pass {
                ArgPass::Proved(kinds) => *kinds,
                ArgPass::Untyped if stock && spike() == Spike::Proposal => {
                    let is_tuple = form::call("erlang", "is_tuple", [leaf::var(name.clone())]);
                    return form::call("erlang", "not", [is_tuple]);
                }
                ArgPass::Untyped => return Document::Str("'true'"),
            };
            let bifs = FFI_ARG_RUNTIME_GUARDS
                .iter()
                .copied()
                .chain(kinds.extra_guards());
            bifs.map(|bif| {
                docvec![
                    "call 'erlang':",
                    leaf::atom(bif),
                    "(",
                    leaf::var(name.clone()),
                    ")"
                ]
            })
            .reduce(|acc, test| docvec!["call 'erlang':'or'(", acc, ", ", test, ")"])
            .unwrap_or(Document::Str("'true'"))
        })
        .reduce(|acc, test| docvec!["call 'erlang':'and'(", acc, ", ", test, ")"])
        .unwrap_or(Document::Str("'true'"))
}

/// What the shared FFI proof table says about `module:function/arity`'s result
/// (BT-4485, BT-4762): `None` when the call must keep the proxy, otherwise
/// whether the call builds the `Result` itself (`true`, a stock-mode `{ok, V}` /
/// `ok` spec) or needs no result coercion at all (`false`). The one rule shared
/// by an inline `Erlang module fn:` send and a `self delegate` body.
fn ffi_result_proof(
    registry: &NativeTypeRegistry,
    module: &str,
    function: &str,
    arity: u8,
) -> Option<bool> {
    if registry.proves_no_result_coercion(module, function, arity) {
        return Some(false);
    }
    (crate::core_erlang::util::ffi_coercion_mode(module) == "stock"
        && registry.proves_inline_result(module, function, arity))
    .then_some(true)
}

/// BT-4986 measurement spike, never to be merged: which unproved FFI calls skip
/// the proxy, from the `BT4986_SPIKE` environment variable of the compiling
/// process.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Spike {
    /// Codegen as on `main`.
    Off,
    /// The issue's proposal: the result is proved, the arguments need not be.
    /// Stock mode keeps the proxy for a tuple (it may be a tagged `String`).
    Proposal,
    /// The ceiling: every inline send and delegate is a direct call; arguments
    /// are unwrapped and the result is checked at the call site.
    All,
}

fn spike() -> Spike {
    match std::env::var("BT4986_SPIKE").as_deref() {
        Ok("proposal") => Spike::Proposal,
        Ok("all") => Spike::All,
        _ => Spike::Off,
    }
}

/// What a direct call does with the raw result.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum ResultShape {
    Raw,
    Inline,
    Coerce,
}

/// How a spike argument is let through: as proved on `main`, or untyped.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum ArgPass {
    Proved(FfiArgKinds),
    Untyped,
}

/// The spike's choice for one call: `None` keeps the proxy. `BT4986_LOG=1`
/// prints one line per call site with what `main`'s proofs say.
fn spike_shape(
    proof: Option<bool>,
    args: &[Option<InferredType>],
    what: &str,
) -> Option<ResultShape> {
    let args_ok = args
        .iter()
        .all(|t| t.as_ref().is_some_and(ffi_arg_passes_unchanged));
    if std::env::var_os("BT4986_LOG").is_some() {
        eprintln!(
            "BT4986 {what} result_proved={} args_proved={args_ok}",
            proof.is_some()
        );
    }
    let shape = proof.map(|inline| {
        if inline {
            ResultShape::Inline
        } else {
            ResultShape::Raw
        }
    });
    match spike() {
        Spike::Off => shape.filter(|_| args_ok),
        Spike::Proposal => shape,
        Spike::All => Some(shape.unwrap_or(ResultShape::Coerce)),
    }
}

fn arg_pass(ty: Option<&InferredType>) -> ArgPass {
    match ty {
        Some(t) if ffi_arg_passes_unchanged(t) => ArgPass::Proved(ffi_arg_kinds(t)),
        _ => ArgPass::Untyped,
    }
}

/// `case A of <{beamtalk_string, B}> -> B <O> -> O end`
fn unwrap_string_doc(arg: Document<'static>, b: String, o: String) -> Document<'static> {
    form::case_of(
        arg,
        [
            form::clause(
                [docvec![
                    "{",
                    leaf::atom("beamtalk_string"),
                    ", ",
                    leaf::var(b.clone()),
                    "}"
                ]],
                None,
                leaf::var(b),
                Layout::Flat,
            ),
            form::clause([leaf::var(o.clone())], None, leaf::var(o), Layout::Flat),
        ],
        Layout::Flat,
    )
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
    /// Both proofs are the FFI type table's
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
    ///     try call 'M':'F'(A1)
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
        let Ok(arity) = u8::try_from(arguments.len()) else {
            return Ok(None);
        };
        let proof = self
            .native_type_registry
            .as_ref()
            .and_then(|r| ffi_result_proof(r, module_name, function_name, arity));
        let arg_types: Vec<Option<InferredType>> = arguments
            .iter()
            .map(|arg| self.type_map.get(arg.span()).cloned())
            .collect();
        let what = format!("{module_name}:{function_name}/{arity} send");
        let Some(shape) = spike_shape(proof, &arg_types, &what) else {
            return Ok(None);
        };

        let mut bindings: Vec<Document<'static>> = Vec::with_capacity(arguments.len());
        let mut arg_names: Vec<(String, ArgPass)> = Vec::with_capacity(arguments.len());
        let unwrap = spike() == Spike::All
            && crate::core_erlang::util::ffi_coercion_mode(module_name) == "stock";
        for (arg, ty) in arguments.iter().zip(&arg_types) {
            let var = self.fresh_temp_var("FfiArg");
            let pass = arg_pass(ty.as_ref());
            let value = if let Some(block) = Self::extract_block_literal(arg) {
                self.generate_erlang_interop_block(block)?
            } else {
                self.expression_doc(arg)?
            };
            bindings.push(docvec![
                "let ",
                leaf::var(var.clone()),
                " = ",
                value,
                " in "
            ]);
            if unwrap && pass == ArgPass::Untyped {
                let bare = self.fresh_temp_var("FfiBare");
                let b = self.fresh_temp_var("FfiBin");
                let o = self.fresh_temp_var("FfiOther");
                bindings.push(docvec![
                    "let ",
                    leaf::var(bare.clone()),
                    " = ",
                    unwrap_string_doc(leaf::var(var), b, o),
                    " in "
                ]);
                arg_names.push((bare, pass));
            } else {
                arg_names.push((var, pass));
            }
        }
        Ok(Some(docvec![
            Document::Vec(bindings),
            self.guarded_direct_ffi_doc(module_name, function_name, &arg_names, None, shape),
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
        let arity = u8::try_from(arg_vars.len()).ok()?;
        let function_name = selector.leading_word();
        let proof = self
            .native_type_registry
            .as_ref()
            .and_then(|r| ffi_result_proof(r, backing_module, function_name, arity));
        let what = format!("{backing_module}:{function_name}/{arity} delegate");
        let shape = spike_shape(proof, arg_types, &what)?;
        let args: Vec<(String, ArgPass)> = arg_vars
            .iter()
            .zip(arg_types)
            .map(|(var, ty)| (var.clone(), arg_pass(ty.as_ref())))
            .collect();
        Some(self.guarded_direct_ffi_doc(
            backing_module,
            function_name,
            &args,
            Some((class_name, selector.name().as_ref())),
            shape,
        ))
    }

    /// The direct call of a proved FFI call: each of `args` (a bound variable
    /// and the extra guards its type needs, [`FfiArgKinds`]) is checked at run time with the
    /// table's guards, and anything else takes the proxy — `direct_call/4` for
    /// an inline send, `native_call/5` when `context` (a delegate's `{Class,
    /// Selector}`) is given.
    fn guarded_direct_ffi_doc(
        &mut self,
        module_name: &str,
        function_name: &str,
        args: &[(String, ArgPass)],
        context: Option<(&str, &str)>,
        shape: ResultShape,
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
            shape,
        );
        if args.is_empty()
            || (spike() == Spike::All && args.iter().any(|a| a.1 == ArgPass::Untyped))
        {
            return direct;
        }
        // Static types are not enforced at run time: check each argument with
        // the table's runtime guards and keep the proxy for anything else.
        let guard = ffi_arg_runtime_guard(
            args,
            crate::core_erlang::util::ffi_coercion_mode(module_name) == "stock",
        );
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
    #[allow(clippy::too_many_arguments, clippy::too_many_lines)] // the atoms, arguments and shapes (BT-4986 spike)
    fn ffi_try_direct_doc(
        &mut self,
        module_atom: &Document<'static>,
        function_atom: &Document<'static>,
        mode_atom: &Document<'static>,
        arg_vars: &[Document<'static>],
        context: Option<&Document<'static>>,
        shape: ResultShape,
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
        let call_expr = if shape == ResultShape::Coerce {
            let raw = self.fresh_temp_var("FfiRaw");
            let same = self.fresh_temp_var("FfiSame");
            let other = self.fresh_temp_var("FfiOther");
            let is = |bif: &'static str| form::call("erlang", bif, [leaf::var(same.clone())]);
            let ne = |atom: &'static str| {
                form::call("erlang", "=/=", [leaf::var(same.clone()), leaf::atom(atom)])
            };
            let both = |a, b| form::call("erlang", "and", [a, b]);
            let guard = ["is_map", "is_binary", "is_integer", "is_reference"]
                .into_iter()
                .map(is)
                .fold(both(is("is_atom"), both(ne("ok"), ne("error"))), |a, b| {
                    form::call("erlang", "or", [a, b])
                });
            form::let_in(
                leaf::var(raw.clone()),
                remote_call,
                form::case_of(
                    leaf::var(raw),
                    [
                        form::clause(
                            [leaf::var(same.clone())],
                            Some(guard),
                            leaf::var(same.clone()),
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
                    ],
                    Layout::Flat,
                ),
                Layout::Flat,
            )
        } else if shape == ResultShape::Inline {
            let vars = [
                self.fresh_temp_var("FfiRaw"),
                self.fresh_temp_var("FfiPayload"),
                self.fresh_temp_var("FfiOther"),
            ];
            Self::inline_result_doc(&vars, remote_call, module_atom, mode_atom)
        } else {
            remote_call
        };
        try_catch_doc(
            call_expr,
            leaf::var(result_var),
            catch,
            handler,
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
