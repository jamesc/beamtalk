// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-4485: an inline FFI call whose spec proves the result needs no
//! coercion, and whose arguments are proved to reach the callee unchanged,
//! compiles to a direct remote call wrapped in the proxy's error translation
//! (`beamtalk_erlang_proxy:ffi_call_raised/8`). Anything the FFI type table
//! cannot prove keeps `beamtalk_erlang_proxy:direct_call/4`.

use super::{assert_has, assert_lacks, codegen_named};
use beamtalk_core::semantic_analysis::type_checker::{
    FunctionSignature, NativeTypeRegistry, ParamType,
};
use beamtalk_core::semantic_analysis::{InferredType, TypeProvenance};

fn extracted(class_name: &str) -> InferredType {
    InferredType::Known {
        class_name: ecow::EcoString::from(class_name),
        type_args: vec![],
        provenance: TypeProvenance::Extracted,
    }
}

fn sig(name: &str, params: &[&str], ret: &str) -> FunctionSignature {
    FunctionSignature {
        name: name.to_string(),
        arity: u8::try_from(params.len()).expect("small arity"),
        params: params
            .iter()
            .map(|p| ParamType {
                keyword: None,
                type_: extracted(p),
            })
            .collect(),
        return_type: extracted(ret),
        provenance: TypeProvenance::Extracted,
        line: None,
        declared: None,
    }
}

/// A signature whose return type is a union, as the spec reader emits for
/// `binary()` (`String | Binary`) and `string()` (`String | List`).
fn sig_union(name: &str, params: &[&str], members: &[&str]) -> FunctionSignature {
    let mut s = sig(name, params, "Dynamic");
    s.return_type = InferredType::simple_union(members);
    s
}

/// A signature whose return type is the `Result(V, Exception)` the spec reader
/// emits for an `{ok, V}` / `ok` / `{error, R}` spec.
fn sig_result(name: &str, params: &[&str], value: &str) -> FunctionSignature {
    let mut s = sig(name, params, "Dynamic");
    s.return_type = InferredType::Known {
        class_name: ecow::EcoString::from("Result"),
        type_args: vec![
            // The spec reader maps an open type (a type variable, `any()`) to
            // the real `Dynamic`, not a class named "Dynamic".
            if value == "Dynamic" {
                InferredType::Dynamic(beamtalk_core::semantic_analysis::DynamicReason::DynamicSpec)
            } else {
                extracted(value)
            },
            extracted("Exception"),
        ],
        provenance: TypeProvenance::Extracted,
    };
    s
}

fn registry() -> NativeTypeRegistry {
    let mut registry = NativeTypeRegistry::new();
    registry.register_module(
        "erlang",
        vec![
            sig("monotonic_time", &[], "Integer"),
            sig("phash2", &["Dynamic"], "Integer"),
            sig("abs", &["Number"], "Number"),
            sig_union("integer_to_binary", &["Integer"], &["String", "Binary"]),
            sig_union("integer_to_list", &["Integer"], &["String", "List"]),
            sig("binary_to_integer", &["String"], "Integer"),
            sig("get", &["Dynamic"], "Dynamic"),
            sig("node", &[], "Symbol"),
            sig_result("find_int", &["Integer"], "Integer"),
            sig_result("find_bin", &["Integer"], "Binary"),
            sig_result("just_ok", &[], "Nil"),
            sig_result("find_list", &["Integer"], "List"),
            sig_result("find_dyn", &["Integer"], "Dynamic"),
            sig("map_size", &["Dictionary"], "Integer"),
            sig_result("find_map", &["Integer", "Dictionary"], "Dynamic"),
        ],
    );
    registry.register_module("beamtalk_process_ops", vec![sig("current", &[], "Pid")]);
    registry.register_module(
        "beamtalk_ops",
        vec![sig_result("find", &["Integer"], "Integer")],
    );
    registry.register_module(
        "beamtalk_raw_probe",
        vec![
            sig("beamtalk_ffi_raw_results", &[], "True"),
            sig("fetch", &["Dynamic"], "Dynamic"),
            sig("fetchOr", &["Dynamic", "Block"], "Dynamic"),
            sig("fresh", &[], "Reference"),
            sig("has", &["Dynamic"], "Boolean"),
        ],
    );
    registry.trust_all_modules();
    registry
}

fn compile_run_body(body: &str) -> String {
    let src = format!(
        "Object subclass: Probe\n  class run: n :: Integer str: s :: String dict: d :: Dictionary =>\n    {body}\n"
    );
    let tokens = beamtalk_core::source_analysis::lex_with_eof(&src);
    let (module, diagnostics) = beamtalk_core::source_analysis::parse(tokens);
    assert!(
        diagnostics
            .iter()
            .all(|d| d.severity != beamtalk_core::source_analysis::Severity::Error),
        "fixture failed to parse: {diagnostics:?}"
    );
    crate::core_erlang::generate_module(
        &module,
        crate::core_erlang::CodegenOptions::new("probe")
            .with_native_type_registry(Some(std::sync::Arc::new(registry()))),
    )
    .expect("codegen should succeed")
}

/// [`compile_run_body`] with the source text, so sends carry line annotations.
fn compile_run_body_with_lines(body: &str) -> String {
    let src = format!(
        "Object subclass: Probe\n  class run: n :: Integer str: s :: String dict: d :: Dictionary =>\n    {body}\n"
    );
    let tokens = beamtalk_core::source_analysis::lex_with_eof(&src);
    let (module, _) = beamtalk_core::source_analysis::parse(tokens);
    crate::core_erlang::generate_module(
        &module,
        crate::core_erlang::CodegenOptions::new("probe")
            .with_source(&src)
            .with_native_type_registry(Some(std::sync::Arc::new(registry()))),
    )
    .expect("codegen should succeed")
}

fn assert_direct(code: &str, module: &str, function: &str, mode: &str) {
    // Every form looks at what comes back, inside the `try`:
    // `try let <Raw> = call 'M':'F'(`.
    let call = format!("= call '{module}':'{function}'(");
    assert!(
        code.contains("try let _FfiRaw") && code.contains(&call),
        "expected a `try` around `{call}` in:\n{code}"
    );
    assert_has(
        "a direct call keeps the proxy's error translation",
        code,
        &["call 'beamtalk_erlang_proxy':'ffi_call_raised'("],
    );
    // The catch variable is the raw stacktrace; the helper takes the list,
    // plus the call site's frame, read only on the error path.
    assert_has(
        "the raw stacktrace is built before the hand-off",
        code,
        &["primop 'build_stacktrace'(_FfiStk"],
    );
    assert_has(
        "the call site is read in the catch",
        code,
        &["call 'erlang':'process_info'(_FfiSelf"],
    );
    let tail = format!("'{module}', '{function}', [");
    assert!(code.contains(&tail), "expected `{tail}` in:\n{code}");
    let mode_site = format!("], '{mode}', _FfiSite");
    assert!(
        code.contains(&mode_site),
        "expected `{mode_site}` in:\n{code}"
    );
}

/// A direct call with arguments checks them at run time and falls back to
/// the proxy for a value its static type did not promise.
fn assert_guarded(code: &str, module: &str, function: &str) {
    assert_has("expected a guard in", code, &["case <> of <> when "]);
    for bif in beamtalk_core::semantic_analysis::type_checker::FFI_ARG_RUNTIME_GUARDS {
        let test = format!("call 'erlang':'{bif}'(_FfiArg");
        assert!(code.contains(&test), "expected `{test}` in:\n{code}");
    }
    let fallback = format!(
        "<> when 'true' -> call 'beamtalk_erlang_proxy':'direct_call'('{module}', '{function}', ["
    );
    assert!(
        code.contains(&fallback),
        "expected `{fallback}` in:\n{code}"
    );
}

fn assert_proxied(code: &str, module: &str, function: &str) {
    let call = format!("call 'beamtalk_erlang_proxy':'direct_call'('{module}', '{function}',");
    assert!(code.contains(&call), "expected `{call}` in:\n{code}");
    assert_lacks(
        "an unproved call stays on the proxy",
        code,
        &["'ffi_call_raised'("],
    );
}

#[test]
fn zero_arity_scalar_result_is_direct() {
    assert_direct(
        &compile_run_body("Erlang erlang monotonic_time"),
        "erlang",
        "monotonic_time",
        "stock",
    );
}

#[test]
fn scalar_arg_scalar_result_is_direct() {
    let code = compile_run_body("Erlang erlang phash2: n");
    assert_direct(&code, "erlang", "phash2", "stock");
    assert_guarded(&code, "erlang", "phash2");
    // The argument is bound before the `try`, so a raise while evaluating it
    // is not translated.
    let bind = code.find("FfiArg");
    let try_pos = code.find("try let _FfiRaw");
    assert!(
        code.contains("= call 'erlang':'phash2'(_FfiArg")
            && matches!((bind, try_pos), (Some(b), Some(t)) if b < t)
            && code[..try_pos.unwrap_or(0)].contains(" = _n@"),
        "argument bound before the try:\n{code}"
    );
}

/// BT-7296: the module can have been replaced since its spec was read, so a value
/// of a shape that the proxy may convert goes to the proxy's coercion, as it came
/// back: the function isn't called again.
#[test]
fn a_result_that_the_spec_does_not_promise_is_coerced() {
    let code = compile_run_body("Erlang erlang monotonic_time");
    let raw = code
        .split_once("try let <")
        .or_else(|| code.split_once("try let "))
        .map(|(_, rest)| rest.split([' ', '>']).next().unwrap_or_default())
        .expect("a bound result");
    let tests: Vec<_> = [
        format!("call 'erlang':'is_tuple'({raw})"),
        format!("call 'erlang':'is_list'({raw})"),
        format!("call 'erlang':'=:='({raw}, 'ok')"),
        format!("call 'erlang':'=:='({raw}, 'error')"),
        format!("-> call 'beamtalk_erlang_proxy':'coerce_ffi_result'('erlang', {raw}, 'stock')"),
        format!("<> when 'true' -> {raw}"),
    ]
    .into_iter()
    .filter(|part| !code.contains(part))
    .collect();
    assert!(tests.is_empty(), "missing {tests:?} in:\n{code}");
    assert_eq!(
        code.matches("call 'erlang':'monotonic_time'(").count(),
        1,
        "{code}"
    );
}

#[test]
fn literal_scalar_arg_is_direct() {
    let code = compile_run_body("Erlang erlang abs: -3");
    assert_direct(&code, "erlang", "abs", "stock");
    assert_guarded(&code, "erlang", "abs");
}

#[test]
fn beamtalk_module_keeps_its_mode() {
    assert_direct(
        &compile_run_body("Erlang beamtalk_process_ops current"),
        "beamtalk_process_ops",
        "current",
        "beamtalk",
    );
}

/// BT-4759: a `String`/`Binary` argument is proved behind the `is_binary`
/// guard: a raw binary (a `Binary`, or a `binary()` FFI result typed
/// `String | Binary`) takes the direct call; a tagged String fails the guard
/// and falls back to the proxy.
#[test]
fn string_arg_is_direct_behind_is_binary_guard() {
    let code = compile_run_body("Erlang erlang phash2: s");
    assert_direct(&code, "erlang", "phash2", "stock");
    assert_guarded(&code, "erlang", "phash2");
    assert_has(
        "the String argument is guarded by is_binary",
        &code,
        &["call 'erlang':'is_binary'(_FfiArg"],
    );
    // ADR 0153: no class-variable snapshot; the error path is
    // `ffi_call_raised/8` even though the argument can retry on `badarg`.
    assert!(
        code.contains("'stock', _FfiSite@") && !code.contains("FfiSnap"),
        "no snapshot is handed to ffi_call_raised:\n{code}"
    );
    // No proxy hop on the happy path: the only `direct_call` is the guard's
    // fallback arm.
    assert_eq!(
        code.matches("'direct_call'(").count(),
        1,
        "only the fallback arm calls the proxy:\n{code}"
    );
    assert_lacks(
        "no dynamic send in",
        &code,
        &["'beamtalk_message_dispatch':'send'"],
    );
}

/// A scalar-typed argument is checked exactly as before BT-4759: no
/// `is_binary`, no snapshot, `ffi_call_raised/8`.
#[test]
fn scalar_arg_has_no_binary_guard_or_snapshot() {
    let code = compile_run_body("Erlang erlang phash2: n");
    assert!(!code.contains("'is_binary'"), "{code}");
    assert!(!code.contains("'snapshot'"), "{code}");
}

/// A `string()` argument position holding a charlist (`List`) still proxies.
#[test]
fn list_arg_stays_on_proxy() {
    assert_proxied(
        &compile_run_body("Erlang erlang phash2: (List new)"),
        "erlang",
        "phash2",
    );
}

#[test]
fn block_arg_stays_on_proxy() {
    assert_proxied(
        &compile_run_body("Erlang erlang phash2: [n]"),
        "erlang",
        "phash2",
    );
}

/// BT-4755: a `beamtalk_string:t() | binary()` result (`String | Binary`) crosses the proxy
/// unchanged in both modes, so the call is direct and keeps the proxy's error
/// translation.
#[test]
fn binary_result_is_direct() {
    let code = compile_run_body("Erlang erlang integer_to_binary: n");
    assert_direct(&code, "erlang", "integer_to_binary", "stock");
    assert_guarded(&code, "erlang", "integer_to_binary");
}

/// `string()` (`String | List`) is a charlist the proxy converts, so it keeps
/// the proxy even though its `String` member is now proved.
#[test]
fn charlist_result_stays_on_proxy() {
    assert_proxied(
        &compile_run_body("Erlang erlang integer_to_list: n"),
        "erlang",
        "integer_to_list",
    );
}

#[test]
fn dynamic_result_stays_on_proxy() {
    assert_proxied(&compile_run_body("Erlang erlang get: #k"), "erlang", "get");
}

#[test]
fn symbol_result_stays_on_proxy() {
    // `atom()` includes `ok` and `error`, which the proxy coerces to a Result.
    assert_proxied(&compile_run_body("Erlang erlang node"), "erlang", "node");
}

#[test]
fn function_without_spec_stays_on_proxy() {
    assert_proxied(
        &compile_run_body("Erlang erlang unknownFn: n"),
        "erlang",
        "unknownFn",
    );
}

#[test]
fn no_registry_stays_on_proxy() {
    let src = "Object subclass: Probe\n  class run: n :: Integer =>\n    Erlang erlang phash2: n\n";
    let code = codegen_named(src, "probe");
    assert_proxied(&code, "erlang", "phash2");
}

#[test]
fn stub_declared_result_stays_on_proxy() {
    // A hand-written stub may misstate the return type: it never removes a
    // coercion, only an extracted `-spec` does.
    let mut registry = NativeTypeRegistry::new();
    let mut stub = sig("answer", &[], "Integer");
    stub.provenance = TypeProvenance::Declared(beamtalk_core::source_analysis::Span::new(0, 0));
    registry.register_module("native_mod", vec![stub]);
    let src = "Object subclass: Probe\n  class run =>\n    Erlang native_mod answer\n";
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (module, _) = beamtalk_core::source_analysis::parse(tokens);
    let code = crate::core_erlang::generate_module(
        &module,
        crate::core_erlang::CodegenOptions::new("probe")
            .with_native_type_registry(Some(std::sync::Arc::new(registry))),
    )
    .expect("codegen should succeed");
    assert_proxied(&code, "native_mod", "answer");
}

#[test]
fn untrusted_dependency_spec_stays_on_proxy() {
    // BT-4507: dialyzer specs are not enforced, so an extracted spec from a
    // hex/path dependency must not remove the result coercion.
    let mut registry = NativeTypeRegistry::new();
    registry.register_module("dep_mod", vec![sig("answer", &[], "Integer")]);
    let src = "Object subclass: Probe\n  class run =>\n    Erlang dep_mod answer\n";
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (module, _) = beamtalk_core::source_analysis::parse(tokens);
    let code = crate::core_erlang::generate_module(
        &module,
        crate::core_erlang::CodegenOptions::new("probe")
            .with_native_type_registry(Some(std::sync::Arc::new(registry))),
    )
    .expect("codegen should succeed");
    assert_proxied(&code, "dep_mod", "answer");
}

/// BT-4762: a stock-mode call whose spec is `Result(V, _)` with a proved `V`
/// builds the `Result` inside the `try`, with the proxy's `coerce_ffi_result/3`
/// as the fallback for every other shape. No new send or proxy hop: the call
/// is the same direct remote call, and the `Result` is `beamtalk_result`'s
/// own constructor.
#[test]
fn ok_value_result_is_built_inline() {
    let code = compile_run_body("Erlang erlang find_int: n");
    assert_direct(&code, "erlang", "find_int", "stock");
    assert_guarded(&code, "erlang", "find_int");
    assert!(
        code.contains("let _FfiRaw") && code.contains("= call 'erlang':'find_int'(_FfiArg"),
        "the raw result is bound inside the try:\n{code}"
    );
    assert!(
        code.contains("<{'ok', _FfiPayload") && code.contains("<{'error', _FfiPayload"),
        "the ok and error arms match the tagged tuples:\n{code}"
    );
    assert_has(
        "a list payload is left to the proxy's charlist coercion",
        &code,
        &["call 'erlang':'not'(call 'erlang':'is_list'(_FfiPayload"],
    );
    assert_has(
        "the Result is the constructor the proxy ends in",
        &code,
        &["call 'beamtalk_result':'from_tagged_tuple'(_FfiRaw"],
    );
    assert_has(
        "a bare `ok` is `{ok, nil}`",
        &code,
        &["call 'beamtalk_result':'from_tagged_tuple'({'ok', 'nil'})"],
    );
    assert_has(
        "everything else is coerced by the proxy on the value already returned",
        &code,
        &["call 'beamtalk_erlang_proxy':'coerce_ffi_result'('erlang', _FfiOther"],
    );
    // No dynamic send, class-process call or `Result ok:` dispatch.
    for banned in [
        "'beamtalk_message_dispatcher'",
        "'beamtalk_class_registry'",
        "'ok:'",
    ] {
        assert!(!code.contains(banned), "unexpected {banned}:\n{code}");
    }
}

#[test]
fn binary_value_result_is_built_inline() {
    let code = compile_run_body("Erlang erlang find_bin: n");
    assert_direct(&code, "erlang", "find_bin", "stock");
    assert!(code.contains("'from_tagged_tuple'"), "{code}");
}

#[test]
fn bare_ok_result_is_built_inline_with_no_arguments() {
    let code = compile_run_body("Erlang erlang just_ok");
    assert_direct(&code, "erlang", "just_ok", "stock");
    assert!(
        code.contains("'from_tagged_tuple'({'ok', 'nil'})"),
        "{code}"
    );
}

#[test]
fn list_value_result_stays_on_proxy() {
    // `V` may be a charlist: stock mode must convert it.
    assert_proxied(
        &compile_run_body("Erlang erlang find_list: n"),
        "erlang",
        "find_list",
    );
}

/// BT-4770: a spec that leaves `V` open (`maps:find/2`'s `Value` type variable
/// reads as `Dynamic`) still builds the `Result` inline: the payload is
/// checked with `not is_list` at run time and a list goes to the proxy.
#[test]
fn dynamic_value_result_is_built_inline() {
    let code = compile_run_body("Erlang erlang find_dyn: n");
    assert_direct(&code, "erlang", "find_dyn", "stock");
    assert_has(
        "a list payload is left to the proxy",
        &code,
        &["call 'erlang':'not'(call 'erlang':'is_list'(_FfiPayload"],
    );
    assert!(
        code.contains("call 'beamtalk_erlang_proxy':'coerce_ffi_result'('erlang', _FfiOther"),
        "{code}"
    );
}

/// BT-4770: a `Dictionary` argument is proved (the stock-mode unwrap is shallow
/// and a map is never a tagged String), guarded at run time by `is_map`. The
/// `badarg` retry deep-unwraps a map, in `ffi_call_raised/8`, as for a binary.
#[test]
fn dictionary_arg_is_direct_behind_is_map_guard() {
    let code = compile_run_body("Erlang erlang map_size: d");
    assert_direct(&code, "erlang", "map_size", "stock");
    assert_guarded(&code, "erlang", "map_size");
    assert_has(
        "the Dictionary argument is guarded by is_map",
        &code,
        &["call 'erlang':'is_map'(_FfiArg"],
    );
    assert!(!code.contains("'is_binary'"), "{code}");
    // ADR 0153: no class-variable snapshot; the error path is
    // `ffi_call_raised/8` even though the argument can retry on `badarg`.
    assert!(
        code.contains("'stock', _FfiSite@") && !code.contains("FfiSnap"),
        "no snapshot is handed to ffi_call_raised:\n{code}"
    );
    // No proxy hop on the happy path and no dynamic send.
    assert_eq!(
        code.matches("'direct_call'(").count(),
        1,
        "only the fallback arm calls the proxy:\n{code}"
    );
    for banned in [
        "'unwrap_string_args'",
        "'apply_with_coercion'",
        "'beamtalk_message_dispatch':'send'",
    ] {
        assert!(!code.contains(banned), "unexpected {banned}:\n{code}");
    }
}

/// A scalar argument next to a `Dictionary` one: each is guarded on its own,
/// and only the map gets `is_map`.
#[test]
fn dictionary_and_scalar_args_are_guarded_separately() {
    let code = compile_run_body("Erlang erlang find_map: n dict: d");
    assert_direct(&code, "erlang", "find_map", "stock");
    assert_eq!(
        code.matches("call 'erlang':'is_map'(").count(),
        1,
        "only the Dictionary argument has is_map:\n{code}"
    );
    // `find_map`'s `Dynamic` value is built inline as well.
    assert!(code.contains("'from_tagged_tuple'(_FfiRaw"), "{code}");
}

/// A map *shape* or any other container stays on the proxy (a shape could hold
/// a tagged String the unwrap must see; only a plain `Dictionary` is proved).
#[test]
fn list_and_tuple_args_still_stay_on_proxy() {
    assert_proxied(
        &compile_run_body("Erlang erlang map_size: (List new)"),
        "erlang",
        "map_size",
    );
}

#[test]
fn beamtalk_module_result_stays_on_proxy() {
    // Beamtalk-mode coercion differs (raw-result opt-out, bare `error`).
    assert_proxied(
        &compile_run_body("Erlang beamtalk_ops find: n"),
        "beamtalk_ops",
        "find",
    );
}

/// BT-4851: `stdlib/test/call_node_line_test.bt`'s `inlineDirect:` relies on
/// this exact send taking the BT-4485 direct form; if the proofs
/// stop holding it silently falls back to the proxy and that `BUnit` case would
/// no longer cover the direct path.
#[test]
fn string_arg_binary_to_integer_is_direct() {
    let code = compile_run_body("Erlang erlang binary_to_integer: s");
    assert_direct(&code, "erlang", "binary_to_integer", "stock");
}

/// Whether every `call 'module':'function'(...)` in `code` is wrapped in a
/// source-line annotation, `( call ... -| [Line, ...] )`.
fn every_call_carries_a_line(code: &str, module: &str, function: &str) -> bool {
    let needle = format!("call '{module}':'{function}'(");
    let mut seen = 0;
    for (start, _) in code.match_indices(&needle) {
        seen += 1;
        let mut depth = 0usize;
        let mut end = None;
        for (i, c) in code[start + needle.len() - 1..].char_indices() {
            match c {
                '(' => depth += 1,
                ')' => {
                    depth -= 1;
                    if depth == 0 {
                        end = Some(start + needle.len() - 1 + i + 1);
                        break;
                    }
                }
                _ => {}
            }
        }
        let end = end.expect("balanced call");
        if !code[end..].starts_with(" -| [") {
            return false;
        }
    }
    seen > 0
}

/// BT-6410: the direct form's two calls that can raise through the caller's
/// frame carry the send's line themselves, as the proxy form's `direct_call`
/// does: `ffi_call_raised` (the handler's hand-off, below which the badarg
/// retry fails) and the proxy fallback taken when the run-time argument guard
/// fails. Bare, the method's stack frame answered no line, which only a
/// package compiled with the direct form (any build with OTP specs) saw.
#[test]
fn direct_form_calls_carry_the_send_line() {
    let code = compile_run_body_with_lines("Erlang erlang binary_to_integer: s");
    assert_direct(&code, "erlang", "binary_to_integer", "stock");
    assert!(
        every_call_carries_a_line(&code, "beamtalk_erlang_proxy", "ffi_call_raised"),
        "`ffi_call_raised` needs a line annotation in:\n{code}"
    );
    assert!(
        every_call_carries_a_line(&code, "beamtalk_erlang_proxy", "direct_call"),
        "the proxy fallback needs a line annotation in:\n{code}"
    );
}

/// BT-7108: a call to a module that returns raw results is direct whatever its
/// spec and argument types say. The value comes back as is, but for a 3-tuple,
/// which may be a class object of an earlier release and goes through
/// `beamtalk_class_object:normalise/1`, inside the `try`.
#[test]
fn raw_results_module_is_direct_for_any_type() {
    let code = compile_run_body("Erlang beamtalk_raw_probe fetch: (List new)");
    assert_direct(&code, "beamtalk_raw_probe", "fetch", "beamtalk");
    assert_has(
        "a 3-tuple is normalised, anything else is the answer",
        &code,
        &[
            "> when 'true' -> call 'beamtalk_class_object':'normalise'(_FfiRaw",
            "<_FfiOther",
        ],
    );
    // The one check: a fun keeps the proxy.
    assert_has(
        "only a fun takes the proxy",
        &code,
        &[
            "case <> of <> when call 'erlang':'not'(call 'erlang':'is_function'(_FfiArg",
            "<> when 'true' -> call 'beamtalk_erlang_proxy':'direct_call'('beamtalk_raw_probe', 'fetch', [",
        ],
    );
    assert_lacks(
        "no type guard",
        &code,
        &["'is_number'", "'coerce_ffi_result'"],
    );
}

/// BT-7108: a spec that rules out a class object needs no look at the result.
#[test]
fn raw_results_module_with_a_proved_result_is_not_normalised() {
    let code = compile_run_body("Erlang beamtalk_raw_probe has: (List new)");
    assert_direct(&code, "beamtalk_raw_probe", "has", "beamtalk");
    assert_lacks("a Boolean is no class object", &code, &["'normalise'"]);
    let code = compile_run_body("Erlang beamtalk_raw_probe fresh");
    assert_direct(&code, "beamtalk_raw_probe", "fresh", "beamtalk");
    assert_lacks(
        "a Reference is no class object, and nothing is guarded",
        &code,
        &["'normalise'", "'direct_call'"],
    );
}

/// BT-7108: the callee may run a block, and an error raised in one is told from
/// the callee's by the proxy's stack frame; and a function the specs don't name
/// is the proxy's to report.
#[test]
fn raw_results_module_keeps_the_proxy_for_blocks_and_unknown_functions() {
    assert_proxied(
        &compile_run_body("Erlang beamtalk_raw_probe fetchOr: n block: [1]"),
        "beamtalk_raw_probe",
        "fetchOr",
    );
    assert_proxied(
        &compile_run_body("Erlang beamtalk_raw_probe missing: n"),
        "beamtalk_raw_probe",
        "missing",
    );
}
