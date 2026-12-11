// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `lower_and_render` (test shim) coverage of `render()`'s `BindOp`/
//! `ThreadedStmt` variants.

use super::*;

// ── lower_and_render (test shim) ─────────────────────────────────────

#[test]
fn lower_and_render_put_renders_maps_put_chain() {
    let f0 = FrameId::ROOT;
    let ir = vec![ThreadedStmt::Bind {
        target: self_var(1, f0),
        source: self_var(0, f0),
        op: BindOp::Put {
            field: "runs".to_string(),
            value: ValueRef::Var("_Val0".to_string()),
        },
        span: span(),
    }];
    let rendered = lower_and_render(&ir).to_pretty_string();
    assert!(
        rendered.contains("let Self1 = call 'maps':'put'('runs', _Val0, Self) in"),
        "got: {rendered}"
    );
}

#[test]
fn lower_and_render_unpack_renders_maps_get() {
    let frame = FrameId::new(1);
    let ir = vec![ThreadedStmt::Bind {
        target: local("sum", 1, frame),
        source: local("sum", 0, frame),
        op: BindOp::Unpack {
            field: "__local__sum".to_string(),
        },
        span: span(),
    }];
    let rendered = lower_and_render(&ir).to_pretty_string();
    assert_eq!(
        rendered,
        "let Sum@1 = call 'maps':'get'('__local__sum', Sum@) in "
    );
}

#[test]
fn lower_and_render_direct_renders_plain_let() {
    let f0 = FrameId::ROOT;
    let ir = vec![ThreadedStmt::Bind {
        target: local("sum", 1, f0),
        source: local("sum", 0, f0),
        op: BindOp::Direct(ValueRef::Var("Sum0".to_string())),
        span: span(),
    }];
    assert_eq!(
        lower_and_render(&ir).to_pretty_string(),
        "let Sum@1 = Sum0 in "
    );
}

#[test]
fn lower_and_render_return_renders_tuple() {
    let ir = vec![ThreadedStmt::Return(
        ValueRef::Literal("'nil'"),
        VersionedVar::new(VersionPrefix::Bindings, 2, FrameId::ROOT),
        span(),
    )];
    assert_eq!(lower_and_render(&ir).to_pretty_string(), "{'nil', State2}");
}

#[test]
fn lower_and_render_threaded_direct_params_emits_real_letrec() {
    // `Threaded { mode: DirectParams, .. }` renders a real `letrec`
    // (fresh-named via `fresh_temp_var("Loop")`, hence the `_Loop@1` — see
    // `VariableContext::fresh_var`), not a flattened body.
    let frame = FrameId::new(1);
    let sum_source = local("sum", 0, frame);
    let ir = vec![ThreadedStmt::Threaded {
        mode: ThreadingMode::DirectParams,
        frame,
        threads: Vec::new(),
        body: vec![ThreadedStmt::Bind {
            target: local("sum", 1, frame),
            source: sum_source.clone(),
            op: BindOp::Direct(ValueRef::Version(sum_source)),
            span: span(),
        }],
        produces: vec![local("sum", 1, frame)],
        span: span(),
    }];
    let rendered = lower_and_render(&ir).to_pretty_string();
    assert_eq!(
        rendered,
        "letrec '_Loop@1'/1 = fun (Sum@) -> let Sum@1 = Sum@ in \
         apply '_Loop@1'/1 (Sum@1) in apply '_Loop@1'/1 (Sum@)"
    );
}
