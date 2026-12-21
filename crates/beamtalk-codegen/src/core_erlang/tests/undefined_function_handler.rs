// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0166 §6a: every class module, of every module kind and with or without
//! class methods, exports and defines `'$handle_undefined_function'/2`, which
//! forwards to `beamtalk_class_dispatch:undefined_class_function/4` with the
//! module's own name and class. A reload can remove a class method (the last
//! one included) while older code still calls it directly; the handler turns
//! that call into the class-side send. The end-to-end reload test is
//! `tests/repl-protocol/cases/class_self_send_removed_reload.btscript`.

use super::{assert_has, codegen};

const KINDS: &[(&str, &str, &str)] = &[
    (
        "value type with class methods",
        "Object subclass: Host\n  class foo => 1\n  class bar => self foo\n",
        "Host",
    ),
    (
        "value type, no class methods",
        "Object subclass: Host\n  foo => 1\n",
        "Host",
    ),
    (
        "actor with class methods",
        "Actor subclass: Host\n  state: n = 0\n  class foo => 1\n  bump => self.n := self.n + 1\n",
        "Host",
    ),
    (
        "actor, no class methods",
        "Actor subclass: Host\n  state: n = 0\n  get => self.n\n",
        "Host",
    ),
    (
        "abstract actor",
        "abstract Actor subclass: Host\n  class foo => 1\n",
        "Host",
    ),
    (
        "supervisor",
        "Supervisor subclass: Host\n  class children => #()\n",
        "Host",
    ),
    (
        "native facade",
        "Actor subclass: Host native: some_backing_module\n  class foo => 1\n  get => self delegate\n",
        "Host",
    ),
];

#[test]
fn every_class_module_exports_and_defines_the_handler() {
    for (label, src, class) in KINDS {
        let code = codegen(src);
        let call = format!(
            "call 'beamtalk_class_dispatch':'undefined_class_function'('test', '{class}', FunName, Args)"
        );
        assert_has(
            label,
            &code,
            &[
                "'$handle_undefined_function'/2 = fun (FunName, Args) ->",
                &call,
            ],
        );
        // The export list is the module header, ahead of `attributes`.
        let header = &code[..code.find("attributes").expect("module header")];
        assert_has(label, header, &["'$handle_undefined_function'/2"]);
        assert_eq!(
            code.matches("'$handle_undefined_function'/2 = fun").count(),
            1,
            "[{label}] one definition. Got:\n{code}"
        );
    }
}
