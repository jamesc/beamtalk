// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `handle_request` command-vocabulary dispatch, inline class definitions with a superclass index, REPL directive defaults, and class-hierarchy round-tripping (including generic/Self return-type survival) through the ETF wire.

use super::*;

/// Conformance: every command in the shared wire-vocabulary
/// corpus must be recognized by `handle_request`'s dispatch — i.e. it
/// must not fall through to the catch-all `"Unknown command: ..."` arm.
/// The corpus is the single source of truth both implementations are
/// pinned to; the Erlang side asserts the identical list drives real
/// dispatch on the compiled binary in
/// `beamtalk_compiler_tests:command_vocabulary_corpus_is_recognized_test/0`.
/// See `handle_request`'s doc comment for the full rationale.
#[test]
fn handle_request_recognizes_shared_command_vocabulary_corpus() {
    let path = beamtalk_workspace::cargo_workspace_root!().join(
        "runtime/apps/beamtalk_compiler/test/fixtures/compiler_port_command_vocabulary_corpus.json",
    );
    let raw = std::fs::read_to_string(&path)
        .unwrap_or_else(|e| panic!("read corpus {}: {e}", path.display()));
    let corpus: Vec<String> = serde_json::from_str(&raw).expect("corpus is a JSON array");
    assert!(!corpus.is_empty(), "corpus must have cases");

    for command in &corpus {
        // Deliberately send no fields beyond `command` — a recognized
        // command may still fail (e.g. "Missing or invalid 'source'
        // field"), but that failure is distinct from the dispatcher's
        // catch-all message, which is the unique fingerprint of an
        // unrecognized command atom.
        let request = Term::from(Map::from([(atom("command"), atom(command.as_str()))]));
        let response = handle_request(&request);
        let Term::Map(ref m) = response else {
            panic!("command {command:?}: expected a map response, got {response:?}");
        };
        let unknown_message = format!("Unknown command: {command}");
        if let Some(Term::List(diagnostics)) = map_get(m, "diagnostics") {
            for diag in &diagnostics.elements {
                let Term::Map(diag_map) = diag else {
                    continue;
                };
                if let Some(msg) = map_get(diag_map, "message").and_then(term_to_string) {
                    assert_ne!(
                        msg, unknown_message,
                        "corpus command {command:?} is not recognized by handle_request's \
                             dispatch — add a match arm (or remove it from the corpus if it was \
                             deliberately retired)"
                    );
                }
            }
        }
    }
}

/// Inline class definition with cross-file superclass index must compile
/// as a value type, not an Actor, when the parent's chain resolves to Object.
#[test]
fn inline_class_definition_with_superclass_index_compiles_as_value_type() {
    // Build a compile_expression request for `Shape subclass: Triangle`
    // where Shape's superclass (Object) is provided via class_superclass_index.
    let superclass_index_map = Map::from([(binary("Shape"), binary("Object"))]);
    let request = Map::from([
        (atom("command"), atom("compile_expression")),
        (
            atom("source"),
            binary("Shape subclass: Triangle\n  state: base = 1.0\n  class withBase: b => b"),
        ),
        (atom("module"), binary("bt@triangle")),
        (atom("known_vars"), Term::from(eetf::List::from(vec![]))),
        (
            atom("class_superclass_index"),
            Term::from(superclass_index_map),
        ),
    ]);

    let response = handle_compile_expression(&request);
    let Term::Map(ref m) = response else {
        panic!("Expected a map response, got: {response:?}");
    };

    // Must succeed
    let status = map_get(m, "status");
    assert_eq!(
        status,
        Some(&atom("ok")),
        "Expected ok status, got: {response:?}"
    );

    // Must be a class_definition response
    let kind = map_get(m, "kind");
    assert_eq!(
        kind,
        Some(&atom("class_definition")),
        "Expected class_definition kind, got: {response:?}"
    );

    // The generated Core Erlang must NOT contain gen_server (value type, not Actor)
    let core_erlang = map_get(m, "core_erlang")
        .and_then(term_to_string)
        .expect("core_erlang field must be present");
    assert!(
        !core_erlang.contains("'gen_server'"),
        "Triangle should be a value type (Object chain), not an Actor. \
             Shape→Object means Triangle→Shape→Object. Got core_erlang:\n{core_erlang}"
    );
}

/// BT-3652 (ADR 0129 §2): a trailing send to a sealed, stateless facade
/// defined in the same turn emits a direct `call`, not `class_send`.
#[test]
fn inline_class_definition_trailing_send_to_sealed_facade_is_direct_call() {
    let request = Map::from([
        (atom("command"), atom("compile_expression")),
        (
            atom("source"),
            binary(
                "sealed Object subclass: Facade\n  class sealed osName -> String => \"linux\"\n\nFacade osName",
            ),
        ),
        (atom("module"), binary("bt@repl_trailing")),
        (atom("known_vars"), Term::from(eetf::List::from(vec![]))),
    ]);

    let response = handle_compile_expression(&request);
    let Term::Map(ref m) = response else {
        panic!("Expected a map response, got: {response:?}");
    };
    assert_eq!(
        map_get(m, "kind"),
        Some(&atom("class_definition")),
        "Expected class_definition kind, got: {response:?}"
    );
    let trailing = map_get(m, "trailing_core_erlang")
        .and_then(term_to_string)
        .expect("trailing_core_erlang field must be present");
    assert!(
        trailing.contains("call 'bt@facade':"),
        "Expected a direct call into the class module in: {trailing}"
    );
    // BT-4301 (ADR 0142 §2): the direct call is guarded; `class_send` is
    // only its fallback.
    assert!(
        (trailing.contains("call 'beamtalk_class_shadow_flags':'static_call_target'({")
            && trailing.contains(", 'Facade class'}, 'Facade', ")),
        "Eligible trailing send must be guarded in: {trailing}"
    );
}

#[test]
fn directive_defaults() {
    assert_eq!(
        directive_for_verbosity(0),
        "beamtalk_compiler_port=info,beamtalk_core=info"
    );
    assert_eq!(
        directive_for_verbosity(1),
        "beamtalk_compiler_port=debug,beamtalk_core=debug"
    );
    assert_eq!(
        directive_for_verbosity(2),
        "beamtalk_compiler_port=trace,beamtalk_core=trace"
    );
}

/// BT-7296: a class of the live image has the selectors that its source has, also
/// those that its metadata names by a hash. A send in a source file has the full one,
/// so the class seemed not to understand it.
#[test]
fn a_selector_too_long_for_an_atom_is_read_back_in_full() {
    use eetf::{FixInteger, List};

    let method = || {
        Term::from(Map::from([
            (atom("arity"), Term::from(FixInteger::from(1))),
            (
                atom("param_types"),
                Term::from(List::from(vec![atom("Integer")])),
            ),
            (atom("return_type"), atom("Integer")),
        ]))
    };
    let long = "aRatherLongPart:".repeat(20);
    let meta = Map::from([
        (atom("class"), atom("Wide")),
        (atom("superclass"), atom("Object")),
        (
            atom("method_info"),
            Term::from(Map::from([(atom("kw_01"), method())])),
        ),
        (
            atom("class_method_info"),
            Term::from(Map::from([
                (atom("kw_02"), method()),
                (atom("kw_03"), method()),
            ])),
        ),
        (
            atom("long_selectors"),
            Term::from(Map::from([
                (atom("kw_01"), binary(&long)),
                (atom("kw_02"), binary(&format!("the{long}"))),
            ])),
        ),
    ]);
    let classes =
        parse_class_hierarchy_from_term(&Term::from(Map::from([(atom("Wide"), Term::from(meta))])));
    let selectors =
        |methods: &[beamtalk_core::semantic_analysis::class_hierarchy::MethodInfo]| {
            let mut names: Vec<_> = methods.iter().map(|m| m.selector.to_string()).collect();
            names.sort();
            names
        };
    assert_eq!(selectors(&classes[0].methods), std::slice::from_ref(&long));
    assert_eq!(
        selectors(&classes[0].class_methods),
        ["kw_03".to_string(), format!("the{long}")]
    );
}

/// ADR 0050 Phase 4: roundtrip — construct ETF `class_hierarchy` map, deserialize,
/// verify `ClassInfo` fields match.
#[test]
fn parse_class_hierarchy_from_term_roundtrip() {
    use eetf::{FixInteger, List};

    let value_method_map = Map::from([
        (atom("arity"), Term::from(FixInteger::from(0))),
        (atom("param_types"), Term::from(List::from(vec![]))),
        (atom("return_type"), atom("Integer")),
    ]);
    let method_info_map = Map::from([(atom("value"), Term::from(value_method_map))]);

    let new_class_method_map = Map::from([
        (atom("arity"), Term::from(FixInteger::from(0))),
        (atom("param_types"), Term::from(List::from(vec![]))),
        (atom("return_type"), atom("counter")),
    ]);
    let class_method_info_map = Map::from([(atom("new"), Term::from(new_class_method_map))]);

    let field_types_map = Map::from([(atom("count"), atom("Integer"))]);

    let meta_map = Map::from([
        (atom("class"), atom("counter")),
        (atom("superclass"), atom("Actor")),
        (atom("meta_version"), Term::from(FixInteger::from(2))),
        (atom("is_sealed"), atom("false")),
        (atom("is_abstract"), atom("false")),
        (atom("is_value"), atom("false")),
        (atom("is_typed"), atom("false")),
        (atom("fields"), Term::from(List::from(vec![atom("count")]))),
        (atom("field_types"), Term::from(field_types_map)),
        (atom("method_info"), Term::from(method_info_map)),
        (atom("class_method_info"), Term::from(class_method_info_map)),
        (atom("class_fields"), Term::from(List::from(vec![]))),
    ]);

    let class_hierarchy_term = Term::from(Map::from([(atom("counter"), Term::from(meta_map))]));

    let classes = parse_class_hierarchy_from_term(&class_hierarchy_term);
    assert_eq!(classes.len(), 1, "Should parse one class");

    let info = &classes[0];
    assert_eq!(info.name.as_str(), "counter");
    assert_eq!(info.superclass.as_deref(), Some("Actor"));
    assert!(!info.is_sealed);
    assert!(!info.is_abstract);
    assert!(!info.is_value);
    assert!(!info.is_typed);
    assert_eq!(info.state.len(), 1);
    assert_eq!(info.state[0].as_str(), "count");
    assert_eq!(
        info.state_types.get("count"),
        Some(&beamtalk_core::semantic_analysis::class_hierarchy::DeclaredType::simple("Integer"))
    );
    assert_eq!(info.methods.len(), 1);
    assert_eq!(info.methods[0].selector.as_str(), "value");
    assert_eq!(info.methods[0].arity, 0);
    assert_eq!(
        info.methods[0].return_type,
        Some(beamtalk_core::semantic_analysis::class_hierarchy::DeclaredType::simple("Integer"))
    );
    assert_eq!(info.class_methods.len(), 1);
    assert_eq!(info.class_methods[0].selector.as_str(), "new");
    assert_eq!(info.class_methods[0].arity, 0);
}

/// ADR 0124 §1: `'field_kinds'` (`class_meta.rs`'s `meta_field_kinds_map`)
/// must survive the ETF `__beamtalk_meta/0` boundary into
/// `ClassInfo.state_kinds` — the cross-file half of the guarded read (B3): a
/// `late` slot declared in a class whose AST is not in the current
/// compilation is only visible through this metadata. A module built before
/// ADR 0153 still carries `'class_fields'`/`'class_field_kinds'`; the decoder
/// ignores them (classes have no class variables).
#[test]
fn field_kinds_survive_etf_meta_and_legacy_class_fields_are_ignored() {
    use beamtalk_core::ast::SlotKind;
    use eetf::{FixInteger, List};

    let field_types_map = Map::from([(atom("proc"), atom("Subprocess"))]);
    let field_kinds_map = Map::from([(atom("proc"), atom("late")), (atom("id"), atom("eager"))]);
    let class_field_kinds_map = Map::from([(atom("current"), atom("late"))]);

    let meta_map = Map::from([
        (atom("class"), atom("codexClient")),
        (atom("superclass"), atom("Actor")),
        (atom("meta_version"), Term::from(FixInteger::from(2))),
        (atom("is_sealed"), atom("false")),
        (atom("is_abstract"), atom("false")),
        (atom("is_value"), atom("false")),
        (atom("is_typed"), atom("true")),
        (
            atom("fields"),
            Term::from(List::from(vec![atom("proc"), atom("id")])),
        ),
        (atom("field_types"), Term::from(field_types_map)),
        (atom("field_kinds"), Term::from(field_kinds_map)),
        (atom("method_info"), Term::from(Map::from([]))),
        (atom("class_method_info"), Term::from(Map::from([]))),
        (
            atom("class_fields"),
            Term::from(List::from(vec![atom("current")])),
        ),
        (atom("class_field_kinds"), Term::from(class_field_kinds_map)),
    ]);

    let class_hierarchy_term = Term::from(Map::from([(atom("codexClient"), Term::from(meta_map))]));
    let classes = parse_class_hierarchy_from_term(&class_hierarchy_term);
    assert_eq!(classes.len(), 1, "Should parse one class");

    let info = &classes[0];
    assert_eq!(
        info.state_kinds.get("proc").copied(),
        Some(SlotKind::Late),
        "late instance field must decode as SlotKind::Late"
    );
    assert_eq!(
        info.state_kinds.get("id").copied(),
        Some(SlotKind::Eager),
        "ordinary instance field must decode as SlotKind::Eager"
    );
    assert!(
        !info.state_kinds.contains_key("current"),
        "a legacy class variable must not leak into the instance-side slots"
    );
}

/// A field absent from `'field_kinds'` (an older BEAM artifact compiled
/// before ADR 0124) must degrade to `SlotKind::Eager` — the pre-existing
/// behaviour every slot had — never panic or leave the map empty for a
/// declared field.
#[test]
fn missing_field_kinds_key_degrades_to_eager() {
    use eetf::List;

    let meta_map = Map::from([
        (atom("class"), atom("legacy")),
        (atom("superclass"), atom("Object")),
        (atom("is_sealed"), atom("false")),
        (atom("is_abstract"), atom("false")),
        (atom("is_value"), atom("false")),
        (atom("is_typed"), atom("false")),
        (atom("fields"), Term::from(List::from(vec![atom("value")]))),
        (atom("field_types"), Term::from(Map::from([]))),
        (atom("method_info"), Term::from(Map::from([]))),
        (atom("class_method_info"), Term::from(Map::from([]))),
        (atom("class_fields"), Term::from(List::from(vec![]))),
    ]);

    let class_hierarchy_term = Term::from(Map::from([(atom("legacy"), Term::from(meta_map))]));
    let classes = parse_class_hierarchy_from_term(&class_hierarchy_term);
    let info = &classes[0];
    assert!(
        info.state_kinds.is_empty(),
        "no field_kinds key means no entries — readers fall back to Eager \
             (see ClassHierarchy::state_field_kind)"
    );
}

/// A generic return type — the `{'generic', Base, [Params]}`
/// `MetaTypeRepr` tagged tuple codegen emits for e.g. `-> Result(T, E)`
/// (`crate::codegen::core_erlang::gen_server::methods::MetaTypeRepr`,
/// beamtalk-core) — must survive the ETF `__beamtalk_meta/0` boundary
/// into `MethodInfo::return_type` *structurally*.
///
/// Before this stage, `term_to_atom` only matched a bare `Term::Atom`,
/// so this exact tagged tuple silently degraded to `None` — a real
/// latent bug (a generic return type crossing the compiler port lost
/// its structure entirely). `term_to_declared_type` is the fix: this
/// test pins the shape `{'generic', 'Result', [{'type_param', 'T', 0},
/// 'Error']}` (a class-level type param nested inside a generic,
/// mirroring what codegen actually emits for `class Box(T) ... unwrap
/// -> Result(T, Error)`) round-tripping to
/// `DeclaredType::Generic { base: "Result", parameters: [Simple("T"),
/// Simple("Error")] }` — the codegen-internal `type_param` index has no
/// `DeclaredType` counterpart and is intentionally dropped (see
/// `term_to_declared_type`'s doc).
#[test]
fn generic_return_type_survives_etf_meta() {
    use beamtalk_core::semantic_analysis::class_hierarchy::DeclaredType;
    use eetf::{FixInteger, List, Tuple};

    let generic_return = Term::from(Tuple {
        elements: vec![
            atom("generic"),
            atom("Result"),
            Term::from(List::from(vec![
                Term::from(Tuple {
                    elements: vec![
                        atom("type_param"),
                        atom("T"),
                        Term::from(FixInteger::from(0)),
                    ],
                }),
                atom("Error"),
            ])),
        ],
    });

    let unwrap_method_map = Map::from([
        (atom("arity"), Term::from(FixInteger::from(0))),
        (atom("param_types"), Term::from(List::from(vec![]))),
        (atom("return_type"), generic_return),
    ]);
    let method_info_map = Map::from([(atom("unwrap"), Term::from(unwrap_method_map))]);

    let meta_map = Map::from([
        (atom("class"), atom("box")),
        (atom("superclass"), atom("Object")),
        (atom("meta_version"), Term::from(FixInteger::from(2))),
        (atom("is_sealed"), atom("false")),
        (atom("is_abstract"), atom("false")),
        (atom("is_value"), atom("true")),
        (atom("is_typed"), atom("false")),
        (atom("fields"), Term::from(List::from(vec![]))),
        (atom("field_types"), Term::from(Map::from([]))),
        (atom("method_info"), Term::from(method_info_map)),
        (atom("class_method_info"), Term::from(Map::from([]))),
        (atom("class_fields"), Term::from(List::from(vec![]))),
    ]);

    let class_hierarchy_term = Term::from(Map::from([(atom("box"), Term::from(meta_map))]));
    let classes = parse_class_hierarchy_from_term(&class_hierarchy_term);
    assert_eq!(classes.len(), 1, "Should parse one class");

    let info = &classes[0];
    let method = info
        .methods
        .iter()
        .find(|m| m.selector == "unwrap")
        .expect("unwrap method should be present");
    assert_eq!(
        method.return_type,
        Some(DeclaredType::generic(
            "Result",
            vec![DeclaredType::simple("T"), DeclaredType::simple("Error")],
        )),
        "generic return type must survive the ETF meta boundary structurally, \
             not degrade to None (the bug this test guards against)"
    );
}

/// `-> Self` / `-> Self class` / `-> <Name> class` return types
/// cross the ETF `__beamtalk_meta/0` boundary as *flat atoms* (codegen's
/// `MetaTypeRepr::Atom` fallback renders them via `Display`), so a method
/// inherited from a class compiled in a previous REPL/workspace step must
/// re-enter `MethodInfo::return_type` as the structured
/// `SelfType`/`SelfClass`/`ClassOf` variants — the checker's fluent-setter
/// and metatype special cases match on those variants, and a degraded
/// `Simple("Self")` would silently fall back to `Dynamic`. Companion to
/// `generic_return_type_survives_etf_meta` for the self-type shapes.
#[test]
fn self_type_return_survives_etf_meta() {
    use beamtalk_core::semantic_analysis::class_hierarchy::DeclaredType;
    use eetf::{FixInteger, List, Tuple};

    let method = |return_type: Term| {
        Term::from(Map::from([
            (atom("arity"), Term::from(FixInteger::from(0))),
            (atom("param_types"), Term::from(List::from(vec![]))),
            (atom("return_type"), return_type),
        ]))
    };
    let method_info_map = Map::from([
        (atom("withX"), method(atom("Self"))),
        (atom("species"), method(atom("Self class"))),
        (atom("actorClass"), method(atom("Actor class"))),
        (atom("remap"), method(atom("Self(R)"))),
        (
            atom("remapStructured"),
            method(Term::from(Tuple::from(vec![
                atom("generic"),
                atom("Self"),
                Term::from(List::from(vec![atom("R")])),
            ]))),
        ),
    ]);

    let meta_map = Map::from([
        (atom("class"), atom("box")),
        (atom("superclass"), atom("Object")),
        (atom("meta_version"), Term::from(FixInteger::from(2))),
        (atom("is_sealed"), atom("false")),
        (atom("is_abstract"), atom("false")),
        (atom("is_value"), atom("true")),
        (atom("is_typed"), atom("false")),
        (atom("fields"), Term::from(List::from(vec![]))),
        (atom("field_types"), Term::from(Map::from([]))),
        (atom("method_info"), Term::from(method_info_map)),
        (atom("class_method_info"), Term::from(Map::from([]))),
        (atom("class_fields"), Term::from(List::from(vec![]))),
    ]);

    let class_hierarchy_term = Term::from(Map::from([(atom("box"), Term::from(meta_map))]));
    let classes = parse_class_hierarchy_from_term(&class_hierarchy_term);
    assert_eq!(classes.len(), 1, "Should parse one class");

    let info = &classes[0];
    let return_type_of = |selector: &str| {
        info.methods
            .iter()
            .find(|m| m.selector == selector)
            .unwrap_or_else(|| panic!("{selector} method should be present"))
            .return_type
            .clone()
    };
    assert_eq!(
        return_type_of("withX"),
        Some(DeclaredType::SelfType),
        "'Self' atom must round-trip as SelfType, not Simple(\"Self\")"
    );
    assert_eq!(
        return_type_of("species"),
        Some(DeclaredType::SelfClass),
        "'Self class' atom must round-trip as SelfClass"
    );
    assert_eq!(
        return_type_of("actorClass"),
        Some(DeclaredType::ClassOf("Actor".into())),
        "'Actor class' atom must round-trip as ClassOf(\"Actor\")"
    );
    assert_eq!(
        return_type_of("remap"),
        Some(DeclaredType::SelfApplied(vec![DeclaredType::simple("R")])),
        "'Self(R)' atom must round-trip as SelfApplied, not Generic(\"Self\")"
    );
    assert_eq!(
        return_type_of("remapStructured"),
        Some(DeclaredType::SelfApplied(vec![DeclaredType::simple("R")])),
        "{{'generic', 'Self', Args}} must decode as SelfApplied"
    );
}

/// BT-6772: every encoding of one type decodes to the same `DeclaredType`:
/// the structured term, the flat atom of a module compiled before the change,
/// and the text of a signature that is not installed yet.
#[test]
fn field_and_signature_types_decode_from_every_encoding() {
    use crate::decode::{term_to_declared_type, term_to_declared_type_atom_map};
    use beamtalk_core::semantic_analysis::class_hierarchy::DeclaredType;
    use eetf::{FixInteger, List, Tuple};

    let tuple = |elements: Vec<Term>| Term::from(Tuple::from(elements));
    let list = |elements: Vec<Term>| Term::from(List::from(elements));
    let cases = [
        (
            "Self(R)",
            tuple(vec![
                atom("generic"),
                atom("Self"),
                list(vec![tuple(vec![
                    atom("type_param"),
                    atom("R"),
                    Term::from(FixInteger::from(-1)),
                ])]),
            ]),
        ),
        (
            "Printable & (Comparable & Object)",
            tuple(vec![
                atom("intersection"),
                atom("Printable"),
                tuple(vec![
                    atom("intersection"),
                    atom("Comparable"),
                    atom("Object"),
                ]),
            ]),
        ),
        (
            "Symbol \\ #a | Nil",
            tuple(vec![
                atom("union"),
                list(vec![
                    tuple(vec![
                        atom("difference"),
                        atom("Symbol"),
                        tuple(vec![atom("singleton"), atom("a")]),
                    ]),
                    atom("Nil"),
                ]),
            ]),
        ),
    ];
    for (text, structured) in cases {
        let expected = DeclaredType::parse(text);
        assert_eq!(expected.to_string(), text);
        for term in [structured, atom(text), binary(text)] {
            assert_eq!(term_to_declared_type(&term).as_ref(), Some(&expected));
            let fields = Term::from(Map::from([(atom("x"), term)]));
            assert_eq!(
                term_to_declared_type_atom_map(&fields).get("x"),
                Some(&expected)
            );
        }
    }
    // Half an operator type is no type, not its other half.
    let malformed = tuple(vec![atom("intersection"), atom("Printable")]);
    assert_eq!(term_to_declared_type(&malformed), None);
}

/// BT-4069: `is_module_less` decodes from the meta map's `module` key. A
/// live module-less (`ClassBuilder`) class registers its own class name as
/// its module; a compiled class's module is always `bt@…`-prefixed, and a
/// compiled `__beamtalk_meta/0` omits `module` entirely (self-describing).
#[test]
fn module_less_decodes_from_meta_module_key() {
    use eetf::FixInteger;

    let decode = |meta_map: Map| {
        let term = Term::from(Map::from([(atom("BuilderWidget"), Term::from(meta_map))]));
        let classes = parse_class_hierarchy_from_term(&term);
        assert_eq!(classes.len(), 1, "should parse one class");
        classes.into_iter().next().expect("one class")
    };
    // (class, superclass, meta_version, is_sealed, is_abstract) shared by
    // all three maps below.
    let shared = || {
        [
            (atom("class"), atom("BuilderWidget")),
            (atom("superclass"), atom("Object")),
            (atom("meta_version"), Term::from(FixInteger::from(2))),
            (atom("is_sealed"), atom("true")),
            (atom("is_abstract"), atom("false")),
        ]
    };

    // Hot-patch meta for a module-less class: module == class name.
    let [class, superclass, version, sealed, abstract_] = shared();
    let info = decode(Map::from([
        class,
        superclass,
        version,
        sealed,
        abstract_,
        (atom("module"), atom("BuilderWidget")),
    ]));
    assert!(info.is_sealed);
    assert!(
        info.is_module_less,
        "module == class name must decode as module-less"
    );

    // Hot-patch meta for a compiled class: bt@-prefixed module.
    let [class, superclass, version, sealed, abstract_] = shared();
    let info = decode(Map::from([
        class,
        superclass,
        version,
        sealed,
        abstract_,
        (atom("module"), atom("bt@live@builder_widget")),
    ]));
    assert!(
        !info.is_module_less,
        "bt@-prefixed module must decode as module-ful"
    );

    // Compiled `__beamtalk_meta/0`: no `module` key at all.
    let info = decode(Map::from(shared()));
    assert!(
        !info.is_module_less,
        "absent module key must decode as module-ful"
    );
}

/// BT-4363: a class-side method that the module's own
/// `'constant_class_methods'` certifies as a literal body arrives as
/// `MethodInfo::constant_value`, so a workspace compile against a loaded class
/// folds a class-literal send of it as a batch compile does. Instance methods
/// and uncertified class methods carry none. BT-4504: every scalar literal
/// kind decodes from the term it compiles to; a term no literal compiles to
/// decodes as no constant.
#[test]
fn constant_class_methods_survive_etf_meta() {
    use beamtalk_core::ast::ConstantValue;
    use eetf::{Binary, FixInteger, Float, List, Tuple};

    let method = || {
        Term::from(Map::from([
            (atom("arity"), Term::from(FixInteger::from(0))),
            (atom("param_types"), Term::from(List::from(vec![]))),
        ]))
    };
    let string = |s: &str| {
        Term::from(Tuple::from(vec![
            atom("beamtalk_string"),
            Term::from(Binary::from(s.as_bytes())),
        ]))
    };
    let selectors = [
        "protocolError",
        "computed",
        "real",
        "text",
        "symbolic",
        "none",
        "yes",
        "no",
        "list",
        "badString",
    ];
    let meta_map = Map::from([
        (atom("class"), atom("Errs")),
        (atom("superclass"), atom("Object")),
        (atom("meta_version"), Term::from(FixInteger::from(2))),
        (atom("fields"), Term::from(List::from(vec![]))),
        (
            atom("method_info"),
            Term::from(Map::from([(atom("protocolError"), method())])),
        ),
        (
            atom("class_method_info"),
            Term::from(Map::from(
                selectors
                    .iter()
                    .map(|sel| (atom(sel), method()))
                    .collect::<std::collections::HashMap<_, _>>(),
            )),
        ),
        (
            atom("constant_class_methods"),
            Term::from(Map::from([
                (atom("protocolError"), Term::from(FixInteger::from(-3))),
                (
                    atom("real"),
                    Term::from(Float::try_from(1.5).expect("finite")),
                ),
                (atom("text"), string("hi")),
                (atom("symbolic"), atom("one")),
                (atom("none"), atom("nil")),
                (atom("yes"), atom("true")),
                (atom("no"), atom("false")),
                (
                    atom("list"),
                    Term::from(List::from(vec![Term::from(FixInteger::from(1))])),
                ),
                (
                    atom("badString"),
                    Term::from(Tuple::from(vec![
                        atom("beamtalk_string"),
                        Term::from(Binary::from(&[0xff_u8][..])),
                    ])),
                ),
            ])),
        ),
    ]);
    let classes = parse_class_hierarchy_from_term(&Term::from(Map::from([(
        atom("Errs"),
        Term::from(meta_map),
    )])));
    let info = &classes[0];
    let class_method = |sel: &str| {
        info.class_methods
            .iter()
            .find(|m| m.selector == sel)
            .unwrap_or_else(|| panic!("class method {sel}"))
            .constant_value
            .clone()
    };
    for (sel, expected) in [
        ("protocolError", Some(ConstantValue::Integer(-3))),
        ("computed", None),
        ("real", Some(ConstantValue::Float(1.5))),
        ("text", Some(ConstantValue::String("hi".into()))),
        ("symbolic", Some(ConstantValue::Symbol("one".into()))),
        ("none", Some(ConstantValue::Nil)),
        ("yes", Some(ConstantValue::True)),
        ("no", Some(ConstantValue::False)),
        ("list", None),
        ("badString", None),
    ] {
        assert_eq!(class_method(sel), expected, "class method {sel}");
    }
    assert_eq!(info.methods[0].constant_value, None);
}

/// BT-4930: `__beamtalk_meta` carries `'native' => 'true'` for a `native:`
/// class and decode reads it back; a `.beam` built before the flag existed (no
/// `native` key) decodes as non-native without error.
#[test]
fn parse_class_hierarchy_reads_the_native_flag() {
    use eetf::List;

    let meta = |native: Option<&str>| {
        let mut m = Map::from([
            (atom("class"), atom("Host")),
            (atom("superclass"), atom("Value")),
            (atom("is_value"), atom("true")),
            (atom("fields"), Term::from(List::from(vec![]))),
            (atom("class_fields"), Term::from(List::from(vec![]))),
        ]);
        if let Some(v) = native {
            m.map.insert(atom("native"), atom(v));
        }
        let term = Term::from(Map::from([(atom("Host"), Term::from(m))]));
        parse_class_hierarchy_from_term(&term)
    };

    let flagged = meta(Some("true"));
    assert_eq!(flagged.len(), 1);
    assert!(flagged[0].is_native, "flag 'true' must decode as native");
    let old = meta(None);
    assert_eq!(old.len(), 1, "a .beam without the flag must still decode");
    assert!(!old[0].is_native, "absent flag must decode as non-native");
}

/// BT-4930: the decoded native flag reaches `threads_actor_state`, the one rule
/// behind the static `CompiledSelfSend`/`super`-send classification. A native
/// actor from a compiled dependency used to look like a state-threading actor;
/// it must now agree with the same class declared in source.
#[test]
fn decoded_native_actor_does_not_thread_actor_state() {
    use beamtalk_core::semantic_analysis::ClassHierarchy;
    use eetf::List;

    let decode = |native: bool| {
        let mut m = Map::from([
            (atom("class"), atom("NatActor")),
            (atom("superclass"), atom("Actor")),
            (atom("fields"), Term::from(List::from(vec![]))),
            (atom("class_fields"), Term::from(List::from(vec![]))),
        ]);
        if native {
            m.map.insert(atom("native"), atom("true"));
        }
        let term = Term::from(Map::from([(atom("NatActor"), Term::from(m))]));
        let mut h = ClassHierarchy::with_builtins();
        for info in parse_class_hierarchy_from_term(&term) {
            h.insert_class(info.name.clone(), info);
        }
        h
    };
    assert!(!decode(true).threads_actor_state("NatActor"));
    assert!(decode(false).threads_actor_state("NatActor"));
}

/// BT-4961: a `native:` actor that arrives only as compiled metadata (no source)
/// is enough for the validator: a source subclass without `native:` is an error,
/// one that redeclares `native:` is not, and a `.beam` built before the flag
/// existed gets no check.
#[test]
fn decoded_native_actor_parent_rejects_a_subclass_without_native() {
    use beamtalk_core::semantic_analysis::{AnalysisContext, analyse_full};
    use eetf::List;

    let analyse = |native: bool, src: &str| {
        let mut m = Map::from([
            (atom("class"), atom("Counter")),
            (atom("superclass"), atom("Actor")),
            (atom("fields"), Term::from(List::from(vec![]))),
            (atom("class_fields"), Term::from(List::from(vec![]))),
        ]);
        if native {
            m.map.insert(atom("native"), atom("true"));
        }
        let term = Term::from(Map::from([(atom("Counter"), Term::from(m))]));
        let infos = parse_class_hierarchy_from_term(&term);
        let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
        let (module, _) = beamtalk_core::source_analysis::parse(tokens);
        let package = beamtalk_core::semantic_analysis::PackageContext::new().with_classes(infos);
        let ctx = AnalysisContext::default()
            .with_current_package("app")
            .with_package(&package);
        analyse_full(&module, ctx)
            .diagnostics
            .iter()
            .filter(|d| d.message.contains("must declare its own `native:`"))
            .count()
    };
    let plain = "Counter subclass: Sub\n  extra => 1\n";
    assert_eq!(analyse(true, plain), 1);
    assert_eq!(
        analyse(
            true,
            "Counter subclass: Sub native: other\n  more -> Integer => self delegate\n"
        ),
        0
    );
    assert_eq!(analyse(false, plain), 0);
}

/// BT-6368: a user generic class's `type_params` and a subclass's
/// `superclass_type_args` (`Box(Small) subclass: B`, `Box(T) subclass: C(T)`)
/// must survive the `__beamtalk_meta/0` round trip, or a live recheck sees
/// the class without its generics.
#[test]
fn generic_class_params_and_superclass_args_survive_etf_meta() {
    use beamtalk_core::semantic_analysis::class_hierarchy::{DeclaredType, SuperclassTypeArg};
    use eetf::{FixInteger, List};

    let meta = |superclass: &str, type_params: Vec<Term>, super_args: Vec<Term>| {
        Term::from(Map::from([
            (atom("superclass"), atom(superclass)),
            (atom("meta_version"), Term::from(FixInteger::from(2))),
            (atom("is_sealed"), atom("false")),
            (atom("is_abstract"), atom("false")),
            (atom("is_value"), atom("false")),
            (atom("is_typed"), atom("false")),
            (atom("fields"), Term::from(List::from(vec![]))),
            (atom("field_types"), Term::from(Map::from([]))),
            (atom("type_params"), Term::from(List::from(type_params))),
            (
                atom("superclass_type_args"),
                Term::from(List::from(super_args)),
            ),
            (atom("method_info"), Term::from(Map::from([]))),
            (atom("class_method_info"), Term::from(Map::from([]))),
        ]))
    };
    let type_param = |name: &str, index: i32| {
        Term::from(eetf::Tuple::from(vec![
            atom("type_param"),
            atom(name),
            Term::from(FixInteger::from(index)),
        ]))
    };

    let term = Term::from(Map::from([
        (atom("Box"), meta("Object", vec![atom("T")], vec![])),
        (atom("Small"), meta("Box", vec![], vec![atom("Integer")])),
        (
            atom("Fwd"),
            meta("Box", vec![atom("U")], vec![type_param("U", 0)]),
        ),
    ]));
    let classes = parse_class_hierarchy_from_term(&term);
    let get = |n: &str| classes.iter().find(|c| c.name == n).unwrap();

    assert_eq!(get("Box").type_params, vec!["T"]);
    assert_eq!(
        get("Small").superclass_type_args,
        vec![SuperclassTypeArg::Concrete {
            declared: DeclaredType::simple("Integer")
        }]
    );
    assert_eq!(get("Fwd").type_params, vec!["U"]);
    assert_eq!(
        get("Fwd").superclass_type_args,
        vec![SuperclassTypeArg::ParamRef { param_index: 0 }]
    );

    // Positional list: one undecodable element drops the whole list.
    let bad = Term::from(Map::from([(
        atom("Bad"),
        meta("Box", vec![], vec![atom("Integer"), atom("none")]),
    )]));
    assert!(
        parse_class_hierarchy_from_term(&bad)[0]
            .superclass_type_args
            .is_empty()
    );
}

/// BT-6644: a `.beam` artifact with no `fields` key has an *unknown* field
/// set, not an empty one. It decodes with `surface_incomplete` so the
/// undeclared-field check does not read `state: []` as "no fields declared".
#[test]
fn missing_fields_key_decodes_as_an_unknown_field_set() {
    let meta = |with_fields: bool| {
        let mut entries = vec![
            (atom("class"), atom("old_counter")),
            (atom("superclass"), atom("Actor")),
            (atom("meta_version"), Term::from(eetf::FixInteger::from(2))),
            (atom("is_sealed"), atom("false")),
            (atom("is_abstract"), atom("false")),
            (atom("is_value"), atom("false")),
            (atom("is_typed"), atom("false")),
        ];
        if with_fields {
            entries.push((atom("fields"), Term::from(List::from(vec![]))));
        }
        Term::from(Map::from([(
            atom("old_counter"),
            Term::from(Map::from(
                entries
                    .into_iter()
                    .collect::<std::collections::HashMap<_, _>>(),
            )),
        )]))
    };
    let without = parse_class_hierarchy_from_term(&meta(false));
    let with = parse_class_hierarchy_from_term(&meta(true));
    assert!(without[0].surface_incomplete, "no `fields` key: unknown");
    assert!(!with[0].surface_incomplete, "empty `fields`: known empty");
}

/// BT-6644: `'has_dynamic_field_writer'` survives the `__beamtalk_meta` wire,
/// and an artifact without the key decodes as "may write".
#[test]
fn has_dynamic_field_writer_survives_the_meta_wire() {
    let meta = |flag: Option<&str>| {
        let mut entries: Vec<(Term, Term)> = vec![
            (atom("class"), atom("dyn")),
            (atom("superclass"), atom("Actor")),
            (atom("meta_version"), Term::from(eetf::FixInteger::from(2))),
            (atom("is_sealed"), atom("false")),
            (atom("is_abstract"), atom("false")),
            (atom("is_value"), atom("false")),
            (atom("is_typed"), atom("false")),
            (atom("fields"), Term::from(List::from(vec![]))),
        ];
        if let Some(f) = flag {
            entries.push((atom("has_dynamic_field_writer"), atom(f)));
        }
        Term::from(Map::from([(
            atom("dyn"),
            Term::from(Map::from(
                entries
                    .into_iter()
                    .collect::<std::collections::HashMap<_, _>>(),
            )),
        )]))
    };
    assert!(parse_class_hierarchy_from_term(&meta(Some("true")))[0].has_dynamic_field_writer);
    assert!(!parse_class_hierarchy_from_term(&meta(Some("false")))[0].has_dynamic_field_writer);
    // A real meta map from before the key existed: unknown, so "may write".
    assert!(parse_class_hierarchy_from_term(&meta(None))[0].has_dynamic_field_writer);
}

/// BT-7391 (ADR 0071): which fields are `internal` reaches the checks of a class that
/// is known from its loaded module only.
#[test]
fn internal_fields_survive_etf_meta() {
    use eetf::{FixInteger, List};

    let parse = |internal: Option<Term>| {
        let mut meta = Map::from([
            (atom("class"), atom("Template")),
            (atom("superclass"), atom("Value")),
            (atom("meta_version"), Term::from(FixInteger::from(2))),
            (
                atom("fields"),
                Term::from(List::from(vec![atom("name"), atom("nodes")])),
            ),
        ]);
        if let Some(internal) = internal {
            meta.map.insert(atom("internal_fields"), internal);
        }
        let hierarchy = Term::from(Map::from([(atom("Template"), Term::from(meta))]));
        let mut classes = parse_class_hierarchy_from_term(&hierarchy);
        assert_eq!(classes.len(), 1);
        classes.remove(0).internal_state
    };
    let named = parse(Some(Term::from(List::from(vec![atom("nodes")]))));
    assert_eq!(
        named.iter().map(ToString::to_string).collect::<Vec<_>>(),
        ["nodes"]
    );
    assert!(
        parse(None).is_empty(),
        "a class compiled before it has none"
    );
}
