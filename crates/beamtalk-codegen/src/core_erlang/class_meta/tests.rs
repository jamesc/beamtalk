// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0098: `__beamtalk_meta` map construction — toolchain provenance, type
//! params, package, kind, and visibility — plus ADR 0068's `MetaTypeRepr`
//! conversion and rendering.

use super::*;
use beamtalk_core::ast::{
    ClassDefinition, ClassKind, Identifier, KeywordPart, MessageSelector, MethodDefinition, Module,
    ParameterDefinition, ShapeVersionDeclaration, TypeAnnotation, TypeParamDecl,
};
use beamtalk_core::source_analysis::Span;
use beamtalk_core::test_helpers::test_support::{empty_module, make_actor_class};

fn s() -> Span {
    Span::new(0, 0)
}

// ─── ADR 0098: `__beamtalk_meta` map construction ──────────────────────────

#[test]
fn test_meta_method_info_map_with_type_params() {
    let entries: Vec<MethodInfoEntry> = vec![(
        "unwrap".to_string(),
        0,
        MetaTypeRepr::TypeParam {
            name: "T".to_string(),
            index: 0,
        },
        vec![],
        true,
        false,
    )];
    let doc = CoreErlangGenerator::meta_method_info_map(&entries);
    let output = doc.to_pretty_string();
    assert!(
        output.contains("{'type_param', 'T', 0}"),
        "method_info map should contain type_param tagged tuple. Got: {output}"
    );
}

#[test]
fn test_meta_type_params_in_meta_map() {
    // Build a generic class and verify type_params appears in meta map
    let mut class = make_actor_class("Container");
    class.type_params = vec![
        TypeParamDecl::new(Identifier::new("T", s())),
        TypeParamDecl::new(Identifier::new("E", s())),
    ];
    let module = Module {
        pipeline_sends: beamtalk_core::ast::PipelineSends::default(),
        literal_comments: beamtalk_core::ast::LiteralComments::default(),
        classes: vec![class],
        span: s(),
        ..empty_module()
    };
    let doc = CoreErlangGenerator::build_meta_map_doc(
        module.classes.first().unwrap(),
        &module,
        false,
        false,
        None,
        MetaProvenance::default(),
    );
    let output = doc.to_pretty_string();
    assert!(
        output.contains("'type_params' => ['T', 'E']"),
        "meta map should include type_params list. Got: {output}"
    );
}

/// BT-6368: `Box(T) subclass: Fwd(T)` and `Box(Integer) subclass: Small`
/// bake the superclass type arguments into the meta map.
#[test]
fn test_meta_superclass_type_args_in_meta_map() {
    use beamtalk_core::ast::TypeAnnotation;
    let mut class = make_actor_class("Fwd");
    class.type_params = vec![TypeParamDecl::new(Identifier::new("T", s()))];
    class.superclass_type_args = vec![
        TypeAnnotation::simple("T", s()),
        TypeAnnotation::simple("Integer", s()),
    ];
    let module = Module {
        classes: vec![class],
        span: s(),
        ..empty_module()
    };
    let output = CoreErlangGenerator::build_meta_map_doc(
        module.classes.first().unwrap(),
        &module,
        false,
        false,
        None,
        MetaProvenance::default(),
    )
    .to_pretty_string();
    assert!(
        output.contains("'superclass_type_args' => [{'type_param', 'T', 0}, 'Integer']"),
        "meta map should include superclass_type_args. Got: {output}"
    );
}

/// Helper: build a single-class module from an actor class (ADR 0098 tests).
fn module_with(class: ClassDefinition) -> Module {
    Module {
        pipeline_sends: beamtalk_core::ast::PipelineSends::default(),
        literal_comments: beamtalk_core::ast::LiteralComments::default(),
        classes: vec![class],
        span: s(),
        ..empty_module()
    }
}

#[test]
fn test_meta_provenance_keys_emitted_when_supplied() {
    // ADR 0098 Phase 3: a known toolchain bakes beamtalk_version + otp_release
    // into __beamtalk_meta as binary string literals (the same compound OTP key
    // the stamp uses — never a runtime system_info call).
    let module = module_with(make_actor_class("Counter"));
    let provenance = MetaProvenance {
        beamtalk_version: Some("0.4.0-dev+abc123"),
        otp_release: Some("28-16.4"),
        ..MetaProvenance::default()
    };
    let output = CoreErlangGenerator::build_meta_map_doc(
        module.classes.first().unwrap(),
        &module,
        false,
        false,
        None,
        provenance,
    )
    .to_pretty_string();

    assert!(
        output.contains("'beamtalk_version' => "),
        "meta map should include beamtalk_version key. Got: {output}"
    );
    assert!(
        output.contains("'otp_release' => "),
        "meta map should include otp_release key. Got: {output}"
    );
    // Values are baked verbatim as binary literals.
    assert!(
        output.contains(&beamtalk_cerl_doc::binary::binary_string_literal(
            "0.4.0-dev+abc123"
        )),
        "beamtalk_version value not baked correctly. Got: {output}"
    );
    assert!(
        output.contains(&beamtalk_cerl_doc::binary::binary_string_literal("28-16.4")),
        "otp_release value not baked correctly. Got: {output}"
    );
}

#[test]
fn test_meta_provenance_keys_absent_by_default() {
    // REPL / test / older-toolchain codegen supplies no provenance; the keys
    // must be omitted entirely (readers treat absence as a stale module).
    let module = module_with(make_actor_class("Counter"));
    let output = CoreErlangGenerator::build_meta_map_doc(
        module.classes.first().unwrap(),
        &module,
        false,
        false,
        None,
        MetaProvenance::default(),
    )
    .to_pretty_string();

    assert!(
        !output.contains("beamtalk_version"),
        "meta map must omit beamtalk_version when unknown. Got: {output}"
    );
    assert!(
        !output.contains("otp_release"),
        "meta map must omit otp_release when unknown. Got: {output}"
    );
}

#[test]
fn test_meta_provenance_version_only_when_otp_unknown() {
    // OTP probe failed but the version is known: emit beamtalk_version alone.
    let module = module_with(make_actor_class("Counter"));
    let provenance = MetaProvenance {
        beamtalk_version: Some("1.2.3"),
        otp_release: None,
        ..MetaProvenance::default()
    };
    let output = CoreErlangGenerator::build_meta_map_doc(
        module.classes.first().unwrap(),
        &module,
        false,
        false,
        None,
        provenance,
    )
    .to_pretty_string();

    assert!(
        output.contains("'beamtalk_version' => "),
        "beamtalk_version should be present. Got: {output}"
    );
    assert!(
        !output.contains("otp_release"),
        "otp_release must be omitted when OTP is unknown. Got: {output}"
    );
}

#[test]
fn test_meta_type_params_empty_for_non_generic() {
    let class = make_actor_class("Counter");
    let module = Module {
        pipeline_sends: beamtalk_core::ast::PipelineSends::default(),
        literal_comments: beamtalk_core::ast::LiteralComments::default(),
        classes: vec![class],
        span: s(),
        ..empty_module()
    };
    let doc = CoreErlangGenerator::build_meta_map_doc(
        module.classes.first().unwrap(),
        &module,
        false,
        false,
        None,
        MetaProvenance::default(),
    );
    let output = doc.to_pretty_string();
    assert!(
        output.contains("'type_params' => []"),
        "non-generic class should have empty type_params. Got: {output}"
    );
}

#[test]
fn test_meta_map_includes_package_name() {
    let class = make_actor_class("Counter");
    let module = Module {
        pipeline_sends: beamtalk_core::ast::PipelineSends::default(),
        literal_comments: beamtalk_core::ast::LiteralComments::default(),
        classes: vec![class],
        span: s(),
        ..empty_module()
    };
    let doc = CoreErlangGenerator::build_meta_map_doc(
        module.classes.first().unwrap(),
        &module,
        false,
        false,
        Some("my_counter"),
        MetaProvenance::default(),
    );
    let output = doc.to_pretty_string();
    assert!(
        output.contains("'package' => 'my_counter'"),
        "meta map should include package name. Got: {output}"
    );
}

#[test]
fn test_meta_map_package_none_without_package() {
    let class = make_actor_class("Counter");
    let module = Module {
        pipeline_sends: beamtalk_core::ast::PipelineSends::default(),
        literal_comments: beamtalk_core::ast::LiteralComments::default(),
        classes: vec![class],
        span: s(),
        ..empty_module()
    };
    let doc = CoreErlangGenerator::build_meta_map_doc(
        module.classes.first().unwrap(),
        &module,
        false,
        false,
        None,
        MetaProvenance::default(),
    );
    let output = doc.to_pretty_string();
    assert!(
        output.contains("'package' => 'none'"),
        "meta map should have 'none' package when no package. Got: {output}"
    );
}

#[test]
fn test_meta_map_includes_kind_actor() {
    let class = make_actor_class("Counter");
    let module = Module {
        pipeline_sends: beamtalk_core::ast::PipelineSends::default(),
        literal_comments: beamtalk_core::ast::LiteralComments::default(),
        classes: vec![class],
        span: s(),
        ..empty_module()
    };
    let doc = CoreErlangGenerator::build_meta_map_doc(
        module.classes.first().unwrap(),
        &module,
        false,
        false,
        None,
        MetaProvenance::default(),
    );
    let output = doc.to_pretty_string();
    assert!(
        output.contains("'kind' => 'actor'"),
        "actor class meta should have kind 'actor'. Got: {output}"
    );
}

#[test]
fn test_meta_map_includes_kind_value() {
    let mut class = make_actor_class("Point");
    class.class_kind = ClassKind::Value;
    let module = Module {
        pipeline_sends: beamtalk_core::ast::PipelineSends::default(),
        literal_comments: beamtalk_core::ast::LiteralComments::default(),
        classes: vec![class],
        span: s(),
        ..empty_module()
    };
    let doc = CoreErlangGenerator::build_meta_map_doc(
        module.classes.first().unwrap(),
        &module,
        false,
        false,
        None,
        MetaProvenance::default(),
    );
    let output = doc.to_pretty_string();
    assert!(
        output.contains("'kind' => 'value'"),
        "value class meta should have kind 'value'. Got: {output}"
    );
}

#[test]
fn test_extract_package_from_module_name() {
    assert_eq!(
        extract_package_from_module_name("bt@my_counter@counter"),
        Some("my_counter".to_string())
    );
    assert_eq!(
        extract_package_from_module_name("bt@stdlib@integer"),
        Some("stdlib".to_string())
    );
    assert_eq!(extract_package_from_module_name("beamtalk_integer"), None);
    assert_eq!(extract_package_from_module_name("bt@"), None);
    assert_eq!(extract_package_from_module_name("bt@@x"), None);
    assert_eq!(
        extract_package_from_module_name("bt@pkg@sub@dir@class"),
        Some("pkg".to_string())
    );
}

#[test]
fn test_meta_map_visibility_public_by_default() {
    let class = make_actor_class("Counter");
    let module = Module {
        pipeline_sends: beamtalk_core::ast::PipelineSends::default(),
        literal_comments: beamtalk_core::ast::LiteralComments::default(),
        classes: vec![class],
        span: s(),
        ..empty_module()
    };
    let doc = CoreErlangGenerator::build_meta_map_doc(
        module.classes.first().unwrap(),
        &module,
        false,
        false,
        None,
        MetaProvenance::default(),
    );
    let output = doc.to_pretty_string();
    assert!(
        output.contains("'visibility' => 'public'"),
        "non-internal class should have visibility 'public'. Got: {output}"
    );
}

#[test]
fn test_meta_map_visibility_internal() {
    let mut class = make_actor_class("Helper");
    class.is_internal = true;
    let module = Module {
        pipeline_sends: beamtalk_core::ast::PipelineSends::default(),
        literal_comments: beamtalk_core::ast::LiteralComments::default(),
        classes: vec![class],
        span: s(),
        ..empty_module()
    };
    let doc = CoreErlangGenerator::build_meta_map_doc(
        module.classes.first().unwrap(),
        &module,
        false,
        false,
        None,
        MetaProvenance::default(),
    );
    let output = doc.to_pretty_string();
    assert!(
        output.contains("'visibility' => 'internal'"),
        "internal class should have visibility 'internal'. Got: {output}"
    );
}

#[test]
fn test_method_info_visibility_public_by_default() {
    let entries: Vec<MethodInfoEntry> = vec![(
        "getValue".to_string(),
        0,
        MetaTypeRepr::None,
        vec![],
        false,
        false,
    )];
    let doc = CoreErlangGenerator::meta_method_info_map(&entries);
    let output = doc.to_pretty_string();
    assert!(
        output.contains("'visibility' => 'public'"),
        "non-internal method should have visibility 'public'. Got: {output}"
    );
}

#[test]
fn test_method_info_visibility_internal() {
    let entries: Vec<MethodInfoEntry> = vec![(
        "helperMethod".to_string(),
        0,
        MetaTypeRepr::None,
        vec![],
        false,
        true,
    )];
    let doc = CoreErlangGenerator::meta_method_info_map(&entries);
    let output = doc.to_pretty_string();
    assert!(
        output.contains("'visibility' => 'internal'"),
        "internal method should have visibility 'internal'. Got: {output}"
    );
}

// ─── ADR 0068: `MetaTypeRepr` conversion and rendering ─────────────────────

#[test]
fn test_meta_type_repr_none_renders_none_atom() {
    let doc = CoreErlangGenerator::meta_type_repr_doc(&MetaTypeRepr::None);
    assert_eq!(doc.to_pretty_string(), "'none'");
}

#[test]
fn test_meta_type_repr_atom_renders_quoted() {
    let doc = CoreErlangGenerator::meta_type_repr_doc(&MetaTypeRepr::Atom("Integer".to_string()));
    assert_eq!(doc.to_pretty_string(), "'Integer'");
}

#[test]
fn test_meta_type_repr_type_param_renders_tagged_tuple() {
    let doc = CoreErlangGenerator::meta_type_repr_doc(&MetaTypeRepr::TypeParam {
        name: "T".to_string(),
        index: 0,
    });
    assert_eq!(doc.to_pretty_string(), "{'type_param', 'T', 0}");
}

#[test]
fn test_meta_type_repr_type_param_method_local() {
    let doc = CoreErlangGenerator::meta_type_repr_doc(&MetaTypeRepr::TypeParam {
        name: "R".to_string(),
        index: -1,
    });
    assert_eq!(doc.to_pretty_string(), "{'type_param', 'R', -1}");
}

#[test]
fn test_meta_type_repr_generic_renders_tagged_tuple() {
    let doc = CoreErlangGenerator::meta_type_repr_doc(&MetaTypeRepr::Generic {
        base: "Result".to_string(),
        parameters: vec![
            MetaTypeRepr::TypeParam {
                name: "T".to_string(),
                index: 0,
            },
            MetaTypeRepr::TypeParam {
                name: "E".to_string(),
                index: 1,
            },
        ],
    });
    assert_eq!(
        doc.to_pretty_string(),
        "{'generic', 'Result', [{'type_param', 'T', 0}, {'type_param', 'E', 1}]}"
    );
}

#[test]
fn test_meta_type_repr_union_renders_tagged_tuple() {
    // `Integer | String` → `{'union', ['Integer', 'String']}`.
    let doc = CoreErlangGenerator::meta_type_repr_doc(&MetaTypeRepr::Union(vec![
        MetaTypeRepr::Atom("Integer".to_string()),
        MetaTypeRepr::Atom("String".to_string()),
    ]));
    assert_eq!(doc.to_pretty_string(), "{'union', ['Integer', 'String']}");
}

#[test]
fn test_meta_type_repr_singleton_renders_tagged_tuple() {
    // `#north` → `{'singleton', 'north'}`.
    let doc =
        CoreErlangGenerator::meta_type_repr_doc(&MetaTypeRepr::Singleton("north".to_string()));
    assert_eq!(doc.to_pretty_string(), "{'singleton', 'north'}");
}

#[test]
fn test_meta_type_repr_generic_of_union_nests_tagged_tuples() {
    // `Result(Integer | String, Error)` — Union nested inside
    // Generic, exercising the shared `meta_type_repr_list_doc` helper.
    let doc = CoreErlangGenerator::meta_type_repr_doc(&MetaTypeRepr::Generic {
        base: "Result".to_string(),
        parameters: vec![
            MetaTypeRepr::Union(vec![
                MetaTypeRepr::Atom("Integer".to_string()),
                MetaTypeRepr::Atom("String".to_string()),
            ]),
            MetaTypeRepr::Atom("Error".to_string()),
        ],
    });
    assert_eq!(
        doc.to_pretty_string(),
        "{'generic', 'Result', [{'union', ['Integer', 'String']}, 'Error']}"
    );
}

#[test]
fn test_declared_type_to_meta_repr_union_converts_structurally() {
    // `declared_type_to_meta_repr` — not the pre-existing
    // atom-of-rendered-string fallback — handles `Union` structurally.
    let dt = DeclaredType::Union(vec![
        DeclaredType::simple("Integer"),
        DeclaredType::simple("String"),
    ]);
    let repr = CoreErlangGenerator::declared_type_to_meta_repr(&dt, &[]);
    assert_eq!(
        repr,
        MetaTypeRepr::Union(vec![
            MetaTypeRepr::Atom("Integer".to_string()),
            MetaTypeRepr::Atom("String".to_string()),
        ])
    );
}

#[test]
fn test_declared_type_to_meta_repr_singleton_converts_structurally() {
    let dt = DeclaredType::singleton("north");
    let repr = CoreErlangGenerator::declared_type_to_meta_repr(&dt, &[]);
    assert_eq!(repr, MetaTypeRepr::Singleton("north".to_string()));
}

#[test]
fn test_type_annotation_to_meta_repr_simple_concrete() {
    let ta = TypeAnnotation::simple("Integer", s());
    let class_tp = vec![];
    let repr = CoreErlangGenerator::type_annotation_to_meta_repr(&ta, &class_tp);
    assert_eq!(repr, MetaTypeRepr::Atom("Integer".to_string()));
}

#[test]
fn test_type_annotation_to_meta_repr_simple_type_param() {
    let ta = TypeAnnotation::simple("T", s());
    let class_tp = vec![
        TypeParamDecl::new(Identifier::new("T", s())),
        TypeParamDecl::new(Identifier::new("E", s())),
    ];
    let repr = CoreErlangGenerator::type_annotation_to_meta_repr(&ta, &class_tp);
    assert_eq!(
        repr,
        MetaTypeRepr::TypeParam {
            name: "T".to_string(),
            index: 0,
        }
    );
}

#[test]
fn test_type_annotation_to_meta_repr_method_local_type_param() {
    // 'R' is a single uppercase letter not in class type_params → method-local
    let ta = TypeAnnotation::simple("R", s());
    let class_tp = vec![TypeParamDecl::new(Identifier::new("T", s()))];
    let repr = CoreErlangGenerator::type_annotation_to_meta_repr(&ta, &class_tp);
    assert_eq!(
        repr,
        MetaTypeRepr::TypeParam {
            name: "R".to_string(),
            index: -1,
        }
    );
}

#[test]
fn test_type_annotation_to_meta_repr_generic_with_type_params() {
    // Result(R, E) where class has T, E → R is method-local (-1), E is class param (1)
    let ta = TypeAnnotation::generic(
        Identifier::new("Result", s()),
        vec![
            TypeAnnotation::simple("R", s()),
            TypeAnnotation::simple("E", s()),
        ],
        s(),
    );
    let class_tp = vec![
        TypeParamDecl::new(Identifier::new("T", s())),
        TypeParamDecl::new(Identifier::new("E", s())),
    ];
    let repr = CoreErlangGenerator::type_annotation_to_meta_repr(&ta, &class_tp);
    assert_eq!(
        repr,
        MetaTypeRepr::Generic {
            base: "Result".to_string(),
            parameters: vec![
                MetaTypeRepr::TypeParam {
                    name: "R".to_string(),
                    index: -1,
                },
                MetaTypeRepr::TypeParam {
                    name: "E".to_string(),
                    index: 1,
                },
            ],
        }
    );
}

// ─── ADR 0123 §1/§2: `'shape_version'` / `'shape_migrations'` meta ────────

/// Builds a `migrateFromVN:` class-side method with an empty body and no
/// return type — the tests below only need the selector shape to be
/// recognized by `meta_shape_migrations_entry`.
fn make_migrate_from_v_method(version: u32) -> MethodDefinition {
    let span = s();
    let mut m = MethodDefinition::new(
        MessageSelector::Keyword(vec![KeywordPart::new(
            format!("migrateFromV{version}:"),
            span,
        )]),
        vec![ParameterDefinition::new(Identifier::new("old", span))],
        Vec::new(),
        span,
    );
    m.is_class_method = true;
    m
}

#[test]
fn test_meta_omits_shape_version_when_undeclared() {
    let class = make_actor_class("Plain");
    let module = module_with(class.clone());
    let doc = CoreErlangGenerator::build_meta_map_doc(
        &class,
        &module,
        false,
        false,
        None,
        MetaProvenance::default(),
    );
    let output = doc.to_pretty_string();
    assert!(
        !output.contains("shape_version"),
        "meta map should omit 'shape_version' for a class with no shapeVersion: clause. Got: {output}"
    );
    assert!(
        !output.contains("shape_migrations"),
        "meta map should omit 'shape_migrations' for a class with no migrateFromVN: methods. Got: {output}"
    );
}

#[test]
fn test_meta_emits_declared_shape_version() {
    let mut class = make_actor_class("Cart");
    class.shape_version = Some(ShapeVersionDeclaration {
        version: 2,
        span: s(),
    });
    let module = module_with(class.clone());
    let doc = CoreErlangGenerator::build_meta_map_doc(
        &class,
        &module,
        false,
        false,
        None,
        MetaProvenance::default(),
    );
    let output = doc.to_pretty_string();
    assert!(
        output.contains("'shape_version' => 2"),
        "meta map should emit the declared shapeVersion: 2. Got: {output}"
    );
}

#[test]
fn test_meta_emits_shape_migrations_table_sorted_by_version() {
    let mut class = make_actor_class("Cart");
    class.shape_version = Some(ShapeVersionDeclaration {
        version: 3,
        span: s(),
    });
    // Declared out of order — the emitted table must be sorted by version.
    class.class_methods = vec![make_migrate_from_v_method(2), make_migrate_from_v_method(1)];
    let module = module_with(class.clone());
    let doc = CoreErlangGenerator::build_meta_map_doc(
        &class,
        &module,
        false,
        false,
        None,
        MetaProvenance::default(),
    );
    let output = doc.to_pretty_string();
    assert!(
        output.contains("'shape_migrations' => ~{1 => 'migrateFromV1:', 2 => 'migrateFromV2:'}~"),
        "meta map should emit the shape_migrations table sorted by version. Got: {output}"
    );
}

#[test]
fn test_meta_shape_migrations_excludes_non_matching_class_methods() {
    let mut class = make_actor_class("Cart");
    class.class_methods = vec![make_migrate_from_v_method(1)];
    class.class_methods.push({
        let span = s();
        let mut m = MethodDefinition::new(
            MessageSelector::Unary("new".into()),
            Vec::new(),
            Vec::new(),
            span,
        );
        m.is_class_method = true;
        m
    });
    let module = module_with(class.clone());
    let doc = CoreErlangGenerator::build_meta_map_doc(
        &class,
        &module,
        false,
        false,
        None,
        MetaProvenance::default(),
    );
    let output = doc.to_pretty_string();
    assert!(
        output.contains("'shape_migrations' => ~{1 => 'migrateFromV1:'}~"),
        "meta map's shape_migrations table must only include migrateFromVN: methods. Got: {output}"
    );
}

// ─── ADR 0124 A2a: 'initialize_assigns' meta emission ─────────────────────

/// Parses `src` (a single class definition) into a `Module`, for tests that
/// need a real `initialize` method body rather than hand-built AST nodes.
fn parse_single_class_module(src: &str) -> Module {
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (module, diagnostics) = beamtalk_core::source_analysis::parse(tokens);
    assert!(
        diagnostics.is_empty(),
        "test fixture source should parse cleanly, got diagnostics: {diagnostics:?}"
    );
    module
}

#[test]
fn test_meta_map_emits_initialize_assigns() {
    let module = parse_single_class_module(
        "typed Actor subclass: Connection\n  \
         state: socket :: Socket\n  \
         initialize => self.socket := Socket open\n",
    );
    let class = module.classes.first().unwrap();
    let doc = CoreErlangGenerator::build_meta_map_doc(
        class,
        &module,
        false,
        false,
        None,
        MetaProvenance::default(),
    );
    let output = doc.to_pretty_string();
    assert!(
        output.contains("'initialize_assigns' => ['socket']"),
        "meta map should emit the class's own definitely-assigned slots. Got: {output}"
    );
}

#[test]
fn test_meta_map_initialize_assigns_empty_without_initialize() {
    let class = make_actor_class("Counter");
    let module = module_with(class.clone());
    let doc = CoreErlangGenerator::build_meta_map_doc(
        &class,
        &module,
        false,
        false,
        None,
        MetaProvenance::default(),
    );
    let output = doc.to_pretty_string();
    assert!(
        output.contains("'initialize_assigns' => []"),
        "a class with no initialize should emit an empty initialize_assigns list. Got: {output}"
    );
}

#[test]
fn test_meta_map_initialize_assigns_excludes_conditionally_assigned_slot() {
    // Only one arm of ifTrue: assigns `retries` — not definite (ADR 0124 §6).
    let module = parse_single_class_module(
        "typed Actor subclass: Connection\n  \
         state: socket :: Socket\n  \
         state: retries :: Integer = 0\n  \
         initialize =>\n    \
         self.retries > 0 ifTrue: [self.socket := Socket open]\n",
    );
    let class = module.classes.first().unwrap();
    let doc = CoreErlangGenerator::build_meta_map_doc(
        class,
        &module,
        false,
        false,
        None,
        MetaProvenance::default(),
    );
    let output = doc.to_pretty_string();
    assert!(
        output.contains("'initialize_assigns' => []"),
        "a slot assigned only inside ifTrue: (no else) must not appear. Got: {output}"
    );
}

#[test]
fn test_meta_process_bound_class_selectors_emitted_from_the_rust_list() {
    // ADR 0142 §1 rule 3 (BT-4299): every class carries the one Rust-owned
    // list, so the runtime never keeps a copy (the Erlang clauses routing part
    // of it are pinned by `beamtalk_process_bound_selectors_tests`).
    let module = module_with(make_actor_class("Counter"));
    let output = CoreErlangGenerator::build_meta_map_doc(
        module.classes.first().unwrap(),
        &module,
        false,
        false,
        None,
        MetaProvenance::default(),
    )
    .to_pretty_string();
    assert!(
        output.contains(
            "'process_bound_class_selectors' => ['new', 'new:', 'startLink', 'startLink:', \
             'spawn', 'spawnWith:', 'supervise', 'spawnAs:', 'spawnWith:as:', 'runAll', \
             'runAll:', 'run:', 'run:replay:', 'run:method:']"
        ),
        "meta map should carry the process-bound selector list. Got: {output}"
    );
}

// ─── ADR 0133 Phase 2: no `tier2_methods` / `tier2_class_methods` ──────────

#[test]
fn test_meta_carries_no_tier2_keys() {
    // ADR 0133 Phase 2 (BT-3904): no threaded entries are generated, so the
    // ADR 0132 keys are not emitted; the runtime reads a missing key as none.
    let module = module_with(make_actor_class("Counter"));
    let output = CoreErlangGenerator::build_meta_map_doc(
        module.classes.first().unwrap(),
        &module,
        false,
        false,
        None,
        MetaProvenance::default(),
    )
    .to_pretty_string();
    assert!(
        !output.contains("tier2_methods") && !output.contains("tier2_class_methods"),
        "meta map should carry no tier2 keys. Got: {output}"
    );
}

#[test]
fn test_meta_caller_safe_class_primitives_lists_only_primitive_signal_bodies() {
    // BT-4270: the runtime installs a class-literal signal send's caller-safe
    // raise key only while the defining module maps the selector to the key's
    // primitive here, so only a body that is exactly a caller-safe primitive
    // that compiles to the raise (in `Exception`) is listed.
    let module = parse_single_class_module(
        "Object subclass: Exception\n  \
         class signal: msg => @primitive \"classSignal:\"\n  \
         class signal => @primitive \"classSignal\"\n  \
         class loud: msg => self signal: msg\n  \
         class other => @primitive \"classClass\"\n",
    );
    let output = CoreErlangGenerator::build_meta_map_doc(
        module.classes.first().unwrap(),
        &module,
        false,
        false,
        None,
        MetaProvenance::default(),
    )
    .to_pretty_string();
    assert!(
        output.contains(
            "'caller_safe_class_primitives' => ~{'signal:' => 'classSignal:', 'signal' => 'classSignal'}~"
        ),
        "the primitive signal bodies are listed, nothing else. Got: {output}"
    );

    // The same primitive name in another class lowers to the runtime
    // placeholder, not the raise, so it is never certified.
    let other = parse_single_class_module(
        "Object subclass: Raising\n  \
         class signal: msg => @primitive \"classSignal:\"\n",
    );
    let output = CoreErlangGenerator::build_meta_map_doc(
        other.classes.first().unwrap(),
        &other,
        false,
        false,
        None,
        MetaProvenance::default(),
    )
    .to_pretty_string();
    assert!(
        !output.contains("'caller_safe_class_primitives'"),
        "a non-Exception class is not certified. Got: {output}"
    );

    let plain = module_with(make_actor_class("Counter"));
    let output = CoreErlangGenerator::build_meta_map_doc(
        plain.classes.first().unwrap(),
        &plain,
        false,
        false,
        None,
        MetaProvenance::default(),
    )
    .to_pretty_string();
    assert!(
        !output.contains("'caller_safe_class_primitives'"),
        "omitted for a class with none. Got: {output}"
    );
}

/// BT-4621: the `method_info` entries codegen writes for a value class's
/// synthesized getters, `with*:` setters and keyword constructor carry the
/// same return types as the `MethodInfo`s the class hierarchy synthesizes
/// from the AST. The REPL types an earlier input's class from this
/// metadata, so a drift here hides it from `cascade-drops-update` and every
/// other check that reads a synthesized method's return type.
#[test]
fn test_meta_synthesized_value_methods_agree_with_hierarchy() {
    let cases = [
        "Value subclass: Pt\n  field: x :: Integer = 0\n  field: y = 0\n",
        "Value subclass: Box(T)\n  field: item :: T = nil\n  field: tags :: List(T) = #()\n",
        "Value subclass: Pt\n  field: x :: Integer = 0\n  withX: v -> Pt => self\n",
    ];
    for src in cases {
        let module = beamtalk_core::test_helpers::test_support::parse_bt(src);
        let class = module.classes.first().expect("fixture declares a class");
        let hierarchy =
            beamtalk_core::semantic_analysis::class_hierarchy::ClassHierarchy::build(&module).0;
        let info = hierarchy
            .get_class(class.name.name.as_str())
            .expect("class should be present");
        let auto = compute_auto_slot_methods(class);
        let instance =
            CoreErlangGenerator::meta_instance_method_entries(class, &module, auto.as_ref(), false);
        let class_side = CoreErlangGenerator::meta_class_method_entries(
            class,
            &module,
            auto.as_ref(),
            false,
            false,
        );
        let check =
            |methods: &[beamtalk_core::semantic_analysis::class_hierarchy::MethodInfo],
             entries: &[MethodInfoEntry]| {
                for method in methods.iter().filter(|m| {
                    m.doc
                        .as_deref()
                        .is_some_and(|d| d.contains("compiler-generated"))
                }) {
                    let entry = entries
                        .iter()
                        .find(|e| e.0 == method.selector.as_str())
                        .unwrap_or_else(|| {
                            panic!("{src}: no meta entry for `{}`", method.selector)
                        });
                    let expected = method
                        .return_type
                        .as_ref()
                        .map_or(MetaTypeRepr::None, |rt| {
                            CoreErlangGenerator::declared_type_to_meta_repr(rt, &class.type_params)
                        });
                    assert_eq!(
                        entry.2, expected,
                        "{src}: return type of synthesized `{}`",
                        method.selector
                    );
                }
            };
        check(&info.methods, &instance);
        check(&info.class_methods, &class_side);
    }
}

// ─── ADR 0147: map-shape field types in metadata ───────────────────────────

#[test]
fn test_meta_field_types_map_records_shape_as_dictionary() {
    // A shape lists every key, so its raw text can exceed Erlang's 255-byte
    // atom limit; metadata records it as `Dictionary`.
    let keys: String = (0..20)
        .map(|i| format!("#aVeryLongFieldKeyName{i} => String"))
        .collect::<Vec<_>>()
        .join(", ");
    let src = format!("Object subclass: Foo\n  state: cfg :: #{{{keys}}} = nil\n");
    let (module, diags) =
        beamtalk_core::source_analysis::parse(beamtalk_core::source_analysis::lex_with_eof(&src));
    assert!(diags.is_empty(), "{diags:?}");
    let doc = CoreErlangGenerator::meta_field_types_map(&module.classes[0].state, &[]);
    let text = doc.to_pretty_string();
    assert!(text.contains("'cfg' => 'Dictionary'"), "{text}");
}

/// The runtime's load gate compares a module's `module_abi` with
/// `?BT_MODULE_ABI` in the checked-in runtime header; this test is what
/// keeps the Rust constant and that header equal.
#[test]
fn module_abi_matches_the_runtime_header() {
    let hrl = include_str!(
        "../../../../../runtime/apps/beamtalk_runtime/include/beamtalk_module_abi.hrl"
    );
    let expected = format!("-define(BT_MODULE_ABI, {MODULE_ABI}).");
    assert!(
        hrl.lines().any(|line| line == expected),
        "beamtalk_module_abi.hrl must contain `{expected}`"
    );
}

// ─── BT-6644: 'has_dynamic_field_writer' meta emission ────────────────────

#[test]
fn test_meta_map_emits_has_dynamic_field_writer() {
    let emit = |src: &str| {
        let module = parse_single_class_module(src);
        let class = module.classes.first().unwrap();
        CoreErlangGenerator::build_meta_map_doc(
            class,
            &module,
            false,
            false,
            None,
            MetaProvenance::default(),
        )
        .to_pretty_string()
    };
    let dynamic =
        emit("Actor subclass: Dyn\n  state: n = 0\n  setup => self fieldAt: #extra put: 1\n");
    assert!(
        dynamic.contains("'has_dynamic_field_writer' => 'true'"),
        "a fieldAt:put: sender must be flagged. Got: {dynamic}"
    );
    let plain = emit("Actor subclass: Plain\n  state: n = 0\n  bump => self.n := self.n + 1\n");
    assert!(
        plain.contains("'has_dynamic_field_writer' => 'false'"),
        "a class with no dynamic writer must say false. Got: {plain}"
    );
}

#[test]
fn test_meta_self_applied_renders_structurally_so_long_types_fit_an_atom() {
    // `Self(List(List(…Integer)))`, well over the 255-character atom limit
    // as one rendered string.
    let mut inner = DeclaredType::simple("Integer");
    for _ in 0..60 {
        inner = DeclaredType::generic("List", vec![inner]);
    }
    let long = DeclaredType::SelfApplied(vec![inner]);
    assert!(long.to_string().len() > 255);

    let doc = CoreErlangGenerator::meta_type_repr_doc(
        &CoreErlangGenerator::declared_type_to_meta_repr(&long, &[]),
    )
    .to_pretty_string();

    assert!(
        doc.starts_with("{'generic', 'Self', [{'generic', 'List', "),
        "{doc}"
    );
    let longest = doc.split('\'').skip(1).step_by(2).map(str::len).max();
    assert!(longest.is_some_and(|n| n <= 255), "{doc}");
}

/// `beamtalk_meta_type_tests` (Erlang) reads the same file and renders each
/// term back to its text, so the two sides cannot drift.
#[test]
fn meta_type_repr_matches_shared_fixture() {
    let path = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../../runtime/apps/beamtalk_runtime/test/fixtures/meta_type_conformance.json");
    let raw = std::fs::read_to_string(&path).expect("read meta_type_conformance.json");
    let cases: Vec<serde_json::Value> = serde_json::from_str(&raw).expect("fixture is JSON");
    assert!(!cases.is_empty());
    for case in cases {
        let text = case["text"].as_str().expect("text");
        let dt = DeclaredType::parse(text);
        assert_eq!(dt.to_string(), text);
        let doc = CoreErlangGenerator::meta_type_repr_doc(
            &CoreErlangGenerator::declared_type_to_meta_repr(&dt, &[]),
        );
        assert_eq!(doc.to_pretty_string(), case["term"], "{text}");
    }
}

#[test]
fn test_meta_field_types_map_uses_the_method_signature_encoding() {
    let module = parse_single_class_module(
        "Object subclass: Foo(T)\n  state: a :: T = nil\n  state: b :: List(T) | Nil = nil\n  state: c = nil\n",
    );
    let class = &module.classes[0];
    let text = CoreErlangGenerator::meta_field_types_map(&class.state, &class.type_params)
        .to_pretty_string();
    assert!(text.contains("'a' => {'type_param', 'T', 0}"), "{text}");
    assert!(
        text.contains("'b' => {'union', [{'generic', 'List', [{'type_param', 'T', 0}]}, 'Nil']}"),
        "{text}"
    );
    assert!(text.contains("'c' => 'none'"), "{text}");
}
