// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Dialyzer `-spec` and `-type` generation from type annotations.
//!
//! **DDD Context:** Code Generation
//!
//! Generates Core Erlang `'spec'` and `'type'` module attributes from Beamtalk
//! type annotations. This enables Dialyzer to perform cross-language type
//! checking at the BEAM level.
//!
//! - [`generate_class_specs`] / [`format_spec_attributes`] — emit `-spec`
//!   annotations for each method with type-annotated parameters or return type
//! - [`generate_type_alias`] — emit a `-type t()` map alias for Value classes
//!   with `state:` declarations, so Erlang producers can reference `Module:t()`
//!   in their own `-spec` annotations (requires a paired `-export_type([t/0])`
//!   emitted by `value_type_codegen.rs`)
//! - [`generate_alias_type_attrs`] / [`format_alias_type_attributes`] — emit a
//!   named `-type` per Beamtalk `type Name = ...` alias (ADR 0108),
//!   so annotation sites referencing the alias can emit a `user_type`
//!   reference instead of re-expanding the alias inline. Every function above
//!   takes an `Option<&AliasRegistry>`: `None` preserves pre-ADR-0108
//!   behaviour exactly (an alias name falls through to `any()` like any other
//!   unrecognised class name), `Some(registry)` resolves alias references to
//!   named `user_type` forms.
//!
//! ## Core Erlang Spec Format
//!
//! Each spec is encoded as an abstract type representation in the module
//! attributes list:
//!
//! ```erlang
//! 'spec' = [{{'function_name', Arity},
//!            [{'type', 0, 'fun',
//!              [{'type', 0, 'product', [ParamTypes...]}
//!               , ReturnType]}]}]
//! ```
//!
//! ## Type Mapping
//!
//! | Beamtalk Type | Erlang Type |
//! |---------------|-------------|
//! | `Integer` | `integer()` |
//! | `Float` | `float()` |
//! | `Number` | `number()` |
//! | `String` | `binary()` |
//! | `Boolean` | `boolean()` |
//! | `Symbol` | `atom()` |
//! | `Character` | `integer()` |
//! | `List` | `list()` |
//! | `Tuple` | `tuple()` |
//! | `Dictionary` | `map()` |
//! | `Set` | `map()` |
//! | `Nil` / `UndefinedObject` | `nil` (atom) |
//! | `True` | `true` (atom) |
//! | `False` | `false` (atom) |
//! | `Object` / custom | `any()` |
//! | Union | `union(...)` |
//! | Singleton `#foo` | atom `foo` |
//!
//! ## Relation to the ADR 0160 argument guards
//!
//! A stdlib method of an allowlisted class starts with a generated type test
//! per guarded parameter (`argument_guard.rs`). The `-spec` and the guard are
//! two statements of the same declared type, so the audit of ADR 0160
//! ("Dialyzer specs") is pinned by `tests::guarded_parameter_specs_are_audited_against_the_guards`:
//! each guarded type is `Agree` (spec and guard accept the same terms), has a
//! `SpecWider` spec (the guard rejects terms the spec allows, which is
//! harmless to Dialyzer), or is `Disjoint`. The one `Disjoint` row is `String`:
//! the spec says `binary()` but a `String` is `{beamtalk_string, Bytes}`, an
//! existing inconsistency this ADR records and does not fix. v1 does not
//! narrow generated specs.

use std::cell::RefCell;
use std::collections::{BTreeMap, HashSet};

use ecow::EcoString;

use super::error::{CodeGenError, Result};
use super::selector_mangler::{method_fn_name, safe_class_method_fn_name};
use crate::core_erlang::sentinel_tags;
use beamtalk_cerl_doc::docvec;
use beamtalk_cerl_doc::leaf::{atom, int_lit};
use beamtalk_cerl_doc::{Document, join};
use beamtalk_core::ast::{ClassDefinition, Identifier, MethodDefinition, TypeAnnotation};
use beamtalk_core::semantic_analysis::alias_registry::{
    AliasInfo, AliasRegistry, alias_erlang_type_name,
};
use beamtalk_core::source_analysis::Span;

/// The aliases a module's annotations emit a `user_type` reference for, each
/// with the place of its first reference: the `-type`s the module must define
/// ([`generate_alias_type_attrs`]), and where to report one that it cannot.
#[derive(Debug, Default)]
pub struct AliasUses {
    uses: RefCell<BTreeMap<EcoString, AliasUse>>,
    /// The instance method whose signature is being walked.
    in_method: RefCell<Option<EcoString>>,
}

/// The place of a reference to an alias.
#[derive(Debug, Clone)]
struct AliasUse {
    span: Span,
    /// The instance method whose signature it is in. If a protocol provides that
    /// method, `span` is one of the protocol's file (ADR 0127 §3).
    method: Option<EcoString>,
}

impl AliasUses {
    fn record(&self, alias_name: &str, span: Span) {
        let method = self.in_method.borrow().clone();
        self.uses
            .borrow_mut()
            .entry(alias_name.into())
            .or_insert(AliasUse { span, method });
    }

    /// Attributes the references recorded from here on to the instance method
    /// `method`, or to none.
    fn enter(&self, method: Option<EcoString>) {
        self.in_method.replace(method);
    }
}

/// Converts a `TypeAnnotation` to its Core Erlang abstract type representation.
///
/// `aliases`, when present, is consulted for `TypeAnnotation::Simple` names:
/// a name registered in the alias table emits a `user_type` reference to the
/// alias's named `-type` (see [`alias_type_reference`]) instead of falling
/// through to `any()`. `None` reproduces pre-ADR-0108 behaviour exactly.
///
/// `referenced`, when present, records every alias name this walk actually
/// emits a `user_type` reference for — callers use this to scope
/// [`generate_alias_type_attrs`]'s emission to only the aliases a module's
/// specs/state fields reference, instead of every pre-loaded alias.
///
/// `pub(super)`: also called directly from `gen_server::methods`
/// to embed type metadata in `register_protocol` maps — protocol methods
/// have no standalone function to attach a real `-spec` to, so they never go
/// through [`generate_method_spec`]/[`generate_class_specs`].
pub(super) fn type_annotation_to_spec(
    annotation: &TypeAnnotation,
    aliases: Option<&AliasRegistry>,
    referenced: Option<&AliasUses>,
) -> Document<'static> {
    annotation_spec(annotation, aliases, referenced, None)
}

/// The type parameters in scope while a parametric alias's own `-type` body
/// is emitted (ADR 0164 §6), and the ones the emitted body actually uses: a
/// parameter the spec widens away (`Dictionary(String, V)` is `map()`) must
/// be written `_V` in the head, or `erlc +warnings_as_errors` rejects the
/// singleton type variable.
struct AliasParamScope<'p> {
    params: &'p [EcoString],
    used: RefCell<HashSet<EcoString>>,
}

/// [`type_annotation_to_spec`], with `scope` holding the type parameters of
/// the alias whose body is being emitted: a reference to one is the Erlang
/// type variable of the same name.
fn annotation_spec(
    annotation: &TypeAnnotation,
    aliases: Option<&AliasRegistry>,
    referenced: Option<&AliasUses>,
    scope: Option<&AliasParamScope<'_>>,
) -> Document<'static> {
    match annotation {
        TypeAnnotation::Simple(id) => {
            if let Some(scope) = scope
                && scope.params.contains(&id.name)
            {
                scope.used.borrow_mut().insert(id.name.clone());
                docvec!["{'var', 0, ", atom(id.name.to_string()), "}"]
            } else if aliases.is_some_and(|registry| registry.has_alias(id.name.as_str())) {
                alias_type_reference(id.name.as_str(), id.span, &[], aliases, referenced, scope)
            } else {
                simple_type_to_spec(id.name.as_str())
            }
        }
        TypeAnnotation::Union { types, .. } => {
            let type_specs: Vec<Document<'static>> = types
                .iter()
                .map(|t| annotation_spec(t, aliases, referenced, scope))
                .collect();
            docvec![
                "{'type', 0, 'union', [",
                join(type_specs, &Document::Str(", ")),
                "]}"
            ]
        }
        TypeAnnotation::Singleton { name, .. } => {
            docvec!["{'atom', 0, ", atom(name.to_string()), "}"]
        }
        TypeAnnotation::Generic {
            base, parameters, ..
        } => generic_type_to_spec(base, parameters, aliases, referenced, scope),
        // Difference (`base \ excluded`) has no precise Erlang spec form; the
        // excluded set only narrows `base`, so the base spec is a sound (if
        // wider) over-approximation for the generated `-spec`. This same
        // widening applies when `base \ excluded` is an alias RHS (ADR 0108
        // Consequences — Positive): the alias's own `-type` ends up widened
        // too, with the exclusion lost.
        TypeAnnotation::Difference { base, .. } => {
            annotation_spec(base, aliases, referenced, scope)
        }
        // Intersection (`left & right`, ADR 0102 §1/§3) has no Erlang spec
        // form either (Erlang `-spec` has no intersection-type constructor).
        // Any single member's spec is a sound (if wider) over-approximation —
        // a value of the intersection type is, in particular, a value of
        // `left` — so pick the left operand, mirroring `Difference` above.
        TypeAnnotation::Intersection { left, .. } => {
            annotation_spec(left, aliases, referenced, scope)
        }
        // A map shape (ADR 0147) has no checked codegen meaning yet; it is
        // exactly a `Dictionary` at runtime, so spec it as one.
        TypeAnnotation::Shape { .. } => simple_type_to_spec("Dictionary"),
        // Self / Self class / <Name> class resolve to a receiver class at call
        // sites; in specs, treat as any()
        TypeAnnotation::SelfType { .. }
        | TypeAnnotation::SelfClass { .. }
        | TypeAnnotation::SelfApplied { .. }
        | TypeAnnotation::ClassOf { .. } => Document::Str("{'type', 0, 'any', []}"),
    }
}

/// Builds a `user_type` reference to a named alias `-type` (e.g.
/// `{'user_type', 0, 'restart_strategy', []}`), for use at annotation sites
/// that reference the alias by name (ADR 0108 Codegen: "annotation sites
/// reference it" rather than re-expanding inline). The reference has the
/// alias's arity (ADR 0164 §6): a parametric alias's arguments are emitted
/// in order, a missing one (a bare `Option`) as `any()`, an extra one
/// dropped; a non-parametric alias given arguments drops them.
///
/// This is the *only* place a `user_type` term is emitted, so recording
/// `alias_name` into `referenced` here — rather than as a
/// separate statement at each of this function's call sites — makes it
/// structurally impossible for a `user_type` emission to go untracked: any
/// future call site automatically gets the bookkeeping for free.
fn alias_type_reference(
    alias_name: &str,
    span: Span,
    args: &[TypeAnnotation],
    aliases: Option<&AliasRegistry>,
    referenced: Option<&AliasUses>,
    scope: Option<&AliasParamScope<'_>>,
) -> Document<'static> {
    if let Some(uses) = referenced {
        uses.record(alias_name, span);
    }
    let arity = aliases
        .and_then(|registry| registry.get(alias_name))
        .map_or(0, |info| info.params.len());
    let arg_specs: Vec<Document<'static>> = (0..arity)
        .map(|i| match args.get(i) {
            Some(arg) => annotation_spec(arg, aliases, referenced, scope),
            None => Document::Str("{'type', 0, 'any', []}"),
        })
        .collect();
    docvec![
        "{'user_type', 0, ",
        atom(alias_erlang_type_name(alias_name)),
        ", [",
        join(arg_specs, &Document::Str(", ")),
        "]}"
    ]
}

/// Maps a simple Beamtalk type name to its Core Erlang abstract type representation.
fn simple_type_to_spec(name: &str) -> Document<'static> {
    Document::Str(match name {
        "Integer" | "Character" => "{'type', 0, 'integer', []}",
        "Float" => "{'type', 0, 'float', []}",
        "Number" => "{'type', 0, 'number', []}",
        "String" => "{'type', 0, 'binary', []}",
        "Boolean" => "{'type', 0, 'boolean', []}",
        "Symbol" => "{'type', 0, 'atom', []}",
        "List" => "{'type', 0, 'list', []}",
        "Tuple" => "{'type', 0, 'tuple', 'any'}",
        "Dictionary" | "Set" => "{'type', 0, 'map', 'any'}",
        "Nil" | "UndefinedObject" => "{'atom', 0, 'nil'}",
        "True" => "{'atom', 0, 'true'}",
        "False" => "{'atom', 0, 'false'}",
        "Block" => "{'type', 0, 'fun', []}",
        _ => "{'type', 0, 'any', []}",
    })
}

/// Maps a generic `TypeAnnotation::Generic` to its Core Erlang abstract type representation.
///
/// For known parameterized types, incorporates the type parameters into the spec:
///
/// - `List(T)` → `{'type', 0, 'list', [T_spec]}`
/// - `Block(A, R)` → `{'type', 0, 'fun', [{'type', 0, 'product', [A_spec]}, R_spec]}`
/// - `Block(R)` → `{'type', 0, 'fun', [{'type', 0, 'product', []}, R_spec]}`
///
/// For types where Dialyzer does not support parameterization (Dictionary, Set, Tuple),
/// the base type is emitted without parameters. For unknown/custom classes, `any()` is used.
///
/// Unresolved type parameters (bare names like `T`, `E` that do not match a known class)
/// are recursively resolved — ultimately falling through to `any()` via [`simple_type_to_spec`].
fn generic_type_to_spec(
    base: &Identifier,
    parameters: &[TypeAnnotation],
    aliases: Option<&AliasRegistry>,
    referenced: Option<&AliasUses>,
    scope: Option<&AliasParamScope<'_>>,
) -> Document<'static> {
    match base.name.as_str() {
        // List(T) → list(T) — Erlang list type supports an element type parameter
        "List" => {
            if let Some(elem) = parameters.first() {
                let elem_spec = annotation_spec(elem, aliases, referenced, scope);
                docvec!["{'type', 0, 'list', [", elem_spec, "]}"]
            } else {
                Document::Str("{'type', 0, 'list', []}")
            }
        }
        // Block(...) → fun type with product args and return type
        // Block(R) = zero-arg block returning R
        // Block(A, R) = one-arg block with arg A, returning R
        // Block(A, B, R) = two-arg block, etc.
        // Last parameter is always the return type; preceding ones are arg types.
        "Block" => {
            if parameters.is_empty() {
                Document::Str("{'type', 0, 'fun', []}")
            } else {
                let (arg_params, return_param) = parameters.split_at(parameters.len() - 1);
                let return_spec = annotation_spec(&return_param[0], aliases, referenced, scope);
                let arg_specs: Vec<Document<'static>> = arg_params
                    .iter()
                    .map(|p| annotation_spec(p, aliases, referenced, scope))
                    .collect();
                let product = if arg_specs.is_empty() {
                    Document::Str("{'type', 0, 'product', []}")
                } else {
                    docvec![
                        "{'type', 0, 'product', [",
                        join(arg_specs, &Document::Str(", ")),
                        "]}"
                    ]
                };
                docvec!["{'type', 0, 'fun', [", product, ", ", return_spec, "]}"]
            }
        }
        // Dictionary, Set, Tuple — Dialyzer doesn't support parameterized forms
        // for these in the abstract type representation, so emit the base type.
        "Dictionary" | "Set" => Document::Str("{'type', 0, 'map', 'any'}"),
        "Tuple" => Document::Str("{'type', 0, 'tuple', 'any'}"),
        // Any other generic type (custom classes like Result, Array, etc.)
        // maps to any() — the base class is not a built-in Erlang type.
        // If the base name is itself a registered alias (`Option(Integer)`,
        // or a non-parametric `type MyList = List` applied as
        // `MyList(Integer)`), reference it by name instead — mirrors the
        // `Simple` case in `annotation_spec`, with the arguments the
        // alias's arity takes (ADR 0164 §6).
        _ => {
            if aliases.is_some_and(|registry| registry.has_alias(base.name.as_str())) {
                alias_type_reference(
                    base.name.as_str(),
                    base.span,
                    parameters,
                    aliases,
                    referenced,
                    scope,
                )
            } else {
                simple_type_to_spec(base.name.as_str())
            }
        }
    }
}

/// Generates the spec attribute for a single method.
///
/// Returns `None` if the method has no type annotations at all.
/// When at least one annotation exists, unannotated parts default to `any()`.
///
/// For actor methods, the `dispatch_arity` is the selector arity (no Self/State params).
/// For value type methods, the arity includes the Self parameter.
///
/// `aliases`, when present, resolves alias-named annotations to `user_type`
/// references (ADR 0108) — see [`type_annotation_to_spec`].
///
/// `referenced`, when present, accumulates the alias names this method's
/// annotations actually reference — see [`type_annotation_to_spec`].
pub fn generate_method_spec(
    method: &MethodDefinition,
    is_value_type: bool,
    aliases: Option<&AliasRegistry>,
    referenced: Option<&AliasUses>,
) -> Option<Document<'static>> {
    let has_any_annotation = method.return_type.is_some()
        || method
            .parameters
            .iter()
            .any(|p| p.type_annotation.is_some());

    if !has_any_annotation {
        return None;
    }

    let erlang_name = method_fn_name(&method.selector.name());

    let mut param_types: Vec<Document<'static>> = Vec::new();

    if is_value_type {
        param_types.push(Document::Str("{'type', 0, 'map', 'any'}"));
    }

    for param in &method.parameters {
        let type_spec = param
            .type_annotation
            .as_ref()
            .map_or(Document::Str("{'type', 0, 'any', []}"), |ann| {
                type_annotation_to_spec(ann, aliases, referenced)
            });
        param_types.push(type_spec);
    }

    let return_spec = method
        .return_type
        .as_ref()
        .map_or(Document::Str("{'type', 0, 'any', []}"), |ann| {
            type_annotation_to_spec(ann, aliases, referenced)
        });

    let arity = if is_value_type {
        method.parameters.len() + 1
    } else {
        method.parameters.len()
    };
    // Method arities are bounded by the parameter count and always fit in i64.
    let arity = i64::try_from(arity).unwrap_or(i64::MAX);

    let product = if param_types.is_empty() {
        Document::Str("{'type', 0, 'product', []}")
    } else {
        docvec![
            "{'type', 0, 'product', [",
            join(param_types, &Document::Str(", ")),
            "]}"
        ]
    };

    Some(docvec![
        "{",
        atom(erlang_name),
        ", ",
        int_lit(arity),
        "}",
        ", [{'type', 0, 'fun', [",
        product,
        ", ",
        return_spec,
        "]}]"
    ])
}

/// Generates the spec attribute for a class-side method.
///
/// Class methods have one implicit parameter (`ClassSelf`) and use the
/// `class_{selector}` naming convention.
///
/// `aliases`, when present, resolves alias-named annotations to `user_type`
/// references (ADR 0108) — see [`type_annotation_to_spec`].
///
/// `referenced`, when present, accumulates the alias names this method's
/// annotations actually reference — see [`type_annotation_to_spec`].
fn generate_class_method_spec(
    method: &MethodDefinition,
    aliases: Option<&AliasRegistry>,
    referenced: Option<&AliasUses>,
) -> Option<Document<'static>> {
    let has_any_annotation = method.return_type.is_some()
        || method
            .parameters
            .iter()
            .any(|p| p.type_annotation.is_some());

    if !has_any_annotation {
        return None;
    }

    let erlang_name = safe_class_method_fn_name(method.selector.name().as_ref());

    let mut param_types: Vec<Document<'static>> = vec![
        Document::Str("{'type', 0, 'any', []}"), // ClassSelf
    ];

    for param in &method.parameters {
        let type_spec = param
            .type_annotation
            .as_ref()
            .map_or(Document::Str("{'type', 0, 'any', []}"), |ann| {
                type_annotation_to_spec(ann, aliases, referenced)
            });
        param_types.push(type_spec);
    }

    let return_spec = method
        .return_type
        .as_ref()
        .map_or(Document::Str("{'type', 0, 'any', []}"), |ann| {
            type_annotation_to_spec(ann, aliases, referenced)
        });

    let arity = method.parameters.len() + 1;
    // Method arities are bounded by the parameter count and always fit in i64.
    let arity = i64::try_from(arity).unwrap_or(i64::MAX);

    let product = docvec![
        "{'type', 0, 'product', [",
        join(param_types, &Document::Str(", ")),
        "]}"
    ];

    Some(docvec![
        "{",
        atom(erlang_name),
        ", ",
        int_lit(arity),
        "}",
        ", [{'type', 0, 'fun', [",
        product,
        ", ",
        return_spec,
        "]}]"
    ])
}

/// Generates all spec attributes for methods in a class definition.
///
/// Returns a vector of spec attribute Documents, one per annotated method.
/// Every method generates a spec.
/// Includes both instance methods and class-side methods.
///
/// For actor classes (`is_value_type: false`), instance method specs
/// are skipped because actor methods are dispatch clauses inside `safe_dispatch/3`,
/// not standalone functions — a spec referencing a non-existent function is invalid.
/// Value type methods ARE standalone functions, so their specs are valid.
///
/// `aliases`, when present, resolves alias-named annotations to `user_type`
/// references (ADR 0108) — see [`type_annotation_to_spec`].
///
/// `referenced`, when present, accumulates the alias names this class's
/// method specs actually reference — pass the same accumulator to
/// [`generate_alias_type_attrs`] to scope its emission to just those names.
pub fn generate_class_specs(
    class: &ClassDefinition,
    is_value_type: bool,
    aliases: Option<&AliasRegistry>,
    referenced: Option<&AliasUses>,
) -> Vec<Document<'static>> {
    // Only generate instance method specs for value types where methods
    // are standalone functions. Actor instance methods live inside safe_dispatch/3.
    let instance_specs: Box<dyn Iterator<Item = Document<'static>>> = if is_value_type {
        Box::new(class.methods.iter().filter_map(move |m| {
            if let Some(uses) = referenced {
                uses.enter(Some(m.selector.name()));
            }
            generate_method_spec(m, is_value_type, aliases, referenced)
                .map(|spec| docvec!["'spec' =\n        [{", spec, "}]"])
        }))
    } else {
        Box::new(std::iter::empty())
    };

    let class_specs = class.class_methods.iter().filter_map(move |m| {
        if let Some(uses) = referenced {
            uses.enter(None);
        }
        generate_class_method_spec(m, aliases, referenced)
            .map(|spec| docvec!["'spec' =\n        [{", spec, "}]"])
    });

    let specs = instance_specs.chain(class_specs).collect();
    if let Some(uses) = referenced {
        uses.enter(None);
    }
    specs
}

/// Formats spec attributes for inclusion in the module `attributes [...]` list.
///
/// Returns `None` if there are no specs to generate.
pub fn format_spec_attributes(specs: &[Document<'static>]) -> Option<Document<'static>> {
    if specs.is_empty() {
        return None;
    }
    Some(join(specs.to_vec(), &Document::Str(",\n     ")))
}

/// Generates the `-type t()` module attribute for a Value class with `state:` fields.
///
/// Produces a map type that includes the `$beamtalk_class` tag field (as a required
/// `:=` association) followed by each declared `state:` field with its Erlang type.
///
/// Returns `None` if the class has no `state:` declarations.
///
/// ## Generated Format
///
/// ```erlang
/// 'type' =
///         [{'t', {'type', 0, 'map', [
///           {'type', 0, 'map_field_exact', [{'atom', 0, '$beamtalk_class'}, {'atom', 0, 'ClassName'}]},
///           {'type', 0, 'map_field_exact', [{'atom', 0, 'field1'}, FieldType1]},
///           ...]}, []}]
/// ```
///
/// `aliases`, when present, resolves alias-named field annotations to
/// `user_type` references (ADR 0108) — see [`type_annotation_to_spec`].
///
/// `referenced`, when present, accumulates the alias names this class's
/// `state:` fields actually reference — see [`type_annotation_to_spec`].
pub fn generate_type_alias(
    class: &ClassDefinition,
    class_name: &str,
    aliases: Option<&AliasRegistry>,
    referenced: Option<&AliasUses>,
) -> Option<Document<'static>> {
    if class.state.is_empty() {
        return None;
    }

    let mut field_types: Vec<Document<'static>> = Vec::new();

    // '$beamtalk_class' tag field: always present, value = the class atom
    field_types.push(docvec![
        "{'type', 0, 'map_field_exact', [{'atom', 0, ",
        atom(sentinel_tags::CLASS_TAG),
        "}, {'atom', 0, ",
        atom(class_name.to_string()),
        "}]}"
    ]);

    // One required field entry per declared state: field
    for field in &class.state {
        let fname = atom(field.name.name.to_string());
        let ftype = field
            .type_annotation
            .as_ref()
            .map_or(Document::Str("{'type', 0, 'any', []}"), |ann| {
                type_annotation_to_spec(ann, aliases, referenced)
            });
        field_types.push(docvec![
            "{'type', 0, 'map_field_exact', [{'atom', 0, ",
            fname,
            "}, ",
            ftype,
            "]}"
        ]);
    }

    Some(docvec![
        "'type' =\n        [{'t', {'type', 0, 'map', [",
        join(field_types, &Document::Str(", ")),
        "]}, []}]"
    ])
}

/// Generates the named `-type` attribute for a single type alias declaration
/// (ADR 0108).
///
/// Produces `'type' = [{alias_name, <expansion-spec>, []}]`, where
/// `<expansion-spec>` is the alias RHS's Erlang abstract type representation
/// — identical to what `type_annotation_to_spec` would produce for the
/// spelled-out annotation, since aliases are transparent (structural, not
/// nominal — ADR 0108 Semantics). A `\`/`&` RHS emits the same widened
/// over-approximation `type_annotation_to_spec` already applies to anonymous
/// `Difference`/`Intersection` (ADR 0108 Consequences — Positive).
fn generate_alias_type_attr(
    alias_name: &str,
    params: &[EcoString],
    annotation: &TypeAnnotation,
    aliases: &AliasRegistry,
    referenced: Option<&AliasUses>,
) -> Document<'static> {
    let erlang_name = atom(alias_erlang_type_name(alias_name));
    let scope = AliasParamScope {
        params,
        used: RefCell::new(HashSet::new()),
    };
    let expansion_spec = annotation_spec(annotation, Some(aliases), referenced, Some(&scope));
    // ADR 0164 §6: a parameter the emitted body does not mention is written
    // with a leading `_` (`'table'(_V) :: map()`), which `erlc
    // +warnings_as_errors` accepts.
    let used = scope.used.into_inner();
    let vars: Vec<Document<'static>> = params
        .iter()
        .map(|p| {
            let name = if used.contains(p) {
                p.to_string()
            } else {
                ["_", p.as_str()].concat()
            };
            docvec!["{'var', 0, ", atom(name), "}"]
        })
        .collect();
    docvec![
        "'type' =\n        [{",
        erlang_name,
        ", ",
        expansion_spec,
        ", [",
        join(vars, &Document::Str(", ")),
        "]}]"
    ]
}

/// Generates named `-type` attributes for the alias names in `referenced`,
/// transitively closed over any further aliases those aliases' own
/// expansions reference.
///
/// One `Document` per alias, in alias-name sorted order (deterministic
/// output).
/// Pass the result to [`format_alias_type_attributes`] to join them for
/// inclusion in the module `attributes [...]` list, mirroring
/// [`generate_class_specs`] / [`format_spec_attributes`]'s shape for
/// `'spec'` entries.
///
/// Called from the module-level codegen drivers (`actor_codegen.rs`,
/// `value_type_codegen.rs`, `supervisor_codegen.rs`,
/// `gen_server/native_facade.rs`; ADR 0108) after their
/// `generate_class_specs`/`generate_method_spec`/`generate_type_alias` call
/// sites have populated `referenced` by walking the module's own
/// annotations with `Some(&referenced)` — every class module that could
/// contain a `user_type` reference must declare the corresponding named
/// `-type` in the same module attribute list, since a reference to an
/// undeclared type is an `erlc` compile error, not just a Dialyzer warning.
///
/// Emits a `-type` only for names actually referenced (directly or
/// transitively) by the module's own specs/state fields, not every alias in
/// `aliases` — `aliases` is the full pre-loaded registry seeded from every
/// source file in the compilation unit, so emitting the full set instead
/// would have a module using one cross-module alias declare `-type`
/// attributes for the
/// full project's alias count (`A` aliases × `M` modules), growing Dialyzer's
/// PLT scan well past the actual reference count at project scale.
///
/// Transitive closure: an alias in `referenced` may itself reference further
/// aliases (e.g. `type B = A | #z` — a module referencing only `B` must
/// also emit `A`'s `-type`, discovered by walking `B`'s own expansion). Each
/// alias is walked once, with its own fresh tracker, off an explicit worklist.
///
/// # Errors
///
/// [`CodeGenError::AliasTypeNameCollision`] when two of those aliases have one
/// Erlang `-type` ([`AliasInfo::same_erlang_type`]): a module may not define it
/// twice. Aliases that no module emits together are never compared (BT-6671).
pub fn generate_alias_type_attrs(
    aliases: &AliasRegistry,
    referenced: &AliasUses,
) -> Result<Vec<Document<'static>>> {
    // Each alias with the place of the annotation that brings it in: its own
    // first reference, or that of the alias it was reached through.
    let mut closure: BTreeMap<EcoString, AliasUse> = referenced.uses.borrow().clone();
    let mut worklist: Vec<(EcoString, AliasUse)> = closure
        .iter()
        .map(|(name, place)| (name.clone(), place.clone()))
        .collect();

    while let Some((name, place)) = worklist.pop() {
        if let Some(info) = aliases.get(&name) {
            let direct_deps = AliasUses::default();
            let scope = AliasParamScope {
                params: &info.params,
                used: RefCell::new(HashSet::new()),
            };
            let _ = annotation_spec(
                &info.annotation,
                Some(aliases),
                Some(&direct_deps),
                Some(&scope),
            );
            for dep in direct_deps.uses.into_inner().into_keys() {
                if !closure.contains_key(&dep) {
                    closure.insert(dep.clone(), place.clone());
                    worklist.push((dep, place.clone()));
                }
            }
        }
    }

    let emitted: Vec<(&AliasInfo, &AliasUse)> = closure
        .iter()
        .filter_map(|(name, place)| aliases.get(name).map(|info| (info, place)))
        .collect();
    check_alias_type_names(&emitted)?;

    Ok(emitted
        .into_iter()
        .map(|(info, _)| {
            // `referenced` is not passed here: the closure loop above has
            // already discovered every transitively-referenced name, so
            // this render pass has nothing further to track.
            generate_alias_type_attr(&info.name, &info.params, &info.annotation, aliases, None)
        })
        .collect())
}

/// Rejects two aliases of `emitted` with one Erlang `-type`, at the later of
/// the two uses.
fn check_alias_type_names(emitted: &[(&AliasInfo, &AliasUse)]) -> Result<()> {
    for (i, (info, place)) in emitted.iter().enumerate() {
        let Some((other, other_place)) = emitted[..i]
            .iter()
            .find(|(other, _)| other.same_erlang_type(info))
        else {
            continue;
        };
        let (first, second, place) = if other_place.span.start() <= place.span.start() {
            (other, info, place)
        } else {
            (info, other, other_place)
        };
        return Err(CodeGenError::AliasTypeNameCollision {
            first: first.name_and_file(),
            second: second.name_and_file(),
            erlang_name: alias_erlang_type_name(&second.name),
            span: Some(place.span),
            method: place.method.clone(),
        });
    }
    Ok(())
}

/// Formats a list of alias `'type'` attribute Documents (from
/// [`generate_alias_type_attrs`]) for inclusion in the module
/// `attributes [...]` list.
///
/// Returns `None` if there are no alias types to generate. Shares
/// [`format_spec_attributes`]'s join shape (`,\n     ` between entries) since
/// both are lists of `Key = [...]` module attribute blocks.
///
pub fn format_alias_type_attributes(
    alias_types: &[Document<'static>],
) -> Option<Document<'static>> {
    if alias_types.is_empty() {
        return None;
    }
    Some(join(alias_types.to_vec(), &Document::Str(",\n     ")))
}

#[cfg(test)]
mod tests {
    use super::*;
    use beamtalk_core::ast::{
        ClassModifiers, Identifier, KeywordPart, MessageSelector, MethodDefinition,
        ParameterDefinition, TypeAnnotation,
    };

    use beamtalk_core::test_helpers::test_support::{alias_registry_with, test_span as span};

    fn render(doc: &Document<'_>) -> String {
        doc.to_pretty_string()
    }

    /// Plain type names and the `-spec` form each maps to: `(case, type name,
    /// expected form)`. The case name is in the failure message.
    const SIMPLE_SPEC_CASES: &[(&str, &str, &str)] = &[
        (
            "integer_type_maps_correctly",
            "Integer",
            "{'type', 0, 'integer', []}",
        ),
        (
            "string_type_maps_to_binary",
            "String",
            "{'type', 0, 'binary', []}",
        ),
        (
            "float_type_maps_correctly",
            "Float",
            "{'type', 0, 'float', []}",
        ),
        (
            "boolean_type_maps_correctly",
            "Boolean",
            "{'type', 0, 'boolean', []}",
        ),
        (
            "symbol_type_maps_to_atom",
            "Symbol",
            "{'type', 0, 'atom', []}",
        ),
        ("nil_maps_to_atom_nil", "Nil", "{'atom', 0, 'nil'}"),
        ("true_maps_to_atom_true", "True", "{'atom', 0, 'true'}"),
        ("false_maps_to_atom_false", "False", "{'atom', 0, 'false'}"),
        (
            "list_type_maps_correctly",
            "List",
            "{'type', 0, 'list', []}",
        ),
        (
            "dictionary_maps_to_map",
            "Dictionary",
            "{'type', 0, 'map', 'any'}",
        ),
        (
            "tuple_maps_correctly",
            "Tuple",
            "{'type', 0, 'tuple', 'any'}",
        ),
        (
            "custom_class_maps_to_any",
            "Counter",
            "{'type', 0, 'any', []}",
        ),
        ("block_type_maps_to_fun", "Block", "{'type', 0, 'fun', []}"),
        (
            "number_type_maps_correctly",
            "Number",
            "{'type', 0, 'number', []}",
        ),
        (
            "character_maps_to_integer",
            "Character",
            "{'type', 0, 'integer', []}",
        ),
        ("set_maps_to_map", "Set", "{'type', 0, 'map', 'any'}"),
    ];

    #[test]
    fn simple_type_annotations_map_to_spec_forms() {
        for &(case, type_name, expected) in SIMPLE_SPEC_CASES {
            let ann = TypeAnnotation::simple(type_name, span());
            assert_eq!(
                render(&type_annotation_to_spec(&ann, None, None)),
                expected,
                "case `{case}`"
            );
        }
    }

    /// Composite annotations: `(case, type annotation, expected form)`.
    fn composite_spec_cases() -> Vec<(&'static str, TypeAnnotation, &'static str)> {
        vec![
            (
                "union_type_maps_correctly",
                TypeAnnotation::union(
                    vec![
                        TypeAnnotation::simple("Integer", span()),
                        TypeAnnotation::simple("Nil", span()),
                    ],
                    span(),
                ),
                "{'type', 0, 'union', [{'type', 0, 'integer', []}, {'atom', 0, 'nil'}]}",
            ),
            (
                "singleton_type_maps_to_atom",
                TypeAnnotation::singleton("north", span()),
                "{'atom', 0, 'north'}",
            ),
            (
                "integer_or_false_union_maps_correctly",
                TypeAnnotation::union(
                    vec![
                        TypeAnnotation::simple("Integer", span()),
                        TypeAnnotation::simple("False", span()),
                    ],
                    span(),
                ),
                "{'type', 0, 'union', [{'type', 0, 'integer', []}, {'atom', 0, 'false'}]}",
            ),
        ]
    }

    #[test]
    fn composite_type_annotations_map_to_spec_forms() {
        for (case, ann, expected) in composite_spec_cases() {
            assert_eq!(
                render(&type_annotation_to_spec(&ann, None, None)),
                expected,
                "case `{case}`"
            );
        }
    }

    #[test]
    fn unary_method_with_return_type_generates_spec() {
        let method = MethodDefinition::with_return_type(
            MessageSelector::Unary("getBalance".into()),
            vec![],
            vec![],
            TypeAnnotation::simple("Integer", span()),
            span(),
        );

        let spec = render(&generate_method_spec(&method, false, None, None).unwrap());
        assert_eq!(
            spec,
            "{'__method_getBalance', 0}, [{'type', 0, 'fun', [{'type', 0, 'product', []}, {'type', 0, 'integer', []}]}]"
        );
    }

    #[test]
    fn keyword_method_with_typed_param_generates_spec() {
        let method = MethodDefinition::with_return_type(
            MessageSelector::Keyword(vec![KeywordPart::new("deposit:", span())]),
            vec![ParameterDefinition::with_type(
                Identifier::new("amount", span()),
                TypeAnnotation::simple("Integer", span()),
            )],
            vec![],
            TypeAnnotation::simple("Integer", span()),
            span(),
        );

        let spec = render(&generate_method_spec(&method, false, None, None).unwrap());
        assert_eq!(
            spec,
            "{'__method_deposit:', 1}, [{'type', 0, 'fun', [{'type', 0, 'product', [{'type', 0, 'integer', []}]}, {'type', 0, 'integer', []}]}]"
        );
    }

    #[test]
    fn method_without_annotations_returns_none() {
        let method = MethodDefinition::new(
            MessageSelector::Unary("increment".into()),
            vec![],
            vec![],
            span(),
        );

        assert!(generate_method_spec(&method, false, None, None).is_none());
    }

    #[test]
    fn method_with_only_return_type_uses_any_for_params() {
        let method = MethodDefinition::with_return_type(
            MessageSelector::Unary("getValue".into()),
            vec![ParameterDefinition::new(Identifier::new("x", span()))],
            vec![],
            TypeAnnotation::simple("Integer", span()),
            span(),
        );

        let spec = render(&generate_method_spec(&method, false, None, None).unwrap());
        assert!(spec.contains("'any'"));
        assert!(spec.contains("'integer'"));
    }

    #[test]
    fn value_type_method_includes_self_param() {
        let method = MethodDefinition::with_return_type(
            MessageSelector::Unary("size".into()),
            vec![],
            vec![],
            TypeAnnotation::simple("Integer", span()),
            span(),
        );

        let spec = render(&generate_method_spec(&method, true, None, None).unwrap());
        assert!(spec.contains("{'__method_size', 1}"));
        assert!(spec.contains("'map', 'any'"));
    }

    #[test]
    fn multiple_keyword_params() {
        let method = MethodDefinition::with_return_type(
            MessageSelector::Keyword(vec![
                KeywordPart::new("transfer:", span()),
                KeywordPart::new("to:", span()),
            ]),
            vec![
                ParameterDefinition::with_type(
                    Identifier::new("amount", span()),
                    TypeAnnotation::simple("Integer", span()),
                ),
                ParameterDefinition::with_type(
                    Identifier::new("target", span()),
                    TypeAnnotation::simple("String", span()),
                ),
            ],
            vec![],
            TypeAnnotation::simple("Boolean", span()),
            span(),
        );

        let spec = render(&generate_method_spec(&method, false, None, None).unwrap());
        assert!(spec.contains("'__method_transfer:to:'"));
        assert!(spec.contains("'integer'"));
        assert!(spec.contains("'binary'"));
        assert!(spec.contains("'boolean'"));
    }

    #[test]
    fn union_return_type() {
        let method = MethodDefinition::with_return_type(
            MessageSelector::Keyword(vec![KeywordPart::new("find:", span())]),
            vec![ParameterDefinition::with_type(
                Identifier::new("key", span()),
                TypeAnnotation::simple("Symbol", span()),
            )],
            vec![],
            TypeAnnotation::union(
                vec![
                    TypeAnnotation::simple("Integer", span()),
                    TypeAnnotation::simple("Nil", span()),
                ],
                span(),
            ),
            span(),
        );

        let spec = render(&generate_method_spec(&method, false, None, None).unwrap());
        assert!(spec.contains("'union'"));
        assert!(spec.contains("'integer'"));
        assert!(spec.contains("'nil'"));
    }

    #[test]
    fn format_spec_attributes_empty() {
        assert!(format_spec_attributes(&[]).is_none());
    }

    #[test]
    fn format_spec_attributes_single() {
        let specs = vec![Document::Str("'spec' =\n        [{{spec}}]")];
        let result = render(&format_spec_attributes(&specs).unwrap());
        assert_eq!(result, "'spec' =\n        [{{spec}}]");
    }

    #[test]
    fn format_spec_attributes_multiple() {
        let specs = vec![
            Document::Str("'spec' =\n        [{{spec1}}]"),
            Document::Str("'spec' =\n        [{{spec2}}]"),
        ];
        let result = render(&format_spec_attributes(&specs).unwrap());
        assert!(result.contains("spec1"));
        assert!(result.contains("spec2"));
    }

    #[test]
    fn value_type_method_with_two_params_generates_correct_cons() {
        let method = MethodDefinition::with_return_type(
            MessageSelector::Keyword(vec![
                KeywordPart::new("at:", span()),
                KeywordPart::new("put:", span()),
            ]),
            vec![
                ParameterDefinition::with_type(
                    Identifier::new("key", span()),
                    TypeAnnotation::simple("Symbol", span()),
                ),
                ParameterDefinition::with_type(
                    Identifier::new("value", span()),
                    TypeAnnotation::simple("Object", span()),
                ),
            ],
            vec![],
            TypeAnnotation::simple("Object", span()),
            span(),
        );

        let spec = render(&generate_method_spec(&method, true, None, None).unwrap());
        assert!(spec.contains("{'__method_at:put:', 3}"));
        assert!(
            spec.contains(
                "{'type', 0, 'map', 'any'}, {'type', 0, 'atom', []}, {'type', 0, 'any', []}"
            ),
            "Product should use proper cons nesting: got {spec}"
        );
    }

    #[test]
    fn three_element_union_generates_correct_cons() {
        let ann = TypeAnnotation::union(
            vec![
                TypeAnnotation::simple("Integer", span()),
                TypeAnnotation::simple("String", span()),
                TypeAnnotation::simple("Nil", span()),
            ],
            span(),
        );
        let result = render(&type_annotation_to_spec(&ann, None, None));
        assert_eq!(
            result,
            "{'type', 0, 'union', [{'type', 0, 'integer', []}, {'type', 0, 'binary', []}, {'atom', 0, 'nil'}]}"
        );
    }

    #[test]
    fn class_method_spec_includes_class_self_only() {
        let method = MethodDefinition::with_return_type(
            MessageSelector::Keyword(vec![KeywordPart::new("from:", span())]),
            vec![ParameterDefinition::with_type(
                Identifier::new("start", span()),
                TypeAnnotation::simple("Integer", span()),
            )],
            vec![],
            TypeAnnotation::simple("Stream", span()),
            span(),
        );

        let spec = render(&generate_class_method_spec(&method, None, None).unwrap());
        assert!(
            spec.contains("{'class_from:', 2}"),
            "Expected class_ prefix and arity 2 (ClassSelf + 1 param), got: {spec}"
        );
        assert!(spec.contains("'any'"));
        assert!(
            !spec.contains("'map'"),
            "no ClassVars parameter type (ADR 0130 §3), got: {spec}"
        );
        assert!(spec.contains("'integer'"));
    }

    #[test]
    fn class_method_without_annotations_returns_none() {
        let method = MethodDefinition::new(
            MessageSelector::Unary("create".into()),
            vec![],
            vec![],
            span(),
        );
        assert!(generate_class_method_spec(&method, None, None).is_none());
    }

    // Tests for generate_type_alias

    fn make_class_with_state(
        class_name: &str,
        fields: Vec<(&str, Option<TypeAnnotation>)>,
    ) -> ClassDefinition {
        use beamtalk_core::ast::StateDeclaration;
        let state = fields
            .into_iter()
            .map(|(name, ann)| match ann {
                Some(a) => StateDeclaration::with_type(Identifier::new(name, span()), a, span()),
                None => StateDeclaration::new(Identifier::new(name, span()), span()),
            })
            .collect();
        ClassDefinition::with_modifiers(
            Identifier::new(class_name, span()),
            Some(Identifier::new("Value", span())),
            ClassModifiers::default(),
            state,
            vec![],
            span(),
        )
    }

    #[test]
    fn type_alias_returns_none_for_empty_state() {
        let class = make_class_with_state("Empty", vec![]);
        assert!(generate_type_alias(&class, "Empty", None, None).is_none());
    }

    #[test]
    fn type_alias_includes_beamtalk_class_tag_field() {
        let class = make_class_with_state(
            "Point",
            vec![("x", Some(TypeAnnotation::simple("Integer", span())))],
        );
        let result = render(&generate_type_alias(&class, "Point", None, None).unwrap());
        assert!(
            result.contains("'$beamtalk_class'"),
            "Should include $beamtalk_class tag field, got: {result}"
        );
        assert!(
            result.contains("'Point'"),
            "Should include class name atom, got: {result}"
        );
    }

    #[test]
    fn type_alias_maps_integer_field() {
        let class = make_class_with_state(
            "Counter",
            vec![("count", Some(TypeAnnotation::simple("Integer", span())))],
        );
        let result = render(&generate_type_alias(&class, "Counter", None, None).unwrap());
        assert!(
            result.contains("'count'"),
            "Should include field name, got: {result}"
        );
        assert!(
            result.contains("'integer'"),
            "Should include integer type, got: {result}"
        );
        assert!(
            result.contains("'map_field_exact'"),
            "Should use map_field_exact for required fields, got: {result}"
        );
    }

    #[test]
    fn type_alias_http_response_fields() {
        let class = make_class_with_state(
            "HTTPResponse",
            vec![
                ("status", Some(TypeAnnotation::simple("Integer", span()))),
                ("headers", Some(TypeAnnotation::simple("List", span()))),
                ("body", Some(TypeAnnotation::simple("String", span()))),
            ],
        );
        let result = render(&generate_type_alias(&class, "HTTPResponse", None, None).unwrap());
        assert!(
            result.contains("'HTTPResponse'"),
            "Should contain class name atom"
        );
        assert!(result.contains("'status'"), "Should contain status field");
        assert!(result.contains("'headers'"), "Should contain headers field");
        assert!(result.contains("'body'"), "Should contain body field");
        assert!(result.contains("'integer'"), "status should be integer");
        assert!(result.contains("'list'"), "headers should be list");
        assert!(
            result.contains("'binary'"),
            "body (String) should be binary"
        );
        assert!(
            result.starts_with("'type' ="),
            "Should start with type attribute"
        );
        assert!(
            result.contains("'map'"),
            "Should use map type, got: {result}"
        );
    }

    #[test]
    fn type_alias_unannotated_field_uses_any() {
        let class = make_class_with_state("Pair", vec![("value", None)]);
        let result = render(&generate_type_alias(&class, "Pair", None, None).unwrap());
        assert!(
            result.contains("'any'"),
            "Unannotated field should use any(), got: {result}"
        );
    }

    // Tests for generic type spec generation

    #[test]
    fn generic_list_with_integer_element() {
        let ann = TypeAnnotation::generic(
            Identifier::new("List", span()),
            vec![TypeAnnotation::simple("Integer", span())],
            span(),
        );
        assert_eq!(
            render(&type_annotation_to_spec(&ann, None, None)),
            "{'type', 0, 'list', [{'type', 0, 'integer', []}]}"
        );
    }

    #[test]
    fn generic_list_with_string_element() {
        let ann = TypeAnnotation::generic(
            Identifier::new("List", span()),
            vec![TypeAnnotation::simple("String", span())],
            span(),
        );
        assert_eq!(
            render(&type_annotation_to_spec(&ann, None, None)),
            "{'type', 0, 'list', [{'type', 0, 'binary', []}]}"
        );
    }

    #[test]
    fn generic_list_no_params_falls_back_to_unparameterized() {
        let ann = TypeAnnotation::generic(Identifier::new("List", span()), vec![], span());
        assert_eq!(
            render(&type_annotation_to_spec(&ann, None, None)),
            "{'type', 0, 'list', []}"
        );
    }

    #[test]
    fn generic_block_zero_arg_with_return_type() {
        // Block(Integer) = zero-arg block returning Integer
        let ann = TypeAnnotation::generic(
            Identifier::new("Block", span()),
            vec![TypeAnnotation::simple("Integer", span())],
            span(),
        );
        assert_eq!(
            render(&type_annotation_to_spec(&ann, None, None)),
            "{'type', 0, 'fun', [{'type', 0, 'product', []}, {'type', 0, 'integer', []}]}"
        );
    }

    #[test]
    fn generic_block_one_arg() {
        // Block(Integer, String) = one-arg block: Integer → String
        let ann = TypeAnnotation::generic(
            Identifier::new("Block", span()),
            vec![
                TypeAnnotation::simple("Integer", span()),
                TypeAnnotation::simple("String", span()),
            ],
            span(),
        );
        assert_eq!(
            render(&type_annotation_to_spec(&ann, None, None)),
            "{'type', 0, 'fun', [{'type', 0, 'product', [{'type', 0, 'integer', []}]}, {'type', 0, 'binary', []}]}"
        );
    }

    #[test]
    fn generic_block_two_args() {
        // Block(Integer, String, Boolean) = two-arg block: (Integer, String) → Boolean
        let ann = TypeAnnotation::generic(
            Identifier::new("Block", span()),
            vec![
                TypeAnnotation::simple("Integer", span()),
                TypeAnnotation::simple("String", span()),
                TypeAnnotation::simple("Boolean", span()),
            ],
            span(),
        );
        let result = render(&type_annotation_to_spec(&ann, None, None));
        assert_eq!(
            result,
            "{'type', 0, 'fun', [{'type', 0, 'product', [{'type', 0, 'integer', []}, {'type', 0, 'binary', []}]}, {'type', 0, 'boolean', []}]}"
        );
    }

    #[test]
    fn generic_block_no_params_falls_back() {
        let ann = TypeAnnotation::generic(Identifier::new("Block", span()), vec![], span());
        assert_eq!(
            render(&type_annotation_to_spec(&ann, None, None)),
            "{'type', 0, 'fun', []}"
        );
    }

    #[test]
    fn generic_dictionary_ignores_params() {
        // Dictionary(String, Integer) → map() (Dialyzer doesn't parameterize maps)
        let ann = TypeAnnotation::generic(
            Identifier::new("Dictionary", span()),
            vec![
                TypeAnnotation::simple("String", span()),
                TypeAnnotation::simple("Integer", span()),
            ],
            span(),
        );
        assert_eq!(
            render(&type_annotation_to_spec(&ann, None, None)),
            "{'type', 0, 'map', 'any'}"
        );
    }

    #[test]
    fn generic_set_ignores_params() {
        let ann = TypeAnnotation::generic(
            Identifier::new("Set", span()),
            vec![TypeAnnotation::simple("Integer", span())],
            span(),
        );
        assert_eq!(
            render(&type_annotation_to_spec(&ann, None, None)),
            "{'type', 0, 'map', 'any'}"
        );
    }

    #[test]
    fn generic_tuple_ignores_params() {
        let ann = TypeAnnotation::generic(
            Identifier::new("Tuple", span()),
            vec![
                TypeAnnotation::simple("Integer", span()),
                TypeAnnotation::simple("String", span()),
            ],
            span(),
        );
        assert_eq!(
            render(&type_annotation_to_spec(&ann, None, None)),
            "{'type', 0, 'tuple', 'any'}"
        );
    }

    #[test]
    fn generic_custom_class_maps_to_any() {
        // Result(Integer, Error) — custom class maps to any()
        let ann = TypeAnnotation::generic(
            Identifier::new("Result", span()),
            vec![
                TypeAnnotation::simple("Integer", span()),
                TypeAnnotation::simple("Error", span()),
            ],
            span(),
        );
        assert_eq!(
            render(&type_annotation_to_spec(&ann, None, None)),
            "{'type', 0, 'any', []}"
        );
    }

    #[test]
    fn unresolved_type_param_maps_to_any() {
        // Bare type variable T maps to any() via simple_type_to_spec catch-all
        let ann = TypeAnnotation::simple("T", span());
        assert_eq!(
            render(&type_annotation_to_spec(&ann, None, None)),
            "{'type', 0, 'any', []}"
        );
    }

    #[test]
    fn generic_list_with_unresolved_type_param() {
        // List(T) — T is unresolved, maps to any()
        let ann = TypeAnnotation::generic(
            Identifier::new("List", span()),
            vec![TypeAnnotation::simple("T", span())],
            span(),
        );
        assert_eq!(
            render(&type_annotation_to_spec(&ann, None, None)),
            "{'type', 0, 'list', [{'type', 0, 'any', []}]}"
        );
    }

    #[test]
    fn nested_generic_list_of_lists() {
        // List(List(Integer)) — nested generic
        let inner = TypeAnnotation::generic(
            Identifier::new("List", span()),
            vec![TypeAnnotation::simple("Integer", span())],
            span(),
        );
        let ann = TypeAnnotation::generic(Identifier::new("List", span()), vec![inner], span());
        assert_eq!(
            render(&type_annotation_to_spec(&ann, None, None)),
            "{'type', 0, 'list', [{'type', 0, 'list', [{'type', 0, 'integer', []}]}]}"
        );
    }

    #[test]
    fn generic_block_with_nested_generic_return() {
        // Block(Integer, List(String)) — block taking Integer, returning List(String)
        let return_type = TypeAnnotation::generic(
            Identifier::new("List", span()),
            vec![TypeAnnotation::simple("String", span())],
            span(),
        );
        let ann = TypeAnnotation::generic(
            Identifier::new("Block", span()),
            vec![TypeAnnotation::simple("Integer", span()), return_type],
            span(),
        );
        let result = render(&type_annotation_to_spec(&ann, None, None));
        assert_eq!(
            result,
            "{'type', 0, 'fun', [{'type', 0, 'product', [{'type', 0, 'integer', []}]}, {'type', 0, 'list', [{'type', 0, 'binary', []}]}]}"
        );
    }

    #[test]
    fn method_with_generic_param_type_generates_spec() {
        // Method: process: items :: List(Integer) -> Integer
        let method = MethodDefinition::with_return_type(
            MessageSelector::Keyword(vec![KeywordPart::new("process:", span())]),
            vec![ParameterDefinition::with_type(
                Identifier::new("items", span()),
                TypeAnnotation::generic(
                    Identifier::new("List", span()),
                    vec![TypeAnnotation::simple("Integer", span())],
                    span(),
                ),
            )],
            vec![],
            TypeAnnotation::simple("Integer", span()),
            span(),
        );

        let spec = render(&generate_method_spec(&method, false, None, None).unwrap());
        assert!(
            spec.contains("'list', [{'type', 0, 'integer', []}]"),
            "Should contain parameterized list type, got: {spec}"
        );
        assert!(
            spec.contains("{'__method_process:', 1}"),
            "Should have correct selector and arity, got: {spec}"
        );
    }

    #[test]
    fn method_with_generic_return_type_generates_spec() {
        // Method: getItems -> List(String)
        let method = MethodDefinition::with_return_type(
            MessageSelector::Unary("getItems".into()),
            vec![],
            vec![],
            TypeAnnotation::generic(
                Identifier::new("List", span()),
                vec![TypeAnnotation::simple("String", span())],
                span(),
            ),
            span(),
        );

        let spec = render(&generate_method_spec(&method, false, None, None).unwrap());
        assert!(
            spec.contains("'list', [{'type', 0, 'binary', []}]"),
            "Return type should be parameterized list, got: {spec}"
        );
    }

    #[test]
    fn method_with_block_param_generates_fun_spec() {
        // Method: do: block :: Block(Integer, Object) -> Nil
        let method = MethodDefinition::with_return_type(
            MessageSelector::Keyword(vec![KeywordPart::new("do:", span())]),
            vec![ParameterDefinition::with_type(
                Identifier::new("block", span()),
                TypeAnnotation::generic(
                    Identifier::new("Block", span()),
                    vec![
                        TypeAnnotation::simple("Integer", span()),
                        TypeAnnotation::simple("Object", span()),
                    ],
                    span(),
                ),
            )],
            vec![],
            TypeAnnotation::simple("Nil", span()),
            span(),
        );

        let spec = render(&generate_method_spec(&method, false, None, None).unwrap());
        assert!(
            spec.contains("'fun'"),
            "Block param should generate fun type, got: {spec}"
        );
        assert!(
            spec.contains("'integer'"),
            "Block arg type should be integer, got: {spec}"
        );
    }

    #[test]
    fn type_alias_with_generic_field_type() {
        // Value class with a field typed as List(Integer)
        use beamtalk_core::ast::StateDeclaration;
        let state = vec![StateDeclaration::with_type(
            Identifier::new("items", span()),
            TypeAnnotation::generic(
                Identifier::new("List", span()),
                vec![TypeAnnotation::simple("Integer", span())],
                span(),
            ),
            span(),
        )];
        let class = ClassDefinition::with_modifiers(
            Identifier::new("Container", span()),
            Some(Identifier::new("Value", span())),
            ClassModifiers::default(),
            state,
            vec![],
            span(),
        );
        let result = render(&generate_type_alias(&class, "Container", None, None).unwrap());
        assert!(
            result.contains("'list', [{'type', 0, 'integer', []}]"),
            "Field type should be parameterized list, got: {result}"
        );
    }

    // ---- Named `-type` emission for type aliases (ADR 0108) ----

    fn restart_strategy_expansion() -> TypeAnnotation {
        TypeAnnotation::Union {
            types: vec![
                TypeAnnotation::singleton("temporary", span()),
                TypeAnnotation::singleton("transient", span()),
                TypeAnnotation::singleton("permanent", span()),
            ],
            span: span(),
        }
    }

    #[test]
    fn alias_reference_emits_user_type_reference() {
        // A `Simple` annotation naming a registered alias must emit a
        // `user_type` reference, not `any()` and not an inlined re-expansion
        // of the union.
        let registry = alias_registry_with("RestartStrategy", restart_strategy_expansion());
        let ann = TypeAnnotation::simple("RestartStrategy", span());

        let result = render(&type_annotation_to_spec(&ann, Some(&registry), None));
        assert_eq!(result, "{'user_type', 0, 'restart_strategy', []}");
    }

    #[test]
    fn alias_reference_without_registry_falls_back_to_any() {
        // `None` (no alias registry supplied) reproduces pre-ADR-0108
        // behaviour exactly: an unrecognised `Simple` name is any().
        let ann = TypeAnnotation::simple("RestartStrategy", span());
        let result = render(&type_annotation_to_spec(&ann, None, None));
        assert_eq!(result, "{'type', 0, 'any', []}");
    }

    #[test]
    fn alias_reference_with_registry_not_containing_name_falls_back_to_any() {
        // A registry that doesn't have this particular name behaves like `None`
        // for that name — only registered aliases get `user_type` treatment.
        let registry = alias_registry_with("Timeout", TypeAnnotation::simple("Integer", span()));
        let ann = TypeAnnotation::simple("Counter", span());
        let result = render(&type_annotation_to_spec(&ann, Some(&registry), None));
        assert_eq!(result, "{'type', 0, 'any', []}");
    }

    #[test]
    fn alias_reference_inside_union_member_uses_user_type() {
        // Nested `Simple` positions (e.g. a member of a larger union) must
        // also consult the alias table, mirroring resolve_type_annotation's
        // recursive alias lookup.
        let registry = alias_registry_with("Timeout", TypeAnnotation::simple("Integer", span()));
        let ann = TypeAnnotation::union(
            vec![
                TypeAnnotation::simple("Timeout", span()),
                TypeAnnotation::simple("Nil", span()),
            ],
            span(),
        );
        let result = render(&type_annotation_to_spec(&ann, Some(&registry), None));
        assert_eq!(
            result,
            "{'type', 0, 'union', [{'user_type', 0, 'bt__timeout', []}, {'atom', 0, 'nil'}]}"
        );
    }

    #[test]
    fn alias_reference_as_generic_base_uses_user_type() {
        // A non-parametric alias applied generically (e.g. `MyList(Integer)`
        // where `type MyList = List`) is ill-formed, but the generic-base
        // catch-all should still reference the alias by name (dropping the
        // type argument) rather than falling through to any() — mirrors the
        // `Simple` case for symmetry.
        let registry = alias_registry_with("MyList", TypeAnnotation::simple("List", span()));
        let ann = TypeAnnotation::generic(
            Identifier::new("MyList", span()),
            vec![TypeAnnotation::simple("Integer", span())],
            span(),
        );
        let result = render(&type_annotation_to_spec(&ann, Some(&registry), None));
        assert_eq!(result, "{'user_type', 0, 'my_list', []}");
    }

    #[test]
    fn generate_alias_type_attr_for_singleton_union() {
        // `type RestartStrategy = #temporary | #transient | #permanent`
        let registry = alias_registry_with("RestartStrategy", restart_strategy_expansion());
        let result = render(&generate_alias_type_attr(
            "RestartStrategy",
            &[],
            &restart_strategy_expansion(),
            &registry,
            None,
        ));
        assert_eq!(
            result,
            "'type' =\n        [{'restart_strategy', {'type', 0, 'union', \
             [{'atom', 0, 'temporary'}, {'atom', 0, 'transient'}, {'atom', 0, 'permanent'}]}, []}]"
        );
    }

    #[test]
    fn generate_alias_type_attr_widens_difference() {
        // `type PublicTag = Symbol \ (#reserved | #internal)` — no exact
        // Erlang spec form for difference; widens to the base (Symbol),
        // same over-approximation `type_annotation_to_spec` already applies
        // to anonymous `Difference` (ADR 0108 Consequences — Positive).
        let excluded = TypeAnnotation::union(
            vec![
                TypeAnnotation::singleton("reserved", span()),
                TypeAnnotation::singleton("internal", span()),
            ],
            span(),
        );
        let rhs = TypeAnnotation::Difference {
            base: Box::new(TypeAnnotation::simple("Symbol", span())),
            excluded: Box::new(excluded),
            span: span(),
        };
        let registry = alias_registry_with("PublicTag", rhs.clone());
        let result = render(&generate_alias_type_attr(
            "PublicTag",
            &[],
            &rhs,
            &registry,
            None,
        ));
        assert_eq!(
            result,
            "'type' =\n        [{'public_tag', {'type', 0, 'atom', []}, []}]"
        );
    }

    #[test]
    fn generate_alias_type_attr_widens_intersection() {
        // `type X = Collection(Object) & Comparable` — widens to the left
        // operand, same as anonymous `Intersection`.
        let rhs = TypeAnnotation::Intersection {
            left: Box::new(TypeAnnotation::simple("Integer", span())),
            right: Box::new(TypeAnnotation::simple("Comparable", span())),
            span: span(),
        };
        let registry = alias_registry_with("X", rhs.clone());
        let result = render(&generate_alias_type_attr("X", &[], &rhs, &registry, None));
        assert_eq!(
            result,
            "'type' =\n        [{'x', {'type', 0, 'integer', []}, []}]"
        );
    }

    #[test]
    fn generate_alias_type_attr_references_another_alias_by_name() {
        // `type B = A | #z`, `type A = #x | #y` — B's generated `-type` must
        // reference `a()` via `user_type`, not re-expand A inline (ADR 0108
        // Codegen: "annotation sites reference it").
        let a_expansion = TypeAnnotation::union(
            vec![
                TypeAnnotation::singleton("x", span()),
                TypeAnnotation::singleton("y", span()),
            ],
            span(),
        );
        let b_expansion = TypeAnnotation::union(
            vec![
                TypeAnnotation::simple("A", span()),
                TypeAnnotation::singleton("z", span()),
            ],
            span(),
        );
        let mut registry = AliasRegistry::new();
        registry.register_test_alias(AliasInfo {
            name: "A".into(),
            params: vec![],
            annotation: a_expansion,
            is_internal: false,
            package: None,
            span: span(),

            file: None,
        });
        registry.register_test_alias(AliasInfo {
            name: "B".into(),
            params: vec![],
            annotation: b_expansion.clone(),
            is_internal: false,
            package: None,
            span: span(),

            file: None,
        });

        let result = render(&generate_alias_type_attr(
            "B",
            &[],
            &b_expansion,
            &registry,
            None,
        ));
        assert!(
            result.contains("{'user_type', 0, 'a', []}"),
            "B's -type should reference A by name, not inline it, got: {result}"
        );
        assert!(
            !result.contains("'x'") && !result.contains("'y'"),
            "B's -type should not contain A's expansion inline, got: {result}"
        );
    }

    /// Uses of the aliases `names`, in that order in the source.
    fn uses(names: &[&str]) -> AliasUses {
        let uses = AliasUses::default();
        for (at, name) in (0u32..).zip(names) {
            uses.record(name, Span::new(at, at + 1));
        }
        uses
    }

    /// The registry of the declarations `decls`, each from its own file.
    fn alias_files(decls: &[(&str, &str)]) -> AliasRegistry {
        let mut registry = AliasRegistry::new();
        for (file, decl) in decls {
            let mut info = AliasRegistry::from_source_text(decl).expect("an alias");
            info.file = Some((*file).into());
            registry.register_test_alias(info);
        }
        registry
    }

    #[test]
    fn aliases_of_one_erlang_type_used_together_are_rejected_at_the_later_use() {
        let registry = alias_files(&[
            ("a.bt", "type MyType = Integer"),
            ("b.bt", "type My_type = String"),
        ]);
        for (names, first, second) in [
            (["MyType", "My_type"], "`MyType` (a.bt)", "`My_type` (b.bt)"),
            (["My_type", "MyType"], "`My_type` (b.bt)", "`MyType` (a.bt)"),
        ] {
            let error = generate_alias_type_attrs(&registry, &uses(&names)).unwrap_err();
            assert_eq!(error.span(), Some(Span::new(1, 2)));
            let message = error.to_string();
            let (a, b) = (message.find(first), message.find(second));
            assert!(a.is_some() && a < b, "{message}");
            assert!(message.contains("`my_type()`"), "{message}");
        }
    }

    #[test]
    fn an_alias_reached_through_another_collides_at_the_annotation_that_reaches_it() {
        let registry = alias_files(&[
            ("a.bt", "type MyType = Integer"),
            ("b.bt", "type My_type = String"),
            ("b.bt", "type Wrapped = My_type | Nil"),
        ]);
        let error =
            generate_alias_type_attrs(&registry, &uses(&["MyType", "Wrapped"])).unwrap_err();
        assert_eq!(error.span(), Some(Span::new(1, 2)));
        assert!(error.to_string().contains("`My_type` (b.bt)"), "{error}");
    }

    #[test]
    fn aliases_of_one_erlang_type_not_used_together_are_accepted() {
        let registry = alias_files(&[
            ("a.bt", "type MyType = Integer"),
            ("b.bt", "type My_type = String"),
            ("c.bt", "type My_Type(T) = List(T)"),
        ]);
        for names in [&["MyType"][..], &["My_type"], &["MyType", "My_Type"]] {
            let attrs = generate_alias_type_attrs(&registry, &uses(names)).unwrap();
            assert_eq!(attrs.len(), names.len());
        }
    }

    #[test]
    fn generate_alias_type_attrs_sorted_deterministic() {
        let mut registry = AliasRegistry::new();
        registry.register_test_alias(AliasInfo {
            name: "Zeta".into(),
            params: vec![],
            annotation: TypeAnnotation::simple("Integer", span()),
            is_internal: false,
            package: None,
            span: span(),

            file: None,
        });
        registry.register_test_alias(AliasInfo {
            name: "Alpha".into(),
            params: vec![],
            annotation: TypeAnnotation::simple("String", span()),
            is_internal: false,
            package: None,
            span: span(),

            file: None,
        });

        // Both names must be marked referenced for this test —
        // `generate_alias_type_attrs` now only emits names present in the
        // `referenced` accumulator, not every name in `aliases`.
        let referenced = uses(&["Zeta", "Alpha"]);
        let attrs: Vec<String> = generate_alias_type_attrs(&registry, &referenced)
            .expect("no colliding aliases")
            .iter()
            .map(render)
            .collect();
        assert_eq!(attrs.len(), 2);
        assert!(
            attrs[0].contains("'alpha'"),
            "Alpha should sort before Zeta, got: {attrs:?}"
        );
        assert!(
            attrs[1].contains("'zeta'"),
            "Zeta should sort after Alpha, got: {attrs:?}"
        );
    }

    #[test]
    fn generate_alias_type_attrs_empty_registry_returns_empty_vec() {
        let registry = AliasRegistry::new();
        let referenced = AliasUses::default();
        assert!(
            generate_alias_type_attrs(&registry, &referenced)
                .unwrap()
                .is_empty()
        );
    }

    #[test]
    fn generate_alias_type_attrs_only_emits_referenced_names() {
        // A registry with several pre-loaded aliases, only one of
        // which is actually referenced, must only emit a `-type` for that
        // one — not every alias in the registry (the A×M scaling bug).
        let mut registry = AliasRegistry::new();
        registry.register_test_alias(AliasInfo {
            name: "Used".into(),
            params: vec![],
            annotation: TypeAnnotation::simple("Integer", span()),
            is_internal: false,
            package: None,
            span: span(),

            file: None,
        });
        registry.register_test_alias(AliasInfo {
            name: "Unused".into(),
            params: vec![],
            annotation: TypeAnnotation::simple("String", span()),
            is_internal: false,
            package: None,
            span: span(),

            file: None,
        });

        let referenced = uses(&["Used"]);
        let attrs: Vec<String> = generate_alias_type_attrs(&registry, &referenced)
            .expect("no colliding aliases")
            .iter()
            .map(render)
            .collect();
        assert_eq!(
            attrs.len(),
            1,
            "only the referenced alias should get a -type declaration, got: {attrs:?}"
        );
        assert!(attrs[0].contains("'used'"), "got: {attrs:?}");
        assert!(
            !attrs[0].contains("'unused'"),
            "unreferenced alias must not be emitted, got: {attrs:?}"
        );
    }

    #[test]
    fn generate_alias_type_attrs_includes_transitive_alias_dependency() {
        // `type B = A | #z` — a module referencing only `B` must
        // still get `A`'s `-type` declaration too, since B's own expansion
        // names it via `user_type`. A third, wholly unrelated alias must
        // still be excluded.
        let mut registry = AliasRegistry::new();
        registry.register_test_alias(AliasInfo {
            name: "A".into(),
            params: vec![],
            annotation: TypeAnnotation::union(
                vec![
                    TypeAnnotation::singleton("x", span()),
                    TypeAnnotation::singleton("y", span()),
                ],
                span(),
            ),
            is_internal: false,
            package: None,
            span: span(),

            file: None,
        });
        registry.register_test_alias(AliasInfo {
            name: "B".into(),
            params: vec![],
            annotation: TypeAnnotation::union(
                vec![
                    TypeAnnotation::simple("A", span()),
                    TypeAnnotation::singleton("z", span()),
                ],
                span(),
            ),
            is_internal: false,
            package: None,
            span: span(),

            file: None,
        });
        registry.register_test_alias(AliasInfo {
            name: "Unrelated".into(),
            params: vec![],
            annotation: TypeAnnotation::simple("Integer", span()),
            is_internal: false,
            package: None,
            span: span(),

            file: None,
        });

        // Only B is directly referenced by the module's own specs.
        let referenced = uses(&["B"]);
        let attrs: Vec<String> = generate_alias_type_attrs(&registry, &referenced)
            .expect("no colliding aliases")
            .iter()
            .map(render)
            .collect();
        assert_eq!(
            attrs.len(),
            2,
            "B and its transitive dependency A should be emitted, got: {attrs:?}"
        );
        assert!(attrs.iter().any(|a| a.contains("'a'")), "got: {attrs:?}");
        assert!(attrs.iter().any(|a| a.contains("'b'")), "got: {attrs:?}");
        assert!(
            !attrs.iter().any(|a| a.contains("'unrelated'")),
            "unrelated alias must not be emitted, got: {attrs:?}"
        );
    }

    #[test]
    fn generate_alias_type_attrs_diamond_dependency_emits_shared_alias_once() {
        // `type C = A | #p`, `type D = A | #q` — both C and D are
        // directly referenced, and both transitively depend on the same A.
        // The worklist-based closure (an explicit worklist rather than a
        // full-set rescan, for linear-time closure) must not emit A twice,
        // nor loop, when two different referenced aliases converge on the
        // same dependency.
        let mut registry = AliasRegistry::new();
        registry.register_test_alias(AliasInfo {
            name: "A".into(),
            params: vec![],
            annotation: TypeAnnotation::simple("Integer", span()),
            is_internal: false,
            package: None,
            span: span(),

            file: None,
        });
        registry.register_test_alias(AliasInfo {
            name: "C".into(),
            params: vec![],
            annotation: TypeAnnotation::union(
                vec![
                    TypeAnnotation::simple("A", span()),
                    TypeAnnotation::singleton("p", span()),
                ],
                span(),
            ),
            is_internal: false,
            package: None,
            span: span(),

            file: None,
        });
        registry.register_test_alias(AliasInfo {
            name: "D".into(),
            params: vec![],
            annotation: TypeAnnotation::union(
                vec![
                    TypeAnnotation::simple("A", span()),
                    TypeAnnotation::singleton("q", span()),
                ],
                span(),
            ),
            is_internal: false,
            package: None,
            span: span(),

            file: None,
        });

        // Both C and D are directly referenced by the module's own specs.
        let referenced = uses(&["C", "D"]);
        let attrs: Vec<String> = generate_alias_type_attrs(&registry, &referenced)
            .expect("no colliding aliases")
            .iter()
            .map(render)
            .collect();
        assert_eq!(
            attrs.len(),
            3,
            "C, D, and their shared dependency A should each be emitted exactly once, got: {attrs:?}"
        );
        // Match each alias's own `-type` declaration head (`[{'name', `) —
        // not just any substring — since C's and D's bodies also legitimately
        // contain `'a'` as their nested `user_type` reference to A.
        assert_eq!(
            attrs.iter().filter(|a| a.contains("[{'a', ")).count(),
            1,
            "A's own -type declaration must appear exactly once despite being \
             reached via both C and D, got: {attrs:?}"
        );
        assert!(
            attrs.iter().any(|a| a.contains("[{'c', ")),
            "got: {attrs:?}"
        );
        assert!(
            attrs.iter().any(|a| a.contains("[{'d', ")),
            "got: {attrs:?}"
        );
    }

    #[test]
    fn format_alias_type_attributes_empty() {
        assert!(format_alias_type_attributes(&[]).is_none());
    }

    #[test]
    fn format_alias_type_attributes_joins_multiple() {
        let attrs = vec![
            Document::Str("'type' =\n        [{'a', {'type', 0, 'integer', []}, []}]"),
            Document::Str("'type' =\n        [{'b', {'type', 0, 'binary', []}, []}]"),
        ];
        let result = render(&format_alias_type_attributes(&attrs).unwrap());
        assert!(result.contains("'a'"));
        assert!(result.contains("'b'"));
        assert!(result.contains(",\n     "));
    }

    // ---- Annotation-site reference correctness (method/class/field specs) ----

    #[test]
    fn method_param_annotated_with_alias_emits_user_type_reference() {
        // `deposit: strategy :: RestartStrategy -> Nil`
        let registry = alias_registry_with("RestartStrategy", restart_strategy_expansion());
        let method = MethodDefinition::with_return_type(
            MessageSelector::Keyword(vec![KeywordPart::new("deposit:", span())]),
            vec![ParameterDefinition::with_type(
                Identifier::new("strategy", span()),
                TypeAnnotation::simple("RestartStrategy", span()),
            )],
            vec![],
            TypeAnnotation::simple("Nil", span()),
            span(),
        );

        let spec = render(&generate_method_spec(&method, false, Some(&registry), None).unwrap());
        assert!(
            spec.contains("{'user_type', 0, 'restart_strategy', []}"),
            "Method param typed with an alias should reference the named -type, got: {spec}"
        );
        assert!(
            !spec.contains("'temporary'"),
            "Should not inline the alias's expansion, got: {spec}"
        );
    }

    #[test]
    fn method_without_alias_registry_unaffected_by_unrelated_aliases() {
        // Confirms `generate_class_specs`/`generate_method_spec` output is
        // byte-identical whether an (unrelated or absent) alias registry is
        // supplied, when the method's own annotations never reference an
        // alias — the only codegen surface aliases touch is `type_annotation_to_spec`
        // resolving a name that IS in the table (ADR 0108 Consequences).
        let method = MethodDefinition::with_return_type(
            MessageSelector::Unary("getBalance".into()),
            vec![],
            vec![],
            TypeAnnotation::simple("Integer", span()),
            span(),
        );
        let registry = alias_registry_with("RestartStrategy", restart_strategy_expansion());

        let without_registry = render(&generate_method_spec(&method, false, None, None).unwrap());
        let with_unrelated_registry =
            render(&generate_method_spec(&method, false, Some(&registry), None).unwrap());
        assert_eq!(without_registry, with_unrelated_registry);
    }

    #[test]
    fn class_method_param_annotated_with_alias_emits_user_type_reference() {
        let registry = alias_registry_with("RestartStrategy", restart_strategy_expansion());
        let method = MethodDefinition::with_return_type(
            MessageSelector::Keyword(vec![KeywordPart::new("from:", span())]),
            vec![ParameterDefinition::with_type(
                Identifier::new("strategy", span()),
                TypeAnnotation::simple("RestartStrategy", span()),
            )],
            vec![],
            TypeAnnotation::simple("Nil", span()),
            span(),
        );

        let spec = render(&generate_class_method_spec(&method, Some(&registry), None).unwrap());
        assert!(
            spec.contains("{'user_type', 0, 'restart_strategy', []}"),
            "Class method param typed with an alias should reference the named -type, got: {spec}"
        );
    }

    #[test]
    fn value_type_field_annotated_with_alias_emits_user_type_reference() {
        let registry = alias_registry_with("RestartStrategy", restart_strategy_expansion());
        let class = make_class_with_state(
            "Child",
            vec![(
                "strategy",
                Some(TypeAnnotation::simple("RestartStrategy", span())),
            )],
        );
        let result = render(&generate_type_alias(&class, "Child", Some(&registry), None).unwrap());
        assert!(
            result.contains("{'user_type', 0, 'restart_strategy', []}"),
            "State field typed with an alias should reference the named -type, got: {result}"
        );
    }

    #[test]
    fn generate_class_specs_byte_identical_with_and_without_unrelated_alias_registry() {
        // ADR 0108 Consequences: "generated Core Erlang for message dispatch,
        // field access, etc. is byte-identical with or without the alias" —
        // for a class whose signatures never reference the alias, the spec
        // output (the only surface aliases touch) must also be unaffected.
        let method = MethodDefinition::with_return_type(
            MessageSelector::Unary("size".into()),
            vec![],
            vec![],
            TypeAnnotation::simple("Integer", span()),
            span(),
        );
        let class = ClassDefinition::with_modifiers(
            Identifier::new("Bag", span()),
            Some(Identifier::new("Value", span())),
            ClassModifiers::default(),
            vec![],
            vec![method],
            span(),
        );
        let registry = alias_registry_with("RestartStrategy", restart_strategy_expansion());

        let without: Vec<String> = generate_class_specs(&class, true, None, None)
            .iter()
            .map(render)
            .collect();
        let with: Vec<String> = generate_class_specs(&class, true, Some(&registry), None)
            .iter()
            .map(render)
            .collect();
        assert_eq!(without, with);
    }

    /// How a type's generated `-spec` relates to its ADR 0160 argument guard.
    #[derive(Clone, Copy, Debug, PartialEq, Eq)]
    enum SpecVsGuard {
        /// Spec and guard accept the same terms.
        Agree,
        /// The spec admits terms the guard rejects (`atom()` vs `Symbol`):
        /// the guard narrows, the spec does not contradict it.
        SpecWider,
        /// The spec excludes terms the guard accepts (`binary()` vs the
        /// `String` tag): a recorded inconsistency, not fixed by ADR 0160 v1.
        Disjoint,
    }

    /// The audit: every type the argument-check table guards, with the form
    /// its `-spec` takes today and how that relates to the guard. A new
    /// guarded type must be added here, so it is audited rather than assumed.
    const GUARDED_SPEC_AUDIT: &[(&str, &str, SpecVsGuard)] = &[
        ("Integer", "{'type', 0, 'integer', []}", SpecVsGuard::Agree),
        ("Float", "{'type', 0, 'float', []}", SpecVsGuard::Agree),
        ("Number", "{'type', 0, 'number', []}", SpecVsGuard::Agree),
        ("Boolean", "{'type', 0, 'boolean', []}", SpecVsGuard::Agree),
        ("String", "{'type', 0, 'binary', []}", SpecVsGuard::Disjoint),
        ("Binary", "{'type', 0, 'any', []}", SpecVsGuard::SpecWider),
        (
            "Bitstring",
            "{'type', 0, 'any', []}",
            SpecVsGuard::SpecWider,
        ),
        ("Symbol", "{'type', 0, 'atom', []}", SpecVsGuard::SpecWider),
        ("List", "{'type', 0, 'list', []}", SpecVsGuard::Agree),
        (
            "Tuple",
            "{'type', 0, 'tuple', 'any'}",
            SpecVsGuard::SpecWider,
        ),
        (
            "Dictionary",
            "{'type', 0, 'map', 'any'}",
            SpecVsGuard::SpecWider,
        ),
        ("Block", "{'type', 0, 'fun', []}", SpecVsGuard::Agree),
        ("Pid", "{'type', 0, 'any', []}", SpecVsGuard::SpecWider),
        ("Port", "{'type', 0, 'any', []}", SpecVsGuard::SpecWider),
        (
            "Reference",
            "{'type', 0, 'any', []}",
            SpecVsGuard::SpecWider,
        ),
        ("True", "{'atom', 0, 'true'}", SpecVsGuard::Agree),
        ("False", "{'atom', 0, 'false'}", SpecVsGuard::Agree),
        ("Nil", "{'atom', 0, 'nil'}", SpecVsGuard::Agree),
        ("UndefinedObject", "{'atom', 0, 'nil'}", SpecVsGuard::Agree),
    ];

    #[test]
    fn guarded_parameter_specs_are_audited_against_the_guards() {
        use crate::core_erlang::routing::argument_check_for_class;
        // Every guarded type is in the audit, and every audited type is guarded.
        let guarded: Vec<&str> = crate::core_erlang::routing::rows()
            .iter()
            .map(|row| row.class)
            .chain(["Number", "Nil"])
            .filter(|class| argument_check_for_class(class).is_ok())
            .collect();
        for class in &guarded {
            assert!(
                GUARDED_SPEC_AUDIT.iter().any(|(c, ..)| c == class),
                "{class} has an argument guard but is not in GUARDED_SPEC_AUDIT: audit its -spec"
            );
        }
        for (class, spec, relation) in GUARDED_SPEC_AUDIT {
            assert!(
                argument_check_for_class(class).is_ok(),
                "{class} is audited but has no argument guard"
            );
            assert_eq!(
                render(&simple_type_to_spec(class)),
                *spec,
                "{class}: the -spec changed, so re-audit it against the guard ({relation:?})"
            );
        }
        // `String` is the only spec the guard contradicts.
        let disjoint: Vec<&str> = GUARDED_SPEC_AUDIT
            .iter()
            .filter(|(_, _, r)| *r == SpecVsGuard::Disjoint)
            .map(|(c, ..)| *c)
            .collect();
        assert_eq!(disjoint, ["String"]);
    }

    /// The `{Name, Body, Vars}` term of a rendered `'type' = [{...}]` alias
    /// attribute.
    fn alias_type_term(doc: &Document<'_>) -> String {
        let rendered = render(doc);
        let start = rendered.find("[{").expect("an attribute list") + 1;
        let end = rendered.rfind("}]").expect("an attribute list") + 1;
        rendered[start..end].to_string()
    }

    /// Whether `erl_lint` accepts the `-type` definitions `terms` under
    /// `warnings_as_errors`, as `erlc +warnings_as_errors` would on the
    /// equivalent Erlang source. Every type is exported, so none is unused.
    fn lint_accepts_types(terms: &[String]) -> bool {
        let eval = format!(
            "Ts = [{}], \
             Forms = [{{attribute, 1, module, alias_types}}, \
                      {{attribute, 1, export_type, [{{N, length(Vs)}} || {{N, _, Vs}} <- Ts]}}] \
                     ++ [{{attribute, 1, type, T}} || T <- Ts], \
             case compile:forms(Forms, [warnings_as_errors, return, binary]) of \
                 {{ok, _, _, _}} -> io:format(\"accepted\"); \
                 Other -> io:format(\"~p\", [Other]) \
             end, \
             halt().",
            terms.join(", ")
        );
        let output = std::process::Command::new("erl")
            .args(["-noshell", "-eval", &eval])
            .output()
            .expect("run erl");
        String::from_utf8_lossy(&output.stdout) == "accepted"
    }

    /// ADR 0164 §6: the parametric `-type` forms pass the Erlang linter with
    /// warnings as errors. A parameter the emitted body widens away is
    /// `_V`; written `V`, the same form is rejected ("type variable 'V' is
    /// only used once"), which this test also checks so it cannot pass
    /// vacuously.
    #[test]
    fn parametric_alias_types_pass_the_erlang_linter() {
        use beamtalk_core::test_helpers::test_support::erlang_available;
        let registry = AliasRegistry::from_source_text("type Option(T) = T | Nil")
            .into_iter()
            .chain(AliasRegistry::from_source_text(
                "type Table(V) = Dictionary(String, V)",
            ))
            .chain(AliasRegistry::from_source_text(
                "type Pair(A, B) = Option(A) | List(B)",
            ))
            .fold(AliasRegistry::new(), |mut registry, info| {
                registry.register_test_alias(info);
                registry
            });
        let referenced = uses(&["Pair", "Table"]);
        let terms: Vec<String> = generate_alias_type_attrs(&registry, &referenced)
            .expect("no colliding aliases")
            .iter()
            .map(alias_type_term)
            .collect();
        assert_eq!(
            terms,
            [
                "{'option', {'type', 0, 'union', [{'var', 0, 'T'}, {'atom', 0, 'nil'}]}, \
                 [{'var', 0, 'T'}]}",
                "{'pair', {'type', 0, 'union', [{'user_type', 0, 'option', [{'var', 0, 'A'}]}, \
                 {'type', 0, 'list', [{'var', 0, 'B'}]}]}, [{'var', 0, 'A'}, {'var', 0, 'B'}]}",
                "{'table', {'type', 0, 'map', 'any'}, [{'var', 0, '_V'}]}",
            ]
        );
        if !erlang_available() {
            return;
        }
        assert!(lint_accepts_types(&terms), "{terms:?}");
        let unprefixed = terms[2].replace("'_V'", "'V'");
        assert!(
            !lint_accepts_types(std::slice::from_ref(&unprefixed)),
            "the linter should reject the unused `V`: {unprefixed}"
        );
    }
    /// The alias table `decls` registers, and the rendered `{Name, Body,
    /// Vars}` terms of the `-type`s emitted for the aliases `referenced`
    /// (and every alias they reach).
    fn alias_type_terms(decls: &[&str], referenced: &[&str]) -> Vec<String> {
        let registry = decls
            .iter()
            .map(|decl| AliasRegistry::from_source_text(decl).expect("an alias"))
            .fold(AliasRegistry::new(), |mut registry, info| {
                registry.register_test_alias(info);
                registry
            });
        generate_alias_type_attrs(&registry, &uses(referenced))
            .expect("no colliding aliases")
            .iter()
            .map(alias_type_term)
            .collect()
    }

    const JSON_VALUE: &str = "type JsonValue = Nil | Boolean | Integer | Float | String \
                              | List(JsonValue) | Dictionary(String, JsonValue)";

    /// An alias whose `snake_case` name is an Erlang built-in type is
    /// mangled (`bt__` prefix) in its definition and every reference, and
    /// `erl_lint` accepts the result; non-clashing names are unchanged.
    #[test]
    fn builtin_clashing_alias_names_are_mangled() {
        use beamtalk_core::test_helpers::test_support::erlang_available;
        assert_eq!(alias_erlang_type_name("Timeout"), "bt__timeout");
        assert_eq!(alias_erlang_type_name("Node"), "bt__node");
        assert_eq!(alias_erlang_type_name("Iodata"), "bt__iodata");
        assert_eq!(
            alias_erlang_type_name("RestartStrategy"),
            "restart_strategy"
        );
        let terms = alias_type_terms(
            &[
                "type Timeout = Integer | Symbol",
                "type Wait = Timeout | Nil",
            ],
            &["Wait"],
        );
        assert!(terms[0].starts_with("{'bt__timeout', "), "{terms:?}");
        assert!(
            terms[1].contains("{'user_type', 0, 'bt__timeout', []}"),
            "{terms:?}"
        );
        assert!(terms[1].starts_with("{'wait', "), "{terms:?}");
        if erlang_available() {
            assert!(lint_accepts_types(&terms));
        }
    }

    /// Conformance with OTP: every name in `ERLANG_BUILTIN_TYPE_NAMES` is a
    /// built-in to `erl_internal:is_type/2` (no bogus entries), and every
    /// built-in type OTP documents is in the list.
    #[test]
    fn builtin_type_names_conform_to_erl_internal() {
        use beamtalk_core::semantic_analysis::alias_registry::ERLANG_BUILTIN_TYPE_NAMES;
        use beamtalk_core::test_helpers::test_support::erlang_available;
        if !erlang_available() {
            return;
        }
        let quoted = |names: &[&str]| {
            names
                .iter()
                .map(|n| format!("'{n}'"))
                .collect::<Vec<_>>()
                .join(",")
        };
        let eval = format!(
            "Is = fun(N) -> lists:any(fun(A) -> erl_internal:is_type(N, A) end, \
                                      lists:seq(0, 3)) end, \
             Ours = [{ours}], Documented = [{documented}], \
             Bogus = [N || N <- Ours, N =/= 'fun', not Is(N)], \
             Missing = [N || N <- Documented, Is(N), not lists:member(N, Ours)], \
             io:format(\"~p ~p\", [Bogus, Missing]), halt().",
            ours = quoted(ERLANG_BUILTIN_TYPE_NAMES),
            documented = quoted(&[
                "any",
                "arity",
                "atom",
                "binary",
                "bitstring",
                "bool",
                "boolean",
                "byte",
                "char",
                "dynamic",
                "float",
                "fun",
                "function",
                "identifier",
                "integer",
                "iodata",
                "iolist",
                "list",
                "map",
                "maybe_improper_list",
                "mfa",
                "module",
                "neg_integer",
                "nil",
                "no_return",
                "node",
                "non_neg_integer",
                "none",
                "nonempty_binary",
                "nonempty_bitstring",
                "nonempty_improper_list",
                "nonempty_list",
                "nonempty_maybe_improper_list",
                "nonempty_string",
                "number",
                "pid",
                "port",
                "pos_integer",
                "reference",
                "string",
                "term",
                "timeout",
                "tuple",
            ]),
        );
        let out = std::process::Command::new("erl")
            .args(["-noshell", "-eval", &eval])
            .output()
            .expect("run erl");
        assert_eq!(String::from_utf8_lossy(&out.stdout), "[] []");
    }

    /// `Timeout` and a user alias spelled `BtTimeout` must not collide.
    #[test]
    fn mangled_alias_name_cannot_collide_with_a_user_alias() {
        assert_ne!(
            alias_erlang_type_name("Timeout"),
            alias_erlang_type_name("BtTimeout")
        );
    }

    /// ADR 0164 §6: a recursive alias emits a recursive `-type`: its own
    /// reference is a `user_type` of itself, and a mutually recursive pair
    /// emits both types, each naming the other. A recursive occurrence
    /// under a widened constructor (`Dictionary` is `map()`) is lost, which
    /// stays a sound over-approximation.
    #[test]
    fn a_recursive_alias_emits_a_recursive_type() {
        assert_eq!(
            alias_type_terms(&[JSON_VALUE], &["JsonValue"]),
            ["{'json_value', {'type', 0, 'union', [{'atom', 0, 'nil'}, \
              {'type', 0, 'boolean', []}, {'type', 0, 'integer', []}, \
              {'type', 0, 'float', []}, {'type', 0, 'binary', []}, \
              {'type', 0, 'list', [{'user_type', 0, 'json_value', []}]}, \
              {'type', 0, 'map', 'any'}]}, []}"]
        );
        assert_eq!(
            alias_type_terms(
                &["type Doc = Nil | List(Item)", "type Item = Integer | Doc"],
                &["Doc"]
            ),
            [
                "{'doc', {'type', 0, 'union', [{'atom', 0, 'nil'}, \
                 {'type', 0, 'list', [{'user_type', 0, 'item', []}]}]}, []}",
                "{'item', {'type', 0, 'union', [{'type', 0, 'integer', []}, \
                 {'user_type', 0, 'doc', []}]}, []}",
            ]
        );
    }

    /// Compiles a module declaring the `-type`s `terms` and the Erlang
    /// `functions` (with their `-spec`s) under `warnings_as_errors`, then runs
    /// Dialyzer over it (with a PLT built from the module alone, so the run
    /// takes a second, not the minutes an OTP PLT would). Answers
    /// `"compile: …"` when the compile fails, otherwise the formatted
    /// Dialyzer warnings, each starting `warning: ` on a new line, minus the
    /// unknown-function ones a module-only PLT always gives.
    fn dialyze_module(terms: &[String], functions: &str, exports: &str) -> String {
        let dir = tempfile::tempdir().expect("a temporary directory");
        let dir_text = dir
            .path()
            .to_str()
            .expect("a UTF-8 path")
            .replace('\\', "/");
        let functions = functions.replace('"', "\\\"");
        let types = terms.join(", ");
        // Each `.`-terminated form of `functions` is parsed in turn.
        let eval = format!(
            "Ts = [{types}], \
             {{ok, Toks, _}} = erl_scan:string(\"{functions}\"), \
             Split = fun Split([], [], Acc) -> lists:reverse(Acc); \
                         Split([{{dot, _}} = D | Rest], Cur, Acc) -> \
                             Split(Rest, [], [lists:reverse([D | Cur]) | Acc]); \
                         Split([T | Rest], Cur, Acc) -> Split(Rest, [T | Cur], Acc) end, \
             Fs = [begin {{ok, F}} = erl_parse:parse_form(Form), F end \
                   || Form <- Split(Toks, [], [])], \
             Forms = [{{attribute, 1, module, alias_dialyzer}}, \
                      {{attribute, 1, export, [{exports}]}}, \
                      {{attribute, 1, export_type, [{{N, length(Vs)}} || {{N, _, Vs}} <- Ts]}}] \
                     ++ [{{attribute, 1, type, T}} || T <- Ts] ++ Fs, \
             case compile:forms(Forms, [warnings_as_errors, return, debug_info]) of \
                 {{ok, Mod, Bin, _}} -> \
                     Beam = \"{dir_text}/\" ++ atom_to_list(Mod) ++ \".beam\", \
                     Plt = \"{dir_text}/own.plt\", \
                     ok = file:write_file(Beam, Bin), \
                     _ = dialyzer:run([{{analysis_type, plt_build}}, {{files, [Beam]}}, \
                                       {{output_plt, Plt}}]), \
                     Ws = dialyzer:run([{{files, [Beam]}}, {{analysis_type, succ_typings}}, \
                                        {{init_plt, Plt}}]), \
                     [io:format(\"warning: ~s~n\", [string:trim(dialyzer:format_warning(W))]) \
                      || {{Tag, _, _}} = W <- Ws, Tag =/= warn_unknown]; \
                 Other -> io:format(\"compile: ~p~n\", [Other]) \
             end, \
             halt()."
        );
        let output = std::process::Command::new("erl")
            .args(["-noshell", "-eval", &eval])
            .output()
            .expect("run erl");
        assert!(
            output.status.success(),
            "erl failed: {}",
            String::from_utf8_lossy(&output.stderr)
        );
        String::from_utf8_lossy(&output.stdout).into_owned()
    }

    /// ADR 0164 §6: the emitted recursive `-type` passes the Erlang linter
    /// with warnings as errors, and Dialyzer checks a module that uses it:
    /// silent on a function that answers the type, a warning on one that
    /// answers a pid, which the type does not admit (so the run cannot
    /// pass vacuously).
    #[test]
    fn a_recursive_alias_type_passes_the_linter_and_dialyzer() {
        use beamtalk_core::test_helpers::test_support::erlang_available;
        let terms = alias_type_terms(
            &[
                JSON_VALUE,
                "type Doc = Nil | List(Item)",
                "type Item = Integer | Doc",
            ],
            &["JsonValue", "Doc"],
        );
        if !erlang_available() {
            return;
        }
        assert!(lint_accepts_types(&terms), "{terms:?}");
        let functions = "\
            -spec depth(json_value()) -> non_neg_integer().\n\
            depth(L) when is_list(L) -> 1 + lists:max([0 | [depth(X) || X <- L]]);\n\
            depth(_) -> 0.\n\
            -spec leaf() -> doc().\n\
            leaf() -> [1, [2, nil], nil].\n\
            -spec bad() -> json_value().\n\
            bad() -> self().\n";
        let warnings = dialyze_module(&terms, functions, "{depth, 1}, {leaf, 0}, {bad, 0}");
        assert!(!warnings.starts_with("compile:"), "{warnings}");
        let reported: Vec<&str> = warnings
            .lines()
            .filter(|line| line.starts_with("warning: "))
            .collect();
        assert_eq!(reported.len(), 1, "{warnings}");
        assert!(reported[0].contains("bad/0"), "{warnings}");
    }
}
