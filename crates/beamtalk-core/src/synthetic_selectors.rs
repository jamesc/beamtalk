// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Shared naming and signature authority for compiler-synthesized
//! `Value subclass:` methods.
//!
//! `Value` classes get auto-generated slot accessors, `with<Field>:` copy-setters,
//! and a keyword constructor (ADR 0042). The *names* of those selectors, and
//! the return types they are recorded with, are a convention that must agree
//! across the consumers:
//!
//! - **codegen** (`value_type_codegen`, `gen_server::methods`) — emits the Core
//!   Erlang functions and their exports, and records them in the class's
//!   `__beamtalk_meta` `method_info` (which is how the REPL and other
//!   cross-file compiles see an already-loaded class).
//! - **`class_hierarchy`** — synthesizes matching [`MethodInfo`](crate::semantic_analysis::MethodInfo)
//!   entries so the type checker and LSP know the methods exist before codegen runs.
//!
//! Keeping the selector-name and return-type computation here (rather than
//! duplicating it in each consumer) makes this module the single source of
//! truth and removes the drift risk that previously existed between codegen
//! and the hierarchy.

use crate::ast::{ClassDefinition, StateDeclaration};
use crate::semantic_analysis::class_hierarchy::{DeclaredType, format_default_value};

/// Computes the `with*:` copy-setter selector name for a slot field.
///
/// Capitalises the first letter of the field name and prepends `"with"`:
/// - `"x"` → `"withX:"`
/// - `"firstName"` → `"withFirstName:"`
/// - `""` → `"with:"`
#[must_use]
pub fn with_star_selector(field_name: &str) -> String {
    let mut chars = field_name.chars();
    match chars.next() {
        None => "with:".to_string(),
        Some(first) => {
            let cap: String = first.to_uppercase().collect();
            format!("with{}{}:", cap, chars.as_str())
        }
    }
}

/// Returns `true` if `selector_name` has the shape a `with_star_selector`
/// call could have produced — the single-keyword-part `with<Field>:`
/// naming convention: the literal prefix `"with"`, an upper-cased first
/// letter, and a trailing `:` (e.g. `"withX:"`, `"withFirstName:"`, but not
/// `"withdraw:"`, `"with:"` — the empty-field-name degenerate case — or the
/// unary `"withCounter"` with no colon at all, since a bare unary selector
/// can never be the single keyword part this convention describes).
///
/// This is the recognition counterpart to [`with_star_selector`]'s
/// generation, kept in the same module as the single naming authority for
/// this convention (see the module doc comment) so callers on both sides of
/// the `beamtalk-core` / `beamtalk-lint` boundary — which can only depend on
/// `beamtalk-core`, never the reverse — share one implementation instead of
/// each re-deriving the shape check.
///
/// Callers that only have a full multi-part keyword selector string (e.g.
/// `"at:put:"`) should first confirm it is a *single* keyword part — this
/// function only judges the naming shape, not part count, since that
/// requires the caller's own selector representation (an AST
/// `MessageSelector`'s parts list, or a `MethodDefinition`'s parameter
/// count) rather than the bare string this function takes.
#[must_use]
pub fn is_with_star_selector(selector_name: &str) -> bool {
    let Some(rest) = selector_name.strip_prefix("with") else {
        return false;
    };
    rest.ends_with(':') && rest.chars().next().is_some_and(char::is_uppercase)
}

/// Computes the keyword-constructor selector for a value class's slots.
///
/// Each slot name becomes one keyword part, e.g. `["x", "y"]` → `"x:y:"`.
/// An empty slot list yields the empty string; callers should treat a class
/// with no slots as having no keyword constructor.
#[must_use]
pub fn keyword_constructor_selector<'a>(slot_names: impl IntoIterator<Item = &'a str>) -> String {
    let mut sel = String::new();
    for name in slot_names {
        sel.push_str(name);
        sel.push(':');
    }
    sel
}

/// The keyword constructor a value class's compilation synthesizes, if any:
/// [`keyword_constructor_selector`] over the class's *own* slots, unless the
/// class declares no slots or `user_defines_class_side` reports that the
/// class already defines that selector class-side.
///
/// The one decision behind codegen's emission, the hierarchy's synthesized
/// `MethodInfo` and its `auto_ctors` anchor, and the stdlib builtins
/// generator (BT-4132): a drift between them mints direct calls to functions
/// the class's module does not export. `user_defines_class_side` must see
/// user methods only — after synthesis the selector is in the class-side
/// surface too, so a re-check could not tell synthesis from a collision.
#[must_use]
pub fn synthesized_keyword_constructor<'a>(
    slot_names: impl IntoIterator<Item = &'a str>,
    user_defines_class_side: impl FnOnce(&str) -> bool,
) -> Option<String> {
    let sel = keyword_constructor_selector(slot_names);
    if sel.is_empty() || user_defines_class_side(&sel) {
        None
    } else {
        Some(sel)
    }
}

/// A slot as [`synthesized_public_constructor`] sees it.
#[derive(Debug, Clone, Copy)]
pub struct ConstructorSlot<'a> {
    /// The slot's name.
    pub name: &'a str,
    /// Whether the slot is `internal` (ADR 0071).
    pub is_internal: bool,
    /// Whether the slot declares a default value.
    pub has_default: bool,
}

impl<'a> From<&'a StateDeclaration> for ConstructorSlot<'a> {
    fn from(slot: &'a StateDeclaration) -> Self {
        Self {
            name: slot.name.name.as_str(),
            is_internal: slot.is_internal,
            has_default: slot.default_value.is_some(),
        }
    }
}

/// The keyword constructor over the public slots of a value class that has
/// `internal` ones (ADR 0071), if any. The constructor over every slot
/// ([`synthesized_keyword_constructor`]) names the internal slots, so only the
/// declaring package may send it; this one is for everyone else.
///
/// It exists when each internal slot declares a default, which is the value it
/// gets, and at least one slot is public. A class-side method that the user
/// wrote with the same selector wins, as above.
#[must_use]
pub fn synthesized_public_constructor(
    slots: &[ConstructorSlot<'_>],
    user_defines_class_side: impl FnOnce(&str) -> bool,
) -> Option<String> {
    let (internal, public): (Vec<ConstructorSlot<'_>>, Vec<ConstructorSlot<'_>>) =
        slots.iter().partition(|slot| slot.is_internal);
    if internal.is_empty() || !internal.iter().all(|slot| slot.has_default) {
        return None;
    }
    synthesized_keyword_constructor(public.iter().map(|slot| slot.name), user_defines_class_side)
}

/// The declared return type of a synthesized `with<Field>:` copy-setter:
/// `Self`, since the copy is `maps:put` on the receiver and keeps its class.
///
/// `Self` rather than the bare class name, so a generic value class keeps
/// its type arguments through a copy: on `b :: Box(Integer)`,
/// `b withItem: 3` is `Box(Integer)` and `(b withItem: 3) item` is
/// `Integer`, where a bare `Box` would drop them (BT-4648). On a subclass
/// instance the copy is that subclass. The flat `'Self'` rendering
/// round-trips through `__beamtalk_meta` (`DeclaredType::parse`).
///
/// Read by the hierarchy's synthesized `MethodInfo`s, the stdlib builtins
/// generator (`build_stdlib`) and codegen's `__beamtalk_meta` `method_info`
/// entries, so a class seen through its loaded BEAM metadata (the REPL's
/// view of an earlier input) records the same return types as one built
/// from its AST (BT-4621) — the `cascade-drops-update` warning, for one,
/// reads them.
#[must_use]
pub fn synthesized_copy_return_type() -> DeclaredType {
    DeclaredType::SelfType
}

/// The declared return type of the synthesized keyword constructor: `Self`,
/// the class it is sent to. A subclass that inherits it (`Sub item: 3`) gets a
/// `Sub` instance (BT-6750). Read by the same consumers as
/// [`synthesized_copy_return_type`].
#[must_use]
pub fn synthesized_constructor_return_type() -> DeclaredType {
    DeclaredType::SelfType
}

/// The declared return type of the synthesized getter for `slot`: the
/// field's declared type, or none when the field is untyped. Read by the
/// same consumers as [`synthesized_copy_return_type`].
#[must_use]
pub fn synthesized_getter_return_type(slot: &StateDeclaration) -> Option<DeclaredType> {
    slot.type_annotation.as_ref().map(DeclaredType::from)
}

/// The declared parameter type of the synthesized `with<Field>:` copy-setter
/// for `slot`: the field's declared type, or none when the field is untyped.
///
/// With the copy typed `Self` ([`synthesized_copy_return_type`]), its argument
/// must be checked against the field type too — over the receiver's type
/// arguments on a generic class — or `(b withItem: 'hi') item` on
/// `b :: Box(Integer)` would infer `Integer` for a `String` (BT-4648). Read by
/// the same consumers as [`synthesized_copy_return_type`].
#[must_use]
pub fn synthesized_copy_param_type(slot: &StateDeclaration) -> Option<DeclaredType> {
    synthesized_getter_return_type(slot)
}

/// The declared parameter type of the synthesized keyword constructor's
/// argument for `slot` (`Point x: 1 y: 2`): the field's declared type, or none
/// when untyped (BT-4663). Same rule as [`synthesized_copy_param_type`].
#[must_use]
pub fn synthesized_constructor_param_type(slot: &StateDeclaration) -> Option<DeclaredType> {
    synthesized_getter_return_type(slot)
}

/// One compiler-synthesized `Value subclass:` method, as a plain signature
/// record that each consumer maps onto its own method-metadata type
/// (`MethodInfo` in the class hierarchy, `MethodMeta` in the stdlib builtins
/// generator).
#[derive(Debug, Clone, PartialEq)]
pub struct SynthesizedMethod {
    /// Message selector (`x`, `withX:`, `x:y:`).
    pub selector: String,
    /// Declared return type, if any.
    pub return_type: Option<DeclaredType>,
    /// Declared parameter types, one per parameter (`None` = untyped).
    pub param_types: Vec<Option<DeclaredType>>,
    /// Whether the method names an `internal` slot, so that only the declaring
    /// package may send it (ADR 0071).
    pub is_internal: bool,
    /// Generated doc comment.
    pub doc: String,
}

/// The full set of methods synthesized for a `Value subclass:` class.
#[derive(Debug, Clone, PartialEq, Default)]
pub struct SynthesizedValueMethods {
    /// Instance-side getters and `with*:` copy-setters, in slot order.
    pub instance: Vec<SynthesizedMethod>,
    /// The class-side keyword constructor, unless a user method collides with
    /// its selector or the class has no slots.
    pub constructor: Option<SynthesizedMethod>,
    /// The class-side constructor over the public slots of a class that has
    /// internal ones ([`synthesized_public_constructor`]).
    pub public_constructor: Option<SynthesizedMethod>,
}

/// Computes every method synthesized for the `Value subclass:` class `class`
/// (slot getters, `with*:` copy-setters, keyword constructors), skipping any
/// selector the user already defines.
///
/// Single definition of the synthesis rules shared by the class hierarchy
/// (type checker / LSP) and the stdlib builtins generator, so the two cannot
/// drift in selectors, types or docs.
#[must_use]
pub fn synthesized_value_methods(
    class: &ClassDefinition,
    user_defines_instance: impl Fn(&str) -> bool,
    user_defines_class_side: impl Fn(&str) -> bool,
) -> SynthesizedValueMethods {
    let class_name = class.name.name.as_str();
    let mut instance = Vec::new();

    for slot in &class.state {
        let slot_name = slot.name.name.as_str();

        // Auto-getter: unary method returning the slot value
        if !user_defines_instance(slot_name) {
            let default_str = slot
                .default_value
                .as_ref()
                .map_or_else(|| "nil".to_string(), format_default_value);
            instance.push(SynthesizedMethod {
                selector: slot_name.to_string(),
                return_type: synthesized_getter_return_type(slot),
                param_types: vec![],
                is_internal: slot.is_internal,
                doc: format!(
                    "Returns the `{slot_name}` field value. Default: `{default_str}`.\n\n*(compiler-generated)*"
                ),
            });
        }

        // Auto with*: setter: keyword method returning a new instance
        let with_sel = with_star_selector(slot_name);
        if !user_defines_instance(&with_sel) {
            instance.push(SynthesizedMethod {
                selector: with_sel,
                return_type: Some(synthesized_copy_return_type()),
                param_types: vec![synthesized_copy_param_type(slot)],
                is_internal: slot.is_internal,
                doc: format!(
                    "Returns a new `{class_name}` with `{slot_name}` set to the given value.\n\n*(compiler-generated)*"
                ),
            });
        }
    }

    // Auto keyword constructors on the class side (e.g., `x:y:`)
    let constructor_over = |selector: String, slots: &[&StateDeclaration]| {
        let args_desc = slots
            .iter()
            .map(|s| {
                let dv = s
                    .default_value
                    .as_ref()
                    .map_or_else(|| "nil".to_string(), format_default_value);
                format!("{} (default: {})", s.name.name, dv)
            })
            .collect::<Vec<_>>()
            .join(", ");
        SynthesizedMethod {
            selector,
            return_type: Some(synthesized_constructor_return_type()),
            param_types: slots
                .iter()
                .map(|slot| synthesized_constructor_param_type(slot))
                .collect(),
            is_internal: slots.iter().any(|slot| slot.is_internal),
            doc: format!(
                "Creates a new `{class_name}`. Args: {args_desc}.\n\n*(compiler-generated)*"
            ),
        }
    };
    let all_slots: Vec<&StateDeclaration> = class.state.iter().collect();
    let constructor = synthesized_keyword_constructor(
        all_slots.iter().map(|s| s.name.name.as_str()),
        &user_defines_class_side,
    )
    .map(|selector| constructor_over(selector, &all_slots));
    let slots: Vec<ConstructorSlot<'_>> = class.state.iter().map(Into::into).collect();
    let public_constructor =
        synthesized_public_constructor(&slots, &user_defines_class_side).map(|selector| {
            let public_slots: Vec<_> = class.state.iter().filter(|s| !s.is_internal).collect();
            constructor_over(selector, &public_slots)
        });

    SynthesizedValueMethods {
        instance,
        constructor,
        public_constructor,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn with_star_single_char() {
        assert_eq!(with_star_selector("x"), "withX:");
    }

    #[test]
    fn with_star_multi_char() {
        assert_eq!(with_star_selector("firstName"), "withFirstName:");
    }

    #[test]
    fn with_star_empty() {
        assert_eq!(with_star_selector(""), "with:");
    }

    #[test]
    fn keyword_constructor_multiple_slots() {
        assert_eq!(keyword_constructor_selector(["x", "y"].into_iter()), "x:y:");
    }

    #[test]
    fn synthesized_keyword_constructor_rules() {
        assert_eq!(
            synthesized_keyword_constructor(["x", "y"], |_| false).as_deref(),
            Some("x:y:")
        );
        assert_eq!(
            synthesized_keyword_constructor(std::iter::empty(), |_| false),
            None,
            "no slots, no keyword constructor"
        );
        assert_eq!(
            synthesized_keyword_constructor(["x"], |sel| sel == "x:"),
            None,
            "a user class-side method with the selector suppresses synthesis"
        );
    }

    #[test]
    fn keyword_constructor_empty() {
        assert_eq!(keyword_constructor_selector(std::iter::empty()), "");
    }

    #[test]
    fn is_with_star_selector_recognizes_generated_shapes() {
        assert!(is_with_star_selector("withX:"));
        assert!(is_with_star_selector("withFirstName:"));
        assert!(is_with_star_selector(&with_star_selector("db")));
        assert!(is_with_star_selector(&with_star_selector("x")));
    }

    #[test]
    fn is_with_star_selector_rejects_non_setter_shapes() {
        // Lowercase after "with" — an unrelated `withdraw:` method, not a
        // copy-setter for a field named "draw".
        assert!(!is_with_star_selector("withdraw:"));
        // The empty-field-name degenerate case: `with_star_selector("")`
        // produces "with:", which has nothing uppercase after the prefix.
        assert!(!is_with_star_selector("with:"));
        assert!(!is_with_star_selector(&with_star_selector("")));
        // No "with" prefix at all.
        assert!(!is_with_star_selector("at:put:"));
        assert!(!is_with_star_selector(""));
        // No trailing colon — a bare unary selector can never be the single
        // keyword part this convention describes, even with the right
        // "with" + uppercase shape.
        assert!(!is_with_star_selector("withCounter"));
    }

    fn slot(name: &str, ty: Option<&str>) -> StateDeclaration {
        use crate::ast::{Identifier, TypeAnnotation};
        use crate::source_analysis::Span;
        let span = Span::default();
        StateDeclaration {
            type_annotation: ty.map(|t| TypeAnnotation::Simple(Identifier::new(t, span))),
            ..StateDeclaration::new(Identifier::new(name, span), span)
        }
    }

    #[test]
    fn copy_return_type_is_self_type() {
        // `Self`, not the class name, so generic receivers keep type args.
        assert_eq!(synthesized_copy_return_type(), DeclaredType::SelfType);
    }

    #[test]
    fn constructor_return_type_is_self_type() {
        // `Self`: an inherited constructor builds the class it was sent to.
        assert_eq!(
            synthesized_constructor_return_type(),
            DeclaredType::SelfType
        );
    }

    #[test]
    fn typed_slot_propagates_declared_type_to_all_synthesized_signatures() {
        let s = slot("x", Some("Integer"));
        let expected = Some(DeclaredType::simple("Integer"));
        assert_eq!(synthesized_getter_return_type(&s), expected);
        assert_eq!(synthesized_copy_param_type(&s), expected);
        assert_eq!(synthesized_constructor_param_type(&s), expected);
    }

    #[test]
    fn untyped_slot_yields_no_declared_types() {
        let s = slot("x", None);
        assert_eq!(synthesized_getter_return_type(&s), None);
        assert_eq!(synthesized_copy_param_type(&s), None);
        assert_eq!(synthesized_constructor_param_type(&s), None);
    }

    /// `with_star_selector` has a hand-rolled Erlang mirror,
    /// `beamtalk_recheck:with_star_selector/1`
    /// (`runtime/apps/beamtalk_workspace/src/beamtalk_recheck.erl`), needed
    /// because the workspace app cannot depend on this Rust crate. A shared
    /// corpus fixture
    /// (`runtime/apps/beamtalk_workspace/test/fixtures/with_star_selector_corpus.json`)
    /// pins both implementations to the same cases — including non-ASCII
    /// first letters — so the two can't silently drift apart. The Erlang
    /// side asserts the identical cases in
    /// `beamtalk_recheck_tests:with_star_selector_matches_shared_corpus_test/0`.
    #[test]
    fn with_star_selector_matches_shared_corpus() {
        let path = beamtalk_workspace::cargo_workspace_root!()
            .join("runtime/apps/beamtalk_workspace/test/fixtures/with_star_selector_corpus.json");
        let raw = std::fs::read_to_string(&path)
            .unwrap_or_else(|e| panic!("read corpus {}: {e}", path.display()));
        let cases: Vec<serde_json::Value> =
            serde_json::from_str(&raw).expect("corpus is a JSON array");
        assert!(!cases.is_empty(), "corpus must have cases");
        for case in &cases {
            let field_name = case["field_name"]
                .as_str()
                .expect("case.field_name is a string");
            let expected = case["expected_selector"]
                .as_str()
                .expect("case.expected_selector is a string");
            let why = case["why"].as_str().unwrap_or("");
            assert_eq!(
                with_star_selector(field_name),
                expected,
                "corpus mismatch for field_name {field_name:?} ({why})"
            );
        }
    }
}
