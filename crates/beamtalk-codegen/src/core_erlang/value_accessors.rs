// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Auto-generated value-class accessor rule, emission, metadata and xref.
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! ADR 0042: which slot getters (`field/1`), `with*:` copy-setters, and
//! keyword constructors a `Value subclass:` class gets for free, plus their
//! Core Erlang emission, their compiler-derived `__signature__`/`__doc__`
//! metadata, and their `method_xref` rows (ADR 0087 Phase 6) — unified here
//! because all four are the same "what does this synthetic accessor look
//! like" question asked from different angles, and previously spread across
//! `value_type_codegen.rs` (rule + emission) and `gen_server/methods.rs`
//! (metadata + xref), which is what created the `methods.rs` ↔
//! `value_type_codegen.rs` import cycle.

use super::CoreErlangGenerator;
use super::selector_mangler::{MAX_ATOM_BYTES, method_fn_name};
use super::superclass_module::SuperclassModule;
use crate::core_erlang::sentinel_tags;
use beamtalk_cerl_doc::docvec;
use beamtalk_cerl_doc::{Document, concat, form, join, leaf};
use beamtalk_core::ast::{ClassDefinition, ClassKind, StateDeclaration};
use beamtalk_core::method_source_walker::collect_type_annotation_class_names;
use beamtalk_core::unparse::unparse_type_annotation_display;
use std::fmt::Write as FmtWrite;

/// Auto-generated slot methods for `Value subclass:` classes (ADR 0042).
///
/// Only populated when `class_kind == ClassKind::Value`.
/// Skips any slot whose getter/setter selector the user has already defined.
pub(super) struct AutoSlotMethods {
    /// Field names for which a getter `fieldName/1` is auto-generated.
    pub(super) getters: Vec<String>,
    /// Field names for which a `withFieldName:/2` setter is auto-generated.
    pub(super) setters: Vec<String>,
    /// Keyword constructor selector (e.g., `"x:y:"` for a Point with slots x, y),
    /// `None` if the class has no slots or the user already defined it.
    pub(super) keyword_constructor: Option<String>,
    /// Selector of the keyword constructor over the public slots, for a class
    /// with `internal` ones (ADR 0071,
    /// [`beamtalk_core::synthetic_selectors::synthesized_public_constructor`]).
    pub(super) public_constructor: Option<String>,
}

/// A generated class-side keyword constructor: its selector and the slots it
/// takes, in declaration order.
pub(super) struct AutoConstructor<'a> {
    pub(super) selector: &'a str,
    pub(super) slots: Vec<&'a StateDeclaration>,
}

impl AutoConstructor<'_> {
    /// Whether it names an `internal` slot, which makes it internal too.
    pub(super) fn is_internal(&self) -> bool {
        self.slots.iter().any(|slot| slot.is_internal)
    }
}

/// Where a sub-subclass's keyword constructor gets its inherited fields.
pub(super) enum KeywordInheritance {
    /// From the parent's `new/0`. `fields` is every field the parent has as of
    /// this compilation, `None` when the parent class is not known.
    Parent {
        module: SuperclassModule,
        fields: Option<Vec<String>>,
    },
    /// From the class's own user-written class-side `new`, through
    /// `beamtalk_class_instantiation:new_declared/4`.
    OwnNew { module: String },
}

impl AutoSlotMethods {
    /// Computes the `with*:` selector name for a slot.
    ///
    /// Delegates to [`beamtalk_core::synthetic_selectors::with_star_selector`], the shared
    /// naming authority for value-class synthetics.
    pub(super) fn with_star_selector(field_name: &str) -> String {
        beamtalk_core::synthetic_selectors::with_star_selector(field_name)
    }

    /// The generated class-side constructors of `class`, whose auto methods
    /// these are.
    pub(super) fn constructors<'a>(
        &'a self,
        class: &'a ClassDefinition,
    ) -> Vec<AutoConstructor<'a>> {
        let all = self
            .keyword_constructor
            .as_deref()
            .map(|selector| AutoConstructor {
                selector,
                slots: class.state.iter().collect(),
            });
        let public = self
            .public_constructor
            .as_deref()
            .map(|selector| AutoConstructor {
                selector,
                slots: class.state.iter().filter(|s| !s.is_internal).collect(),
            });
        all.into_iter().chain(public).collect()
    }
}

/// Computes which slot methods to auto-generate for a `Value subclass:` class.
///
/// Returns `None` for `ClassKind::Object` and `ClassKind::Actor` — only
/// `ClassKind::Value` classes get auto-generated slot accessors.
pub(super) fn compute_auto_slot_methods(class: &ClassDefinition) -> Option<AutoSlotMethods> {
    if class.class_kind != ClassKind::Value {
        return None;
    }

    // Collect selectors the user has already explicitly defined
    let user_instance_selectors: std::collections::HashSet<String> = class
        .methods
        .iter()
        .map(|m| m.selector.name().to_string())
        .collect();
    let user_class_selectors: std::collections::HashSet<String> = class
        .class_methods
        .iter()
        .map(|m| m.selector.name().to_string())
        .collect();

    let getters: Vec<String> = class
        .state
        .iter()
        .filter(|s| !user_instance_selectors.contains(s.name.name.as_str()))
        .map(|s| s.name.name.to_string())
        .collect();

    let setters: Vec<String> = class
        .state
        .iter()
        .filter(|s| {
            let with_name = AutoSlotMethods::with_star_selector(s.name.name.as_str());
            !user_instance_selectors.contains(&with_name)
        })
        .map(|s| s.name.name.to_string())
        .collect();

    // The shared decision (BT-4132): the hierarchy's `auto_ctors` anchor and
    // the stdlib builtins generator make the same call.
    let keyword_constructor = beamtalk_core::synthetic_selectors::synthesized_keyword_constructor(
        class.state.iter().map(|s| s.name.name.as_str()),
        |sel| user_class_selectors.contains(sel),
    );
    let slots: Vec<_> = class.state.iter().map(Into::into).collect();
    let public_constructor =
        beamtalk_core::synthetic_selectors::synthesized_public_constructor(&slots, |sel| {
            user_class_selectors.contains(sel)
        });

    Some(AutoSlotMethods {
        getters,
        setters,
        keyword_constructor,
        public_constructor,
    })
}

/// Whether this class's instances are opaque terms owned entirely by
/// a paired Erlang module, so the inherited `basicNew` cannot build one.
///
/// `Value class>>new` is `@intrinsic basicNew`, which compiles to a map of
/// `$beamtalk_class` plus every declared field's default. That is a complete
/// instance for an ordinary value type — but a `native:` class keeps its state
/// in the shape its backing module defines (`beamtalk_datetime`'s calendar
/// tuple, `beamtalk_uuid`'s 16 raw bytes, …) and declares no BT fields to
/// stand in for it. `basicNew` therefore yields `~{'$beamtalk_class' => 'X'}~`:
/// correctly tagged, so dispatch accepts it, and empty, so the very first
/// method call dies inside the Erlang module on an unrelated-looking
/// `function_clause`. Codegen raises a clear `instantiation_error` instead.
///
/// Deliberately narrow on both counts:
///
/// * A `native:` class that *does* declare fields (`Package`,
///   `SupervisionNode`) has a real default instance, so `basicNew` is right.
/// * A class that declares its own `new` (`Random`, `Queue`) already routes
///   `new/0` through `generate_delegating_new` to that method; this predicate
///   is only consulted on the auto-generated path.
pub(in crate::core_erlang) fn has_opaque_native_representation(class: &ClassDefinition) -> bool {
    class.backing_module.is_some() && class.state.is_empty()
}

/// Compiler-derived `__signature__` / `__doc__` selector-map entries
/// for a value class's auto-generated accessors, split by dispatch side.
///
/// Each `Vec` holds ready-to-embed `'selector' => <binary>` fragments (built by
/// [`CoreErlangGenerator::synthetic_selector_map_entry`]). Instance-side entries
/// feed the `methodSignatures` / `methodDocs` maps; class-side entries feed the
/// `classMethodSignatures` / `classMethodDocs` maps (the keyword constructor).
#[derive(Default)]
pub(in crate::core_erlang) struct SyntheticAccessorMetadata {
    pub(in crate::core_erlang) instance_sigs: Vec<Document<'static>>,
    pub(in crate::core_erlang) instance_docs: Vec<Document<'static>>,
    pub(in crate::core_erlang) class_sigs: Vec<Document<'static>>,
    pub(in crate::core_erlang) class_docs: Vec<Document<'static>>,
}

/// One compiler-derived accessor's readable metadata:
/// `(selector, signature, doc)`. The pure, unit-testable intermediate produced
/// by [`CoreErlangGenerator::synthetic_value_accessor_entries`] before it is
/// rendered into Core Erlang `'selector' => <binary>` map fragments.
type SyntheticAccessorEntry = (String, String, String);

/// A value class's synthetic-accessor metadata, split by dispatch side.
/// `instance` holds slot getters and `with*:` setters; `class` holds the keyword
/// constructor.
#[derive(Default)]
struct SyntheticAccessorEntries {
    instance: Vec<SyntheticAccessorEntry>,
    class: Vec<SyntheticAccessorEntry>,
}

impl CoreErlangGenerator {
    /// BT-4279: `'__is_slot'/1`: `'true'` exactly for the selectors whose
    /// `dispatch/3` clause in this module is an auto-generated slot getter
    /// (`getters`, [`compute_auto_slot_methods`]), `'false'` for every other
    /// term. A typed slot read in an actor method asks the loaded module this
    /// before skipping its cell bracket, so a reload that replaces a getter
    /// with a method is seen at once.
    ///
    /// ```erlang
    /// '__is_slot'/1 = fun (IsSlotSelector) ->
    ///     case IsSlotSelector of <'x'> when 'true' -> 'true' <_> when 'true' -> 'false' end
    /// ```
    pub(in crate::core_erlang) fn generate_is_slot(getters: &[String]) -> Document<'static> {
        let arms: Vec<Document<'static>> = getters
            .iter()
            .map(|field| docvec!["<", leaf::atom(field.clone()), "> when 'true' -> 'true' "])
            .collect();
        docvec![
            leaf::fname("__is_slot".to_string(), 1),
            " = fun (IsSlotSelector) ->\n",
            "    case IsSlotSelector of ",
            concat(arms),
            "<_> when 'true' -> 'false' end\n",
            "\n",
        ]
    }

    /// Generates an auto `with*:` functional setter for a single slot.
    ///
    /// ```erlang
    /// '__method_withX:'/2 = fun (Self, NewVal) -> call 'maps':'put'('x', NewVal, Self)
    /// ```
    pub(in crate::core_erlang) fn generate_slot_setter(field_name: &str) -> Document<'static> {
        let with_sel = AutoSlotMethods::with_star_selector(field_name);
        docvec![
            leaf::fname(method_fn_name(&with_sel), 2),
            " = fun (Self, NewVal) ->\n",
            "    call 'maps':'put'(",
            leaf::atom(field_name.to_string()),
            ", NewVal, Self)\n",
            "\n",
        ]
    }

    /// Generates a keyword constructor class method.
    ///
    /// ```erlang
    /// 'class_x:y:'/3 = fun (ClassSelf, X, Y) ->
    ///   case call 'erlang':'element'(2, ClassSelf) of
    ///     <'Point'> when 'true' ->
    ///         ~{'$beamtalk_class' => 'Point', 'x' => X, 'y' => Y}~
    ///     <ClassName> when 'true' ->
    ///         call 'beamtalk_class_instantiation':'class_self_new_declared'(
    ///             ClassName, ['x', 'y'], ~{'x' => X, 'y' => Y}~)
    ///   end
    /// ```
    /// The second arm is a subclass that inherited the constructor.
    ///
    /// For a sub-subclass (`inheritance` is `Some`), the inherited fields take
    /// their values from the parent's `new/0`: see [`Self::inheriting_instance_doc`].
    ///
    /// `defaults` are the class's own fields that the constructor doesn't take
    /// (its internal ones, ADR 0071), each with a variable that `prelude` binds
    /// to the field's default. A subclass fills in its own defaults, so the
    /// second arm doesn't name them. `checked` brackets the code that runs those
    /// defaults with the development check of a constructor; the superclass's
    /// `new/0` checks its own.
    pub(in crate::core_erlang) fn generate_keyword_constructor_fn(
        class_name: &str,
        kw_selector: &str,
        slots: &[String],
        (prelude, defaults): (Document<'static>, Vec<(String, Document<'static>)>),
        checked: impl FnOnce(Document<'static>) -> Document<'static>,
        inheritance: Option<&KeywordInheritance>,
    ) -> Document<'static> {
        let arity = slots.len() + 1; // ClassSelf + N slot args

        // Pre-compute slot argument names once; write! instead of format! per codegen rules.
        let slot_arg_names: Vec<String> = (0..slots.len())
            .map(|i| {
                let mut name = String::from("SlotArg");
                let _ = write!(&mut name, "{i}");
                name
            })
            .collect();

        // Extra slot parameters appended after "ClassSelf": ", SlotArg0", ...
        let slot_param_docs: Vec<Document<'static>> = slot_arg_names
            .iter()
            .flat_map(|name| [Document::Str(", "), leaf::var(name.clone())])
            .collect();

        // Hash long keyword constructor atoms to stay within Erlang's
        // 255-char atom limit.
        let safe_fn_name = super::selector_mangler::safe_class_method_fn_name(kw_selector);

        let own: Vec<(String, Document<'static>)> = slots
            .iter()
            .cloned()
            .zip(slot_arg_names.iter().map(|name| leaf::var(name.clone())))
            .collect();
        let map_of = |fields: &[(String, Document<'static>)]| {
            form::map_literal(
                fields
                    .iter()
                    .map(|(name, value)| (leaf::atom(name.clone()), value.clone())),
            )
        };
        let keys_of = |fields: &[(String, Document<'static>)]| {
            let mut names: Vec<String> = fields.iter().map(|(name, _)| name.clone()).collect();
            names.sort();
            CoreErlangGenerator::atom_list_doc(&names)
        };
        let taken = own.clone();
        let own: Vec<_> = own.into_iter().chain(defaults).collect();

        let own_instance = match inheritance {
            None => checked(docvec![prelude, Self::tagged_map_doc(class_name, &own)]),
            Some(KeywordInheritance::Parent { module, fields }) => docvec![
                form::let_header(leaf::var("ParentState"), module.new_call()),
                "\n    ",
                checked(docvec![
                    prelude,
                    Self::inheriting_instance_doc(class_name, fields.as_deref(), &own),
                ]),
            ],
            // BT-6058: every key is an own slot, so the runtime can prove
            // them declared once per class generation and skip
            // `check_init_args/5`.
            Some(KeywordInheritance::OwnNew { module }) => checked(docvec![
                prelude,
                form::call(
                    "beamtalk_class_instantiation",
                    "new_declared",
                    [
                        leaf::atom(class_name.to_string()),
                        leaf::atom(module.clone()),
                        keys_of(&own),
                        map_of(&own),
                    ],
                )
            ]),
        };

        // BT-6750: a subclass inherits this constructor, so `ClassSelf` may
        // name another class. That class builds its own instance, with its own
        // defaults, exactly as `self new: #{...}` does.
        let body = form::case_of(
            form::element(2, leaf::var("ClassSelf")),
            [
                form::clause(
                    [leaf::atom(class_name.to_string())],
                    None,
                    own_instance,
                    form::Layout::Flat,
                ),
                form::clause(
                    [leaf::var("ClassName")],
                    None,
                    form::call(
                        "beamtalk_class_instantiation",
                        "class_self_new_declared",
                        [leaf::var("ClassName"), keys_of(&taken), map_of(&taken)],
                    ),
                    form::Layout::Flat,
                ),
            ],
            form::Layout::Flat,
        );
        docvec![
            leaf::fname(safe_fn_name, arity),
            " = fun (ClassSelf",
            concat(slot_param_docs),
            ") ->\n    ",
            body,
            "\n\n",
        ]
    }

    /// `~{'$beamtalk_class' => 'Point', 'x' => X}~`: an instance from its fields.
    fn tagged_map_doc(
        class_name: &str,
        fields: &[(String, Document<'static>)],
    ) -> Document<'static> {
        let tag = (
            leaf::atom(sentinel_tags::CLASS_TAG),
            leaf::atom(class_name.to_string()),
        );
        form::map_literal(
            std::iter::once(tag).chain(
                fields
                    .iter()
                    .map(|(name, value)| (leaf::atom(name.clone()), value.clone())),
            ),
        )
    }

    /// An instance of a Value subclass built from `ParentState`, the instance
    /// the parent's *current* `new/0` answered, plus the class's own fields:
    /// the shared tail of a sub-subclass's `new/0` and keyword constructor.
    ///
    /// `inherited` is every field the parent had when this class was compiled
    /// (`None`: parent unknown). When `ParentState` holds exactly those, the
    /// instance is one map literal; otherwise it is the general merge:
    ///
    /// ```erlang
    /// case ParentState of
    ///   <~{'$beamtalk_class' := _ParentTag, 'x' := Inherited0}~>
    ///     when call 'erlang':'=:='(call 'erlang':'map_size'(ParentState), 2) ->
    ///       ~{'$beamtalk_class' => 'Child', 'x' => Inherited0, 'y' => SlotArg0}~
    ///   <_> when 'true' ->
    ///       call 'maps':'merge'(ParentState, ~{'$beamtalk_class' => 'Child', 'y' => SlotArg0}~)
    /// end
    /// ```
    ///
    /// The parent's defaults are never baked in here: a hot reload of the
    /// parent that changes a default is seen by the call to its `new/0`, and
    /// one that adds or removes a field takes the merge, both without
    /// recompiling this class.
    ///
    /// The `own` values appear in both arms, so pass variables or literals.
    pub(in crate::core_erlang) fn inheriting_instance_doc(
        class_name: &str,
        inherited: Option<&[String]>,
        own: &[(String, Document<'static>)],
    ) -> Document<'static> {
        let own_entries = || {
            std::iter::once((
                leaf::atom(sentinel_tags::CLASS_TAG),
                leaf::atom(class_name.to_string()),
            ))
            .chain(
                own.iter()
                    .map(|(name, value)| (leaf::atom(name.clone()), value.clone())),
            )
        };
        let merge = form::call(
            "maps",
            "merge",
            [leaf::var("ParentState"), form::map_literal(own_entries())],
        );
        let Some(inherited) = inherited else {
            return merge;
        };

        // The class tag and one entry per inherited field; a field the class
        // redeclares only has to be present. Every variable is distinct: Core
        // Erlang rejects a pattern with two `_` as binding one name twice.
        let tag = leaf::atom(sentinel_tags::CLASS_TAG);
        let mut pattern = vec![docvec![tag, " := ", leaf::var("_ParentTag")]];
        let mut entries: Vec<_> = own_entries().collect();
        for (i, field) in inherited.iter().enumerate() {
            let key = leaf::atom(field.clone());
            let mut var = String::from("Inherited");
            let _ = write!(&mut var, "{i}");
            pattern.push(docvec![key.clone(), " := ", leaf::var(var.clone())]);
            if !own.iter().any(|(name, _)| name == field) {
                entries.push((key, leaf::var(var)));
            }
        }
        let size = i64::try_from(pattern.len()).unwrap_or(i64::MAX);
        let same_fields = form::call(
            "erlang",
            "=:=",
            [
                form::call("erlang", "map_size", [leaf::var("ParentState")]),
                leaf::int_lit(size),
            ],
        );
        form::case_of(
            leaf::var("ParentState"),
            [
                form::clause(
                    [docvec!["~{", join(pattern, &Document::Str(", ")), "}~"]],
                    Some(same_fields),
                    form::map_literal(entries),
                    form::Layout::Flat,
                ),
                form::clause([leaf::var("_")], None, merge, form::Layout::Flat),
            ],
            form::Layout::Flat,
        )
    }

    /// Generates dispatch arms for auto-generated getter and `with*:` setter methods.
    ///
    /// Each arm follows the same pattern as user-defined methods in `generate_primitive_dispatch`.
    pub(in crate::core_erlang) fn generate_auto_slot_dispatch_arms(
        mod_name: &str,
        auto: &AutoSlotMethods,
    ) -> Vec<Document<'static>> {
        let mut arms: Vec<Document<'static>> = Vec::new();

        for field in &auto.getters {
            arms.push(docvec![
                "        <",
                leaf::atom(field.clone()),
                "> when 'true' ->\n",
            ]);
            arms.push(docvec![
                "            call ",
                leaf::atom(mod_name.to_string()),
                ":",
                leaf::atom(method_fn_name(field)),
                "(Self)\n",
            ]);
        }

        for field in &auto.setters {
            let with_sel = AutoSlotMethods::with_star_selector(field);
            arms.push(docvec![
                "        <",
                leaf::atom(with_sel.clone()),
                "> when 'true' ->\n",
            ]);
            arms.push(Document::Str(
                "            let <DispArg0> = call 'erlang':'hd'(Args) in\n",
            ));
            arms.push(docvec![
                "            call ",
                leaf::atom(mod_name.to_string()),
                ":",
                leaf::atom(method_fn_name(&with_sel)),
                "(Self, DispArg0)\n",
            ]);
        }

        arms
    }

    /// Builds the four Core Erlang selector-map entry lists for a value
    /// class's auto-generated accessors, ready to inject into the
    /// `methodSignatures` / `methodDocs` (instance) and
    /// `classMethodSignatures` / `classMethodDocs` (class-side) maps.
    ///
    /// Value-type slot getters, `with*:` copy-setters, and the keyword constructor
    /// are emitted by `value_type_codegen` with no AST `MethodDefinition`, so they
    /// never reach those maps and their runtime `__doc__` / `__signature__` would
    /// be `nil`. Wrapping [`Self::synthetic_value_accessor_entries`], this renders
    /// each `(selector, signature, doc)` triple into `'selector' => <binary>`
    /// entries so the synthetics carry the same self-describing metadata every
    /// reflective surface reads (reusing the existing resolver — no new read path).
    /// Builds a single `'selector' => <binary>` selector-map entry for a
    /// compiler-derived signature or doc string. The value is a human-readable
    /// data string (not a Core Erlang structural fragment), so it is wrapped once
    /// in an `embedded_text` typed leaf — mirroring how the AST-driven maps embed
    /// `unparse_method_display_signature` / `doc_comment` strings.
    fn synthetic_selector_map_entry(selector: &str, value: &str) -> Document<'static> {
        docvec![
            leaf::atom(selector.to_string()),
            " => ",
            leaf::embedded_text(value),
        ]
    }

    pub(in crate::core_erlang) fn build_synthetic_value_accessor_metadata(
        class: &ClassDefinition,
    ) -> SyntheticAccessorMetadata {
        let raw = Self::synthetic_value_accessor_entries(class);
        let mut md = SyntheticAccessorMetadata::default();
        for (selector, sig, doc) in &raw.instance {
            md.instance_sigs
                .push(Self::synthetic_selector_map_entry(selector, sig));
            md.instance_docs
                .push(Self::synthetic_selector_map_entry(selector, doc));
        }
        for (selector, sig, doc) in &raw.class {
            md.class_sigs
                .push(Self::synthetic_selector_map_entry(selector, sig));
            md.class_docs
                .push(Self::synthetic_selector_map_entry(selector, doc));
        }
        md
    }

    /// Computes the readable `(selector, signature, doc)` triples for a
    /// value class's compiler-generated accessors — the pure, unit-testable core
    /// of [`Self::build_synthetic_value_accessor_metadata`].
    ///
    /// The auto-accessor set and slot types come from the same sources
    /// [`Self::build_synthetic_accessor_xref_entries`] uses:
    /// [`compute_auto_slot_methods`] (which slots the user has *not* overridden)
    /// and each slot's `StateDeclaration` type annotation. `instance` holds the
    /// getters and `with*:` setters; `class` holds the keyword constructor.
    /// Returns all-empty for non-`Value` classes and for value classes with no
    /// auto-generated accessors.
    fn synthetic_value_accessor_entries(class: &ClassDefinition) -> SyntheticAccessorEntries {
        let mut entries = SyntheticAccessorEntries::default();
        let Some(auto) = compute_auto_slot_methods(class) else {
            return entries;
        };
        let class_name = class.name.name.as_str();

        // Getters: `field -> <SlotType>`. The return type is the slot's declared
        // type (falling back to `Object` for an untyped slot).
        for field in &auto.getters {
            let Some(slot) = class.state.iter().find(|s| s.name.name.as_str() == field) else {
                continue;
            };
            let slot_type = Self::synthetic_slot_type_display(slot);
            entries.instance.push((
                field.clone(),
                format!("{field} -> {slot_type}"),
                format!("Compiler-derived accessor. Returns the value of slot `{field}`."),
            ));
        }

        // Setters: `withField: aValue -> <ClassName>` (returns a copy).
        for field in &auto.setters {
            if !class.state.iter().any(|s| s.name.name.as_str() == field) {
                continue;
            }
            let with_sel = AutoSlotMethods::with_star_selector(field);
            entries.instance.push((
                with_sel.clone(),
                format!("{with_sel} aValue -> {class_name}"),
                format!(
                    "Compiler-derived copy-setter. Returns a copy with slot `{field}` replaced."
                ),
            ));
        }

        // Keyword constructors (class-side): `slot0: slot0 slot1: slot1 -> <ClassName>`.
        // The selector's keyword parts are the slot names in declaration order, so
        // the same names serve as the display parameter names.
        for constructor in auto.constructors(class) {
            let sig_parts: Vec<String> = constructor
                .slots
                .iter()
                .map(|s| {
                    let n = s.name.name.as_str();
                    format!("{n}: {n}")
                })
                .collect();
            // The map *key* must be the same atom the runtime dispatch and
            // `__beamtalk_meta/0` entry use (`safe_atom_name` — hashed once the
            // selector exceeds Erlang's 255-byte atom limit),
            // so a many-field Value class's keyword constructor doesn't blow the
            // atom limit here even though it already gets hashed for dispatch.
            // The signature/doc *text* keeps the full readable selector — it is a
            // binary literal, not an atom, so it carries no length limit.
            let safe_kw_sel = super::selector_mangler::safe_atom_name(constructor.selector);
            entries.class.push((
                safe_kw_sel,
                format!("{} -> {class_name}", sig_parts.join(" ")),
                format!(
                    "Compiler-derived keyword constructor. Returns a new {class_name} from the given slot values."
                ),
            ));
        }

        entries
    }

    /// Display form of a slot's declared type for a synthetic accessor
    /// signature, falling back to `Object` when the slot carries no annotation.
    fn synthetic_slot_type_display(slot: &StateDeclaration) -> String {
        slot.type_annotation
            .as_ref()
            .map_or_else(|| "Object".to_string(), unparse_type_annotation_display)
    }

    /// ADR 0087 Phase 6: Builds `method_xref` rows for the
    /// compiler-generated auto-accessors of a `Value subclass:` class.
    ///
    /// For each auto-generated slot getter (`field/1`) and `with*:` setter
    /// (`withField:/2`) — i.e. those the user did *not* hand-define — one row is
    /// emitted with:
    /// - `source_status => synthetic` (the parity-exception marker),
    /// - `synthetic_origin => N`, the 1-based source line of the generating
    ///   `field:` / `state:` slot declaration (falling back to the class header
    ///   line when the slot span cannot be resolved),
    /// - `line => N` mirroring the origin so LSP / System Browser navigation has
    ///   a target,
    /// - an empty `sends` list — accessors delegate to runtime map primitives
    ///   (`maps:get` / `maps:put`), not Beamtalk sends — and
    /// - a `references` list carrying the slot's declared type (e.g. a slot
    ///   `state: count :: Integer` yields a reference to `Integer` on both its
    ///   getter and its `withCount:` setter).
    ///
    /// Returns an empty vector for non-`Value` classes (only value types get
    /// auto-accessors) and for classes with no auto-generated accessors.
    pub(in crate::core_erlang) fn build_synthetic_accessor_xref_entries(
        &self,
        class: &ClassDefinition,
    ) -> Vec<Document<'static>> {
        let Some(auto) = compute_auto_slot_methods(class) else {
            return Vec::new();
        };

        // Map field name -> its slot declaration so each accessor can derive its
        // origin line and type references from the generating declaration.
        let mut entries: Vec<Document<'static>> = Vec::new();

        for field in &auto.getters {
            if let Some(slot) = class.state.iter().find(|s| s.name.name.as_str() == field) {
                entries.push(self.build_synthetic_accessor_entry(
                    field,
                    slot,
                    &[slot],
                    class,
                    false,
                ));
            }
        }
        for field in &auto.setters {
            if let Some(slot) = class.state.iter().find(|s| s.name.name.as_str() == field) {
                let with_sel = AutoSlotMethods::with_star_selector(field);
                entries.push(self.build_synthetic_accessor_entry(
                    &with_sel,
                    slot,
                    &[slot],
                    class,
                    false,
                ));
            }
        }

        // The class-side keyword constructors (`Point x: 1 y: 2`). Each is a
        // compiler-synthesized method like the accessors, so it needs a row too:
        // otherwise a send of it is "defined nowhere" and
        // `SelectorAudit unimplementedSelectors` flags it (BT-6196). It is
        // attributed to its first slot's declaration line.
        // A selector too long to be a Core Erlang atom (a value class with very
        // many slots) gets no row, as for the type references below.
        for AutoConstructor { selector, slots } in auto.constructors(class) {
            if let Some(slot) = slots.first()
                && selector.len() <= MAX_ATOM_BYTES
            {
                entries
                    .push(self.build_synthetic_accessor_entry(selector, slot, &slots, class, true));
            }
        }

        entries
    }

    /// Builds a single synthetic auto-accessor `method_xref` row
    /// (ADR 0087 Phase 6).
    ///
    /// `selector` is the accessor selector (`field` or `withField:`) or the
    /// class-side keyword constructor, `slot` the generating slot declaration
    /// that supplies the derived origin line, and `ref_slots` the slots whose
    /// declared types the signature mentions (just `slot` for an accessor, every
    /// slot for the keyword constructor).
    fn build_synthetic_accessor_entry(
        &self,
        selector: &str,
        slot: &StateDeclaration,
        ref_slots: &[&StateDeclaration],
        class: &ClassDefinition,
        class_side: bool,
    ) -> Document<'static> {
        // Derived location: the 1-based line of the generating slot declaration,
        // falling back to the class-header line when the slot span cannot be
        // resolved to a source line.
        let origin_line = self
            .span_to_line(slot.span)
            .or_else(|| self.span_to_line(class.span))
            .unwrap_or(1);

        // References: the slot's declared type names (e.g. `Integer`). Accessors
        // have no Beamtalk sends, but their type signature mentions the slot type
        // exactly like a hand-written `field :: Integer` accessor would.
        let mut ref_class_names: Vec<String> = Vec::new();
        for ref_slot in ref_slots {
            if let Some(ref ann) = ref_slot.type_annotation {
                collect_type_annotation_class_names(ann, &mut ref_class_names);
            }
        }
        let mut seen = std::collections::HashSet::new();
        ref_class_names.retain(|name| seen.insert(name.clone()));
        let refs_doc = {
            let ref_docs: Vec<Document<'static>> = ref_class_names
                .iter()
                .filter(|name| name.len() <= MAX_ATOM_BYTES)
                .map(|name| {
                    form::map_literal([
                        (leaf::atom("class"), leaf::atom(name.clone())),
                        (leaf::atom("line"), leaf::int_lit(i64::from(origin_line))),
                    ])
                })
                .collect();
            docvec!["[", join(ref_docs, &Document::Str(", ")), "]"]
        };

        Self::synthetic_xref_row(selector, class_side, origin_line, refs_doc)
    }

    /// A `method_xref` row for a method the compiler generates: no sends, and
    /// `synthetic_origin` naming the source line it comes from.
    fn synthetic_xref_row(
        selector: &str,
        class_side: bool,
        origin_line: u32,
        references: Document<'static>,
    ) -> Document<'static> {
        form::map_literal([
            (leaf::atom("class_side"), leaf::atom(class_side.to_string())),
            (leaf::atom("selector"), leaf::atom(selector.to_string())),
            (leaf::atom("line"), leaf::int_lit(i64::from(origin_line))),
            (leaf::atom("sends"), Document::Str("[]")),
            (leaf::atom("references"), references),
            (leaf::atom("source_status"), leaf::atom("synthetic")),
            (
                leaf::atom("synthetic_origin"),
                leaf::int_lit(i64::from(origin_line)),
            ),
        ])
    }
}

#[cfg(test)]
mod tests;
