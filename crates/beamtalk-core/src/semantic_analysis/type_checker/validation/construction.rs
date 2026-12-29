// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Construction and field checks: field assignment, `spawn`/`new` definite assignment, spawn map keys and state-default validation.
//!
//! **DDD Context:** Semantic Analysis

use crate::ast::{
    ConstructorSelectors, Expression, Literal, MapPatternKey, MapPatternPair, SlotKind,
};
use crate::semantic_analysis::alias_registry::AliasRegistry;
use crate::semantic_analysis::class_hierarchy::{ClassHierarchy, DeclaredType};
use crate::semantic_analysis::string_utils::edit_distance;
use crate::semantic_analysis::validators::internal_field_diagnostic;
use crate::source_analysis::{Diagnostic, DiagnosticCategory, DiagnosticSubject, Span};
use ecow::{EcoString, eco_format};

use super::super::assignability::{Mode, class_only, judged_name};
use super::super::diagnostic_facts::ClassObjectType;
use super::super::type_resolver;
use super::super::well_known::WellKnownClass;
use super::super::{InferredType, TypeChecker, TypeEnv};

impl TypeChecker {
    /// Check a field assignment `self.field := value` against the declared state type.
    ///
    /// If the field has a type annotation in the class hierarchy and the inferred
    /// value type is known and incompatible, emits a warning.
    #[allow(clippy::too_many_lines)] // includes alias-structural resolution
    pub(in super::super) fn check_field_assignment(
        &mut self,
        field: &crate::ast::Identifier,
        value_ty: &InferredType,
        span: Span,
        hierarchy: &ClassHierarchy,
        env: &TypeEnv,
    ) {
        let Some(InferredType::Known { class_name, .. }) = env.get_local("self") else {
            return;
        };
        let Some(declared_type) = hierarchy.state_field_type(&class_name, &field.name) else {
            return; // No type annotation on this field
        };
        // ADR 0164 §4: a value headed by a recursive alias reference is
        // judged by its head-normal form, which carries the alias's name.
        let normal_value = self.cx(hierarchy).head_normal_if_alias(value_ty);
        let value_ty = normal_value.as_ref().unwrap_or(value_ty);
        // `expand_alias_structural` / `resolve_display_name` below
        // key an alias lookup by exact bare name — only a `DeclaredType::
        // Simple` could ever be a registered alias reference to begin with,
        // matching `state_field_type`'s bare-`EcoString` return —
        // so render the structured type once at this boundary.
        // BT-4607: the structured slot type, so a protocol-typed slot
        // (`P`, `P | Nil`, `P1 & P2`) is judged by structural conformance
        // (`slot_accepts`) rather than by name.
        let (declared_resolved, alias_deps) =
            type_resolver::resolve_declared_type_in_with_alias_deps(
                &declared_type,
                &type_resolver::SubstitutionMap::new(),
                self.protocol_registry.as_deref(),
                self.alias_registry.as_deref(),
                super::super::TypeStringContext::Declared,
                Some(hierarchy),
            );
        self.referenced_aliases.extend(alias_deps);
        // ADR 0147: a shape on either side is judged structurally;
        // `assignable` below knows no `#{...}` class.
        if self.check_shape_slot(
            value_ty,
            &declared_resolved,
            hierarchy,
            span,
            None,
            |value, declared| {
                format!(
                    "Type mismatch: field `{}` declared as {declared}, got {value}",
                    field.name
                )
            },
        ) {
            return;
        }
        let declared_structured = declared_type;
        let declared_type = eco_format!("{declared_structured}");
        // `ClassHierarchy::state_field_type` predates ADR 0108 and
        // returns a bare `EcoString` with no alias provenance — unlike an
        // `InferredType`, which tags via
        // `TypeProvenance::Aliased` when it flows through
        // `resolve_type_annotation`. Re-resolve `declared_type` through
        // `AliasRegistry::resolve_display_name` when it names a registered
        // alias so this diagnostic renders `AliasName (expansion)` just like
        // a mismatched alias-typed parameter already does; fall back to the
        // existing `UndefinedObject` -> `Nil` display otherwise.
        let declared_display = self
            .alias_registry
            .as_ref()
            .and_then(|registry| registry.resolve_display_name(&declared_type))
            .unwrap_or_else(|| InferredType::class_name_for_diagnostic(declared_type.as_str()));
        // BT-4199: an explicit `:: Dynamic` annotation opts the slot out of
        // checking (ADR 0077), same as `check_state_defaults`.
        if matches!(declared_resolved, InferredType::Dynamic(_)) {
            return;
        }
        match value_ty {
            InferredType::Known { .. }
            | InferredType::Singleton { .. }
            | InferredType::Negation { .. } => {
                let Some(value_type) = &judged_name(value_ty) else {
                    return;
                };
                if !Self::slot_accepts(
                    &class_only(value_ty),
                    &declared_resolved,
                    &self.cx(hierarchy),
                ) {
                    // Render `UndefinedObject` as `Nil` in user-facing messages.
                    let declared_display = declared_display.clone();
                    let value_display =
                        InferredType::class_name_for_diagnostic(value_type.as_str());
                    // ADR 0124 §3/§4f: assigning `nil` to a non-nilable
                    // `late` field is still this same type mismatch (a
                    // `late` field's type is never nilable — enforced by
                    // `late_slot_validators`) — but the hint should point at
                    // `clearField:`, the actual way to return the slot to
                    // "unassigned", rather than suggesting a differently
                    // *typed* value as the fix.
                    let hint = if WellKnownClass::from_str(value_type.as_str())
                        .is_some_and(WellKnownClass::is_nil_class)
                        && hierarchy.state_field_kind(&class_name, &field.name) == SlotKind::Late
                    {
                        format!(
                            "`{}` is `late` — use `clearField: #{}` to return it to the \
                             unassigned state instead of assigning nil",
                            field.name, field.name
                        )
                    } else {
                        format!("Expected {declared_display} but assigning {value_display}")
                    };
                    let diag = Diagnostic::warning(
                        format!(
                            "Type mismatch: field `{}` declared as {declared_display}, got {value_display}",
                            field.name
                        ),
                        span,
                    )
                    .with_category(DiagnosticCategory::Type)
                    .with_hint(hint);
                    self.diagnostics.push(self.with_missing_protocol_methods(
                        diag,
                        value_ty,
                        &declared_resolved,
                        hierarchy,
                    ));
                }
            }
            InferredType::Union { members, .. } => {
                // BT-4454: class-object members are judged by the slot rule,
                // as a bare class object is below.
                let declared_display_for_members = declared_display.clone();
                if let Some(diag) = self.union_class_object_diagnostic(
                    members,
                    &declared_resolved,
                    hierarchy,
                    Mode::Strict,
                    span,
                    |class_object| {
                        (
                            format!(
                                "Type mismatch: field `{}` declared as {declared_display_for_members}, got {class_object}",
                                field.name
                            ),
                            format!(
                                "Expected {declared_display_for_members} but assigning {class_object}"
                            ),
                        )
                    },
                ) {
                    self.diagnostics.push(diag);
                    return;
                }
                // Check the other union members against the declared field type.
                let instance_members = Self::non_class_object_members(members);
                let Some((compat, total, incompatible)) =
                    Self::classify_union_members_with(&instance_members, |member, _| {
                        Self::slot_accepts(member, &declared_resolved, &self.cx(hierarchy))
                    })
                else {
                    return; // Contains Dynamic — skip
                };
                if compat == total {
                    return; // All match → pass
                }
                // Accepted class objects are compatible members too.
                let compat = compat + (members.len() - instance_members.len());
                let union_display = value_ty
                    .display_for_diagnostic()
                    .unwrap_or_else(|| EcoString::from("Dynamic"));
                let declared_display = declared_display.clone();
                let diag = if compat == 0 {
                    Diagnostic::warning(
                        format!("Type mismatch: field `{}` declared as {declared_display}, got {union_display}", field.name),
                        span,
                    )
                    .with_hint(format!("No member of {union_display} is compatible with {declared_display}"))
                } else {
                    let list = incompatible
                        .iter()
                        .map(|m| InferredType::class_name_for_diagnostic(m.as_str()))
                        .collect::<Vec<_>>()
                        .join(", ");
                    Diagnostic::hint(
                        format!("Type mismatch: field `{}` declared as {declared_display}, got {union_display}", field.name),
                        span,
                    )
                    .with_hint(format!("Some members of the union are not compatible with {declared_display}: {list}"))
                };
                let diag = self.with_missing_protocol_methods(
                    diag,
                    value_ty,
                    &declared_resolved,
                    hierarchy,
                );
                self.diagnostics
                    .push(diag.with_category(DiagnosticCategory::Type));
            }
            InferredType::Meta { .. } | InferredType::ProtocolMeta { .. } => {
                // ADR 0083: a class object `C class` is assignable to a field
                // declared `:: Class` / `:: Behaviour` / `:: Object` (the
                // metaclass tower). Model the metatype as `Class` for the
                // assignability walk. ADR 0144: `:: P class` accepts it iff
                // `C` conforms to `P`.
                let Some(class_object) = ClassObjectType::of(value_ty) else {
                    return;
                };
                if !Self::metatype_assignable(
                    value_ty,
                    &declared_resolved,
                    &self.cx(hierarchy),
                    Mode::Strict,
                ) {
                    let declared_display = declared_display.clone();
                    let diag = Self::metatype_mismatch_diagnostic(
                        class_object,
                        &declared_resolved,
                        hierarchy,
                        self.protocol_registry.as_deref(),
                        format!(
                            "Type mismatch: field `{}` declared as {declared_display}, got {class_object}",
                            field.name
                        ),
                        format!("Expected {declared_display} but assigning {class_object}"),
                        span,
                    );
                    self.diagnostics.push(diag);
                }
            }
            // An `Intersection` (`P1 & P2`, ADR 0102) as the value's own
            // inferred type — skip conservatively.
            // A shape is judged before this match (ADR 0147).
            // A recursive alias reference (ADR 0164 §4) was head-normalised
            // above, so none reaches here.
            InferredType::TypeVar { .. }
            | InferredType::Dynamic(_)
            | InferredType::Never
            | InferredType::Intersection { .. }
            | InferredType::Shape { .. }
            | InferredType::AliasRef { .. } => {}
        }
    }

    /// Shared call-site boundary for `spawnWith:` map-literal inspection
    /// (ADR 0104 Phase 2).
    ///
    /// Returns the `MapPair`s of a `C spawnWith: #{...}` send when the argument
    /// is a *literal* map — the only point at which per-key inspection is
    /// possible, because map-literal inference otherwise collapses `#{...}` to a
    /// single joined `Dictionary(K, V)` and discards the individual literal
    /// keys. Returns `None` for any non-`spawnWith:` selector or a non-literal
    /// first argument (e.g. a `Dictionary`-typed variable), so callers never
    /// inspect a non-literal map — the key check produces no false positives.
    ///
    /// This is the reusable walk boundary: ADR 0103's value-sendability
    /// check iterates the *same* `(key, value)` pairs at the same call site and
    /// hooks in here.
    pub(in super::super) fn spawn_with_map_pairs<'a>(
        selector: &str,
        arguments: &'a [Expression],
    ) -> Option<&'a [crate::ast::MapPair]> {
        if selector != "spawnWith:" {
            return None;
        }
        match arguments.first() {
            Some(Expression::MapLiteral { pairs, .. }) => Some(pairs),
            _ => None,
        }
    }

    /// Check a `C spawnWith: #{...}` call site's map keys against `C`'s declared
    /// `state:` slots (ADR 0104 Phase 2).
    ///
    /// For each symbol key in the literal map:
    ///   * a key matching a declared slot (including inherited slots) passes;
    ///     when that slot carries a type annotation, the literal value's inferred
    ///     type is checked against it (see [`Self::check_spawn_with_value`]).
    ///   * an unknown key emits a **Warning** — the provably-failing tier per
    ///     ADR 0100, since a class's `state:` slot set is closed and declared
    ///     in-program — with a typo suggestion naming the nearest slot when one
    ///     is close (edit distance).
    ///
    /// No-ops when the argument is not a literal map (via
    /// [`Self::spawn_with_map_pairs`]) or when the class declares no state slots.
    pub(in super::super) fn check_spawn_with_map_keys(
        &mut self,
        class_name: &EcoString,
        selector: &str,
        arguments: &[Expression],
        hierarchy: &ClassHierarchy,
    ) {
        let Some(pairs) = Self::spawn_with_map_pairs(selector, arguments) else {
            return;
        };
        // `spawnWith:` is an Actor protocol (ADR 0104). A non-Actor class with
        // `state:` slots that receives a `spawnWith:` send is already a terminal
        // DNU — key-checking on top of that is noise. Guard on the class kind so
        // the diagnostic only fires where `spawnWith:` is a real constructor.
        // Supervisor / DynamicSupervisor receivers (ADR 0135 §1) are not Actor
        // subclasses, so they are skipped here too: a supervisor's
        // `spawnWith:` args are free-form start args (`self args`), not
        // `state:` slots.
        //
        // Scoping note: `is_actor_subclass` returns `false` when any link in the
        // superclass chain is absent from the hierarchy, so key-checking is
        // silently skipped for a partially-unresolved chain — a false negative,
        // never a false positive. This is consistent with `all_state` /
        // `state_field_type` / `superclass_chain`, which all break at the same
        // unknown ancestor.
        if !hierarchy.is_actor_subclass(class_name) {
            return;
        }
        // Declared state slot names, including inherited slots. An empty set
        // means the class declares no state (e.g. a builtin, or one whose slots
        // are not in the hierarchy) — bail rather than flag every key.
        let slots = hierarchy.all_state(class_name);
        if slots.is_empty() {
            return;
        }
        for pair in pairs {
            // Keys are symbol literals (`#count`); a non-symbol key is already a
            // parse error — skip it here.
            let Expression::Literal(Literal::Symbol(key_name), key_span) = &pair.key else {
                continue;
            };
            if slots.iter().any(|s| s.as_str() == key_name.as_str()) {
                // Known slot — value-check against the declared type when typed.
                if let Some(declared_ty) = hierarchy.state_field_type(class_name, key_name) {
                    self.check_spawn_with_value(
                        class_name,
                        key_name,
                        &declared_ty,
                        &pair.value,
                        hierarchy,
                    );
                }
                continue;
            }
            // Unknown key → Warning + typo suggestion.
            let message = match Self::closest_state_slot(key_name, &slots) {
                Some(suggestion) => format!(
                    "unknown state key `{key_name}` for `{class_name}` — did you mean `{suggestion}`?"
                ),
                None => format!("unknown state key `{key_name}` for `{class_name}`"),
            };
            self.diagnostics.push(
                Diagnostic::warning(message, *key_span)
                    .with_category(DiagnosticCategory::Type)
                    .with_subject(DiagnosticSubject::StateKey {
                        class: class_name.clone(),
                        key: key_name.to_string().into(),
                    })
                    .with_hint(format!(
                        "`spawnWith:` keys must be declared `state:` slots of `{class_name}`"
                    )),
            );
        }
    }

    /// ADR 0071 (E0404): a literal `C new: #{...}` or `C spawnWith: #{...}`
    /// that sets a field which is `internal` to another package. A map that is
    /// not a literal is not checked, as for the other checks of such maps.
    pub(in super::super) fn check_construction_names_internal_field(
        &mut self,
        class_name: &EcoString,
        selector: &str,
        arguments: &[Expression],
        hierarchy: &ClassHierarchy,
    ) {
        let Some(package) = self.current_package.clone() else {
            return;
        };
        // The first argument of each of these sets the slots.
        let sets_fields = match selector {
            "new:" => {
                hierarchy.is_value_subclass(class_name)
                    && !Self::value_new_selector_is_overridden(hierarchy, class_name, selector)
            }
            "spawnMonitoredWith:" | "spawnMonitoredAsyncWith:" => {
                hierarchy.is_actor_subclass(class_name)
            }
            _ => selector.starts_with("spawnWith:") && hierarchy.is_actor_subclass(class_name),
        };
        let Some(Expression::MapLiteral { pairs, .. }) = arguments.first().filter(|_| sets_fields)
        else {
            return;
        };
        for pair in pairs {
            let Expression::Literal(Literal::Symbol(field), span) = &pair.key else {
                continue;
            };
            if let Some((owner, owner_package)) =
                hierarchy.field_internal_elsewhere(class_name, field, &package)
            {
                self.diagnostics.push(internal_field_diagnostic(
                    field,
                    owner,
                    owner_package,
                    &package,
                    *span,
                ));
            }
        }
    }

    /// ADR 0071 (E0404): a map pattern reads the fields of a Value, so a key of
    /// one that is matched against `position` may not name a field that another
    /// package declares `internal`. One finding per key, also for a union.
    pub(in super::super) fn check_map_pattern_names_internal_field(
        &mut self,
        pairs: &[MapPatternPair],
        position: &InferredType,
        hierarchy: &ClassHierarchy,
    ) {
        let Some(package) = self.current_package.clone() else {
            return;
        };
        let members = match position {
            InferredType::Union { members, .. } => members.as_slice(),
            single => std::slice::from_ref(single),
        };
        for pair in pairs {
            let MapPatternKey::Symbol(field) = &pair.key else {
                continue;
            };
            let internal = members.iter().find_map(|member| {
                hierarchy.field_internal_elsewhere(member.selector_class()?, field, &package)
            });
            if let Some((owner, owner_package)) = internal {
                self.diagnostics.push(internal_field_diagnostic(
                    field,
                    owner,
                    owner_package,
                    &package,
                    pair.span,
                ));
            }
        }
    }

    /// ADR 0071 (E0404): `C new`, `C new: #{...}` or a generated keyword
    /// constructor of a Value class, sent from a package that may not set one
    /// of its fields, when that `internal` field has no default. No such
    /// instance can be complete, so this is an error at the send, and the
    /// answer is whether it was reported.
    pub(in super::super) fn check_construction_leaves_internal_field(
        &mut self,
        class_name: &EcoString,
        selector: &str,
        span: Span,
        hierarchy: &ClassHierarchy,
    ) -> bool {
        let Some(package) = self.current_package.clone() else {
            return false;
        };
        if !hierarchy.is_value_subclass(class_name) {
            return false;
        }
        let Some((field, owner, owner_package)) = hierarchy
            .all_state(class_name)
            .into_iter()
            .find_map(|field| {
                let (owner, owner_package) =
                    hierarchy.field_internal_elsewhere(class_name, &field, &package)?;
                (!hierarchy.state_field_has_default(class_name, &field)).then_some((
                    field,
                    owner,
                    owner_package,
                ))
            })
        else {
            return false;
        };
        let constructs = if ConstructorSelectors::Implicit.contains(selector) {
            !Self::value_new_selector_is_overridden(hierarchy, class_name, selector)
        } else if let Some(method) = hierarchy.find_class_method(class_name, selector) {
            // A constructor that is internal to another package is reported as
            // an internal method; one that the user wrote may do anything.
            hierarchy.get_class(&method.defined_in).is_some_and(|info| {
                let foreign = info.package.as_deref() != Some(package.as_str());
                let generated = info.auto_ctors.as_ref().is_some_and(|auto| {
                    [&auto.keyword_constructor, &auto.public_constructor]
                        .into_iter()
                        .any(|generated| generated.as_deref() == Some(selector))
                });
                generated && !(method.is_internal && foreign)
            })
        } else {
            // The constructor that `owner` would have if the field had a default.
            hierarchy
                .ancestors(class_name)
                .any(|info| info.public_constructor_selector().as_deref() == Some(selector))
        };
        if constructs {
            self.diagnostics.push(
                Diagnostic::error(
                    format!(
                        "'{class_name}' cannot be created from '{package}' with '{selector}': its field '{field}' is internal to package '{owner_package}' and has no default"
                    ),
                    span,
                )
                .with_hint(format!(
                    "In '{owner_package}', give '{field}' a default value in '{owner}', or write a class method that creates the instance"
                ))
                .with_category(DiagnosticCategory::Visibility),
            );
        }
        constructs
    }

    /// Whether `field_name` of `class_name` is `internal` to a package other
    /// than the one being compiled (ADR 0071).
    fn is_internal_elsewhere(
        &self,
        hierarchy: &ClassHierarchy,
        class_name: &str,
        field_name: &str,
    ) -> bool {
        self.current_package.as_deref().is_some_and(|package| {
            hierarchy
                .field_internal_elsewhere(class_name, field_name, package)
                .is_some()
        })
    }

    /// Definite-assignment check at a Value construction site (ADR 0124 §6,
    /// §7, Implementation A3+A4): `Cls new` or a literal-map `Cls new:
    /// #{...}` that leaves a declared, no-default, non-nilable, non-`late`
    /// field unassigned.
    ///
    /// Values have no runtime post-`initialize` check at all —
    /// `generate_post_initialize_check` is wired only from
    /// `generate_handle_continue` (Actor-only) — so this static check is the
    /// *only* one a Value's typed-no-default fields ever get. Reuses the A1
    /// predicate via
    /// `requires_definite_assignment_for_declared_type_recording`
    /// (the `ClassHierarchy`-level sibling of
    /// [`crate::semantic_analysis::requires_definite_assignment`]) over
    /// [`ClassHierarchy::all_state`], so an inherited unassigned field is
    /// reported with the same rules as a directly-declared one.
    ///
    /// Called from the same three class-side-send call sites as
    /// [`Self::check_spawn_with_map_keys`] (`inference/send/receiver.rs`) —
    /// a syntactic `Cls new`, a `Meta`-typed receiver (`aClassVar new`), and
    /// a class method's own `self new: #{...}` factory call — so the
    /// canonical "class-method factory is the construction site" pattern
    /// (ADR 0124 §6, e.g. `WorkflowHandle class for:client:`) is covered the
    /// same way the `spawnWith:` key check already covers it.
    ///
    /// Fires only when:
    /// - `selector` is `new` (arity 0) or `new:` (arity 1) and `class_name`
    ///   is a Value subclass ([`ClassHierarchy::is_value_subclass`]) known to
    ///   the hierarchy.
    /// - Neither `class_name` nor any ancestor defines its own class-side
    ///   `new`/`new:` (checked per selector) — when it does, the send
    ///   doesn't resolve to the auto-generated constructor this check
    ///   assumes (ADR 0124 §6's "only when `new` resolves to the
    ///   auto-generated default" carve-out; applied to `new:` too since an
    ///   overridden `class new:` may do anything with its argument —
    ///   `stdlib/src/duration.bt:31`/`date_time.bt:41` ignore it entirely).
    /// - For `new:`, the argument is a *literal* map (a non-literal `new:
    ///   someMap` is no evidence, reported nothing — same boundary as
    ///   [`Self::spawn_with_map_pairs`]).
    ///
    /// Never fires for the auto-generated keyword constructor (a different
    /// selector entirely — it supplies every field by construction, ADR
    /// 0042) or for an untyped/defaulted/`late` field.
    ///
    /// Severity is Warning when the ancestor chain is fully known (no
    /// cross-file-unresolved or parse-error-degraded ancestor) and no
    /// ancestor is `native:`; Hint otherwise — ADR 0124 §6's severity table
    /// ("chain incomplete ... => Hint").
    pub(in super::super) fn check_value_construction_definite_assignment(
        &mut self,
        class_name: &EcoString,
        selector: &str,
        arguments: &[Expression],
        span: Span,
        hierarchy: &ClassHierarchy,
    ) {
        if selector != "new" && selector != "new:" {
            return;
        }
        if !hierarchy.has_class(class_name) || !hierarchy.is_value_subclass(class_name) {
            return;
        }
        // Only when this selector resolves to the auto-generated
        // constructor — see this function's doc comment.
        if Self::value_new_selector_is_overridden(hierarchy, class_name, selector) {
            return;
        }

        // For `new:`, only a literal map is evidence; anything else
        // (including no argument at all, which can't parse as `new:`) is
        // silently skipped.
        let Some(pairs) = Self::construction_evidence_pairs(selector, "new:", arguments) else {
            return;
        };

        // Confidence: a fully-known, locally-visible ancestor chain with no
        // `native:` ancestor is a Warning; anything less certain is a Hint.
        let chain_known = !hierarchy.has_cross_file_parent(class_name)
            && !hierarchy.has_incomplete_surface_in_chain(class_name);
        let has_native_ancestor = hierarchy.is_native(class_name)
            || hierarchy
                .ancestors(class_name)
                .any(|ancestor| hierarchy.is_native(&ancestor.name));
        let confident = chain_known && !has_native_ancestor;

        self.report_unsupplied_slots(
            hierarchy,
            class_name,
            span,
            pairs,
            hierarchy.all_state(class_name),
            |_| false,
            confident,
            |field_name, type_display| {
                (
                    format!(
                        "`{class_name}` declares `{field_name} :: {type_display}` with no default, and `{class_name} {selector}` supplies no `{field_name}` — the constructed instance would hold `nil` there despite its non-nilable declared type"
                    ),
                    format!(
                        "Supply `{field_name}` at the construction site, give the field a default value, or widen its type to `{type_display} | Nil`"
                    ),
                )
            },
        );
    }

    /// Check each value of a literal `C new: #{...}` against the declared type
    /// of its field (BT-7306), as the keyword constructor's arguments are
    /// ([`Self::check_new_field_value`]).
    ///
    /// Only where `new:` is the auto-generated constructor of a Value subclass:
    /// the rule of [`Self::check_value_construction_definite_assignment`], which
    /// reports the missing fields. A key that names no field is
    /// `check_new_field_names`'s, and a map that is not a literal is not checked.
    pub(in super::super) fn check_new_map_values(
        &mut self,
        class_name: &EcoString,
        selector: &str,
        arguments: &[Expression],
        hierarchy: &ClassHierarchy,
        env: &TypeEnv,
    ) {
        if selector != "new:"
            || !hierarchy.has_class(class_name)
            || !hierarchy.is_value_subclass(class_name)
            || Self::value_new_selector_is_overridden(hierarchy, class_name, selector)
        {
            return;
        }
        let Some(Expression::MapLiteral { pairs, .. }) = arguments.first() else {
            return;
        };
        for pair in pairs {
            let Expression::Literal(Literal::Symbol(field), _) = &pair.key else {
                continue;
            };
            let field = EcoString::from(field.as_str());
            let Some(declared) = hierarchy.state_field_type(class_name, &field) else {
                continue; // Untyped, or no such field.
            };
            let emitted_from = self.diagnostics.len();
            self.check_new_field_value(class_name, &field, &declared, &pair.value, hierarchy, env);
            for diag in &mut self.diagnostics[emitted_from..] {
                diag.subject = Some(Self::state_key_subject(class_name, &field));
            }
        }
    }

    /// Definite-assignment check at an Actor construction site (ADR 0124 §6
    /// Implementation A2b, BT-1948): `C spawn` or a literal-map `C
    /// spawnWith: #{...}` that leaves a declared, no-default, non-nilable,
    /// non-`late` state slot unassigned.
    ///
    /// Sibling to [`Self::check_spawn_with_map_keys`] (beside it, per
    /// BT-1948's acceptance criteria, rather than extending it in place —
    /// this predicate answers a different question over the same literal
    /// map and needs its own bare-`spawn` call-site shape
    /// `check_spawn_with_map_keys` never sees) and structurally mirrors
    /// [`Self::check_value_construction_definite_assignment`], reading two
    /// facts a Value's construction site has no equivalent of: A2a's
    /// composed [`ClassHierarchy::all_initialize_assigns`] summary
    /// (flattened parent-first over the ADR 0078 auto-chained `initialize`
    /// sequence — union, not intersection, is correct here because every
    /// ancestor's `initialize` is guaranteed to have run by the time the
    /// leaf's own body starts, so an ancestor's assignment is as good as
    /// the leaf's own) and the same summary's
    /// [`crate::semantic_analysis::class_hierarchy::InitializeAssignsSummary::has_dynamic_writer`]
    /// (this module's confidence signal for a `fieldAt:put:`/`perform:`
    /// write the must-analysis can't attribute to a slot at all, ADR 0124
    /// §6's Hint trigger — chain-wide, not leaf-only, since an ancestor's
    /// dynamic write is just as invisible to the must-analysis as the
    /// leaf's own). A slot the composed summary says is definitely assigned
    /// is treated exactly like a slot the literal map supplies — neither
    /// produces a diagnostic.
    ///
    /// Called from the same three class-side-send call sites as
    /// [`Self::check_spawn_with_map_keys`] and
    /// [`Self::check_value_construction_definite_assignment`]
    /// (`inference/send/receiver.rs`): a syntactic `C spawn`/`spawnWith:`, a
    /// `Meta`-typed receiver (`aClassVar spawn`), and a class method's own
    /// `self spawn` (spawning a sibling actor from a factory).
    ///
    /// Fires only when:
    /// - `selector` is `spawn` (arity 0) or `spawnWith:` (arity 1) and
    ///   `class_name` is an Actor subclass ([`ClassHierarchy::is_actor_subclass`])
    ///   known to the hierarchy with at least one declared `state:` slot —
    ///   the same guard [`Self::check_spawn_with_map_keys`] already applies,
    ///   inheriting its deliberate false-negative choice for an unresolved
    ///   receiver or empty `all_state` (`validation/:2382-2396`'s comment):
    ///   report nothing rather than risk a false positive.
    /// - For `spawnWith:`, the argument is a *literal* map — a non-literal
    ///   `spawnWith: someMap` is no evidence, reported nothing (same
    ///   boundary as [`Self::spawn_with_map_pairs`]). A `late` slot
    ///   supplied by key in that literal map counts as assigned exactly
    ///   like any other slot — `init/1` merges with the caller winning
    ///   (ADR 0124 §6), so no separate carve-out is needed here: `late`
    ///   slots are already excluded from `requires_definite_assignment_for_declared_type`
    ///   regardless of whether they're supplied.
    ///
    /// `spawn`/`spawnWith:` are Actor protocol constants (ADR 0104), never
    /// user-overridable the way a Value's `new`/`new:` is, so there is no
    /// override guard here analogous to
    /// [`Self::value_new_selector_is_overridden`].
    ///
    /// Severity mirrors [`Self::check_value_construction_definite_assignment`]:
    /// Warning when the composed summary's chain is fully known
    /// ([`crate::semantic_analysis::class_hierarchy::InitializeAssignsSummary::incomplete`]
    /// is `false`, which already covers both a `native:` ancestor and a
    /// missing/cross-file chain link), the surface is complete
    /// ([`ClassHierarchy::has_incomplete_surface_in_chain`]), and no
    /// dynamic-writer selector was found anywhere in the class; Hint
    /// otherwise (ADR 0124 §6's severity table).
    pub(in super::super) fn check_actor_construction_definite_assignment(
        &mut self,
        class_name: &EcoString,
        selector: &str,
        arguments: &[Expression],
        span: Span,
        hierarchy: &ClassHierarchy,
    ) {
        if !ConstructorSelectors::ActorSpawn.contains(selector) {
            return;
        }
        if !hierarchy.is_actor_subclass(class_name) {
            return;
        }
        let slots = hierarchy.all_state(class_name);
        if slots.is_empty() {
            return;
        }

        // For `spawnWith:`, only a literal map is evidence; bare `spawn`
        // supplies nothing. Mirrors `spawn_with_map_pairs`'s boundary.
        let Some(pairs) = Self::construction_evidence_pairs(selector, "spawnWith:", arguments)
        else {
            return;
        };

        let summary = hierarchy.all_initialize_assigns(class_name);
        let confident = !summary.incomplete
            && !hierarchy.has_incomplete_surface_in_chain(class_name)
            && !summary.has_dynamic_writer;

        self.report_unsupplied_slots(
            hierarchy,
            class_name,
            span,
            pairs,
            slots,
            |field_name| summary.assigned.contains(field_name),
            confident,
            |field_name, type_display| {
                (
                    format!(
                        "`{class_name}` declares `{field_name} :: {type_display}` with no default, and no `initialize` in its chain assigns it. `{class_name} {selector}` supplies no `{field_name}`, so it may raise `UninitializedStateError`"
                    ),
                    format!(
                        "Supply `{field_name}` at the construction site, give the field a default value, widen its type to `{type_display} | Nil`, or declare it `late`"
                    ),
                )
            },
        );
    }

    /// The map pairs that count as evidence at a construction site.
    ///
    /// For `keyed_selector` (`new:` / `spawnWith:`) only a *literal* map is
    /// evidence, so any other argument shape answers `None` and the caller
    /// reports nothing; for the bare selector (`new` / `spawn`) nothing is
    /// supplied, so the pairs are empty.
    fn construction_evidence_pairs<'a>(
        selector: &str,
        keyed_selector: &str,
        arguments: &'a [Expression],
    ) -> Option<&'a [crate::ast::MapPair]> {
        if selector != keyed_selector {
            return Some(&[]);
        }
        match arguments.first() {
            Some(Expression::MapLiteral { pairs, .. }) => Some(pairs),
            _ => None,
        }
    }

    /// The shared body of [`Self::check_value_construction_definite_assignment`]
    /// and [`Self::check_actor_construction_definite_assignment`]: emit a
    /// definite-assignment diagnostic for each of `slots` that the construction
    /// site neither supplies (a symbol key of `pairs`) nor `already_assigned`
    /// covers, and whose declared type is non-nilable with no default.
    ///
    /// `describe` builds the `(message, hint)` text from the field name and the
    /// declared type's display; `confident` picks Warning over Hint.
    #[allow(clippy::too_many_arguments)] // the two callers differ in exactly these inputs
    fn report_unsupplied_slots(
        &mut self,
        hierarchy: &ClassHierarchy,
        class_name: &EcoString,
        span: Span,
        pairs: &[crate::ast::MapPair],
        slots: Vec<EcoString>,
        already_assigned: impl Fn(&EcoString) -> bool,
        confident: bool,
        describe: impl Fn(&EcoString, &str) -> (String, String),
    ) {
        let supplied: std::collections::HashSet<&str> = pairs
            .iter()
            .filter_map(|pair| match &pair.key {
                Expression::Literal(Literal::Symbol(sym), _) => Some(sym.as_str()),
                _ => None,
            })
            .collect();

        let empty_registry = AliasRegistry::new();
        let aliases = self.alias_registry.as_deref().unwrap_or(&empty_registry);

        for field_name in slots {
            if supplied.contains(field_name.as_str()) || already_assigned(&field_name) {
                continue;
            }
            let Some(ty) = hierarchy.state_field_type(class_name, &field_name) else {
                continue; // Untyped — defaults to `nil`, no check (ADR 0124 §6).
            };
            let has_default = hierarchy.state_field_has_default(class_name, &field_name);
            let slot_kind = hierarchy.state_field_kind(class_name, &field_name);
            let mut alias_deps = Vec::new();
            let requires = crate::semantic_analysis::definite_assignment::requires_definite_assignment_for_declared_type_recording(
                &ty,
                has_default,
                slot_kind,
                aliases,
                &mut alias_deps,
            );
            self.referenced_aliases.extend(alias_deps);
            if !requires {
                continue;
            }
            let (message, mut hint) = describe(&field_name, &ty.to_string());
            if self.is_internal_elsewhere(hierarchy, class_name, &field_name) {
                // The send can't supply it. A Value's is reported as an error
                // (`check_construction_leaves_internal_field`).
                if hierarchy.is_value_subclass(class_name) {
                    continue;
                }
                hint = format!(
                    "`{field_name}` is internal to another package, which has to give it a default value or assign it in `initialize`"
                );
            }
            let diagnostic = if confident {
                Diagnostic::warning(message, span)
            } else {
                Diagnostic::hint(message, span)
            }
            .with_hint(hint)
            .with_category(DiagnosticCategory::DefiniteAssignment);
            self.diagnostics.push(diagnostic);
        }
    }

    /// `true` if `class_name` or an ancestor **strictly between it and
    /// `Value`** defines its own class-side method named `selector` — i.e.
    /// `selector` does not resolve to the auto-generated Value constructor
    /// [`Self::check_value_construction_definite_assignment`] assumes.
    ///
    /// `Value` itself carries the real, sealed, source-backed `new`/`new:`
    /// methods every Value subclass inherits (`stdlib/src/value.bt`) — *that*
    /// definition **is** the auto-generated default this check assumes, not
    /// an override of it, so the ancestor walk stops there rather than
    /// treating every Value subclass as having an "overridden" constructor.
    /// A native Value subclass genuinely overriding `new:` (e.g.
    /// `stdlib/src/duration.bt:31`, `date_time.bt:41`) is caught by the walk
    /// stopping *before* `Value`, not after.
    fn value_new_selector_is_overridden(
        hierarchy: &ClassHierarchy,
        class_name: &str,
        selector: &str,
    ) -> bool {
        if hierarchy.has_own_class_method(class_name, selector) {
            return true;
        }
        // Walk the class's *strict* ancestors; each `info.superclass` is the
        // next name up the chain (it may name a class the map doesn't hold).
        hierarchy
            .ancestors(class_name)
            .map_while(|info| info.superclass.as_deref())
            .take_while(|ancestor| *ancestor != "Value")
            .any(|ancestor| hierarchy.has_own_class_method(ancestor, selector))
    }

    /// The typed subject of a `spawnWith:` or `new:` state-key diagnostic (BT-6062):
    /// `beamtalk_recheck` attributes it to a changed slot by this, not by the
    /// message text.
    fn state_key_subject(class_name: &EcoString, key: &EcoString) -> DiagnosticSubject {
        DiagnosticSubject::StateKey {
            class: class_name.clone(),
            key: key.clone(),
        }
    }

    /// Check a `spawnWith:` literal value against a declared slot type
    /// (ADR 0104 Phase 2).
    ///
    /// The value's inferred type is read back from the type map (populated when
    /// the argument map literal was inferred), so the value expression is not
    /// re-inferred and its own diagnostics are not double-emitted. Union slot
    /// types (e.g. `Integer | #infinity`) are handled by `assignable`,
    /// which already splits the declared union string and checks membership.
    fn check_spawn_with_value(
        &mut self,
        class_name: &EcoString,
        slot_name: &EcoString,
        declared: &DeclaredType,
        value_expr: &Expression,
        hierarchy: &ClassHierarchy,
    ) {
        let Some(value_ty) = self.type_map.get(value_expr.span()).cloned() else {
            return; // Dynamic / unknown value type — skip conservatively.
        };
        // ADR 0147: a shape on either side is judged structurally.
        let declared_resolved = self
            .resolve_declared_recording_aliases(declared, &type_resolver::SubstitutionMap::new());
        let emitted_from = self.diagnostics.len();
        if self.check_shape_slot(
            &value_ty,
            &declared_resolved,
            hierarchy,
            value_expr.span(),
            Some(value_expr),
            |value, declared_display| {
                format!(
                    "type mismatch for state key `{slot_name}` on `{class_name}`: declared {declared_display}, got {value}"
                )
            },
        ) {
            // Whatever the shared slot check emitted is about this state key.
            for diag in &mut self.diagnostics[emitted_from..] {
                diag.subject = Some(Self::state_key_subject(class_name, slot_name));
            }
            return;
        }
        let declared_ty: &EcoString = &eco_format!("{declared}");
        // `declared_ty` is a bare `EcoString` pulled from
        // `ClassHierarchy::state_field_type` — the same pre-ADR-0108
        // storage `check_field_assignment` sits on. Re-resolve through
        // `AliasRegistry::resolve_display_name` when it names a registered
        // alias, mirroring that sibling check.
        let declared_display = self
            .alias_registry
            .as_ref()
            .and_then(|registry| registry.resolve_display_name(declared_ty))
            .unwrap_or_else(|| InferredType::class_name_for_diagnostic(declared_ty.as_str()));
        // A protocol-typed slot is judged by structural conformance, as an
        // assignment to it is (`check_field_assignment`).
        let accepts = |value: &InferredType| {
            Self::slot_accepts(value, &declared_resolved, &self.cx(hierarchy))
        };
        let (value_display, hint) = match &value_ty {
            InferredType::Known { .. }
            | InferredType::Singleton { .. }
            | InferredType::Negation { .. } => {
                if accepts(&class_only(&value_ty)) {
                    return;
                }
                let value_type = judged_name(&value_ty).unwrap_or_default();
                let display = InferredType::class_name_for_diagnostic(value_type.as_str());
                let hint = format!("Expected {declared_display} for `{slot_name}`, got {display}");
                (display, hint)
            }
            InferredType::Union { members, .. } => {
                let Some((compat, total, incompatible)) =
                    Self::classify_union_members_with(members, |member, _| accepts(member))
                else {
                    return; // Contains Dynamic — skip.
                };
                if compat == total {
                    return;
                }
                let display = value_ty
                    .display_for_diagnostic()
                    .unwrap_or_else(|| EcoString::from("Dynamic"));
                // Mirror `check_field_assignment_type`: when no member is
                // compatible, say so plainly rather than "some members".
                let hint = if compat == 0 {
                    format!("No member of {display} is compatible with {declared_display}")
                } else {
                    let list = incompatible
                        .iter()
                        .map(|m| InferredType::class_name_for_diagnostic(m.as_str()))
                        .collect::<Vec<_>>()
                        .join(", ");
                    format!(
                        "Some members of {display} are not compatible with {declared_display}: {list}"
                    )
                };
                (display, hint)
            }
            // Dynamic / Never / Meta / Intersection value — skip.
            _ => return,
        };
        let diag = Diagnostic::warning(
            format!(
                "type mismatch for state key `{slot_name}` on `{class_name}`: declared {declared_display}, got {value_display}"
            ),
            value_expr.span(),
        )
        .with_category(DiagnosticCategory::Type)
        .with_subject(Self::state_key_subject(class_name, slot_name))
        .with_hint(hint);
        let diag =
            self.with_missing_protocol_methods(diag, &value_ty, &declared_resolved, hierarchy);
        self.diagnostics.push(diag);
    }

    /// Find the declared state slot closest (by edit distance) to `target`, for
    /// a "did you mean" typo suggestion. Mirrors [`Self::find_similar_selector`]'s
    /// thresholds so suggestions stay conservative.
    fn closest_state_slot(target: &str, slots: &[EcoString]) -> Option<EcoString> {
        let mut best: Option<(EcoString, usize)> = None;
        for slot in slots {
            let dist = edit_distance(target, slot.as_str());
            // `dist > 0` documents the invariant that exact matches are already
            // filtered by the caller (`continue`d before this is called) — and
            // keeps the function correct if ever reused without that pre-filter.
            if dist > 0
                && dist <= 3
                && dist < target.len() / 2 + 1
                && best.as_ref().is_none_or(|(_, d)| dist < *d)
            {
                best = Some((slot.clone(), dist));
            }
        }
        best.map(|(slot, _)| slot)
    }

    /// Check state default values match declared types at class definition time.
    #[allow(clippy::too_many_lines)] // ADR 0108 alias-aware resolution of the declared type
    pub(in super::super) fn check_state_defaults(
        &mut self,
        class: &crate::ast::ClassDefinition,
        hierarchy: &ClassHierarchy,
    ) {
        // Collect type parameter names once — we can't validate concrete
        // assignability for generic fields at class definition time.
        let type_param_names: Vec<&str> = class
            .type_params
            .iter()
            .map(|tp| tp.name.name.as_str())
            .collect();
        for decl in &class.state {
            let Some(ref type_annotation) = decl.type_annotation else {
                continue;
            };
            if decl.default_value.is_none() {
                continue;
            }
            // ADR 0108: resolve the declared type through the alias
            // table before comparing against the default value's inferred
            // type — mirroring `check_method_return_type`'s existing
            // alias-aware resolution — so `field: restart :: RestartStrategy
            // = #temporary` checks the default against the alias's
            // expansion, not its opaque unresolved name. A plain nominal
            // name (including a generic type-parameter name like `T`, which
            // never resolves via `subst`/the alias table since this call
            // site passes an empty `SubstitutionMap`) round-trips unchanged,
            // so the `type_param_names` check below is unaffected.
            let (resolved_declared, alias_deps) =
                type_resolver::resolve_type_annotation_with_alias_deps_in(
                    type_annotation,
                    &type_resolver::SubstitutionMap::new(),
                    self.protocol_registry.as_deref(),
                    self.alias_registry.as_deref(),
                    Some(hierarchy),
                );
            self.referenced_aliases.extend(alias_deps);
            // BT-4032: an explicit `:: Dynamic` annotation opts the slot
            // out of checking (ADR 0077) — accept any default.
            // `assignable` in `Mode::Strict` below has no unknown-class escape
            // hatch (unlike `Mode::Lenient`), so without this skip a
            // declared `Dynamic` rejects every `Known` literal default.
            // Mirrors the `InferredType::Dynamic(_) => true`
            // expected-type arm in `assignable`'s `Dynamic` rule
            // (return-type checking), which treats a declared `Dynamic`
            // the same way.
            if matches!(resolved_declared, InferredType::Dynamic(_)) {
                continue;
            }
            let declared_type = resolved_declared.display_annotation();
            if type_param_names.contains(&declared_type.as_str()) {
                continue;
            }
            // `resolved_declared` already carries a
            // `TypeProvenance::Aliased` tag when `type_annotation` names a
            // registered alias (see the doc above) — `display_for_diagnostic`
            // renders it as `AliasName (expansion)` directly. Computed once
            // here, before the tag is discarded by `display_annotation`'s
            // flattening above (needed for `assignable`'s structural
            // comparison), and reused by every arm below instead of
            // re-deriving a plain display from the flattened `declared_type`.
            let declared_display = resolved_declared
                .display_for_diagnostic()
                .unwrap_or_else(|| EcoString::from("Dynamic"));
            // Read the pre-computed type instead of re-inferring: `inference/
            // mod.rs::check_module` already inferred every state field's
            // default-value expression (BT-3481) and cached it in
            // `state_default_types` keyed by (class, field) — looking it up
            // here keeps the module dependency direction one-way
            // (`inference` → `validation`, never back).
            let Some(inferred) = self
                .state_default_types
                .get(&(class.name.name.clone(), decl.name.name.clone()))
                .cloned()
            else {
                continue;
            };
            // ADR 0147: shapes are judged structurally.
            if self.check_shape_slot(
                &inferred,
                &resolved_declared,
                hierarchy,
                decl.span,
                decl.default_value.as_ref(),
                |value, declared| {
                    format!(
                        "Type mismatch: state `{}` declared as {declared}, default is {value}",
                        decl.name.name
                    )
                },
            ) {
                continue;
            }
            let value_type_text = judged_name(&inferred);
            match &inferred {
                InferredType::Known { .. }
                | InferredType::Singleton { .. }
                | InferredType::Negation { .. }
                    if !Self::slot_accepts(
                        &class_only(&inferred),
                        &resolved_declared,
                        &self.cx(hierarchy),
                    ) =>
                {
                    let value_type = value_type_text.clone().unwrap_or_default();
                    let declared_display = declared_display.clone();
                    // Render `UndefinedObject` as `Nil` in user-facing messages.
                    let value_display =
                        InferredType::class_name_for_diagnostic(value_type.as_str());
                    let diag = Diagnostic::warning(
                        format!(
                            "Type mismatch: state `{}` declared as {declared_display}, default is {value_display}",
                            decl.name.name
                        ),
                        decl.span,
                    )
                    .with_category(DiagnosticCategory::Type)
                    .with_hint(format!(
                        "Default value type {value_display} is not compatible with {declared_display}"
                    ));
                    self.diagnostics.push(self.with_missing_protocol_methods(
                        diag,
                        &inferred,
                        &resolved_declared,
                        hierarchy,
                    ));
                }
                InferredType::Union { members, .. } => {
                    // BT-4454: class-object members are judged by the slot
                    // rule, as a bare class object is below.
                    if let Some(diag) = self.union_class_object_diagnostic(
                        members,
                        &resolved_declared,
                        hierarchy,
                        Mode::Strict,
                        decl.span,
                        |class_object| {
                            (
                                format!(
                                    "Type mismatch: state `{}` declared as {declared_display}, default is {class_object}",
                                    decl.name.name
                                ),
                                format!(
                                    "Default value type {class_object} is not compatible with {declared_display}"
                                ),
                            )
                        },
                    ) {
                        self.diagnostics.push(diag);
                        continue;
                    }
                    // Check the other union members against the declared field
                    // type, mirroring `check_field_assignment`'s handling.
                    let instance_members = Self::non_class_object_members(members);
                    let Some((compat, total, incompatible)) =
                        Self::classify_union_members_with(&instance_members, |member, _| {
                            Self::slot_accepts(member, &resolved_declared, &self.cx(hierarchy))
                        })
                    else {
                        continue; // Contains Dynamic — skip
                    };
                    if compat == total {
                        continue; // All members compatible
                    }
                    // Accepted class objects are compatible members too.
                    let compat = compat + (members.len() - instance_members.len());
                    let union_display = inferred
                        .display_for_diagnostic()
                        .unwrap_or_else(|| EcoString::from("Dynamic"));
                    let declared_display = declared_display.clone();
                    let diag = if compat == 0 {
                        Diagnostic::warning(
                            format!(
                                "Type mismatch: state `{}` declared as {declared_display}, default is {union_display}",
                                decl.name.name
                            ),
                            decl.span,
                        )
                        .with_hint(format!(
                            "No member of {union_display} is compatible with {declared_display}"
                        ))
                    } else {
                        let list = incompatible
                            .iter()
                            .map(|m| InferredType::class_name_for_diagnostic(m.as_str()))
                            .collect::<Vec<_>>()
                            .join(", ");
                        Diagnostic::hint(
                            format!(
                                "Type mismatch: state `{}` declared as {declared_display}, default is {union_display}",
                                decl.name.name
                            ),
                            decl.span,
                        )
                        .with_hint(format!(
                            "Some members of the union are not compatible with {declared_display}: {list}"
                        ))
                    };
                    let diag = self.with_missing_protocol_methods(
                        diag,
                        &inferred,
                        &resolved_declared,
                        hierarchy,
                    );
                    self.diagnostics
                        .push(diag.with_category(DiagnosticCategory::Type));
                }
                // A class object as the default (`state: k :: Foo class =
                // Bar`): the slot rule `check_field_assignment` applies
                // (BT-4206), including ADR 0144 protocol metatypes.
                InferredType::Meta { .. } | InferredType::ProtocolMeta { .. } => {
                    let Some(class_object) = ClassObjectType::of(&inferred) else {
                        continue;
                    };
                    if Self::metatype_assignable(
                        &inferred,
                        &resolved_declared,
                        &self.cx(hierarchy),
                        Mode::Strict,
                    ) {
                        continue;
                    }
                    let diag = Self::metatype_mismatch_diagnostic(
                        class_object,
                        &resolved_declared,
                        hierarchy,
                        self.protocol_registry.as_deref(),
                        format!(
                            "Type mismatch: state `{}` declared as {declared_display}, default is {class_object}",
                            decl.name.name
                        ),
                        format!(
                            "Default value type {class_object} is not compatible with {declared_display}"
                        ),
                        decl.span,
                    );
                    self.diagnostics.push(diag);
                }
                // Dynamic / Never / Intersection defaults — skip
                // conservatively, matching `check_field_assignment`.
                _ => {}
            }
        }
    }
}
