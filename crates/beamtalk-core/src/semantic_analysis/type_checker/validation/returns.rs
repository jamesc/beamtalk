// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Return-type checking of method bodies against the declared return type.
//!
//! **DDD Context:** Semantic Analysis

use crate::ast::{Expression, TypeAnnotation};
use crate::semantic_analysis::class_hierarchy::ClassHierarchy;
use crate::source_analysis::{Diagnostic, DiagnosticCategory, Span};
use ecow::{EcoString, eco_format};

use super::super::assignability::{Mode, assignable_in};
use super::super::diagnostic_facts::ClassObjectType;
use super::super::type_resolver;
use super::super::{DynamicReason, InferredType, TypeChecker, TypeCx};

/// Where a checked return value comes from: the method's tail expression
/// (anchored on the method, "body returns") or an early `^` (BT-5292:
/// anchored on the `^` expression, worded as a return).
#[derive(Debug, Clone, Copy)]
pub(in super::super) enum ReturnSite {
    Tail,
    Early(Span),
}

impl ReturnSite {
    fn span(self, method: &crate::ast::MethodDefinition) -> Span {
        match self {
            Self::Tail => method.span,
            Self::Early(span) => span,
        }
    }

    fn hint(self, expected: &str, actual: &str) -> String {
        match self {
            Self::Tail => format!("Declared -> {expected}, inferred body type is {actual}"),
            Self::Early(_) => format!("Declared -> {expected}, but this `^` returns {actual}"),
        }
    }

    fn message(
        self,
        selector: &str,
        class_name: &EcoString,
        expected: &str,
        actual: &str,
    ) -> String {
        match self {
            Self::Tail => format!(
                "Method '{selector}' in {class_name} declares return type {expected}, but body returns {actual}"
            ),
            Self::Early(_) => format!(
                "`^` returns {actual}, but method '{selector}' in {class_name} declares return type {expected}"
            ),
        }
    }
}

impl TypeChecker {
    /// What `-> Self(T1, …)` means inside the method that declares it: the
    /// declaring class re-parameterised (`Collection(R)`), `R` a rigid
    /// method-local variable.
    pub(in crate::semantic_analysis::type_checker) fn self_applied_in_declaring_method(
        &mut self,
        arguments: &[TypeAnnotation],
        span: Span,
        class_name: &EcoString,
        hierarchy: &ClassHierarchy,
    ) -> InferredType {
        let declaring = TypeAnnotation::generic(
            crate::ast::Identifier::new(class_name.clone(), span),
            arguments.to_vec(),
            span,
        );
        let (ty, deps) = type_resolver::resolve_type_annotation_with_alias_deps_in(
            &declaring,
            &type_resolver::SubstitutionMap::new(),
            None,
            self.alias_registry.as_deref(),
            Some(hierarchy),
        );
        self.referenced_aliases.extend(deps);
        ty
    }

    /// Check that a method body's inferred return type matches its declared return type.
    #[allow(clippy::too_many_lines)] // includes the type_args comparison arm
    pub(in super::super) fn check_return_type(
        &mut self,
        method: &crate::ast::MethodDefinition,
        body_type: &InferredType,
        class_name: &EcoString,
        hierarchy: &ClassHierarchy,
        site: ReturnSite,
    ) {
        // Skip primitive methods
        if method
            .body
            .iter()
            .any(|s| matches!(s.expression, Expression::Primitive { .. }))
        {
            return;
        }

        // BT-4090: a method that defers its reply (`self deferReply`) returns
        // a filler that is never delivered — the caller is answered later by
        // `ReplyTo>>reply:` — so its declared return type describes that later
        // reply, not the body. Skip syntactically; a conditional deferral also
        // skips the check for the non-deferred path (documented caveat).
        if method
            .body
            .iter()
            .any(|s| Self::contains_defer_reply_send(&s.expression))
        {
            return;
        }

        let Some(ref declared) = method.return_type else {
            return;
        };

        // Resolve the declared return type up front — every `body_type` arm
        // below (`Known`, `Union` [Part A], `Dynamic` [Part
        // B]) needs it. The `-> Self` case needs the static receiver class
        // (which the plain annotation resolver does not thread), so handle it
        // specially via `receiver_type_for_class`. `-> Self class` returns a
        // class object whose class depends on the receiver — skip. A
        // `-> C class` / `-> P class` return resolves like any annotation;
        // a class-object body is then judged by `metatype_assignable`
        // below (BT-4440), and any other body against it is skipped.
        //
        // All other arms — including `Generic` — go through the
        // central `resolve_type_annotation` resolver. ADR 0108:
        // thread the alias registry (but not the protocol registry — this
        // mirrors `Self::resolve_type_annotation`'s existing, unchanged
        // scope) so a declared `-> RestartStrategy` return type expands to
        // its structural union instead of an opaque unknown class.
        let expected = match declared {
            TypeAnnotation::SelfType { .. } => {
                type_resolver::receiver_type_for_class(class_name, hierarchy)
            }
            TypeAnnotation::SelfClass { .. } => {
                self.check_self_class_return(method, body_type, class_name, hierarchy, site);
                return;
            }
            // Every receiver's resolution of `Self(T1, …)` is assignable to
            // the declaring method's own.
            TypeAnnotation::SelfApplied { arguments, span } => {
                self.self_applied_in_declaring_method(arguments, *span, class_name, hierarchy)
            }
            _ => {
                // ADR 0108 hot-reload re-check trigger: a declared
                // `-> RestartStrategy` return type is an annotation site too
                // — record its (transitive) alias deps the same as every
                // other resolved annotation.
                let (expected, deps) = type_resolver::resolve_type_annotation_with_alias_deps_in(
                    declared,
                    &type_resolver::SubstitutionMap::new(),
                    None,
                    self.alias_registry.as_deref(),
                    Some(hierarchy),
                );
                self.referenced_aliases.extend(deps);
                expected
            }
        };

        // BT-4440: a class-object body (`C class` / `P class`) meets the
        // declared return type under the same `metatype_assignable` rule
        // arguments, slots and locals use (ADR 0083 tower, ADR 0144
        // conformance). `-> Self` depends on the receiver side, so skip it.
        if ClassObjectType::of(body_type).is_some() {
            if !matches!(declared, TypeAnnotation::SelfType { .. }) {
                self.check_class_object_return(
                    method, body_type, &expected, class_name, hierarchy, site,
                );
            }
            return;
        }
        // Any other body against a declared class-object return has no
        // reliable comparison here — skip, as before BT-4440.
        if matches!(declared, TypeAnnotation::ClassOf { .. }) {
            return;
        }

        let parts = self.cx_parts();
        let cx = parts.cx(hierarchy, None);
        // ADR 0164 §4: a body headed by a recursive alias reference is judged
        // by its head-normal form, which carries the alias's name for the
        // diagnostic.
        let normal_body = cx.head_normal_if_alias(body_type);
        let body_type = normal_body.as_ref().unwrap_or(body_type);
        // ADR 0147: a shape in the body or the declared return type is judged
        // structurally. A `Dynamic` body keeps its dedicated hint path.
        if !matches!(body_type, InferredType::Dynamic(_))
            && (expected.contains_shape(&cx) || body_type.contains_shape(&cx))
        {
            if let Err(mismatch) = Self::shape_assignable(body_type, &expected, &cx) {
                let show = |t: &InferredType| {
                    t.display_for_diagnostic()
                        .unwrap_or_else(|| EcoString::from("Dynamic"))
                };
                let selector = method.selector.name();
                let diag = Self::shape_mismatch_diagnostic(
                    site.message(&selector, class_name, &show(&expected), &show(body_type)),
                    &mismatch,
                    &expected,
                    site.span(method),
                );
                self.diagnostics.push(diag);
            }
            return;
        }

        let singleton_text;
        let actual_ty: &EcoString = match body_type {
            InferredType::Known { class_name, .. } => class_name,
            InferredType::Singleton { name, .. } => {
                singleton_text = eco_format!("#{name}");
                &singleton_text
            }
            _ => {
                // `Union` and `Dynamic` bodies must not bail out of return-type
                // checking entirely here, even against a concrete declared return
                // type — silently skipping them would hide real return-type
                // mismatches. Route those through dedicated checks (Parts A and B);
                // `Never`/`Meta`/`Negation`/`Intersection` bodies still can't be
                // reliably compared against `expected` here, so they keep bailing
                // silently as before.
                match body_type {
                InferredType::Union { members, .. } => {
                    self.check_union_body_return_type(
                        method, body_type, members, &expected, class_name, hierarchy, site,
                    );
                }
                InferredType::Dynamic(reason) => {
                    self.check_dynamic_body_return_hint(
                        method, *reason, &expected, class_name, hierarchy,
                    );
                }
                // `Known` is unreachable here at runtime (the `let`-`else`
                // above already matched it out) — listed only because the
                // compiler can't narrow `body_type`'s type in this arm.
                InferredType::Never
                // An unbound type variable names no class to compare (BT-6314).
                | InferredType::TypeVar { .. }
                | InferredType::Meta { .. }
                | InferredType::ProtocolMeta { .. }
                | InferredType::Negation { .. }
                | InferredType::Intersection { .. }
                // A shape body is judged before this match (ADR 0147).
                | InferredType::Shape { .. }
                // A recursive alias reference body was head-normalised
                // above (ADR 0164 §4), so none reaches here.
                | InferredType::AliasRef { .. }
                | InferredType::Singleton { .. }
                | InferredType::Known { .. } => {}
            }
                return;
            }
        };

        // The resolver preserves type_args, and the comparison
        // below checks them when both sides carry generic arguments, so
        // `-> Result(Integer, Error)` with body `Result(String, Error)`
        // produces a warning.
        let expected_singleton_text;
        let expected_nominal: Option<(&EcoString, &[InferredType])> = match &expected {
            InferredType::Known {
                class_name,
                type_args,
                ..
            } => Some((class_name, type_args)),
            InferredType::Singleton { name, .. } => {
                expected_singleton_text = eco_format!("#{name}");
                Some((&expected_singleton_text, &[]))
            }
            _ => None,
        };
        match &expected {
            // A recursive alias reference is judged by its unfolding (ADR
            // 0164 §4) and shown by its name.
            InferredType::Known { .. }
            | InferredType::Singleton { .. }
            | InferredType::AliasRef { .. } => {
                // One structured judgement: the base class and, where both
                // sides carry them, the type arguments (`Result(Array(Integer),
                // Error)` against `Result(Array(String), Error)`, a positional
                // tuple of another arity).
                if !assignable_in(body_type, &expected, &self.cx_with_protocols(hierarchy, self.protocol_registry.as_deref()), Mode::Lenient) {
                    let expected_display = expected.display_for_diagnostic().unwrap_or_else(|| {
                        expected_nominal.map_or_else(
                            || EcoString::from("Dynamic"),
                            |(name, _)| InferredType::class_name_for_diagnostic(name.as_str()),
                        )
                    });
                    let actual_display = body_type.display_for_diagnostic().unwrap_or_else(|| {
                        InferredType::class_name_for_diagnostic(actual_ty.as_str())
                    });
                    let selector = method.selector.name();
                    let diag = Diagnostic::warning(
                        site.message(&selector, class_name, &expected_display, &actual_display),
                        site.span(method),
                    )
                    .with_category(DiagnosticCategory::Type)
                    .with_hint(site.hint(&expected_display, &actual_display));
                    self.diagnostics.push(self.with_missing_protocol_methods(
                        diag, body_type, &expected, hierarchy,
                    ));
                }
            }
            InferredType::Union { members, .. } => {
                // Body type must be compatible with at least one union member.
                // Delegates to `assignable`,
                // which also compares generic type args — otherwise a body like
                // `Result(Integer, Error)` is wrongly treated as compatible with
                // a declared `Result(String, Error) | Nil` just because the
                // `Result` base class matches.
                let compatible = members
                    .iter()
                    .any(|member| Self::body_fits_union_member(body_type, member, &self.cx_with_protocols(hierarchy, self.protocol_registry.as_deref())));
                if !compatible {
                    let selector = method.selector.name();
                    let union_display = expected
                        .display_for_diagnostic()
                        .unwrap_or_else(|| EcoString::from("Dynamic"));
                    // BT-5300: keep the type arguments (`Result(Dictionary,
                    // ZErr)`), as the non-union arm does, so a generic body
                    // is not reduced to its bare class name.
                    let actual_display = body_type.display_for_diagnostic().unwrap_or_else(|| {
                        InferredType::class_name_for_diagnostic(actual_ty.as_str())
                    });
                    let diag = Diagnostic::warning(
                        site.message(&selector, class_name, &union_display, &actual_display),
                        site.span(method),
                    )
                    .with_category(DiagnosticCategory::Type)
                    .with_hint(site.hint(&union_display, &actual_display));
                    self.diagnostics.push(self.with_missing_protocol_methods(
                        diag, body_type, &expected, hierarchy,
                    ));
                }
            }
            InferredType::Never => {
                // Declared `-> Never` means the method is divergent
                // (never returns normally). The body must also be Never for the
                // declaration to be honest. Any `Known` body reaching this arm
                // means the method *does* return a value — warn.
                //
                // Note: `Never` body-types cause the early return on line ~753
                // before this match, so we only reach this arm when the body
                // has a non-Never `Known` type (the destructure above extracted
                // `actual_ty`).
                let selector = method.selector.name();
                let actual_display = body_type
                    .display_for_diagnostic()
                    .unwrap_or_else(|| InferredType::class_name_for_diagnostic(actual_ty.as_str()));
                self.diagnostics.push(
                    Diagnostic::warning(
                        site.message(&selector, class_name, "Never", &actual_display),
                        site.span(method),
                    )
                    .with_category(DiagnosticCategory::Type)
                    .with_hint(format!(
                        "`Never` means the method is divergent (throws or loops). Either remove `-> Never` or ensure the body always diverges (e.g. ends with `self error: ...`). Inferred body type is {actual_display}"
                    )),
                );
            }
            // ADR 0083: a declared metatype return (`-> Self class` / `-> X class`)
            // already returned above (a class-object body is judged by
            // `check_class_object_return`), so `Meta` is unreachable in
            // practice; skip checking (like `Dynamic`) to stay safe should a
            // future annotation resolve to a metatype.
            // A `Negation` (`Symbol \ #foo`) is a narrowed `Symbol`; skip like
            // `Meta`/`Dynamic` (ADR 0102). An `Intersection` (`P1 & P2`, ADR
            // 0102) declared return type has no single `Known` body
            // shape to compare against here; skip conservatively too.
            // An unbound type variable accepts any body (BT-6314).
            InferredType::TypeVar { .. }
            | InferredType::Meta { .. }
            | InferredType::ProtocolMeta { .. }
            | InferredType::Dynamic(_)
            | InferredType::Negation { .. }
            | InferredType::Intersection { .. }
            // A shape is judged before this match (ADR 0147).
            | InferredType::Shape { .. } => {}
        }
    }

    /// BT-5290: an error-variant return (`Result(Never, E)`, a `^x` under
    /// `x isError ifTrue:`) with its success slot filled from the declared
    /// `-> Result(U, E')`, giving `Result(U, E)`. It is checked the same way
    /// (`Never` and `U` both fit `U`), but a mismatch then reads "body returns
    /// `Result(U, E)`" and names the error type, not a `Never` the user never
    /// wrote. For a union return (BT-5300) the success slot comes from the
    /// union's single `Result` member, else `Dynamic` (no single member to
    /// copy; rendered as `Dynamic`). Any other declared return leaves `ty`
    /// unchanged.
    pub(in super::super) fn error_variant_as_declared_success(
        &self,
        method: &crate::ast::MethodDefinition,
        ty: &InferredType,
        hierarchy: &ClassHierarchy,
    ) -> InferredType {
        let Some(declared) = method.return_type.as_ref() else {
            return ty.clone();
        };
        let (expected, _) = type_resolver::resolve_type_annotation_with_alias_deps_in(
            declared,
            &type_resolver::SubstitutionMap::new(),
            None,
            self.alias_registry.as_deref(),
            Some(hierarchy),
        );
        if let Some((declared_success, _)) = Self::result_type_args(&expected) {
            return Self::with_result_success(ty, declared_success.clone());
        }
        // BT-5300: a union return (`Result(U, E') | Nil`) has no single
        // success type unless exactly one member is a `Result`; take that
        // member's success slot, else leave it `Dynamic` (wording only — it
        // fits any declared success, so the verdict is unchanged).
        if let InferredType::Union { members, .. } = &expected {
            let mut results = members.iter().filter_map(Self::result_type_args);
            let success = match (results.next(), results.next()) {
                (Some((s, _)), None) => s.clone(),
                _ => InferredType::Dynamic(DynamicReason::Unknown),
            };
            return Self::with_result_success(ty, success);
        }
        ty.clone()
    }

    /// `-> Self class` promises the receiver's own class object: a body
    /// answering another class's (`species -> Self class => List` on a
    /// class that is not a `List`) is an error, since a subclass's receiver
    /// gets the wrong class back. The class itself or a subclass of it fits;
    /// a body that is not a known class object is not judged here.
    fn check_self_class_return(
        &mut self,
        method: &crate::ast::MethodDefinition,
        body_type: &InferredType,
        class_name: &EcoString,
        hierarchy: &ClassHierarchy,
        site: ReturnSite,
    ) {
        let InferredType::Meta {
            class_name: answered,
            ..
        } = body_type
        else {
            return;
        };
        if !hierarchy.has_class(answered)
            || !hierarchy.has_class(class_name)
            || hierarchy.is_subclass_of(answered, class_name)
        {
            return;
        }
        let selector = method.selector.name();
        let actual = format!("{answered} class");
        self.diagnostics.push(
            Diagnostic::error(
                site.message(&selector, class_name, "Self class", &actual),
                site.span(method),
            )
            .with_hint(format!(
                "`-> Self class` answers the receiver's own class or a subclass of it; \
                 declare `-> {answered} class` to answer `{answered}`"
            ))
            .with_category(DiagnosticCategory::Type),
        );
    }

    /// BT-4440: warn when a method whose body is a class object (`C class` /
    /// `P class`) declares a return type that class object does not fit,
    /// judged by `metatype_assignable` with the
    /// `assignable` tower (the same rule as an argument,
    /// which keeps return checking's unknown-class escape). A declared
    /// `P class` the class misses gets the ADR 0144 conformance wording with
    /// the missing selectors. A `Dynamic` declared return accepts anything.
    fn check_class_object_return(
        &mut self,
        method: &crate::ast::MethodDefinition,
        body_type: &InferredType,
        expected: &InferredType,
        class_name: &EcoString,
        hierarchy: &ClassHierarchy,
        site: ReturnSite,
    ) {
        let Some(class_object) = ClassObjectType::of(body_type) else {
            return;
        };
        if matches!(expected, InferredType::Dynamic(_)) {
            return;
        }
        let declared_type = expected.display_annotation();
        if Self::metatype_assignable(
            body_type,
            expected,
            &self.cx_with_protocols(hierarchy, self.protocol_registry.as_deref()),
            Mode::Lenient,
        ) {
            return;
        }
        let expected_display = expected
            .display_for_diagnostic()
            .unwrap_or_else(|| InferredType::class_name_for_diagnostic(declared_type.as_str()));
        let selector = method.selector.name();
        let diag = Self::metatype_mismatch_diagnostic(
            class_object,
            expected,
            hierarchy,
            self.protocol_registry.as_deref(),
            site.message(
                &selector,
                class_name,
                &expected_display,
                &class_object.to_string(),
            ),
            site.hint(&expected_display, &class_object.to_string()),
            site.span(method),
        );
        self.diagnostics.push(diag);
    }

    /// Whether a body type — a method body's whole inferred type or one member
    /// of a `Union` body — fits the `expected` (resolved declared) return
    /// type: [`assignable`] in the lenient mode, which compares the type
    /// arguments of a generic as well as its class. `expected == Never` is
    /// always a mismatch for a concrete value (a divergent declaration
    /// requires a divergent body). A `Meta` / `Dynamic` / `Negation` /
    /// `Intersection` / shape expected type has no reliable comparison here,
    /// so it is treated as compatible (a conservative skip, not a false
    /// positive).
    pub(in crate::semantic_analysis::type_checker) fn body_fits_expected(
        body: &InferredType,
        expected: &InferredType,
        cx: &TypeCx<'_>,
    ) -> bool {
        match expected {
            InferredType::Known { .. } | InferredType::Singleton { .. } => {
                assignable_in(body, expected, cx, Mode::Lenient)
            }
            InferredType::Union { members, .. } => members
                .iter()
                .any(|member| Self::body_fits_union_member(body, member, cx)),
            // A recursive alias reference is judged by its unfolding (ADR
            // 0164 §4), which has no reference at its top.
            InferredType::AliasRef { .. } => {
                Self::body_fits_expected(body, &cx.head_normal(expected), cx)
            }
            InferredType::Never => false,
            InferredType::TypeVar { .. }
            | InferredType::Meta { .. }
            | InferredType::ProtocolMeta { .. }
            | InferredType::Dynamic(_)
            | InferredType::Negation { .. }
            | InferredType::Intersection { .. }
            // A shape is judged by `shape_assignable` (ADR 0147).
            | InferredType::Shape { .. } => true,
        }
    }

    /// A body type against one member of a `Union` expected return type: the
    /// lenient rule for a class or singleton member (type arguments included,
    /// so `Result(Integer, Error)` does not fit `Result(String, Error) | Nil`
    /// merely by base class), and compatible for any other member, which
    /// can't be reasoned about precisely enough to warn.
    fn body_fits_union_member(body: &InferredType, member: &InferredType, cx: &TypeCx<'_>) -> bool {
        match member {
            InferredType::Known { .. } | InferredType::Singleton { .. } => {
                assignable_in(body, member, cx, Mode::Lenient)
            }
            _ => true,
        }
    }

    /// Part A: validate a `Union` method body against the declared
    /// return type.
    ///
    /// `check_return_type` must not bail out of validation entirely for
    /// `Union` bodies — so `foo -> String => self bar ifTrue: ["yes"]
    /// ifFalse: [42]` (body infers `Union(String, Integer)`) must not compile with
    /// zero diagnostics despite `Integer` never satisfying `-> String`.
    ///
    /// Every member is checked with
    /// `assignable` — the same rules the
    /// `Known` body arm applies — and a single incompatible member raises the
    /// same `DiagnosticCategory::Type` mismatch diagnostic the `Known` arm
    /// produces (same severity: this is a real bug, not a new lint class). A
    /// union whose members are all compatible with `expected` — including
    /// a legitimate branch-union case, e.g. `ifNil:ifNotNil:`
    /// producing exactly the declared `T | R` — stays silent.
    ///
    /// Conservative like `classify_union_members`: if any member is
    /// itself not `Known` (nested `Dynamic`/`Union`/`Meta`/`Never`/etc.), skip
    /// — we can't reason about those precisely enough to warn without risking
    /// false positives.
    ///
    /// Scoped to `typed` classes only, matching
    /// Part B's gating even though the underlying comparison itself is
    /// typed-status-agnostic — this keeps both diagnostics equally
    /// narrow and avoids a noise spike in untyped/dynamic classes.
    #[allow(clippy::too_many_arguments)] // BT-5292: carries the return site
    fn check_union_body_return_type(
        &mut self,
        method: &crate::ast::MethodDefinition,
        body_type: &InferredType,
        members: &[InferredType],
        expected: &InferredType,
        class_name: &EcoString,
        hierarchy: &ClassHierarchy,
        site: ReturnSite,
    ) {
        if !hierarchy.is_typed(class_name) {
            return;
        }

        // BT-4454: class-object members are judged by the return slot rule
        // (the same one `check_class_object_return` applies to a bare class
        // object); the remaining members keep the check below.
        if !matches!(expected, InferredType::Dynamic(_)) {
            let declared_type = expected.display_annotation();
            let expected_display = expected
                .display_for_diagnostic()
                .unwrap_or_else(|| InferredType::class_name_for_diagnostic(declared_type.as_str()));
            let selector = method.selector.name();
            if let Some(diag) = self.union_class_object_diagnostic(
                members,
                expected,
                hierarchy,
                Mode::Lenient,
                site.span(method),
                |class_object| {
                    (
                        site.message(
                            &selector,
                            class_name,
                            &expected_display,
                            &class_object.to_string(),
                        ),
                        site.hint(&expected_display, &class_object.to_string()),
                    )
                },
            ) {
                self.diagnostics.push(diag);
                return;
            }
        }
        let instance_members = Self::non_class_object_members(members);
        let members = instance_members.as_slice();

        // A member that is not a plain class can't be judged reliably: skip
        // rather than risk a false positive.
        if members.iter().any(|member| {
            !matches!(
                member,
                InferredType::Known { .. }
                    | InferredType::Singleton { .. }
                    | InferredType::TypeVar { .. }
            )
        }) {
            return;
        }
        let all_compatible = members.iter().all(|member| {
            Self::body_fits_expected(
                member,
                expected,
                &self.cx_with_protocols(hierarchy, self.protocol_registry.as_deref()),
            )
        });
        if all_compatible {
            return;
        }

        let selector = method.selector.name();
        let expected_display = expected
            .display_for_diagnostic()
            .unwrap_or_else(|| EcoString::from("Dynamic"));
        let actual_display = body_type
            .display_for_diagnostic()
            .unwrap_or_else(|| EcoString::from("Dynamic"));
        let diag = Diagnostic::warning(
            site.message(&selector, class_name, &expected_display, &actual_display),
            site.span(method),
        )
        .with_category(DiagnosticCategory::Type);
        self.diagnostics
            .push(self.with_missing_protocol_methods(diag, body_type, expected, hierarchy));
    }

    /// Part B: hint when a `Dynamic` body swallows type information
    /// the checker could plausibly have recovered.
    ///
    /// Fires only when all of the following hold:
    /// - the method is declared in a `typed` class (untyped/dynamic classes
    ///   intentionally don't get this rigor),
    /// - the method has a declared concrete return type (guaranteed by the
    ///   caller — `check_return_type` already returned early otherwise), and
    /// - the `Dynamic` reason is `AmbiguousControlFlow` or `UnannotatedReturn`
    ///   specifically — the two reasons that indicate the checker *could*
    ///   have inferred something better.
    ///
    /// Deliberately excludes `DynamicReceiver`, `UntypedFfi`, `DynamicSpec`,
    /// and `Unknown` — those are legitimately dynamic (FFI boundaries,
    /// dynamic receivers, no-spec externals) and not actionable in `typed`
    /// classes. They stay invisible except via `diagnostic_summary`'s
    /// type-coverage percentage, same as before this change, keeping this new
    /// diagnostic narrowly scoped.
    fn check_dynamic_body_return_hint(
        &mut self,
        method: &crate::ast::MethodDefinition,
        reason: DynamicReason,
        expected: &InferredType,
        class_name: &EcoString,
        hierarchy: &ClassHierarchy,
    ) {
        if !matches!(
            reason,
            DynamicReason::AmbiguousControlFlow | DynamicReason::UnannotatedReturn
        ) {
            return;
        }
        if !hierarchy.is_typed(class_name) {
            return;
        }
        // Only the tail reaches here: an early `^` of a `Dynamic` value is
        // skipped by the caller, so this hint stays anchored on the method.
        let description = reason
            .description()
            .expect("AmbiguousControlFlow/UnannotatedReturn always have a description");

        let selector = method.selector.name();
        let expected_display = expected
            .display_for_diagnostic()
            .unwrap_or_else(|| EcoString::from("Dynamic"));
        self.diagnostics.push(
            Diagnostic::hint(
                format!(
                    "Method '{selector}' in {class_name} declares return type {expected_display}, but its body inferred as Dynamic ({description})"
                ),
                method.span,
            )
            .with_category(DiagnosticCategory::Type)
            .with_hint(
                "Add explicit type annotations or restructure control flow so the checker can infer a concrete return type",
            ),
        );
    }
}
