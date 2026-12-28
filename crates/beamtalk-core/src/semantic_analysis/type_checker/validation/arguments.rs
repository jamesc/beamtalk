// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Argument checking (declared parameter types, sendability, list-literal elements) and binary-operand / comparison operand checks.
//!
//! **DDD Context:** Semantic Analysis

use std::collections::HashMap;

use crate::announce_selectors::is_announce_selector;
use crate::ast::{Expression, Literal, TypeAnnotation};
use crate::semantic_analysis::class_hierarchy::{ClassHierarchy, DeclaredType};
use crate::semantic_analysis::number_coercion::reflected_operator;
use crate::source_analysis::{Diagnostic, DiagnosticCategory, Span, equality_operator_is_negated};
use ecow::{EcoString, eco_format};

use super::super::assignability::{
    Mode, assignable_in, class_only, classify_union_arg_assignable_each, judged_name,
    resolve_declared_boundary, widen_symbol_literal_slots,
};
use super::super::diagnostic_facts::ClassObjectType;
use super::super::known_remote;
use super::super::sendability;
use super::super::type_resolver;
use super::super::well_known::WellKnownClass;
use super::super::{DynamicReason, InferredType, TypeChecker, TypeCx};
use super::UnionArgCompat;
use super::compat::AliasReference;

/// What identifies one argument of a call being checked against its
/// parameter type: shared by the per-argument-kind helpers of
/// [`TypeChecker::check_args_against_param_types`].
#[derive(Clone, Copy)]
struct ArgSite<'a> {
    /// The receiver as the diagnostics name it.
    class_name: &'a EcoString,
    selector: &'a str,
    /// Zero-based position of the argument.
    index: usize,
    /// The field a value of a `new: #{...}` literal is for (BT-7306), judged as
    /// the argument of the keyword constructor is. `arg_exprs` holds that
    /// value alone and `index` is 0.
    field: Option<&'a EcoString>,
    span: Span,
    arg_exprs: Option<&'a [Expression]>,
    env: Option<&'a super::super::TypeEnv>,
    /// A list literal judged element by element (BT-4385): the whole-argument
    /// check then compares its class only, since each element was compared
    /// on its own.
    elementwise: bool,
}

impl ArgSite<'_> {
    /// The headline of a wrong-typed argument, or of a wrong-typed field value.
    fn mismatch_message(
        &self,
        expected: &impl std::fmt::Display,
        actual: &impl std::fmt::Display,
    ) -> String {
        let (selector, class_name) = (self.selector, self.class_name);
        match self.field {
            None => argument_type_message(self.index + 1, &selector, class_name, expected, actual),
            Some(field) => format!(
                "Field '{field}' of '{selector}' on {class_name} expects {expected}, got {actual}"
            ),
        }
    }

    /// The same place in the middle of a sentence ("Element 2 of argument 1").
    fn label(&self) -> String {
        match self.field {
            None => format!("argument {}", self.index + 1),
            Some(field) => format!("field '{field}'"),
        }
    }
}

/// The one compile-time wording of a wrong-typed argument (ADR 0160 decision
/// 4): `Argument N of 'sel' on Class expects X, got Y`.
///
/// The run-time `beamtalk_error:raise_arg_type/6` raises the same sentence. The
/// two sides are pinned to each other by the conformance fixture
/// `runtime/apps/beamtalk_runtime/test/fixtures/arg_type_error_conformance.json`,
/// read by `tests::arg_type_message_matches_conformance_fixture` here and by
/// `beamtalk_error_tests` in the runtime.
pub(crate) fn argument_type_message(
    position: usize,
    selector: &impl std::fmt::Display,
    class_name: &impl std::fmt::Display,
    expected: &impl std::fmt::Display,
    actual: &impl std::fmt::Display,
) -> String {
    format!("Argument {position} of '{selector}' on {class_name} expects {expected}, got {actual}")
}

impl TypeChecker {
    /// ADR 0103 (Phase 1): warn when a process-bound handle
    /// (`HandleScoped(#process)`) appears as a value in a `spawnWith:`
    /// initial-state map — the map is copied into the new actor process, so the
    /// value is only usable by its original owner. Inspects the `MapLiteral`
    /// call-site pairs (shared model with ADR 0104's `spawnWith:` key checking).
    pub(in super::super) fn check_spawn_with_sendability(
        &mut self,
        selector: &str,
        hierarchy: &ClassHierarchy,
        receiver_is_actor: bool,
        arg_exprs: Option<&[Expression]>,
    ) {
        if !receiver_is_actor || selector != "spawnWith:" {
            return;
        }
        let Some(Expression::MapLiteral { pairs, .. }) = arg_exprs.and_then(<[_]>::first) else {
            return;
        };
        for pair in pairs {
            let Some(value_ty) = self.type_map.get(pair.value.span()) else {
                continue;
            };
            let sendability::Tier::HandleScoped(sendability::HandleScope::Process) =
                sendability::tier_of_recording(
                    value_ty,
                    hierarchy,
                    self.alias_registry.as_deref(),
                    &self.referenced_aliases,
                )
            else {
                continue;
            };
            let ty_name = value_ty
                .as_known()
                .cloned()
                .unwrap_or_else(|| EcoString::from("handle"));
            let label = match &pair.value {
                Expression::Identifier(ident) => ident.name.clone(),
                _ => ty_name.clone(),
            };
            self.diagnostics.push(
                Diagnostic::warning(
                    format!(
                        "`{label}` ({ty_name} — process-bound handle) passed in a `spawnWith:` \
                         map; it is only usable by its owning process"
                    ),
                    pair.value.span(),
                )
                .with_hint(
                    "The initial-state map is copied into the new actor process. Consider \
                     passing data, or an Actor that owns the handle",
                )
                .with_category(DiagnosticCategory::Sendability),
            );
        }
    }

    /// ADR 0103 (Phase 0): warn when a process-bound handle
    /// (`HandleScoped(#process)`) is passed as an argument in an actor message
    /// (boundary #1) or used as an Announcement payload (boundary #3) — both
    /// copy the term across a process boundary. The wording differs; the tier
    /// rule does not.
    ///
    /// ADR 0126 §6: also warns when a node-bound handle
    /// (`HandleScoped(#node)`) is passed in an actor message AND the
    /// receiver is known-remote (`receiver_known_remote.is_some()`) —
    /// upgraded from ADR 0103's silent-in-v1 `#node` tier because ADR 0126
    /// §5.4 makes this a deterministic `not_serialisable` runtime
    /// rejection. A `#node` handle to a receiver that is *not*
    /// known-remote (or an Announcement payload) stays silent, unchanged
    /// from ADR 0103.
    ///
    /// Runs independently of whether the receiver's handler has typed
    /// parameters — the hazard is about *what* is sent, not the declared
    /// parameter type — so it is invoked before the method lookup in
    /// [`check_argument_types`]. `Unknown` arguments stay silent in v1
    /// (advisory per ADR 0100). Class-side `spawnWith:` maps are handled by
    /// [`check_spawn_with_sendability`].
    #[allow(clippy::too_many_arguments)] // boundary context: selector + receiver flags + arg spans
    pub(in super::super) fn check_arg_sendability(
        &mut self,
        selector: &str,
        arg_types: &[InferredType],
        span: Span,
        hierarchy: &ClassHierarchy,
        is_class_side: bool,
        receiver_is_actor: bool,
        arg_exprs: Option<&[Expression]>,
        receiver_known_remote: Option<&known_remote::KnownRemote>,
    ) {
        // Two boundaries share this check (ADR 0103): actor *instance* message
        // arguments (#1) and Announcement payloads (#3) — both copy the term
        // across a process boundary. The wording differs; the tier rule does not.
        let is_announce = is_announce_selector(selector);
        let is_actor_message = !is_class_side && receiver_is_actor;
        if !is_announce && !is_actor_message {
            return;
        }
        // ADR 0126 §6: the #node upgrade applies only to the actor-message
        // boundary, on a known-remote receiver — never to an Announcement
        // payload (there is no "receiver" in the remote sense there).
        let node_upgrade_applies = is_actor_message && receiver_known_remote.is_some();
        for (i, arg_ty) in arg_types.iter().enumerate() {
            let tier = sendability::tier_of_recording(
                arg_ty,
                hierarchy,
                self.alias_registry.as_deref(),
                &self.referenced_aliases,
            );
            let scope = match tier {
                sendability::Tier::HandleScoped(sendability::HandleScope::Process) => {
                    sendability::HandleScope::Process
                }
                sendability::Tier::HandleScoped(sendability::HandleScope::Node)
                    if node_upgrade_applies =>
                {
                    sendability::HandleScope::Node
                }
                _ => continue,
            };
            let arg_expr = arg_exprs.and_then(|exprs| exprs.get(i));
            let arg_span = arg_expr.map_or(span, Expression::span);
            let ty_name = arg_ty
                .as_known()
                .cloned()
                .unwrap_or_else(|| EcoString::from("handle"));
            // Prefer the variable name (`port`/`cache`) for the message;
            // fall back to the handle's type name for non-identifier
            // arguments.
            let label = match arg_expr {
                Some(Expression::Identifier(ident)) => ident.name.clone(),
                _ => ty_name.clone(),
            };
            let diagnostic = if matches!(scope, sendability::HandleScope::Node) {
                Diagnostic::warning(
                    format!(
                        "`{label}` ({ty_name} — node-bound handle) sent to a remote actor; it \
                         will be rejected at runtime (not_serialisable)"
                    ),
                    arg_span,
                )
                .with_hint(
                    "A node-bound handle (an ETS table, timer, or atomic counter) does not \
                     exist on the remote node. Consider passing data, or having the remote \
                     actor own the handle",
                )
                .with_category(DiagnosticCategory::Sendability)
            } else {
                let boundary = if is_announce {
                    "used as an Announcement payload"
                } else {
                    "passed in an actor message"
                };
                Diagnostic::warning(
                    format!(
                        "`{label}` ({ty_name} — process-bound handle) {boundary}; it is only \
                         usable by its owning process"
                    ),
                    arg_span,
                )
                .with_hint(
                    "A port-like handle is bound to its owning process. Consider passing \
                     data, or an Actor that owns the handle",
                )
                .with_category(DiagnosticCategory::Sendability)
            };
            self.diagnostics.push(diagnostic);
        }
    }

    /// Check argument types against declared parameter types for a message send.
    ///
    /// Thin wrapper over [`Self::check_argument_types_impl`] with no
    /// known-remote provenance (ADR 0126 §6) — the overwhelming majority of
    /// call sites (self-sends, class-side sends, and the existing unit
    /// tests) have no receiver expression to classify. See
    /// [`Self::check_argument_types_with_known_remote`] for the one call
    /// site that does.
    #[allow(clippy::too_many_arguments)] // arg_exprs + env needed for origin tracing
    pub(in super::super) fn check_argument_types(
        &mut self,
        class_name: &EcoString,
        selector: &str,
        arg_types: &[InferredType],
        span: Span,
        hierarchy: &ClassHierarchy,
        is_class_side: bool,
        arg_exprs: Option<&[Expression]>,
        env: Option<&super::super::TypeEnv>,
        receiver_type_args: &[InferredType],
    ) {
        self.check_argument_types_impl(
            class_name,
            selector,
            arg_types,
            span,
            hierarchy,
            is_class_side,
            arg_exprs,
            env,
            receiver_type_args,
            None,
            false,
        );
    }

    /// [`Self::check_argument_types`], additionally threading the
    /// receiver's known-remote provenance (ADR 0126 §6) through to the
    /// shared ADR 0103 sendability check
    /// ([`Self::check_arg_sendability`]), which upgrades a
    /// `HandleScoped(#node)` argument to a Warning when the receiver is
    /// known-remote (silent otherwise, unchanged from ADR 0103).
    /// `receiver_is_self` marks a `self`/`super` receiver, exempt from the
    /// sendability check (ADR 0103, BT-4447): a self-send never moves its
    /// argument away from the owning actor. At home it runs in the actor's
    /// own process; from a block running away from home (ADR 0137) it
    /// messages the owner back. A block that carries the handle away is the
    /// escape, and ADR 0103's block-capture check (boundary #2) reports it,
    /// not this check.
    #[allow(clippy::too_many_arguments)]
    pub(in super::super) fn check_argument_types_with_known_remote(
        &mut self,
        class_name: &EcoString,
        selector: &str,
        arg_types: &[InferredType],
        span: Span,
        hierarchy: &ClassHierarchy,
        is_class_side: bool,
        arg_exprs: Option<&[Expression]>,
        env: Option<&super::super::TypeEnv>,
        receiver_type_args: &[InferredType],
        receiver_known_remote: Option<&known_remote::KnownRemote>,
        receiver_is_self: bool,
    ) {
        self.check_argument_types_impl(
            class_name,
            selector,
            arg_types,
            span,
            hierarchy,
            is_class_side,
            arg_exprs,
            env,
            receiver_type_args,
            receiver_known_remote,
            receiver_is_self,
        );
    }

    #[allow(clippy::too_many_arguments)] // arg_exprs + env + known-remote needed for origin tracing
    fn check_argument_types_impl(
        &mut self,
        class_name: &EcoString,
        selector: &str,
        arg_types: &[InferredType],
        span: Span,
        hierarchy: &ClassHierarchy,
        is_class_side: bool,
        arg_exprs: Option<&[Expression]>,
        env: Option<&super::super::TypeEnv>,
        receiver_type_args: &[InferredType],
        receiver_known_remote: Option<&known_remote::KnownRemote>,
        receiver_is_self: bool,
    ) {
        // ADR 0103: sendability of actor message arguments and `spawnWith:`
        // map values. Independent of the handler's declared parameter types, so
        // they run before the method lookup / early returns below. A
        // self-send never moves its argument away from the owning actor, so
        // it is exempt (BT-4447; see `check_argument_types_with_known_remote`).
        let receiver_is_actor = hierarchy.is_actor_subclass(class_name);
        self.check_arg_sendability(
            selector,
            arg_types,
            span,
            hierarchy,
            is_class_side,
            receiver_is_actor && !receiver_is_self,
            arg_exprs,
            receiver_known_remote,
        );
        self.check_spawn_with_sendability(selector, hierarchy, receiver_is_actor, arg_exprs);

        let method = if is_class_side {
            hierarchy.find_class_method(class_name, selector)
        } else {
            hierarchy.find_method(class_name, selector)
        };
        let Some(method) = method else { return };
        if method.param_types.is_empty() {
            return;
        }

        // Substitution map from `class_name`'s (or its declaring
        // superclass's, if `method` is inherited) generic type-param names
        // to the receiver's concrete `receiver_type_args` — e.g. `Dictionary
        // (Symbol, JsonValue)` gives `{K -> Symbol, V -> JsonValue}`. Empty
        // (a no-op below) when the receiver has no type args or the class
        // has no type params, so a non-generic call is entirely unaffected.
        // Hoisted out of the loop since it's constant across all arguments.
        //
        // Adversarial-review follow-up: an earlier version of this fix
        // special-cased `class_subst.remove("K")` (Dictionary/Ets's
        // conventional key slot), reasoning that only *keys* infer as narrow
        // singleton types from literals. That was wrong on two counts: (1)
        // ANY type-arg position singleton-narrows from a literal — a `List`
        // built from symbol-literal elements (`#(#a, #b)`) or a `Result`
        // built from a symbol ok/error value (`Result ok: #active`) narrows
        // its `E`/`T` the same way `Dictionary`'s `K` does, so a name-only
        // exclusion of `"K"` still false-positived on `#(#a, #b) ++ #(#c,
        // #d)` and `(Result ok: #active) valueOr: #inactive`; (2) excluding
        // by bare param name regardless of class permanently under-checks
        // any *user-defined* generic class that happens to name a type
        // param `K` for something that isn't a key at all. `widen_singleton_type_arg`
        // below fixes the actual root cause (singleton-narrowed substitution
        // targets) for every position uniformly, so no name-based exclusion
        // is needed at all.
        let class_subst = self.declaring_class_substitution(
            class_name,
            receiver_type_args,
            &method.defined_in,
            hierarchy,
        );

        self.check_args_against_param_types(
            class_name,
            selector,
            arg_types,
            &method.param_types,
            &class_subst,
            span,
            hierarchy,
            arg_exprs,
            env,
        );
    }

    /// What the type parameters of `declared_in` stand for in `class_name` with
    /// `type_args`, for judging a value against a type written in `declared_in`.
    /// Singleton types are widened ([`Self::widen_singleton_type_arg`]).
    pub(in super::super) fn declaring_class_substitution(
        &self,
        class_name: &str,
        type_args: &[InferredType],
        declared_in: &str,
        hierarchy: &ClassHierarchy,
    ) -> HashMap<EcoString, InferredType> {
        Self::build_inherited_substitution_map(
            &self.resolution_context(hierarchy),
            hierarchy,
            class_name,
            type_args,
            declared_in,
        )
        .into_iter()
        .map(|(param, ty)| (param, Self::widen_singleton_type_arg(&ty)))
        .collect()
    }

    /// The per-argument half of [`Self::check_argument_types`]: checks each
    /// argument type against its declared parameter type (`None` = unchecked),
    /// after substituting the receiver's generic type params via `class_subst`.
    /// `class_name` is the receiver as the diagnostics name it — a class, or a
    /// protocol metatype `P class` whose `class` requirement supplies
    /// `param_types` (ADR 0144).
    #[allow(clippy::too_many_arguments)] // arg_exprs + env needed for origin tracing
    pub(in super::super) fn check_args_against_param_types(
        &mut self,
        class_name: &EcoString,
        selector: &str,
        arg_types: &[InferredType],
        param_types: &[Option<DeclaredType>],
        class_subst: &HashMap<EcoString, InferredType>,
        span: Span,
        hierarchy: &ClassHierarchy,
        arg_exprs: Option<&[Expression]>,
        env: Option<&super::super::TypeEnv>,
    ) {
        for (i, (arg_ty, expected)) in arg_types.iter().zip(param_types.iter()).enumerate() {
            let Some(expected_declared) = expected else {
                continue;
            };
            let site = ArgSite {
                class_name,
                selector,
                index: i,
                field: None,
                span,
                arg_exprs,
                env,
                elementwise: false,
            };
            self.check_arg_against_param_type(
                site,
                arg_ty,
                expected_declared,
                class_subst,
                hierarchy,
            );
        }
    }

    /// Check the value given for `field` in `class_name new: #{...}` against
    /// the field's declared type (BT-7306), by the rules and with the severity
    /// of an argument of the keyword constructor.
    pub(super) fn check_new_field_value(
        &mut self,
        class_name: &EcoString,
        field: &EcoString,
        declared: &DeclaredType,
        value: &Expression,
        hierarchy: &ClassHierarchy,
        env: &super::super::TypeEnv,
    ) {
        let Some(value_ty) = self.type_map.get(value.span()).cloned() else {
            return;
        };
        let site = ArgSite {
            class_name,
            selector: "new:",
            index: 0,
            field: Some(field),
            span: value.span(),
            arg_exprs: Some(std::slice::from_ref(value)),
            env: Some(env),
            elementwise: false,
        };
        // An inherited field's type is written in the parameters of its class.
        let declared_in = hierarchy
            .ancestors(class_name)
            .find(|info| info.state.contains(field))
            .map_or(class_name, |info| &info.name);
        let class_subst =
            self.declaring_class_substitution(class_name, &[], declared_in, hierarchy);
        self.check_arg_against_param_type(site, &value_ty, declared, &class_subst, hierarchy);
        // For an argument, the conformance pass judges the protocols a parameter
        // declares; it walks sends and does not see a value inside a map.
        if let Some(registry) = self.protocol_registry.clone() {
            self.check_declared_protocols(&value_ty, declared, value.span(), hierarchy, &registry);
        }
    }

    /// One argument of [`Self::check_args_against_param_types`]. Sets
    /// `site.elementwise` itself.
    #[allow(clippy::too_many_lines)] // one block per kind of argument
    fn check_arg_against_param_type(
        &mut self,
        mut site: ArgSite<'_>,
        arg_ty: &InferredType,
        expected_declared: &DeclaredType,
        class_subst: &HashMap<EcoString, InferredType>,
        hierarchy: &ClassHierarchy,
    ) {
        site.elementwise = site
            .arg_exprs
            .and_then(|exprs| exprs.get(site.index))
            .is_some_and(|arg| {
                self.check_list_literal_elements(&site, arg, expected_declared, hierarchy)
            });
        let site = &site;
        // Resolve a declared parameter type that names one of
        // the receiver's own generic type params — bare (`V`) or nested
        // (`List(E)`, `Dictionary(K, V)`) — to its concrete substituted
        // type before any of the compatibility checks below. Without
        // this, `at:put:`/`++`/etc. on a `Dictionary(K, V)`/`List(E)`
        // instance always passed any element argument: `V`/`E`/`K` are
        // never registered hierarchy classes, so `assignable`'s
        // "unknown declared class -> conservatively compatible" escape
        // hatch (and `assignable`'s generic-placeholder shortcut)
        // fired unconditionally.
        //
        // Only substitutes when `expected_ty` actually references one
        // of `class_subst`'s keys — every other declared type (plain
        // classes, unions, and in particular alias names like
        // `RestartStrategy`, which also aren't registered hierarchy
        // classes) is left byte-for-byte untouched, so this can't
        // regress the alias/protocol/union handling below by feeding
        // `resolve_type_param` an unrelated string it would otherwise
        // resolve to `Dynamic`.
        // `declared_references_class_param` and the compatibility
        // checks below are string-level helpers — render the structured
        // type once at this boundary (byte-
        // identical to the old stored string); `resolve_type_param`
        // itself takes the structured `DeclaredType` directly.
        // A shape (ADR 0147) or a `\` / `&` type (ADR 0102) is judged
        // structurally; everything else keeps the string-level nominal
        // rules below, which know neither.
        if self.check_structural_arg(site, arg_ty, expected_declared, class_subst, hierarchy) {
            return;
        }
        let expected_declared_str = eco_format!("{expected_declared}");
        // `alias_reference` is what the parameter type names, for the alias
        // lookup below: the substituted type when a class type parameter
        // was bound, else the declared type itself.
        let substituted_resolved;
        let substituted_expected;
        let (expected_ty, alias_reference): (&EcoString, AliasReference<'_>) = if !class_subst
            .is_empty()
            && Self::declared_references_class_param(expected_declared, class_subst)
        {
            substituted_resolved = super::super::TypeChecker::resolve_type_param(
                expected_declared,
                class_subst,
                &HashMap::new(),
                hierarchy,
            );
            substituted_expected = substituted_resolved.display_name();
            (
                &substituted_expected,
                AliasReference::Resolved(&substituted_resolved),
            )
        } else {
            (
                &expected_declared_str,
                AliasReference::Declared(expected_declared),
            )
        };
        // `method.param_types` predates ADR 0108 and stores a
        // bare `EcoString` with no alias provenance — unlike an
        // `InferredType`, which tags via
        // `TypeProvenance::Aliased` when resolved through
        // `resolve_type_annotation`. Re-resolve `expected_ty` through
        // `AliasRegistry::resolve_display_name` when it names a
        // registered alias so this diagnostic renders `AliasName
        // (expansion)` just like a mismatched alias-typed local/return
        // type already does; fall back to the existing `UndefinedObject`
        // -> `Nil` display otherwise. Computed once here and reused by
        // every `arg_ty` arm below.
        let expected_display = self
            .alias_registry
            .as_ref()
            .and_then(|registry| registry.resolve_display_name(expected_ty))
            .unwrap_or_else(|| InferredType::class_name_for_diagnostic(expected_ty.as_str()));
        // `expected_display` above only fixes the diagnostic
        // text (display-only scope). `assignable`
        // below still has an "unknown declared class → conservatively
        // compatible" escape hatch that fires on the unresolved bare
        // alias name, making argument-type checking against an
        // alias-typed parameter a silent no-op. Resolve to the
        // structural expansion so the checks below actually validate.
        // The expected type, structurally: an alias expanded, a declared
        // type read once through the boundary, a substituted type as
        // resolved. `expected_structural` is its spelling for the metatype
        // rules, which still read text (ADR 0161 step 4c).
        let declared_here = matches!(alias_reference, AliasReference::Declared(_));
        let expanded = Self::expand_alias_structural(
            alias_reference,
            self.alias_registry.as_deref(),
            hierarchy,
        );
        let (expected_resolved, alias_deps) = expanded.unwrap_or_else(|| match alias_reference {
            AliasReference::Resolved(resolved) => (resolved.clone(), Vec::new()),
            AliasReference::Declared(declared) => resolve_declared_boundary(
                declared,
                hierarchy,
                self.alias_registry.as_deref(),
                self.protocol_registry.as_deref(),
                None,
            ),
        });
        self.referenced_aliases.extend(alias_deps);
        // A parameter declared as a protocol, or as an alias of one, is
        // the conformance pass's (`check_protocol_argument_conformance`,
        // which runs later and words the finding as conformance). It
        // reads the declaration, so a class type parameter bound to a
        // protocol (`add:` on a `List(Engine)`) is judged here.
        if declared_here
            && matches!(&expected_resolved, InferredType::Known { class_name, .. }
                if self.cx(hierarchy).names_protocol(class_name))
        {
            return;
        }
        // A class literal and a class-method `self` infer `Meta` and take
        // the metatype path; this flag is the fallback for a class-literal
        // expression whose inferred type is still an instance (a caller
        // that hands in `Known` for it).
        let is_class_ref_arg = site
            .arg_exprs
            .and_then(|exprs| exprs.get(site.index))
            .is_some_and(|e| matches!(e, Expression::ClassReference { .. }));
        // Complementary to the `expected_structural` resolution
        // above (which only resolves the *declared/expected*
        // side) — `arg_ty` itself can be a bare `InferredType::Known`
        // naming a registered alias on the *actual* side, e.g. a message
        // send whose callee's `MethodInfo::return_type` is the raw alias
        // name `RestartStrategy` (send-site resolution expands aliases
        // only when a registry is threaded through — several
        // `resolve_declared_type` call sites, e.g. the class-object tower,
        // pass `None`).
        // Structural compatibility below (`assignable` and the
        // `InferredType::Union` arm's `classify_union_members`) only
        // understands the *expansion*, not the alias name, so re-resolve
        // `arg_ty` through the same `resolve_type_annotation` entry point
        // every declared annotation uses when its class name is a known
        // alias — this reuses the existing, tested `Known`/`Union`
        // compatibility and diagnostic paths unchanged rather than
        // special-casing alias names here.
        let resolved_arg_ty = self.resolve_alias_named_arg(arg_ty, hierarchy);
        let arg_ty = resolved_arg_ty.as_ref().unwrap_or(arg_ty);
        match arg_ty {
            InferredType::Known { .. }
            | InferredType::Singleton { .. }
            | InferredType::Negation { .. } => self.check_known_arg(
                site,
                arg_ty,
                &expected_resolved,
                &expected_display,
                is_class_ref_arg,
                hierarchy,
            ),
            InferredType::Meta { .. } | InferredType::ProtocolMeta { .. } => self
                .check_metatype_arg(
                    site,
                    arg_ty,
                    &expected_resolved,
                    &expected_display,
                    hierarchy,
                ),
            InferredType::Union { members, .. } => self.check_union_arg(
                site,
                arg_ty,
                members,
                &expected_resolved,
                &expected_display,
                hierarchy,
            ),
            // An `Intersection` (`P1 & P2`, ADR 0102) as the
            // *argument's own* inferred type is likewise skipped — see
            // `check_protocol_argument_conformance` for the flagship
            // "parameter declared `P1 & P2`" conformance check.
            // A shape argument was replaced by the `Dictionary` stand-in
            // above, so it is unreachable here.
            // An unbound type variable accepts any argument (BT-6314).
            // A recursive alias reference (ADR 0164 §4) was head-normalised
            // by `resolve_alias_named_arg` above, so none reaches here.
            InferredType::TypeVar { .. }
            | InferredType::Dynamic(_)
            | InferredType::Never
            | InferredType::Intersection { .. }
            | InferredType::Shape { .. }
            | InferredType::AliasRef { .. } => {}
        }
    }

    /// Judges an argument structurally when a shape (ADR 0147) or a set
    /// operator (ADR 0102) is involved; `true` when it did (the argument is
    /// then fully judged), `false` to leave it to the nominal rules of
    /// [`Self::check_args_against_param_types`].
    fn check_structural_arg(
        &mut self,
        site: &ArgSite<'_>,
        arg_ty: &InferredType,
        expected_declared: &DeclaredType,
        class_subst: &HashMap<EcoString, InferredType>,
        hierarchy: &ClassHierarchy,
    ) -> bool {
        // ADR 0147: a shape on either side (an alias to one included) is
        // judged structurally; the nominal rules know no `#{...}` class.
        let parts = self.cx_parts();
        let cx = parts.cx(hierarchy);
        let expected_resolved = (arg_ty.contains_shape(&cx)
            || class_subst.values().any(|t| t.contains_shape(&cx))
            || self.declared_may_be_shape(expected_declared))
        .then(|| self.resolve_declared_recording_aliases(expected_declared, class_subst))
        .filter(|resolved| resolved.contains_shape(&cx) || arg_ty.contains_shape(&cx));
        // Whether the shape or set-operator rules took the argument, the
        // protocols of a distributed intersection included.
        let distributed = self.intersection_has_union_operand(expected_declared);
        if let Some(expected_resolved) = expected_resolved {
            // The protocols the parameter declares are the conformance pass's,
            // as in [`Self::set_operator_accepts`], unless it leaves this
            // argument or a distributed intersection alone.
            let reported_elsewhere = if distributed || Self::is_or_has_shape(arg_ty, &cx) {
                Vec::new()
            } else {
                self.protocol_registry
                    .clone()
                    .map_or_else(Vec::new, |registry| {
                        self.protocol_operands(expected_declared, hierarchy, &registry)
                    })
            };
            self.check_shape_arg(
                site,
                arg_ty,
                &expected_resolved,
                &reported_elsewhere,
                hierarchy,
            );
            return true;
        }
        let judged =
            self.check_set_operator_arg(site, arg_ty, expected_declared, class_subst, hierarchy);
        if !judged && distributed {
            self.check_distributed_protocols(site, arg_ty, expected_declared, hierarchy);
        }
        judged
    }

    /// Whether a value of type `ty` may itself be a map shape, not only hold
    /// one: a shape, or a union with one. The protocol-conformance pass judges
    /// no such argument (`check_protocol_argument_conformance`).
    fn is_or_has_shape(ty: &InferredType, cx: &TypeCx<'_>) -> bool {
        let normal = cx.head_normal_if_alias(ty);
        match normal.as_ref().unwrap_or(ty) {
            InferredType::Shape { .. } => true,
            InferredType::Union { members, .. } => members
                .iter()
                .any(|m| matches!(m, InferredType::Shape { .. })),
            _ => false,
        }
    }

    /// The protocol operands of an intersection with a union operand
    /// (`(A | B) & P`), checked by structural conformance when the argument
    /// check reached no verdict on it (the distributed union could not be
    /// judged). The protocol-conformance
    /// pass always leaves such a parameter to this check (BT-5363), so this
    /// is the one place its protocols are reported in that case.
    fn check_distributed_protocols(
        &mut self,
        site: &ArgSite<'_>,
        arg_ty: &InferredType,
        expected_declared: &DeclaredType,
        hierarchy: &ClassHierarchy,
    ) {
        let Some(registry) = self.protocol_registry.clone() else {
            return;
        };
        let span = site
            .arg_exprs
            .and_then(|exprs| exprs.get(site.index))
            .map_or(site.span, Expression::span);
        for protocol in self.protocol_operands(expected_declared, hierarchy, &registry) {
            self.check_protocol_argument_conformance(arg_ty, &protocol, span, hierarchy, &registry);
        }
    }

    /// ADR 0102: judges an argument against a `\` or `&` parameter (or an
    /// alias to one) by the type algebra, since the name-based rules of
    /// [`Self::check_args_against_param_types`] would read its rendering as an
    /// unknown class and accept anything (BT-5360). `true` when the parameter
    /// was such a type (the argument is then fully judged here).
    fn check_set_operator_arg(
        &mut self,
        site: &ArgSite<'_>,
        arg_ty: &InferredType,
        expected_declared: &DeclaredType,
        class_subst: &HashMap<EcoString, InferredType>,
        hierarchy: &ClassHierarchy,
    ) -> bool {
        if !self.declared_may_be_set_operator(expected_declared) {
            return false;
        }
        // A spelled `&` / `\`, or an alias whose right-hand side is one
        // (`type Puppy = Animal & Dog`), is resolved operand by operand with
        // the hierarchy; any other alias resolves as usual.
        let operator = self.spelled_operator(expected_declared);
        let spelled = operator.is_some();
        let expected_resolved = match &operator {
            Some(op) => self.resolve_set_operator_operands(op, class_subst, hierarchy),
            None => self.resolve_declared_recording_aliases(expected_declared, class_subst),
        };
        // An intersection with a union operand (`Animal & (Barker | Nil)`,
        // `(A | B) & P`) distributes, so the conformance pass cannot split
        // its protocols out and leaves it alone; judge them here. Any other
        // `&` keeps its protocol operands for that pass (BT-5360).
        let distributed_intersection = if self.intersection_has_union_operand(expected_declared) {
            let cx = self.cx(hierarchy);
            match &expected_resolved {
                InferredType::Union { members, .. } => Self::union_accepts(arg_ty, members, &cx),
                resolved @ (InferredType::Known { .. }
                | InferredType::TypeVar { .. }
                | InferredType::Intersection { .. }) => {
                    Self::union_accepts(arg_ty, std::slice::from_ref(resolved), &cx)
                }
                _ => None,
            }
        } else {
            None
        };
        let cx = self.cx(hierarchy);
        let Some(fits) = distributed_intersection
            .or_else(|| Self::set_operator_accepts(arg_ty, &expected_resolved, &cx))
            .or_else(|| {
                spelled
                    .then(|| Self::collapsed_operator_accepts(arg_ty, &expected_resolved, &cx))
                    .flatten()
            })
        else {
            return false;
        };
        if !fits {
            // The source spelling (`Integer & Comparable`, not the normalised
            // `Comparable & Integer`); an alias renders as `Alias (expansion)`.
            let expected_display: EcoString = match (expected_declared, &operator) {
                (DeclaredType::Simple(name), Some(op)) => format!("{name} ({op})").into(),
                (DeclaredType::Simple(_), None) => expected_resolved
                    .display_for_diagnostic()
                    .unwrap_or_else(|| eco_format!("{expected_declared}")),
                _ => eco_format!("{expected_declared}"),
            };
            self.push_set_operator_arg_mismatch(site, arg_ty, &expected_display);
        }
        true
    }

    /// `declared` as a spelled `A & B` / `A \ B`, or a union with such a
    /// member (BT-5363): itself when spelled so, or the right-hand side of
    /// the alias (chain) it names when that is spelled so, with each union
    /// member that is (an alias to) such a type expanded the same way.
    /// Records the aliases it expands; `None` when no set operator is
    /// spelled.
    pub(in super::super) fn spelled_operator(
        &mut self,
        declared: &DeclaredType,
    ) -> Option<DeclaredType> {
        self.spelled_operator_seen(declared, &mut HashMap::new())
    }

    /// [`Self::spelled_operator`], with `seen` holding the answer for each
    /// alias reference (as written) met before in this walk, so an alias
    /// reached along many paths is expanded once. A reference being expanded
    /// answers `None`: an alias cycle (`type T = T | Nil`) is a reported
    /// compile error, and stopping at the repeat ends the walk on one.
    fn spelled_operator_seen(
        &mut self,
        declared: &DeclaredType,
        seen: &mut HashMap<EcoString, Option<DeclaredType>>,
    ) -> Option<DeclaredType> {
        match declared {
            DeclaredType::Difference { .. } | DeclaredType::Intersection { .. } => {
                Some(declared.clone())
            }
            DeclaredType::Union(members) => {
                let mut any = false;
                let mut expanded: Vec<DeclaredType> = Vec::with_capacity(members.len());
                for member in members {
                    let operator = self.spelled_operator_seen(member, seen);
                    any |= operator.is_some();
                    // A union an alias expands to is flattened, each member
                    // kept once: nested, its size would double per alias.
                    let parts = match operator {
                        Some(DeclaredType::Union(inner)) => inner,
                        Some(other) => vec![other],
                        None => vec![member.clone()],
                    };
                    for part in parts {
                        if !expanded.contains(&part) {
                            expanded.push(part);
                        }
                    }
                }
                any.then_some(DeclaredType::Union(expanded))
            }
            _ => {
                let key = eco_format!("{declared}");
                if let Some(operator) = seen.get(&key) {
                    return operator.clone();
                }
                let (_, expansion) = self.alias_expansion(declared)?;
                seen.insert(key.clone(), None);
                let operator = self.spelled_operator_seen(&expansion, seen);
                seen.insert(key, operator.clone());
                operator
            }
        }
    }

    /// `declared` resolved with the class hierarchy at each spelled `&` / `\`
    /// (ADR 0102 §1), so `Animal & Dog` is `Dog` rather than the
    /// hierarchy-blind resolver's `Never`; any other type (an alias included)
    /// resolves as usual.
    fn resolve_set_operator_operands(
        &mut self,
        declared: &DeclaredType,
        class_subst: &HashMap<EcoString, InferredType>,
        hierarchy: &ClassHierarchy,
    ) -> InferredType {
        let provenance = super::super::TypeProvenance::Inferred(Span::default());
        match declared {
            DeclaredType::Intersection { left, right } => {
                let left = self.resolve_set_operator_operands(left, class_subst, hierarchy);
                let right = self.resolve_set_operator_operands(right, class_subst, hierarchy);
                InferredType::intersect(&left, &right, provenance, &self.cx(hierarchy))
            }
            DeclaredType::Difference { base, excluded } => {
                let base = self.resolve_set_operator_operands(base, class_subst, hierarchy);
                let excluded = self.resolve_set_operator_operands(excluded, class_subst, hierarchy);
                InferredType::difference(&base, &excluded, provenance, &self.cx(hierarchy))
            }
            DeclaredType::Union(members) => {
                let members: Vec<InferredType> = members
                    .iter()
                    .map(|m| self.resolve_set_operator_operands(m, class_subst, hierarchy))
                    .collect();
                InferredType::union_of(&members)
            }
            other => self.resolve_declared_recording_aliases(other, class_subst),
        }
    }

    /// Whether `declared` may resolve to a set-operator type (ADR 0102):
    /// spelled `A \ B` or `A & B`, a registered alias name (whose expansion
    /// may be one), or a union with such a member (BT-5363). Keeps the resolution in
    /// [`Self::check_args_against_param_types`] off the common path.
    fn declared_may_be_set_operator(&self, declared: &DeclaredType) -> bool {
        match declared {
            DeclaredType::Difference { .. } | DeclaredType::Intersection { .. } => true,
            DeclaredType::Simple(name) => self
                .alias_registry
                .as_ref()
                .is_some_and(|registry| registry.get(name).is_some()),
            DeclaredType::Union(members) => {
                members.iter().any(|m| self.declared_may_be_set_operator(m))
            }
            _ => false,
        }
    }

    /// The warning for an argument that does not fit a `\` / `&` parameter
    /// (see [`Self::set_operator_accepts`]). One argument of
    /// [`Self::check_args_against_param_types`].
    fn push_set_operator_arg_mismatch(
        &mut self,
        site: &ArgSite<'_>,
        arg_ty: &InferredType,
        expected_display: &EcoString,
    ) {
        let ArgSite { span, .. } = *site;
        let actual_display = arg_ty
            .display_for_diagnostic()
            .unwrap_or_else(|| EcoString::from("Dynamic"));
        let diag = Diagnostic::warning(
            site.mismatch_message(&expected_display, &actual_display),
            span,
        )
        .with_hint(format!("Expected {expected_display}, got {actual_display}"));
        let diag = Self::with_arg_origin_note(diag, site);
        self.diagnostics
            .push(diag.with_category(DiagnosticCategory::Type));
    }

    /// When `arg_ty` is a bare `Known` type naming a registered alias,
    /// the alias's expansion; when it is headed by a recursive alias
    /// reference, its head-normal form (ADR 0164 §4); `None` otherwise.
    /// Records the alias dependencies the expansion touched.
    fn resolve_alias_named_arg(
        &mut self,
        arg_ty: &InferredType,
        hierarchy: &ClassHierarchy,
    ) -> Option<InferredType> {
        // A recursive alias reference (ADR 0164 §4) is judged by its
        // head-normal form, tagged with the alias's name for the diagnostic.
        if let Some(normal) = self.cx(hierarchy).head_normal_if_alias(arg_ty) {
            return Some(normal);
        }
        match arg_ty {
            InferredType::Known { class_name, .. } => self
                .alias_registry
                .as_ref()
                .and_then(|registry| registry.get(class_name))
                .map(|info| {
                    let reference = TypeAnnotation::Simple(crate::ast::Identifier {
                        name: info.name.clone(),
                        span: info.span,
                    });
                    let (resolved, arg_alias_deps) =
                        type_resolver::resolve_type_annotation_with_alias_deps(
                            &reference,
                            &HashMap::new(),
                            None,
                            self.alias_registry.as_deref(),
                        );
                    self.referenced_aliases.extend(arg_alias_deps);
                    resolved
                }),
            _ => None,
        }
    }

    /// A shape argument or parameter, judged structurally (ADR 0147).
    /// `expected_resolved` is the parameter type with the receiver's generic
    /// params substituted, `reported_elsewhere` its protocols that the
    /// conformance pass judges for this argument. One argument of
    /// [`Self::check_args_against_param_types`].
    fn check_shape_arg(
        &mut self,
        site: &ArgSite<'_>,
        arg_ty: &InferredType,
        expected_resolved: &InferredType,
        reported_elsewhere: &[EcoString],
        hierarchy: &ClassHierarchy,
    ) {
        let ArgSite {
            index: i,
            span,
            arg_exprs,
            ..
        } = *site;
        let parts = self.cx_parts();
        let cx = parts.cx(hierarchy);
        let elsewhere = |ty: &InferredType| {
            matches!(ty, InferredType::Known { class_name, .. }
                if reported_elsewhere.contains(class_name))
        };
        let verdict = match expected_resolved {
            ty if elsewhere(ty) => return,
            InferredType::Intersection { members, .. } => members
                .iter()
                .filter(|m| !elsewhere(m))
                .try_for_each(|m| Self::shape_assignable(arg_ty, m, &cx)),
            _ => Self::shape_assignable(arg_ty, expected_resolved, &cx),
        };
        if let Err(mismatch) = verdict {
            let actual_display = arg_ty
                .display_for_diagnostic()
                .unwrap_or_else(|| EcoString::from("Dynamic"));
            let expected_display = expected_resolved
                .display_for_diagnostic()
                .unwrap_or_else(|| EcoString::from("Dynamic"));
            let mut diag = Self::shape_mismatch_diagnostic(
                site.mismatch_message(&expected_display, &actual_display),
                &mismatch,
                expected_resolved,
                arg_exprs
                    .and_then(|exprs| exprs.get(i))
                    .and_then(|arg| mismatch.key_span_in(arg, expected_resolved))
                    .unwrap_or(span),
            );
            diag = self.with_missing_protocol_methods(diag, arg_ty, expected_resolved, hierarchy);
            diag = Self::with_arg_origin_note(diag, site);
            self.diagnostics.push(diag);
        }
    }

    /// A `Known` argument, or what is left of one (`Symbol \ #a`), against the
    /// (alias-expanded) parameter type `expected`; `expected_display` is how
    /// the diagnostic names the parameter type and `is_class_ref_arg` says the
    /// argument is a class literal. One argument of
    /// [`Self::check_args_against_param_types`].
    fn check_known_arg(
        &mut self,
        site: &ArgSite<'_>,
        arg_ty: &InferredType,
        expected: &InferredType,
        expected_display: &EcoString,
        is_class_ref_arg: bool,
        hierarchy: &ClassHierarchy,
    ) {
        let ArgSite { index: i, span, .. } = *site;
        // A class literal (e.g. `TestCase`) is a class value whose
        // runtime type flows through the metaclass tower
        // (Metaclass → Class → Behaviour → Object → ProtoObject). When the
        // instance-side chain fails, re-check via `Metaclass` so parameters
        // declared `:: Behaviour` / `:: Class` / `:: Object` / `:: ProtoObject`
        // accept any class literal.
        // A plain instance does not satisfy a `:: Class` parameter (ADR 0161
        // step 4j: class literals infer `Meta`, so the old "any known class is
        // a `Class`" shortcut is gone); a value whose own type is `Class` or a
        // subclass of it (a forwarded `:: Class` parameter, BT-4599) is
        // compatible nominally.
        let Some(actual_ty) = judged_name(arg_ty) else {
            return;
        };
        let actual_ty = &actual_ty;
        // The argument's type arguments count (BT-6350): a bare `List(Integer)`
        // is not a `List(String)`. A bare side (`List`) stays gradual.
        // A list literal was judged element by element: its class alone here.
        let judged = if site.elementwise {
            class_only(arg_ty)
        } else {
            arg_ty.clone()
        };
        let parts = self.cx_parts();
        let judge = parts.cx(hierarchy);
        // D13: a `Symbol` type argument fits a symbol-literal one at a call.
        let expected_args_widened = widen_symbol_literal_slots(expected, &[arg_ty]);
        let instance_compat = assignable_in(&judged, &expected_args_widened, &judge, Mode::Lenient);
        // Spans judged while a loop head speculates are discarded with its
        // diagnostics; the real pass records them again.
        if !self.speculating
            && !site.elementwise
            && let Some(arg) = site.arg_exprs.and_then(|exprs| exprs.get(i))
        {
            self.judged_type_arg_spans.insert(arg.span());
        }
        // A class whose superclass chain leaves the hierarchy (a parent in a
        // separately compiled file) cannot be shown to miss the metatype.
        let class_literal_compat = !instance_compat
            && is_class_ref_arg
            && hierarchy.has_class(actual_ty)
            && (Self::class_object_fits_through_unknown_parent(
                actual_ty,
                expected,
                hierarchy,
                self.protocol_registry.as_deref(),
            ) || assignable_in(
                &InferredType::meta(actual_ty.clone()),
                expected,
                &self.cx(hierarchy),
                Mode::Lenient,
            ));
        if !instance_compat && !class_literal_compat {
            // Render `UndefinedObject` as `Nil` in user-facing messages.
            let actual_display =
                InferredType::class_name_for_diagnostic(arg_ty.display_annotation().as_str());
            let expected_display = expected_display.clone();
            // A mismatch only in the type arguments points at the argument
            // itself, where the receiver-side variance pass puts it.
            let span = if assignable_in(
                &class_only(arg_ty),
                &expected_args_widened,
                &judge,
                Mode::Lenient,
            ) {
                site.arg_exprs
                    .and_then(|exprs| exprs.get(i))
                    .map_or(span, Expression::span)
            } else {
                span
            };
            let mut diag = Diagnostic::warning(
                site.mismatch_message(&expected_display, &actual_display),
                span,
            )
            .with_hint(format!(
                "Expected {expected_display} (or a subclass), got {actual_display}"
            ));
            // Attach origin note if available
            diag = Self::with_arg_origin_note(diag, site);
            diag = self.with_missing_protocol_methods(diag, arg_ty, expected, hierarchy);
            self.diagnostics
                .push(diag.with_category(DiagnosticCategory::Type));
        }
    }

    /// A metatype argument (`C class`, `P class`) against the parameter type.
    /// One argument of [`Self::check_args_against_param_types`].
    fn check_metatype_arg(
        &mut self,
        site: &ArgSite<'_>,
        arg_ty: &InferredType,
        expected: &InferredType,
        expected_display: &EcoString,
        hierarchy: &ClassHierarchy,
    ) {
        let ArgSite { span, .. } = *site;
        // ADR 0083: a metatype value `C class` is an instance of the
        // metaclass tower (`Meta{C} <: Class <: Behaviour <: Object`).
        // It satisfies a parameter whose declared type is `Class`,
        // `Behaviour`, `Object`, `ProtoObject` — anything `Class`
        // (the runtime class of a class object) is assignable to.
        // We model the metatype's own type as `Class` for the
        // hierarchy walk, so e.g. `:: Behaviour` accepts it but
        // `:: Integer` does not. ADR 0144: a `P class` parameter
        // accepts `C class` iff `C` conforms to `P`.
        let Some(class_object) = ClassObjectType::of(arg_ty) else {
            return;
        };
        let compat =
            Self::metatype_assignable(arg_ty, expected, &self.cx(hierarchy), Mode::Lenient);
        // A class whose superclass chain leaves the hierarchy cannot be shown to
        // miss a class-object type (`class_object_fits_through_unknown_parent`).
        let compat = compat
            || matches!(
                arg_ty,
                InferredType::Meta { class_name, .. }
                    if Self::class_object_fits_through_unknown_parent(
                        class_name,
                        expected,
                        hierarchy,
                        self.protocol_registry.as_deref(),
                    )
            );
        if !compat {
            let expected_display = expected_display.clone();
            let diag = Self::metatype_mismatch_diagnostic(
                class_object,
                expected,
                hierarchy,
                self.protocol_registry.as_deref(),
                site.mismatch_message(&expected_display, &class_object),
                format!("Expected {expected_display} (or a subclass), got {class_object}"),
                span,
            );
            self.diagnostics.push(diag);
        }
    }

    /// A union argument against the parameter type: class-object members by
    /// the slot rule, the rest by the shared union classification. One
    /// argument of [`Self::check_args_against_param_types`].
    fn check_union_arg(
        &mut self,
        site: &ArgSite<'_>,
        arg_ty: &InferredType,
        members: &[InferredType],
        expected: &InferredType,
        expected_display: &EcoString,
        hierarchy: &ClassHierarchy,
    ) {
        let ArgSite { span, .. } = *site;
        // BT-4454: class-object members are judged by the slot
        // rule, as a bare class object is above.
        if let Some(diag) = self.union_class_object_diagnostic(
            members,
            expected,
            hierarchy,
            Mode::Lenient,
            span,
            |class_object| {
                (
                    site.mismatch_message(&expected_display, &class_object),
                    format!("Expected {expected_display} (or a subclass), got {class_object}"),
                )
            },
        ) {
            self.diagnostics.push(diag);
            return;
        }
        // Check every other union member against the
        // expected type via the shared classification.
        let instance_members = Self::non_class_object_members(members);
        // D13 applies to a union argument's members too, one member at a time.
        let (compat, incompatible) = match classify_union_arg_assignable_each(
            &instance_members,
            |member| widen_symbol_literal_slots(expected, &[member]),
            &self.cx(hierarchy),
        ) {
            UnionArgCompat::AllCompatible | UnionArgCompat::Unclassifiable => return,
            UnionArgCompat::SomeIncompatible {
                compat,
                incompatible,
                ..
            } => (compat, incompatible),
        };
        // Accepted class objects are compatible members too.
        let compat = compat + (members.len() - instance_members.len());
        let union_display = arg_ty
            .display_for_diagnostic()
            .unwrap_or_else(|| EcoString::from("Dynamic"));
        let expected_display = expected_display.clone();
        let mut diag = if compat == 0 {
            Diagnostic::warning(
                site.mismatch_message(&expected_display, &union_display),
                span,
            )
            .with_hint(format!(
                "No member of {union_display} is compatible with {expected_display}"
            ))
        } else {
            let list = incompatible
                .iter()
                .map(|m| InferredType::class_name_for_diagnostic(m.as_str()))
                .collect::<Vec<_>>()
                .join(", ");
            Diagnostic::hint(
                site.mismatch_message(&expected_display, &union_display),
                span,
            )
            .with_hint(format!(
                "Some members of the union are not compatible with {expected_display}: {list}"
            ))
        };
        diag = Self::with_arg_origin_note(diag, site);
        diag = self.with_missing_protocol_methods(diag, arg_ty, expected, hierarchy);
        self.diagnostics
            .push(diag.with_category(DiagnosticCategory::Type));
    }

    /// Attaches the argument identifier's local-origin note to `diag`, when
    /// the argument is a local variable whose origin is tracked.
    fn with_arg_origin_note(diag: Diagnostic, site: &ArgSite<'_>) -> Diagnostic {
        if let (Some(exprs), Some(e)) = (site.arg_exprs, site.env)
            && let Some(Expression::Identifier(ident)) = exprs.get(site.index)
            && let Some(origin) = e.get_local_origin(&ident.name)
        {
            diag.with_note(origin.description.clone(), Some(origin.span))
        } else {
            diag
        }
    }

    /// BT-4385: when `arg` is a non-empty list literal
    /// and the parameter declared `expected_declared` takes a list with a
    /// concrete element type, the literal's elements and that element type.
    /// The argument is then judged element by element
    /// ([`Self::check_list_literal_elements`]), and the whole-argument
    /// variance check (`check_variance_for_send`) leaves it alone, so one
    /// mistake gets one warning.
    ///
    /// The declared type may be `List(E)`, an alias of it, or a union with
    /// exactly one `List` arm (`List(RegexOption) | Nil`). It is `None`, and
    /// the argument keeps the whole-argument checks, when `E` mentions:
    /// - a type param of the receiver class or a superclass (`E` on
    ///   `List>>++`, `Item` on a user `Box(Item)`), resolved to `Dynamic`
    ///   here, or a method-local type variable (`T`);
    /// - a protocol: conformance is structural, and the per-element
    ///   assignability rule is nominal (BT-4482).
    ///
    /// A cons literal (`#(a | rest)`) is judged too: each head is an
    /// element, and the tail's own element type (`E'` of its `List(E')`) is
    /// checked against `E` as one more entry.
    pub(in super::super) fn list_literal_element_expectation<'a>(
        &mut self,
        arg: &'a Expression,
        expected_declared: &DeclaredType,
        class_name: &str,
        hierarchy: &ClassHierarchy,
    ) -> Option<ListLiteralElements<'a>> {
        // `ast::normalize` (BT-4059) already peeled parens off a send argument.
        let Expression::ListLiteral { elements, tail, .. } = arg else {
            return None;
        };
        if elements.is_empty() {
            return None;
        }
        let class_type_params: type_resolver::SubstitutionMap =
            std::iter::once(EcoString::from(class_name))
                .chain(hierarchy.superclass_chain(class_name))
                .filter_map(|name| hierarchy.get_class(&name))
                .flat_map(|info| info.type_params.iter().cloned())
                .map(|param| (param, InferredType::Dynamic(DynamicReason::Unknown)))
                .collect();
        let (resolved, alias_deps) = type_resolver::resolve_declared_type_in_with_alias_deps(
            expected_declared,
            &class_type_params,
            self.protocol_registry.as_deref(),
            self.alias_registry.as_deref(),
            super::super::TypeStringContext::Declared,
            Some(hierarchy),
        );
        self.referenced_aliases.extend(alias_deps);
        let list_element = |ty: &InferredType| match ty {
            InferredType::Known {
                class_name,
                type_args,
                ..
            } if class_name == "List" && type_args.len() == 1 => Some(type_args[0].clone()),
            _ => None,
        };
        let element = match &resolved {
            InferredType::Union { members, .. } => {
                let mut arms = members.iter().filter_map(list_element);
                let first = arms.next()?;
                if arms.next().is_some() {
                    return None;
                }
                first
            }
            other => list_element(other)?,
        };
        if Self::element_type_is_unjudged(&element) {
            return None;
        }
        Some(ListLiteralElements {
            elements,
            tail: tail.as_deref(),
            element,
        })
    }

    /// Whether a declared list element type is left to the whole-argument
    /// checks ([`Self::list_literal_element_expectation`]): it is `Dynamic`,
    /// or mentions a type variable placeholder anywhere in it. A protocol
    /// element type is judged: the per-element rule checks structural
    /// conformance (BT-4482).
    fn element_type_is_unjudged(ty: &InferredType) -> bool {
        match ty {
            InferredType::Dynamic(_) | InferredType::TypeVar { .. } => true,
            InferredType::Known { type_args, .. } => {
                type_args.iter().any(Self::element_type_is_unjudged)
            }
            InferredType::Union { members, .. } => {
                members.iter().any(Self::element_type_is_unjudged)
            }
            InferredType::Shape { fields, .. } => fields
                .iter()
                .any(|f| Self::element_type_is_unjudged(&f.value)),
            // A recursive alias reference is judged (by `assignable`, which
            // unfolds it, ADR 0164 §4) unless an argument is unjudged.
            InferredType::AliasRef { args, .. } => args.iter().any(Self::element_type_is_unjudged),
            InferredType::Singleton { .. }
            | InferredType::Meta { .. }
            | InferredType::ProtocolMeta { .. }
            | InferredType::Never
            | InferredType::Negation { .. }
            | InferredType::Intersection { .. } => false,
        }
    }

    /// BT-4385: a list literal `#(...)` passed to a parameter declared
    /// `List(E)` checks each element against `E`, by the same rule as an
    /// annotated local ([`Self::detect_assignment_type_mismatch`]). The
    /// argument's own joined `List(E')` type cannot carry this: a joined
    /// element type loses which element is wrong, and the nominal argument
    /// check compares only the `List` base. Which arguments are judged, and
    /// against what, is [`Self::list_literal_element_expectation`].
    fn check_list_literal_elements(
        &mut self,
        site: &ArgSite<'_>,
        arg: &Expression,
        expected_declared: &DeclaredType,
        hierarchy: &ClassHierarchy,
    ) -> bool {
        let ArgSite {
            class_name,
            selector,
            ..
        } = *site;
        let Some(ListLiteralElements {
            elements,
            tail,
            element: element_declared,
        }) = self.list_literal_element_expectation(arg, expected_declared, class_name, hierarchy)
        else {
            return false;
        };
        let element_declared = &element_declared;
        // Each head, then the tail's element type (`E'` of its `List(E')`).
        let entries = elements
            .iter()
            .enumerate()
            .map(|(j, element)| {
                (
                    format!("Element {}", j + 1),
                    element.span(),
                    self.type_map.get(element.span()).cloned(),
                )
            })
            .chain(tail.map(|tail| {
                (
                    "Each tail element".to_string(),
                    tail.span(),
                    self.type_map.get(tail.span()).map(Self::tail_element_type),
                )
            }))
            .collect::<Vec<_>>();
        for (label, span, element_ty) in entries {
            let Some(element_ty) = element_ty else {
                continue;
            };
            let Some(mismatch) = Self::detect_assignment_type_mismatch(
                &element_ty,
                element_declared,
                &self.cx(hierarchy),
            ) else {
                continue;
            };
            let diag = if let Some(nonconformance) = &mismatch.nonconformance {
                Self::protocol_metatype_nonconformance_diagnostic(
                    &mismatch.inferred_display,
                    nonconformance,
                    span,
                )
            } else {
                Diagnostic::warning(
                    format!(
                        "{label} of {} of '{selector}' on {class_name} expects {}, got {}",
                        site.label(),
                        mismatch.declared_display,
                        mismatch.inferred_display
                    ),
                    span,
                )
                .with_category(DiagnosticCategory::Type)
                .with_hint(format!(
                    "Every element of the list must be assignable to {}",
                    mismatch.declared_display
                ))
            };
            self.diagnostics.push(diag);
        }
        true
    }

    /// BT-4090: whether `expr` contains a `self deferReply` send (descending
    /// into blocks and arguments).
    pub(super) fn contains_defer_reply_send(expr: &Expression) -> bool {
        let mut found = false;
        crate::ast_walker::walk_expression(expr, &mut |e| {
            if let Expression::MessageSend {
                receiver,
                selector: crate::ast::MessageSelector::Unary(name),
                ..
            } = e
                && name == "deferReply"
                && receiver.is_self()
            {
                found = true;
            }
        });
        found
    }

    /// Validate binary message operand types for arithmetic and string concatenation.
    ///
    /// When both receiver and argument types are known, checks that the argument type
    /// is compatible with the operator. Only emits warnings (not errors) to allow
    /// for dynamic dispatch.
    /// Returns `true` when this function has specific arithmetic/comparison/
    /// concat logic for the `(operator, receiver_ty)` shape — regardless of
    /// whether the argument turned out to be compatible (i.e. `true` even
    /// when no diagnostic was emitted). `false` means this operator/receiver
    /// combination has no bespoke check here (e.g. `String>>,`, `Integer>>**`,
    /// or any other binary selector outside +-*/ / </>/<=/>= / `++` on
    /// String) — the caller must fall back to the generic
    /// `check_argument_types` rather than treat "resolved on the
    /// receiver" as "checked".
    pub(in super::super) fn check_binary_operand_types(
        &mut self,
        receiver: &InferredType,
        operator: &str,
        arg: &InferredType,
        span: Span,
        hierarchy: &ClassHierarchy,
        arg_origin: Option<&(EcoString, Option<Span>)>,
    ) -> bool {
        // A `Known` class, an unbound type variable (hint severity: the
        // variable may be the right type at runtime), a symbol singleton (a
        // `Symbol`), or what is left of one of them, judged like it. Anything
        // else has no bespoke operand check.
        let (InferredType::Known { .. }
        | InferredType::TypeVar { .. }
        | InferredType::Negation { .. }
        | InferredType::Singleton { .. }) = arg
        else {
            return false;
        };
        let (Some(receiver_class), Some(arg_class)) =
            (receiver.selector_class(), arg.selector_class())
        else {
            return false;
        };
        let is_generic = matches!(arg.without_exclusion(), InferredType::TypeVar { .. });
        let is_numeric = |ty: &str| hierarchy.is_numeric_type(ty);
        let is_arithmetic = matches!(operator, "+" | "-" | "*" | "/");
        let is_comparison = matches!(operator, "<" | ">" | "<=" | ">=");
        let is_concat = operator == "++"
            && WellKnownClass::from_str(receiver_class) == Some(WellKnownClass::String);
        // Render `UndefinedObject` as `Nil` in user-facing messages.
        let arg_display =
            InferredType::class_name_for_diagnostic(judged_name(arg).unwrap_or_default().as_str());
        let receiver_display = InferredType::class_name_for_diagnostic(
            receiver.source_name().unwrap_or_default().as_str(),
        );

        // Comparison operators require an argument of the receiver's own kind:
        // numeric for Integer/Float, otherwise Character, String or Symbol.
        // At runtime a number receiver sends a wrong-kind argument its
        // reflected hook and raises `does_not_understand` when it has none
        // (ADR 0116 § Addendum, BT-5176); a String or Symbol receiver still
        // falls back to Erlang term order (BT-5213). Reporting the mismatch
        // here catches both before they run.
        let comparison_expectation = Self::comparison_arg_expectation(receiver_class, hierarchy);

        // Whether this call has bespoke logic for `operator` on
        // `receiver_class` — computed from the same guards each branch below
        // uses, so it stays in lockstep with what's actually checked. If a
        // new operator/receiver shape gets a branch below, its guard must be
        // added here too, or the caller will wrongly treat it as `handled`
        // and skip the generic `check_argument_types` fallback.
        let handled = (is_arithmetic && is_numeric(receiver_class))
            || is_concat
            || (is_comparison && comparison_expectation.is_some());

        // ADR 0116: an argument class that implements the reflected hook is
        // valid; the hook's parameter is checked against the receiver.
        if !is_generic
            && self.check_reflected_hook(receiver_class, operator, arg_class, span, hierarchy)
        {
            return handled;
        }
        let missing_hook_hint =
            |kind: &str| Self::missing_hook_hint(kind, operator, arg_display.as_str());

        // Arithmetic operators on numeric types require numeric arguments
        if is_arithmetic && is_numeric(receiver_class) && !is_numeric(arg_class) {
            // Use hint severity for generic type params (likely false positive)
            let message = format!(
                "`{operator}` on {receiver_display} expects a numeric argument, got {arg_display}"
            );
            let mut diag = if is_generic {
                Diagnostic::hint(message, span)
            } else {
                Diagnostic::warning(message, span)
            };
            diag = diag
                .with_category(DiagnosticCategory::Type)
                .with_hint(missing_hook_hint("Arithmetic"));
            if let Some((desc, origin_span)) = arg_origin {
                diag = diag.with_note(desc.clone(), *origin_span);
            }
            self.diagnostics.push(diag);
            return handled;
        }

        // String concatenation with ++ expects a String argument
        if is_concat
            && WellKnownClass::from_str(arg_class) != Some(WellKnownClass::String)
            && arg_class != "Symbol"
        {
            let diag = Self::concat_mismatch_diag(&arg_display, is_generic, span, arg_origin);
            self.diagnostics.push(diag);
            return handled;
        }

        // Comparison operators require an argument of the receiver's kind
        if let Some(expected) =
            comparison_expectation.filter(|e| is_comparison && !e.accepts(arg_class, hierarchy))
        {
            let expected_label = expected.label();
            let message = format!(
                "`{operator}` on {receiver_display} expects a {expected_label} argument, got {arg_display}"
            );
            let mut diag = if is_generic {
                Diagnostic::hint(message, span)
            } else {
                Diagnostic::warning(message, span)
            };
            diag = diag.with_category(DiagnosticCategory::Type).with_hint(
                if is_numeric(receiver_class) {
                    missing_hook_hint("Comparison")
                } else {
                    "Comparison operators require compatible types".to_string()
                },
            );
            if let Some((desc, origin_span)) = arg_origin {
                diag = diag.with_note(desc.clone(), *origin_span);
            }
            self.diagnostics.push(diag);
        }
        handled
    }

    /// The `++` on String argument-mismatch diagnostic (a hint for a generic
    /// argument, which is likely a false positive).
    fn concat_mismatch_diag(
        arg_display: &str,
        is_generic: bool,
        span: Span,
        arg_origin: Option<&(EcoString, Option<Span>)>,
    ) -> Diagnostic {
        let message = format!("`++` on String expects a String argument, got {arg_display}");
        let diag = if is_generic {
            Diagnostic::hint(message, span).with_hint(
                "This is likely a false positive — the generic type may be String at runtime. \
                 Use `displayString` or `@expect type` to suppress",
            )
        } else {
            Diagnostic::warning(message, span).with_hint("Convert the argument to String first")
        };
        let mut diag = diag.with_category(DiagnosticCategory::Type);
        if let Some((desc, origin_span)) = arg_origin {
            diag = diag.with_note(desc.clone(), *origin_span);
        }
        diag
    }

    /// The hint for a number-on-the-left send whose argument lacks the hook.
    fn missing_hook_hint(kind: &str, operator: &str, arg_display: &str) -> String {
        let selector =
            reflected_operator(operator).map_or("the reflected selector", |r| r.selector);
        format!(
            "{kind} `{operator}` with a non-number argument raises `does_not_understand` \
             at run time; implement `{selector}` on {arg_display} to support it"
        )
    }

    /// Checks the hook parameter against the receiver when `arg_class` declares
    /// the reflected hook for `operator`. `false` when there is no hook.
    fn check_reflected_hook(
        &mut self,
        receiver_class: &str,
        operator: &str,
        arg_class: &str,
        span: Span,
        hierarchy: &ClassHierarchy,
    ) -> bool {
        let Some(hook) = Self::reflected_hook(hierarchy, receiver_class, operator, arg_class)
        else {
            return false;
        };
        let selector = hook.selector.clone();
        self.check_argument_types(
            &EcoString::from(arg_class),
            &selector,
            &[InferredType::known(receiver_class)],
            span,
            hierarchy,
            false,
            None,
            None,
            &[],
        );
        true
    }

    /// The reflected hook (ADR 0116) a number-on-the-left binary send falls
    /// back to: the `<name>FromNumber:` method declared on the argument's
    /// class when `receiver_class` is numeric, `arg_class` is a known non-numeric
    /// class and `operator` is one of the eight reflected operators.
    pub(in super::super) fn reflected_hook<'h>(
        hierarchy: &'h ClassHierarchy,
        receiver_class: &str,
        operator: &str,
        arg_class: &str,
    ) -> Option<&'h crate::semantic_analysis::class_hierarchy::MethodInfo> {
        let reflected = reflected_operator(operator)?;
        if !hierarchy.is_numeric_type(receiver_class) || hierarchy.is_numeric_type(arg_class) {
            return None;
        }
        hierarchy.find_method(arg_class, reflected.selector)
    }

    /// Warn when an `Exception`-typed expression is compared for equality
    /// with a Symbol literal (BT-4023).
    ///
    /// The FFI boundary wraps every `{error, Reason}` in an Exception
    /// (ADR 0101), so an FFI Result's `error` is typed `Exception` and
    /// `r error =:= #closed` is always false at runtime — the raw reason is
    /// `r error reason`. Covers every equality operator
    /// ([`crate::source_analysis::is_equality_operator`]: `=:=`, `==`, `=/=`,
    /// `/=`; Beamtalk has no bare `=` or `~=`) in either operand order, for
    /// `Exception` and its subclasses. Deliberately targeted: this is not a
    /// general disjoint-type comparison lint.
    #[allow(clippy::too_many_arguments)] // two operand (expr, type) pairs + context
    pub(in super::super) fn check_exception_symbol_comparison(
        &mut self,
        operator: &str,
        receiver: &Expression,
        receiver_ty: &InferredType,
        arg: &Expression,
        arg_ty: Option<&InferredType>,
        span: Span,
        hierarchy: &ClassHierarchy,
    ) {
        let Some(negated) = equality_operator_is_negated(operator) else {
            return;
        };
        let is_exception = |ty: Option<&InferredType>| {
            matches!(ty, Some(InferredType::Known { class_name, .. })
                if hierarchy.is_subclass_of(class_name, "Exception"))
        };
        let is_symbol_literal = |e: &Expression| {
            matches!(
                e.unwrap_parens(),
                Expression::Literal(Literal::Symbol(_), _)
            )
        };

        let (exception_expr, exception_ty) =
            if is_exception(Some(receiver_ty)) && is_symbol_literal(arg) {
                (receiver, Some(receiver_ty))
            } else if is_exception(arg_ty) && is_symbol_literal(receiver) {
                (arg, arg_ty)
            } else {
                return;
            };
        // A structured Beamtalk error (an `Error` subclass, e.g. a shim's
        // `#beamtalk_error{}`) usually records no raw `reason`; its Symbol
        // tag is `kind`. Only a plain `Exception` is purely an FFI wrapper.
        let is_plain_exception = matches!(exception_ty,
            Some(InferredType::Known { class_name, .. }) if class_name.as_str() == "Exception");

        let render = |e: &Expression| crate::unparse::unparse_expression(e).to_pretty_string();
        // Appending the unary `reason` binds tighter than a binary/keyword
        // send, cascade or assignment, so those need parentheses.
        let needs_parens = match exception_expr {
            Expression::MessageSend { selector, .. } => {
                !matches!(selector, crate::ast::MessageSelector::Unary(_))
            }
            Expression::Assignment { .. } | Expression::Cascade { .. } => true,
            _ => false,
        };
        let exception_src = render(exception_expr);
        let fixed = if needs_parens {
            format!("({exception_src}) reason")
        } else {
            format!("{exception_src} reason")
        };
        let suggestion = if std::ptr::eq(exception_expr, receiver) {
            format!("{fixed} {operator} {}", render(arg))
        } else {
            format!("{} {operator} {fixed}", render(receiver))
        };
        let outcome = if negated { "true" } else { "false" };
        self.diagnostics.push(
            Diagnostic::warning(
                format!(
                    "comparing an Exception to a Symbol with `{operator}` is always {outcome}; use `{fixed}`"
                ),
                span,
            )
            .with_category(DiagnosticCategory::Type)
            .with_hint(if is_plain_exception {
                format!("did you mean `{suggestion}`?")
            } else {
                format!(
                    "did you mean `{suggestion}`? For a structured Beamtalk error, \
                     compare its `kind` instead"
                )
            }),
        );
    }

    /// The argument kind a comparison (`<` `>` `<=` `>=`) expects for `receiver_ty`.
    ///
    /// `None` when the receiver is not a primitive kind with a defined ordering
    /// (the generic argument check applies instead). `Character` is checked
    /// before the numeric case because it inherits from `Integer`.
    fn comparison_arg_expectation(
        receiver_class: &str,
        hierarchy: &ClassHierarchy,
    ) -> Option<ComparisonArgKind> {
        if receiver_class == "Character" {
            Some(ComparisonArgKind::Character)
        } else if hierarchy.is_numeric_type(receiver_class) {
            Some(ComparisonArgKind::Numeric)
        } else if WellKnownClass::from_str(receiver_class) == Some(WellKnownClass::String) {
            Some(ComparisonArgKind::String)
        } else if receiver_class == "Symbol" {
            Some(ComparisonArgKind::Symbol)
        } else {
            None
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum ComparisonArgKind {
    Numeric,
    Character,
    String,
    Symbol,
}

impl ComparisonArgKind {
    fn label(self) -> &'static str {
        match self {
            Self::Numeric => "numeric",
            Self::Character => "Character",
            Self::String => "String",
            Self::Symbol => "Symbol",
        }
    }

    fn accepts(self, arg_class: &str, hierarchy: &ClassHierarchy) -> bool {
        match self {
            Self::Numeric => hierarchy.is_numeric_type(arg_class),
            Self::Character => arg_class == "Character",
            Self::String => WellKnownClass::from_str(arg_class) == Some(WellKnownClass::String),
            Self::Symbol => arg_class == "Symbol",
        }
    }
}

/// BT-4385: a list-literal argument judged element by element — see
/// [`TypeChecker::list_literal_element_expectation`].
pub(in super::super) struct ListLiteralElements<'a> {
    /// The literal's heads.
    elements: &'a [Expression],
    /// A cons literal's tail (`rest` in `#(a | rest)`).
    tail: Option<&'a Expression>,
    /// The declared element type `E` of the parameter's `List(E)`.
    element: InferredType,
}

#[cfg(test)]
mod arg_type_message_fixture_tests {
    use super::argument_type_message;

    /// The conformance fixture the runtime's `raise_arg_type/6` is pinned to
    /// (`beamtalk_error_tests`). Reading the same file on both sides is what
    /// stops the compile-time and run-time wordings drifting (ADR 0160
    /// decision 4).
    const FIXTURE: &str = include_str!(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../../runtime/apps/beamtalk_runtime/test/fixtures/arg_type_error_conformance.json"
    ));

    #[test]
    fn arg_type_message_matches_conformance_fixture() {
        let rows: serde_json::Value = serde_json::from_str(FIXTURE).expect("fixture is JSON");
        let rows = rows.as_array().expect("fixture is a list");
        assert!(rows.len() >= 6, "the fixture lost rows");
        for row in rows {
            let text = |key: &str| {
                row[key]
                    .as_str()
                    .unwrap_or_else(|| panic!("{key} in {row}"))
            };
            let position = usize::try_from(row["argument"].as_u64().expect("argument"))
                .expect("argument fits usize");
            assert_eq!(
                argument_type_message(
                    position,
                    &text("selector"),
                    &text("class"),
                    &text("expected"),
                    &text("actual"),
                ),
                text("message"),
                "{row}"
            );
        }
    }

    #[test]
    fn the_fixture_covers_class_side_wording() {
        let rows: serde_json::Value = serde_json::from_str(FIXTURE).expect("fixture is JSON");
        assert!(
            rows.as_array()
                .expect("list")
                .iter()
                .any(|row| row["class"].as_str().is_some_and(|c| c.ends_with(" class"))),
            "a class-side method reads `on List class` (ADR 0160 decision 4)"
        );
    }
}
