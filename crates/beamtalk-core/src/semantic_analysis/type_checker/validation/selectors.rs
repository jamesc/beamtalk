// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Class-side and instance-side selector validation: whether a send resolves on its receiver, access to internal methods, and typed method/state annotation checks.
//!
//! **DDD Context:** Semantic Analysis

use std::collections::HashMap;

use crate::ast::{ConstructorSelectors, Expression, WellKnownSelector};
use crate::semantic_analysis::class_hierarchy::{ClassHierarchy, ClassInfo, DeclaredType};
use crate::semantic_analysis::receiver_knowledge;
use crate::source_analysis::{Diagnostic, DiagnosticCategory, Severity, Span};
use ecow::EcoString;

use super::super::type_resolver;
use super::super::well_known::WellKnownClass;
use super::super::{DynamicReason, InferredType, TypeChecker};
use crate::semantic_analysis::type_checker::TypeCx;

/// How a send resolves on a protocol-typed receiver — see
/// [`TypeChecker::protocol_send_resolution`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(in super::super) enum ProtocolSendResolution {
    /// One of the protocol's own (required or provided) selectors.
    Protocol,
    /// Not a protocol selector, but a method every object answers; its
    /// signature comes from `Object`'s method table.
    Object,
    /// Neither — a does-not-understand.
    Unknown,
}

impl TypeChecker {
    /// Check a class-side message send (e.g., `Counter spawn`, `Object new`).
    ///
    /// When `arg_types` is non-empty and the class has type parameters,
    /// constructor inference (ADR 0068 Phase 1c) kicks in: the type checker
    /// maps the class method's parameter types (e.g., `T`) against the concrete
    /// argument types (e.g., `Integer`) to infer the class's type arguments.
    /// Unresolved params default to `Dynamic`.
    #[allow(clippy::too_many_lines)] // one branch per receiver-knowledge shape — irreducible
    pub(in super::super) fn check_class_side_send(
        &mut self,
        class_name: &EcoString,
        self_class: &EcoString,
        selector: &str,
        span: Span,
        hierarchy: &ClassHierarchy,
        arg_types: &[InferredType],
    ) -> InferredType {
        if !hierarchy.has_class(class_name) {
            return InferredType::Dynamic(DynamicReason::Unknown);
        }

        // ADR 0071 Phase 3: E0403 — cross-package send to internal class method
        self.check_internal_method_access(class_name, selector, span, hierarchy, true);

        let cannot_construct =
            self.check_construction_leaves_internal_field(class_name, selector, span, hierarchy);

        // Check if class-side method exists (skip warning for DNU override classes)
        let has_class_method = hierarchy.find_class_method(class_name, selector).is_some();

        // Sealed value types (like Erlang) dispatch class-side messages
        // through instance dispatch. Instance-side DNU suppresses class-side
        // warnings only for sealed classes — not all classes with instance DNU,
        // which would hide valid diagnostics on normal classes. This carve-out
        // is specific to this call site (see `receiver_knowledge` doc comment
        // for why it is not folded into the shared classifier). It asks for the
        // class's own override: an inherited one (BT-6775) answers instance
        // messages, and says nothing about the class side.
        let is_sealed_with_instance_dnu = hierarchy.defines_instance_dnu_override(class_name)
            && hierarchy
                .get_class(class_name)
                .is_some_and(|info| info.is_sealed);

        // Whether the selector is absent from everything the checker can see
        // on this class object — no class method, no class-object-protocol
        // method, no implicit constructor, and no DNU override that would
        // answer it (BT-4526). Drives both the DNU below and the honest
        // `Dynamic` reason of the terminal fallback.
        let selector_absent = !has_class_method
            && !is_sealed_with_instance_dnu
            && !hierarchy.has_class_dnu_override(class_name)
            && !Self::class_chain_resolves(class_name, selector, hierarchy);

        // ADR 0100 Rule 1: the completeness-ladder classifier folds
        // in the class-side DNU override and cross-file-parent
        // suppression — only a `ClosedComplete` receiver's absent class-side
        // method is diagnosable.
        let dnu_reported = selector_absent
            && receiver_knowledge::classify_receiver(class_name, hierarchy, true)
                .is_closed_complete();
        if dnu_reported && !cannot_construct {
            self.emit_unknown_selector_warning(
                class_name,
                class_name,
                selector,
                span,
                hierarchy,
                true,
                Self::unknown_selector_severity(class_name, selector, true),
                None,
                None,
            );
        }

        // Infer return type for known factory methods
        match selector {
            // ADR 0083: a metatype receiver `Meta{C} new` infers an instance of
            // `C` (with the abstract-class guard inside
            // `infer_constructor_type`).
            _ if ConstructorSelectors::Instantiation.contains(selector) => self
                .infer_constructor_type(
                    self_class,
                    hierarchy.find_class_method(class_name, selector),
                    hierarchy,
                    selector,
                    arg_types,
                ),
            _ => {
                if let Some(method) = hierarchy.find_class_method(class_name, selector)
                    && let Some(ref ret_ty) = method.return_type
                {
                    // `Self` resolves to `self_class` (the static receiver
                    // class; the sending class for a `super` send) —
                    // with constructor inference for generic classes (ADR 0068 Phase 1c)
                    if matches!(ret_ty, DeclaredType::SelfType) {
                        return self.infer_constructor_type(
                            self_class,
                            Some(method),
                            hierarchy,
                            selector,
                            arg_types,
                        );
                    }
                    // Parse parameterised return types like
                    // `Result(List(String), Error)` into a fully-nested
                    // `Known { class_name, type_args }` so that downstream
                    // sends on the bound local resolve correctly.
                    //
                    // `Self` appearing as a (nested) type argument —
                    // e.g. `class named: -> Result(Self, Error)` on Actor —
                    // resolves to the static receiver class. This powers
                    // ADR 0079's typed-lookup API where `Counter named: #c`
                    // should infer as `Result(Counter, Error)`.
                    //
                    // Build the class-level substitution map (for generic
                    // class methods like `class wrap: v :: T -> Box(T)`)
                    // by mapping declared param types to argument types.
                    let class_subst = Self::class_method_substitution(
                        class_name,
                        hierarchy,
                        method,
                        arg_types,
                        &self.structural_cx(),
                    );
                    // Method-local type params (`inject: initial :: A
                    // into: Block(A, E, A) -> A`) bind from the arguments
                    // exactly as on the instance side (BT-4110).
                    let method_subst = Self::infer_method_local_params(
                        method,
                        arg_types,
                        &class_subst,
                        hierarchy,
                        &method.defined_in,
                        self.alias_registry.as_deref(),
                    );
                    // Self resolves to the receiver class. For a generic
                    // receiver (e.g. `Box(T)`) we thread the inferred
                    // type args through `self_type` so nested `Self` in
                    // the return type — `-> Result(Self, Error)` —
                    // resolves to `Result(Box(Integer), Error)` rather
                    // than the erased `Result(Box, Error)`. CodeRabbit
                    // on PR #2065.
                    let self_subst =
                        self.self_class_substitution(self_class, hierarchy, method, arg_types);
                    // An unbound parameter of a class that inherits `method`
                    // is unknown: the method's own names say nothing of it.
                    // The defining class's own stays named after itself, as
                    // its method bodies see it.
                    let inherited = *self_class != method.defined_in;
                    let self_type_args: Vec<InferredType> = hierarchy
                        .get_class(self_class)
                        .map(|info| {
                            info.type_params
                                .iter()
                                .map(|param| {
                                    self_subst.get(param).cloned().unwrap_or_else(|| {
                                        if inherited {
                                            InferredType::Dynamic(DynamicReason::Unknown)
                                        } else {
                                            InferredType::known(param.clone())
                                        }
                                    })
                                })
                                .collect()
                        })
                        .unwrap_or_default();
                    let self_type = if self_type_args.is_empty() {
                        InferredType::known(self_class.clone())
                    } else {
                        InferredType::Known {
                            class_name: self_class.clone(),
                            type_args: self_type_args,
                            provenance: crate::semantic_analysis::TypeProvenance::Inferred(
                                crate::source_analysis::Span::default(),
                            ),
                        }
                    };
                    // Thread `self_type` under the reserved
                    // `Self` subst key (see `resolve_declared_type`'s
                    // `SelfType` arm) so nested `Self` in the return type
                    // resolves the same way the old `self_type` parameter
                    // did.
                    return self.resolution_context(hierarchy).resolve_declared_type(
                        ret_ty,
                        &type_resolver::merge_substitutions(
                            &class_subst,
                            &method_subst,
                            Some(&self_type),
                        ),
                        self.protocol_registry.as_deref(),
                        super::super::TypeStringContext::Substitution,
                    );
                }
                // Fall back to return types inferred earlier in this pass.
                // Return the full InferredType (including type_args).
                let key = (class_name.clone(), EcoString::from(selector), true);
                if let Some(ret_ty) = self.inferred_return_for_callers(&key) {
                    return ret_ty.clone();
                }
                // When no class-side method exists, the runtime
                // dispatches the message through the class object's instance
                // chain (Class → Behaviour → Object → ProtoObject; ADR 0032
                // Phase 0 fallthrough). Mirror that here for divergent
                // selectors so a class-side `self error: "..."` carries the
                // `-> Never` annotation from `Object#error:` instead of
                // resolving to Dynamic.
                //
                // Limited to `-> Never` returns: other return types on this
                // chain (e.g. `class -> Metaclass`) involve class-aware
                // semantics that aren't modelled in the static hierarchy
                // (e.g. `Metaclass` not knowing arbitrary class-side
                // selectors), so propagating them would surface false DNUs.
                if !has_class_method
                    && let Some(method) = hierarchy.find_method("Class", selector)
                        && method.return_type.as_ref().is_some_and(|ty| {
                            matches!(ty, DeclaredType::Simple(n) if WellKnownClass::from_str(n) == Some(WellKnownClass::Never))
                        }) {
                            return InferredType::Never;
                        }
                // BT-4526: an absent selector is not an "unannotated return".
                // Where the DNU was reported it is the root cause, so the
                // result is a non-warning `DynamicReceiver` (as on the
                // instance side); where the surface is open (an unseen
                // extension might define it), say the selector is unresolved.
                InferredType::Dynamic(if dnu_reported {
                    DynamicReason::DynamicReceiver
                } else if selector_absent {
                    self.unresolved_selector_sends.insert(span);
                    DynamicReason::UnresolvedSelector
                } else {
                    DynamicReason::UnannotatedReturn
                })
            }
        }
    }

    /// Whether the receiver is a value typed `Class` or `Behaviour` (the answer
    /// of `Beamtalk classNamed:`), and some class may answer the message on its
    /// class side. That value is a class object, and which class is not known:
    /// it may be that one, or one that makes instances.
    pub(in super::super) fn some_class_may_answer(
        receiver_class: &str,
        selector: &str,
        hierarchy: &ClassHierarchy,
    ) -> bool {
        matches!(receiver_class, "Class" | "Behaviour")
            && (ConstructorSelectors::Instantiation.contains(selector)
                || (!hierarchy.resolves_selector(receiver_class, selector)
                    && hierarchy.any_class_answers(selector)))
    }

    /// Whether a class object answers `selector` without a class method of its
    /// own: through the `Class → Behaviour → Object → ProtoObject`
    /// instance-method chain, an implicit constructor, or an actor factory.
    ///
    /// At runtime, class objects dispatch through this chain (ADR 0032 Phase 0
    /// fallthrough), so the type checker must model the same path.
    ///
    /// spawn/spawnWith: are still instance methods on Actor but routed
    /// class-side by `beamtalk_class_dispatch.erl` — they need the bypass.
    /// new/new: are proper class methods on Value and found via
    /// `find_class_method` through the hierarchy, so no bypass needed.
    ///
    /// ADR 0083: `new` / `new:` are implicitly available on
    /// every *concrete* Object subclass via the runtime's class instantiation
    /// path, even when no explicit class-side `new` is declared (e.g. a
    /// `sealed typed Object subclass`), so they are not reported as DNU.
    ///
    /// Excluded:
    ///  * Abstract classes — instantiating them is a genuine error
    ///    (`infer_constructor_type` keeps the result Dynamic for them).
    ///  * Actor subclasses — they are spawned (`spawn` / `spawnWith:`), not
    ///    `new`'d. In the common case this exclusion is moot for `new`/`new:`:
    ///    actor.bt declares real `class sealed new` / `new:`, so the caller's
    ///    `has_class_method` is already `true`. It stays as defense-in-depth
    ///    for a partially-unresolved hierarchy (e.g. a cross-package actor
    ///    whose ancestor chain `find_class_method` can't see) — see
    ///    `new_on_actor_subclass_no_longer_dnu` for the still-current behavior
    ///    and `test_actor_new_error_in_standalone_method` /
    ///    `check_actor_new_usage` for the actual "use spawn" diagnostic.
    fn class_chain_resolves(
        class_name: &EcoString,
        selector: &str,
        hierarchy: &ClassHierarchy,
    ) -> bool {
        let is_factory_selector = ConstructorSelectors::ActorSpawn.contains(selector);
        let is_implicit_constructor = ConstructorSelectors::Implicit.contains(selector)
            && !hierarchy.is_abstract(class_name)
            && !hierarchy.is_actor_subclass(class_name);
        // ADR 0153 decision 7 (BT-5241): `Object` declares the instance-field
        // reflection selectors, but a class has no fields, so the runtime's
        // class-chain fallthrough refuses them for a class object. A class
        // method of that name is found by the caller's `find_class_method`.
        let is_field_reflection = WellKnownSelector::from_name(selector)
            .is_some_and(WellKnownSelector::is_field_reflection);
        (!is_field_reflection && hierarchy.resolves_selector("Class", selector))
            || is_implicit_constructor
            || (is_factory_selector && hierarchy.resolves_selector(class_name, selector))
    }

    /// The bindings of `self_class`'s own type parameters that the arguments
    /// of the class method `method` give. `method`'s parameter types name the
    /// type parameters of the class that defines it, so for an inherited
    /// method (a `super` send included) they are bound there and carried to
    /// `self_class` through its superclass type arguments, never by name alone.
    fn self_class_substitution(
        &self,
        self_class: &EcoString,
        hierarchy: &ClassHierarchy,
        method: &crate::semantic_analysis::class_hierarchy::MethodInfo,
        arg_types: &[InferredType],
    ) -> HashMap<EcoString, InferredType> {
        let declared = Self::class_method_substitution(
            &method.defined_in,
            hierarchy,
            method,
            arg_types,
            &self.structural_cx(),
        );
        if *self_class == method.defined_in {
            return declared;
        }
        let Some(info) = hierarchy.get_class(self_class) else {
            return HashMap::new();
        };
        let own: Vec<InferredType> = info
            .type_params
            .iter()
            .map(|param| InferredType::TypeVar {
                name: param.clone(),
                provenance: super::super::TypeProvenance::Inferred(Span::default()),
            })
            .collect();
        let mut subst = HashMap::new();
        for (theirs, ty) in Self::build_inherited_substitution_map(
            &self.resolution_context(hierarchy),
            hierarchy,
            self_class,
            &own,
            &method.defined_in,
        ) {
            let InferredType::TypeVar { name, .. } = ty else {
                continue;
            };
            let Some(bound) = declared.get(&theirs) else {
                continue;
            };
            // Two superclass parameters can share one of ours; when their
            // bindings differ it is unknown, whatever order they come in.
            subst
                .entry(name)
                .and_modify(|seen| {
                    if seen != bound {
                        *seen = InferredType::Dynamic(DynamicReason::Unknown);
                    }
                })
                .or_insert_with(|| bound.clone());
        }
        subst
    }

    /// Build the class-level substitution map for a class-method call.
    ///
    /// Walks the method's declared parameter types and, for each parameter
    /// whose declared type is one of the class's type parameters (e.g. `T`
    /// in `Box(T)`), records the mapping `T -> arg_type`. The resulting map
    /// is threaded into [`type_resolver::resolve_declared_type`]
    /// so the return type's references to those params resolve to the
    /// concrete inferred types.
    ///
    /// For non-generic classes (or classes with no class-method type
    /// substitution to do), the returned map is empty.
    ///
    /// **ADR 0083 Slice 2: nested element-type composition.** A
    /// class-side constructor whose parameter mentions a class type param
    /// *nested* inside a generic — e.g. `class withAll: list :: List(E) -> Self`
    /// on `Set(E)` — recovers `E` from the matching-base argument:
    /// `Set withAll: aList(Integer)` binds `E -> Integer`, so the `-> Self`
    /// return composes to `Set(Integer)` rather than the erased `Set(Dynamic)`.
    /// This mirrors the instance-side nested unification in
    /// [`super::super::TypeChecker::infer_method_local_params`] (which handles only
    /// *method-local* params); here we resolve *class-level* params on the
    /// class-side. Exact-match params are inserted directly and win: the nested
    /// helper's merge guard refuses to overwrite a `Known`/`Union` binding an
    /// exact match already set.
    ///
    /// **References:** preserve generic return types on class-method
    /// assignments, ADR 0068 Phase 1c, ADR 0083 Slice 2 (nested composition).
    fn class_method_substitution(
        class_name: &EcoString,
        hierarchy: &ClassHierarchy,
        method: &crate::semantic_analysis::class_hierarchy::MethodInfo,
        arg_types: &[InferredType],
        cx: &TypeCx<'_>,
    ) -> HashMap<EcoString, InferredType> {
        let mut subst: HashMap<EcoString, InferredType> = HashMap::new();
        let Some(class_info) = hierarchy.get_class(class_name) else {
            return subst;
        };
        if class_info.type_params.is_empty() {
            return subst;
        }
        for (param_ty_opt, arg_ty) in method.param_types.iter().zip(arg_types.iter()) {
            let Some(param_ty) = param_ty_opt else {
                continue;
            };
            // Exact match: a bare class type param (e.g. `T` in `Box(T)`).
            if let DeclaredType::Simple(name) = param_ty
                && class_info.type_params.contains(name)
            {
                subst.insert(name.clone(), arg_ty.clone());
                continue;
            }
            // ADR 0083 Slice 2: nested match — a param shaped like `List(E)`
            // where `E` is a class type param. Recover the binding from a
            // matching-base `Known` argument (e.g. `List(Integer)` ⇒
            // `E -> Integer`). Only fills params not already bound by an exact
            // match, so a direct `T` parameter still wins.
            Self::unify_nested_class_params(param_ty, arg_ty, class_info, &mut subst, cx);
        }
        subst
    }

    /// Recover class-level type-param bindings nested inside a generic parameter
    /// shape (ADR 0083 Slice 2).
    ///
    /// Given a declared parameter type like `List(E)` and an argument type like
    /// `List(Integer)`, binds `E -> Integer` when `E` is a class type param and
    /// the argument's base class matches the declared base. Recurses positionally
    /// so deeper nesting (`Pair(K, List(V))`) composes too. Merge precedence: a
    /// key already bound to a `Known`/`Union` (e.g. from an exact-match parameter)
    /// is kept and never overwritten; a key that is absent or only bound to
    /// `Dynamic` is filled in with this candidate.
    fn unify_nested_class_params(
        declared: &DeclaredType,
        arg_ty: &InferredType,
        class_info: &crate::semantic_analysis::class_hierarchy::ClassInfo,
        subst: &mut HashMap<EcoString, InferredType>,
        cx: &TypeCx<'_>,
    ) {
        let DeclaredType::Generic {
            base: declared_base,
            parameters: declared_params,
        } = declared
        else {
            return;
        };
        // Strip a nilable union (`List(String) | Nil`) to its non-nil member so
        // the optional-collection shape still composes.
        let stripped;
        let effective_arg = if matches!(arg_ty, InferredType::Union { .. }) {
            stripped = super::super::TypeChecker::non_nil_type(arg_ty, cx);
            &stripped
        } else {
            arg_ty
        }
        .without_exclusion();
        let InferredType::Known {
            class_name: arg_class,
            type_args,
            ..
        } = effective_arg
        else {
            return;
        };
        if arg_class != declared_base || type_args.is_empty() {
            return;
        }
        for (declared_param, actual) in declared_params.iter().zip(type_args.iter()) {
            // A slot is a class type parameter only when it is a bare name.
            if let DeclaredType::Simple(decl_eco) = declared_param
                && class_info.type_params.contains(decl_eco)
            {
                let decl_eco = decl_eco.clone();
                // Don't clobber an existing binding; don't downgrade to Dynamic.
                match subst.get(&decl_eco) {
                    Some(
                        InferredType::Known { .. }
                        | InferredType::TypeVar { .. }
                        | InferredType::Negation { .. }
                        | InferredType::Union { .. },
                    ) => {}
                    _ => {
                        subst.insert(decl_eco, actual.clone());
                    }
                }
            } else {
                // Recurse into deeper nesting (`Pair(K, List(V))`).
                Self::unify_nested_class_params(declared_param, actual, class_info, subst, cx);
            }
        }
    }

    /// Infer the constructor return type for a generic class (ADR 0068 Phase 1c).
    ///
    /// Given a class method call like `GenResult ok: 42`, maps the method's
    /// parameter types (e.g., `T`) against the concrete argument types (e.g.,
    /// `Integer`) to produce `GenResult(Integer, Dynamic)`.
    ///
    /// For non-generic classes, returns `Known(class_name)` with no type args.
    ///
    /// **ADR 0083 abstract-class guard:** `new` / `new:` on an *abstract*
    /// class (e.g. `Collection`, `Behaviour`) must NOT be blessed as a concrete
    /// instance — at runtime instantiating an abstract class is an error, and a
    /// metatype value of an abstract class flowing into `new` (e.g. a
    /// `Behaviour`-typed reflection result, whose instance type is statically
    /// unknown) would otherwise produce a misleadingly-precise type. For these
    /// constructor selectors we fall back to `Dynamic` so downstream sends are
    /// not checked against the abstract class's instance protocol.
    fn infer_constructor_type(
        &self,
        class_name: &EcoString,
        method: Option<&crate::semantic_analysis::class_hierarchy::MethodInfo>,
        hierarchy: &ClassHierarchy,
        selector: &str,
        arg_types: &[InferredType],
    ) -> InferredType {
        // ADR 0083: guard abstract-class instantiation. `new`/`new:`
        // on an abstract class does not yield a concrete instance.
        if ConstructorSelectors::Implicit.contains(selector) && hierarchy.is_abstract(class_name) {
            return InferredType::Dynamic(DynamicReason::Unknown);
        }

        let Some(class_info) = hierarchy.get_class(class_name) else {
            return InferredType::known(class_name.clone());
        };

        // Non-generic class — no type args to infer
        if class_info.type_params.is_empty() {
            return InferredType::known(class_name.clone());
        }

        // Build inference map from class method param types → argument types
        // (shared with non-`Self` returns via `class_method_substitution`).
        let mut inferred = if let Some(method) = method {
            self.self_class_substitution(class_name, hierarchy, method, arg_types)
        } else {
            HashMap::new()
        };

        // Build type_args in class param order, defaulting unresolved to Dynamic
        let type_args: Vec<InferredType> = class_info
            .type_params
            .iter()
            .map(|p| {
                inferred
                    .remove(p)
                    .unwrap_or(InferredType::Dynamic(DynamicReason::Unknown))
            })
            .collect();

        InferredType::Known {
            class_name: class_name.clone(),
            type_args,
            provenance: super::super::TypeProvenance::Inferred(Span::default()),
        }
    }

    /// How an instance-side send of `selector` resolves on a receiver typed
    /// as protocol `name`, or `None` when `name` is not a registered
    /// protocol (a hierarchy class — including the LSP's synthetic protocol
    /// entries, which inherit `Object` already — or an unknown name).
    ///
    /// A protocol-typed value is still an object (BT-4594): the protocol's
    /// own selectors (required ∪ provided) win, then
    /// the methods every object answers (`Object`/`ProtoObject`). This is
    /// the one rule both DNU validation ([`Self::check_instance_selector`])
    /// and inference (the `Known` and union receiver paths) read, so they
    /// cannot disagree about which selectors a protocol receiver
    /// understands. An `Object` method's return type comes from `Object`'s
    /// method table; a send of the protocol's own selector still infers
    /// `Dynamic` on both paths.
    pub(in super::super) fn protocol_send_resolution(
        &self,
        name: &str,
        selector: &str,
        hierarchy: &ClassHierarchy,
    ) -> Option<ProtocolSendResolution> {
        // The language service registers every protocol as a stand-in class
        // (`register_protocol_classes`); `beamtalk build` has none. A stand-in
        // is still a protocol here, so the editor resolves sends exactly as
        // the build does (BT-6546).
        if hierarchy.has_class(name) && !hierarchy.is_protocol_class(name) {
            return None;
        }
        let registry = self.protocol_registry.as_deref()?;
        let info = registry.get(name)?;
        Some(
            if info
                .conformance_selectors()
                .iter()
                .any(|s| s.as_str() == selector)
            {
                ProtocolSendResolution::Protocol
            } else if hierarchy.resolves_selector(WellKnownClass::Object.as_str(), selector) {
                ProtocolSendResolution::Object
            } else {
                ProtocolSendResolution::Unknown
            },
        )
    }

    /// Check if an instance-side selector is valid for a known class.
    pub(in super::super) fn check_instance_selector(
        &mut self,
        receiver_ty: &InferredType,
        class_name: &EcoString,
        selector: &str,
        span: Span,
        hierarchy: &ClassHierarchy,
    ) {
        // A singleton type (`#text`) is a subtype of `Symbol` but is not
        // itself a class in the hierarchy. Resolve its selectors through
        // `Symbol`'s protocol so DNU validation still applies — narrowing a getter
        // from `Symbol` to a singleton (e.g. `#text | #json`, then a single
        // member) would otherwise silently drop the selector checking it had.
        // Mirrors the singleton-union inference handling.
        //
        // `effective_class` is what we resolve selectors/suggestions
        // against (`Symbol` for a singleton); `class_name` stays the type the user
        // wrote so DNU messages name the singleton (e.g. `#infinity`) rather than
        // `Symbol`.
        let symbol: EcoString;
        let effective_class: &EcoString = if matches!(receiver_ty, InferredType::Singleton { .. }) {
            symbol = EcoString::from("Symbol");
            &symbol
        } else {
            class_name
        };
        if !hierarchy.has_class(effective_class) || hierarchy.is_protocol_class(effective_class) {
            // A protocol-typed receiver (a `:: P` annotation, or
            // `respondsTo:` narrowing) answers its protocol's selectors and
            // every `Object` method; anything else is a DNU (BT-4594).
            if self.protocol_send_resolution(effective_class, selector, hierarchy)
                == Some(ProtocolSendResolution::Unknown)
            {
                self.emit_unknown_selector_warning(
                    class_name,
                    effective_class,
                    selector,
                    span,
                    hierarchy,
                    false,
                    Severity::Hint,
                    None,
                    None,
                );
            }
            return;
        }

        // ADR 0071 Phase 3: E0403 — cross-package send to internal method
        self.check_internal_method_access(effective_class, selector, span, hierarchy, false);

        // ADR 0100 Rule 1: suppress unless the checker's knowledge
        // of the receiver's method surface is closed and complete (folds in
        // the instance-side DNU override and cross-file-parent checks).
        if !receiver_knowledge::classify_receiver(effective_class, hierarchy, false)
            .is_closed_complete()
            || Self::some_class_may_answer(effective_class, selector, hierarchy)
        {
            return;
        }

        if !hierarchy.resolves_selector(effective_class, selector) {
            // Nothing checks that an Erlang function keeps to its `-spec`.
            let certain = !matches!(
                receiver_ty.provenance(),
                Some(super::super::TypeProvenance::Extracted)
            );
            self.emit_unknown_selector_warning(
                class_name,
                effective_class,
                selector,
                span,
                hierarchy,
                false,
                Self::unknown_selector_severity(effective_class, selector, certain),
                None,
                None,
            );
        }
    }

    /// ADR 0071 Phase 3: E0403 — cross-package send to internal method.
    ///
    /// When the receiver type is known and the target method is `internal` to
    /// another package, emit a hard error. Skipped when no current package is
    /// set (REPL, single-file scripts) or when sending to a method in the
    /// same package.
    pub(in super::super) fn check_internal_method_access(
        &mut self,
        class_name: &EcoString,
        selector: &str,
        span: Span,
        hierarchy: &ClassHierarchy,
        is_class_side: bool,
    ) {
        let found =
            self.internal_method_access(class_name, selector, span, hierarchy, is_class_side, "");
        self.diagnostics.extend(found);
    }

    /// E0403 for a send to a union (BT-7395): one of the values it stands for
    /// answers with a method that is internal to another package. One finding per
    /// send, which names the class of the first such member. A member whose class
    /// isn't known is not checked, as when it is the whole receiver, and `nil` is
    /// skipped, as for a does-not-understand.
    ///
    /// A send that creates an instance through a class object in the union is
    /// judged by the rules for internal fields (E0404) as well.
    pub(in super::super) fn check_union_internal_access(
        &mut self,
        members: &[InferredType],
        selector: &str,
        arguments: &[Expression],
        span: Span,
        hierarchy: &ClassHierarchy,
    ) {
        if let Some(found) = members
            .iter()
            .find_map(|m| self.union_member_internal_access(m, selector, span, hierarchy))
        {
            self.diagnostics.push(found);
            return;
        }
        let before = self.diagnostics.len();
        for class_name in members.iter().filter_map(InferredType::as_meta) {
            self.check_construction_names_internal_field(
                class_name, selector, arguments, hierarchy,
            );
            self.check_construction_leaves_internal_field(class_name, selector, span, hierarchy);
            if self.diagnostics.len() > before {
                return;
            }
        }
    }

    fn union_member_internal_access(
        &self,
        member: &InferredType,
        selector: &str,
        span: Span,
        hierarchy: &ClassHierarchy,
    ) -> Option<Diagnostic> {
        let (class_name, is_class_side) = match member.without_exclusion() {
            InferredType::Known { class_name, .. }
                if !hierarchy.is_protocol_class(class_name)
                    && !WellKnownClass::from_str(class_name)
                        .is_some_and(WellKnownClass::is_nil_class) =>
            {
                (class_name.clone(), false)
            }
            InferredType::Singleton { .. } => ("Symbol".into(), false),
            InferredType::Meta { class_name, .. } => (class_name.clone(), true),
            InferredType::Intersection { members, .. } => {
                return members
                    .iter()
                    .find_map(|m| self.union_member_internal_access(m, selector, span, hierarchy));
            }
            _ => return None,
        };
        let side = if is_class_side { " class" } else { "" };
        let of_class = format!(" of '{class_name}{side}'");
        self.internal_method_access(
            &class_name,
            selector,
            span,
            hierarchy,
            is_class_side,
            &of_class,
        )
    }

    /// The E0403 for a send of `selector` to `class_name`, if its method is
    /// internal to another package. `of_class` follows the method's name.
    fn internal_method_access(
        &self,
        class_name: &EcoString,
        selector: &str,
        span: Span,
        hierarchy: &ClassHierarchy,
        is_class_side: bool,
        of_class: &str,
    ) -> Option<Diagnostic> {
        let caller_package = self.current_package.as_ref()?;

        let method = if is_class_side {
            hierarchy.find_class_method(class_name, selector)
        } else {
            hierarchy.find_method(class_name, selector)
        }?;

        if !method.is_internal {
            return None;
        }

        // Without the package of the class that defines the method, there is
        // nothing to enforce.
        let method_package = hierarchy
            .get_class(&method.defined_in)
            .and_then(|c| c.package.as_ref())?;

        // Same package — access is allowed
        if caller_package == method_package {
            return None;
        }

        let message: EcoString = format!(
            "Method '{selector}'{of_class} is internal to package '{method_package}' and cannot be called from '{caller_package}'"
        )
        .into();
        let defined_in = &method.defined_in;
        let owner = hierarchy.get_class(defined_in);
        let hint = match owner.and_then(|o| o.internal_field_named_by(selector, is_class_side)) {
            None => format!("'{selector}' is declared 'internal' in '{defined_in}'"),
            Some(field) => {
                let public = owner
                    .filter(|_| is_class_side)
                    .and_then(ClassInfo::public_constructor_selector)
                    .filter(|public| hierarchy.find_class_method(class_name, public).is_some())
                    .map_or_else(String::new, |public| format!(". Use '{public}' instead"));
                format!("The field '{field}' is declared 'internal' in '{defined_in}'{public}")
            }
        };
        Some(
            Diagnostic::error(message, span)
                .with_hint(hint)
                .with_category(DiagnosticCategory::Visibility),
        )
    }

    /// Check that methods in typed classes have proper type annotations.
    pub(in super::super) fn check_typed_method_annotations(
        &mut self,
        method: &crate::ast::MethodDefinition,
        class_name: &EcoString,
    ) {
        // Skip primitive/intrinsic methods — their types are runtime-defined
        if method
            .body
            .iter()
            .any(|s| matches!(s.expression, Expression::Primitive { .. }))
        {
            return;
        }

        let selector = method.selector.name();

        // Check each parameter for missing type annotation
        for param in &method.parameters {
            if param.type_annotation.is_none() {
                self.diagnostics.push(
                    Diagnostic::warning(
                        format!(
                            "Missing type annotation for parameter `{}` in typed class `{class_name}` (method `{selector}`)",
                            param.name.name
                        ),
                        param.name.span,
                    )
                    .with_hint(format!("Add a type annotation: `{} :: Type`", param.name.name))
                    .with_category(DiagnosticCategory::TypeAnnotation),
                );
            }
        }

        // Check for missing return type
        if method.return_type.is_none() {
            self.diagnostics.push(
                Diagnostic::warning(
                    format!(
                        "Missing return type annotation in typed class `{class_name}` (method `{selector}`)"
                    ),
                    method.span,
                )
                .with_hint(format!("Add a return type: `{selector} -> ReturnType =>`"))
                .with_category(DiagnosticCategory::TypeAnnotation),
            );
        }
    }

    /// Check that state fields in typed classes have type annotations.
    pub(in super::super) fn check_typed_state_annotations(
        &mut self,
        state: &[crate::ast::StateDeclaration],
        class_name: &EcoString,
    ) {
        for field in state {
            if field.type_annotation.is_none() {
                self.diagnostics.push(
                    Diagnostic::warning(
                        format!(
                            "Missing type annotation for state field `{}` in typed class `{class_name}`",
                            field.name.name
                        ),
                        field.name.span,
                    )
                    .with_hint(format!("Add a type annotation: `{} :: Type = defaultValue`", field.name.name))
                    .with_category(DiagnosticCategory::TypeAnnotation),
                );
            }
        }
    }
}
