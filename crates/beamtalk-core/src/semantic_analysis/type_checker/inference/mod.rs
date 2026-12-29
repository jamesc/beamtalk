// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Type inference — walking the AST to determine expression types.
//!
//! **DDD Context:** Semantic Analysis
//!
//! This module (split by expression/concern into its `literals`,
//! `assignment`, `cascade`, `send`, `blocks`, `generics`, and `flow`
//! submodules) contains the core inference entry points of [`TypeChecker`]:
//! - Module-level type checking orchestration ([`TypeChecker::check_module`])
//! - The `infer_expr` dispatch skeleton — one match arm per [`Expression`]
//!   variant, delegating the larger ones to a submodule
//! - Shared context: [`TypeStringContext`], [`TypeChecker::set_param_types`]
//!
//! Dependency direction is one-way: this module (and everything under it)
//! calls into `validation/`/`protocol.rs` to render diagnostics
//! (`check_argument_types`, `check_instance_selector`, …), never the other
//! way around. State-field default values are the one place validation
//! needs an inferred type it didn't compute itself; rather than calling
//! back into `infer_expr` (which would make the dependency cyclic),
//! `check_module` infers each default value once here and caches the
//! result in `TypeChecker::state_default_types` (BT-3481) for
//! `validation/`/`protocol.rs` to read.

use crate::ast::{Expression, ExpressionStatement, Module, TypeAnnotation};
use crate::semantic_analysis::class_hierarchy::ClassHierarchy;
use crate::semantic_analysis::type_checker::diagnostic_facts::DynamicInTypedClass;
use crate::semantic_analysis::type_checker::narrowing::extract::extract_variable_name;
use crate::semantic_analysis::type_checker::type_resolver;
use crate::semantic_analysis::type_checker::validation::ReturnSite;
use crate::semantic_analysis::type_checker::well_known::WellKnownClass;
use crate::semantic_analysis::type_checker::{CollectedReturn, CollectedReturnKind};
use crate::semantic_analysis::type_checker::{
    DynamicReason, EnvKey, InferredType, TypeChecker, TypeEnv,
};
use ecow::EcoString;

mod assignment;
pub(super) mod block_outer_writes;
pub(super) mod blocks;
mod cascade;
mod flow;
pub(in crate::semantic_analysis::type_checker) mod generics;
mod literals;
mod loop_head;
mod send;

pub use cascade::cascade_drops_update;

/// How [`type_resolver::resolve_declared_type`] treats constructs that
/// only make sense in a particular resolution setting.
///
/// `Substitution` collapses an unresolved bare type param (`T`) to `Dynamic`
/// and stamps `Substituted` provenance on parsed generics.
/// `Declared` keeps a bare single-letter name as a nominal class — its
/// callers guard with `is_generic_type_param` themselves — and stamps
/// `Declared` provenance. `Extracted` is `Declared`'s sibling for types that
/// came from an Erlang `-spec` rather than Beamtalk source text — same
/// keyword/alias/generic handling, but stamps `Extracted` provenance instead
/// (folds `native_types::map_type_name`'s parsing into this same
/// resolver rather than reimplementing it).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum TypeStringContext {
    /// Resolving a declared signature/field type string as-is.
    Declared,
    /// Resolving a return type while substituting generic params at a send.
    Substitution,
    /// Resolving a type name string auto-extracted from `.beam` abstract
    /// code (ADR 0075) via the Erlang-FFI spec-reader protocol.
    Extracted,
}

impl TypeChecker {
    /// Checks types in a module using the class hierarchy for method resolution.
    ///
    /// Method bodies are processed first so that inferred return types are
    /// available when type-checking top-level expressions. This
    /// enables single-pass chain resolution: the `TypeChecker` consults its own
    /// `method_return_types` map when the hierarchy has no explicit annotation.
    ///
    /// Checks the operand-normalised tree (BT-4238,
    /// [`normalised`](crate::ast::normalize::normalised)) whatever `module`
    /// is: a raw parse from the language service checks exactly like the
    /// module `analyse_full` hands in, so `(e) foo` types as `e foo` and the
    /// [`TypeMap`](super::TypeMap) has no entry for a removed wrapper's span.
    pub fn check_module(&mut self, module: &Module, hierarchy: &ClassHierarchy) {
        self.check_normalised_module(
            &crate::ast::normalize::NormalisedModule::new(module),
            hierarchy,
        );
    }

    /// [`Self::check_module`] on a module whose send operands are already
    /// normalised.
    pub(in crate::semantic_analysis::type_checker) fn check_normalised_module(
        &mut self,
        module: &crate::ast::normalize::NormalisedModule<'_>,
        hierarchy: &ClassHierarchy,
    ) {
        let module: &Module = module;
        self.module_bare_generics = super::bare_generic::index_module(module, hierarchy);
        // Test-only instrumentation — see `CHECK_MODULE_CALL_COUNT`'s doc.
        #[cfg(any(test, feature = "test"))]
        super::CHECK_MODULE_CALL_COUNT.with(|c| c.set(c.get() + 1));

        // `Self(T)` is only a return type, on a generic class, with one
        // argument per type parameter.
        self.check_self_applied_in_module(module, hierarchy);

        let mut env = TypeEnv::new();

        // Check method bodies inside class definitions first, so that inferred
        // return types are available for chain resolution in top-level code.
        for class in &module.classes {
            let is_abstract = class.is_abstract || hierarchy.is_abstract(&class.name.name);

            // Determine if this class requires type annotations (typed modifier or inherited)
            let is_typed = hierarchy.is_typed(&class.name.name);

            if is_typed {
                self.check_typed_state_annotations(&class.state, &class.name.name);
                // Enable Dynamic inference warnings for typed classes
                self.typed_class_context = Some(class.name.name.clone());
            }

            // Instance methods of a class codegen compiles as a value type
            // lower through the value-type body path (BT-4235).
            let value_type_body = !hierarchy.compiles_as_actor(class);
            for method in &class.methods {
                self.check_method_body(
                    method,
                    &class.name.name,
                    false, // instance method
                    is_abstract,
                    is_typed,
                    true, // check override compatibility against the instance-side parent
                    true,
                    value_type_body,
                    hierarchy,
                );
            }
            for method in &class.class_methods {
                self.check_method_body(
                    method,
                    &class.name.name,
                    true, // class method
                    is_abstract,
                    is_typed,
                    true, // class-side overrides are checked against class-side parents (BT-5026)
                    true,
                    false, // class methods never lower through the value-type body path
                    hierarchy,
                );
            }

            // BT-4243: a `native:` Object's `self delegate` methods pass their
            // parameters through the stock-mode FFI boundary, like inline FFI
            // (ADR 0101). A `native:` Actor delegates through
            // `gen_server:call` to the module's own callbacks instead, so it
            // is not covered.
            if let Some(backing) = class.backing_module.as_ref()
                && !hierarchy.is_actor_subclass(&class.name.name)
            {
                for (method, is_class_method) in class
                    .methods
                    .iter()
                    .map(|m| (m, false))
                    .chain(class.class_methods.iter().map(|m| (m, true)))
                {
                    self.check_native_delegate_nested_string_params(
                        backing.name.as_str(),
                        method,
                        is_class_method,
                        hierarchy,
                    );
                }
            }

            // Infer state field default-value types once, before validating
            // them — see `state_default_types`'s doc on `TypeChecker` (BT-3481).
            self.infer_state_default_types(class, hierarchy);

            // Check state default values match declared types
            self.check_state_defaults(class, hierarchy);

            // Uninitialized state is not warned about — a type annotation
            // replaces the need for a default value.

            // Clear typed class context after processing all methods
            self.typed_class_context = None;
        }

        // Check standalone method definitions (Tonel-style: `Counter >> increment => ...`)
        for standalone in &module.method_definitions {
            let class_name = &standalone.class_name.name;
            let is_abstract = hierarchy.is_abstract(class_name);
            let is_typed = hierarchy.is_typed(class_name);

            if is_typed {
                self.typed_class_context = Some(class_name.clone());
            }

            // Standalone (Tonel-style) method definitions never run the
            // typed-annotation check here — `is_typed` above only feeds
            // `typed_class_context` (the Dynamic-in-typed-class warning) for
            // this call site, not `check_typed_method_annotations`.
            // `check_native_delegate_nested_string_params` is not run either,
            // on purpose (BT-4923): a same-file extension is folded into the
            // class body (so the inline loop above reports it), and a
            // cross-file one is compiled as a foreign extension fun whose
            // `self delegate` is a plain send, not a call through the
            // class's backing module, so the "reach <module>:<fun>/n as
            // tagged Strings" hint would be false.
            // `check_override_param_compatibility` is likewise never run for
            // standalone definitions. `check_override_return_compatibility`
            // is: protocol conformance leaves inherited-widening mismatches to
            // it, so an extension override must be checked too (BT-4175).
            self.check_override_return_compatibility(
                &standalone.method,
                class_name,
                standalone.is_class_method,
                hierarchy,
            );
            // An instance-side extension lowers through the value-type body
            // path unless its target is an actor — codegen's rule (BT-4235).
            let value_type_body =
                !standalone.is_class_method && !hierarchy.extension_target_is_actor(class_name);
            self.check_method_body(
                &standalone.method,
                class_name,
                standalone.is_class_method,
                is_abstract,
                is_typed,
                false,
                false,
                value_type_body,
                hierarchy,
            );

            self.typed_class_context = None;
        }

        // Check top-level expressions last — method return types are now available.
        self.block_written_locals =
            super::binary_string_compare::block_written_locals(&module.expressions);
        self.collected_returns.clear();
        self.clear_loop_head_tables();
        let outer_off = std::mem::replace(
            &mut self.discarded_update_off,
            self.skip_module_expression_lint,
        );
        self.infer_stmts(&module.expressions, hierarchy, &mut env, false);
        self.discarded_update_off = outer_off;
    }

    /// Infers each state field's default-value expression type and caches it
    /// in `self.state_default_types`, keyed by `(class name, field name)`
    /// (BT-3481).
    ///
    /// Only infers fields that declare *both* a type annotation and a
    /// default value — `validation/construction.rs::check_state_defaults` and
    /// `protocol.rs::check_state_variance` (this map's only two readers)
    /// both require both to be present before they look anything up, so a
    /// field missing either would never be read back and inferring it here
    /// would be wasted work — and could surface diagnostics (e.g. an
    /// unknown selector inside the default expression) that no code path
    /// previously observed for that field.
    ///
    /// Called once per class from [`Self::check_module`], immediately before
    /// `check_state_defaults` (Phase 1) — strictly before
    /// `check_module_with_protocols_and_aliases`'s Phase 2f
    /// `check_generic_variance_in_module` pass, which reads the same
    /// entries via `check_state_variance` instead of re-inferring them.
    fn infer_state_default_types(
        &mut self,
        class: &crate::ast::ClassDefinition,
        hierarchy: &ClassHierarchy,
    ) {
        for decl in &class.state {
            if decl.type_annotation.is_none() {
                continue;
            }
            let Some(ref default_value) = decl.default_value else {
                continue;
            };
            let mut env = TypeEnv::new();
            env.set_local("self", InferredType::known(class.name.name.clone()));
            let inferred = self.infer_expr(default_value, hierarchy, &mut env, false);
            self.state_default_types
                .insert((class.name.name.clone(), decl.name.name.clone()), inferred);
        }
    }

    /// Type-checks one method body and records its inferred return type —
    /// the shared implementation behind `check_module`'s three call sites
    /// (instance methods, class methods, and standalone Tonel-style
    /// definitions), previously near-identical loop bodies.
    ///
    /// `is_class_method` sets the method's `TypeEnv::in_class_method` flag
    /// and selects which half of the `(class, selector, is_class_method)`
    /// key the inferred return type is cached under.
    /// `check_override` gates the override-compatibility check (a class-side
    /// method is judged against the class-side method it overrides, BT-5026;
    /// a standalone definition runs only the return-type half, from its own
    /// call site). `check_typed_annotations`
    /// gates the typed-class annotation check independently of `is_typed`
    /// (standalone definitions never ran it, even when `is_typed` was true
    /// for `typed_class_context` purposes — preserved verbatim for
    /// diagnostic parity). `value_type_body` says the body lowers through
    /// codegen's value-type path (an instance method of a class for which
    /// [`ClassHierarchy::compiles_as_actor`] is `false`, or an instance-side
    /// extension for which [`ClassHierarchy::extension_target_is_actor`] is
    /// `false`), where a trailing `self.x := v` answers the updated `self`
    /// (BT-4235).
    #[allow(clippy::too_many_arguments)] // one flag per axis the 3 call sites differ on
    #[allow(clippy::fn_params_excessive_bools)] // each bool is an independent, named axis
    fn check_method_body(
        &mut self,
        method: &crate::ast::MethodDefinition,
        class_name: &EcoString,
        is_class_method: bool,
        is_abstract: bool,
        is_typed: bool,
        check_override: bool,
        check_typed_annotations: bool,
        value_type_body: bool,
        hierarchy: &ClassHierarchy,
    ) {
        let diagnostics_before = self.diagnostics.len();
        let outer_value_type_body =
            std::mem::replace(&mut self.in_value_type_body, value_type_body);
        self.check_method_body_inner(
            method,
            class_name,
            is_class_method,
            is_abstract,
            is_typed,
            check_override,
            check_typed_annotations,
            value_type_body,
            hierarchy,
        );
        self.in_value_type_body = outer_value_type_body;
        self.attribute_provision_diagnostics(
            method,
            class_name,
            is_class_method,
            diagnostics_before,
            hierarchy,
        );
    }

    /// ADR 0127 §3 ("Source locations"): a diagnostic raised while checking a
    /// flattened trait provision has a span in the *protocol's* file, so tag
    /// everything `check_method_body_inner` just pushed with the protocol and
    /// the using class. Reporters render the tagged diagnostic against the
    /// protocol's source and collapse the per-user copies
    /// ([`crate::source_analysis::merge_provision_diagnostics`]).
    fn attribute_provision_diagnostics(
        &mut self,
        method: &crate::ast::MethodDefinition,
        class_name: &EcoString,
        is_class_method: bool,
        diagnostics_before: usize,
        hierarchy: &ClassHierarchy,
    ) {
        if is_class_method || self.diagnostics.len() == diagnostics_before {
            return;
        }
        let selector = method.selector.name();
        let Some(protocol) = hierarchy.provision_of(class_name, &selector) else {
            return;
        };
        for diagnostic in &mut self.diagnostics[diagnostics_before..] {
            if diagnostic.provision.is_none() {
                diagnostic.set_provision_origin(protocol.clone(), class_name.clone());
            }
        }
    }

    #[allow(clippy::too_many_arguments)] // mirrors `check_method_body`
    #[allow(clippy::too_many_lines)] // BT-5292: early-`^` loop
    #[allow(clippy::fn_params_excessive_bools)] // mirrors `check_method_body`
    fn check_method_body_inner(
        &mut self,
        method: &crate::ast::MethodDefinition,
        class_name: &EcoString,
        is_class_method: bool,
        is_abstract: bool,
        is_typed: bool,
        check_override: bool,
        check_typed_annotations: bool,
        value_type_body: bool,
        hierarchy: &ClassHierarchy,
    ) {
        let mut method_env = TypeEnv::new();
        method_env.in_class_method = is_class_method;
        let receiver_type = type_resolver::receiver_type_for_class(class_name, hierarchy);
        method_env.set_local("self", receiver_type.clone());
        // Constructed inline rather than via `self.resolution_context()`:
        // this call site also needs `self.protocol_registry` at the same
        // time, and a disjoint field borrow (this) composes with that
        // sibling borrow in one expression where a method call (opaque to
        // the borrow checker) would not — see `resolution_context`'s doc.
        let mut ctx = type_resolver::ResolutionContext::new(
            self.alias_registry.as_deref(),
            &self.referenced_aliases,
            Some(hierarchy),
        );
        Self::set_param_types(
            &mut method_env,
            &method.parameters,
            self.protocol_registry.as_deref(),
            &mut ctx,
        );
        Self::mark_bare_generic_params(&method.parameters, &mut method_env, hierarchy);
        self.stash_return_position_block_pushdown(method, hierarchy);
        self.block_written_locals =
            super::binary_string_compare::block_written_locals(&method.body);
        self.collected_returns.clear();
        self.clear_loop_head_tables();
        let body_type = self.infer_stmts(&method.body, hierarchy, &mut method_env, is_abstract);
        let collected_returns = std::mem::take(&mut self.collected_returns);
        // BT-4235: on the value-type body path a trailing `self.x := v` answers
        // the updated `self` (BT-833), with or without statement-level
        // parentheses (BT-4092), not `v`. A body that already diverged keeps
        // its `Never`.
        let body_type = if value_type_body
            && !matches!(body_type, InferredType::Never)
            && crate::semantic_analysis::block_facts::ends_with_self_field_write(&method.body)
        {
            receiver_type
        } else {
            body_type
        };
        let tail_returned = self.tail_match_return_types(&method.body);
        let body_type = if tail_returned.is_empty() {
            body_type
        } else {
            let mut all = vec![body_type];
            all.extend(tail_returned.iter().cloned());
            InferredType::union_of(&all)
        };
        let body_type =
            self.resolve_self_delegate_return_type(method, body_type, class_name, hierarchy);
        // BT-7404: with no declared type, the method answers what its `^`s
        // answer as well as what its last expression does. BT-6660: a tail that
        // never answers (`[... ^x] repeat`, `self error:`) adds nothing, so the
        // method is `Never` only when there is no `^`.
        let body_type = if method.return_type.is_none() && !collected_returns.is_empty() {
            let mut answers = vec![body_type];
            answers.extend(
                collected_returns
                    .iter()
                    .map(|returned| match &returned.kind {
                        CollectedReturnKind::Value(ty)
                        | CollectedReturnKind::ResultErrorVariant(ty) => ty.clone(),
                    }),
            );
            Self::join_branch_arms(&answers)
        } else {
            body_type
        };
        let diagnostics_before_tail = self.diagnostics.len();
        self.check_return_type(method, &body_type, class_name, hierarchy, ReturnSite::Tail);
        let tail_reported = self.diagnostics.len() > diagnostics_before_tail;
        // BT-5283: every other `^` (early return, non-local return in a block,
        // match arm) answers the method too, so each distinct type is checked
        // against the declared return type on its own — not unioned into the
        // tail type, which would route the tail through the typed-class-only
        // union check and hide a mismatch it reports today. `Dynamic` is
        // skipped (an untyped `^x` says nothing); only a declared return type
        // is checked, so an undeclared method's inferred type is unchanged.
        if method.return_type.is_some() {
            let mut seen: Vec<InferredType> = tail_returned;
            // A body that ends in `^expr` is already checked as the body type.
            seen.push(body_type.clone());
            // BT-5292: when the union tail check already reported, its
            // diagnostic names every member of the union, so an early `^` of
            // one of those types is not reported a second time. (A silent
            // tail check — untyped class — leaves them to the early-`^`
            // check.)
            // A union with a class-object member reports that member and
            // stops before judging the instance members, so only a union of
            // instance members counts as fully judged by the tail check.
            if let (true, InferredType::Union { members, .. }) = (tail_reported, &body_type)
                && Self::non_class_object_members(members).len() == members.len()
            {
                seen.extend(members.iter().cloned());
            }
            let mut seen_spans = Vec::new();
            for returned in collected_returns {
                // The same `^` can be inferred more than once (re-inferred
                // block bodies); report it once, at its own span.
                if seen_spans.contains(&returned.span) {
                    continue;
                }
                let ty = match returned.kind {
                    CollectedReturnKind::Value(ty) => ty,
                    // BT-5290: report an error-variant `^x` with the declared
                    // success type, so a mismatch names the error type.
                    CollectedReturnKind::ResultErrorVariant(ty) => {
                        self.error_variant_as_declared_success(method, &ty, hierarchy)
                    }
                };
                if matches!(ty, InferredType::Dynamic(_) | InferredType::Never)
                    || seen.contains(&ty)
                {
                    continue;
                }
                let before = self.diagnostics.len();
                self.check_return_type(
                    method,
                    &ty,
                    class_name,
                    hierarchy,
                    ReturnSite::Early(returned.span),
                );
                // Only a reported `^` is final: a later inference of the same
                // `^` under different narrowing is still checked otherwise.
                if self.diagnostics.len() > before {
                    seen_spans.push(returned.span);
                }
            }
        }
        if check_override {
            self.check_override_param_compatibility(method, class_name, is_class_method, hierarchy);
            self.check_override_return_compatibility(
                method,
                class_name,
                is_class_method,
                hierarchy,
            );
        }
        self.check_no_self_in_params(method, class_name);
        if is_typed && check_typed_annotations {
            self.check_typed_method_annotations(method, class_name);
        }
        // Cache the full InferredType (including type_args)
        // so callers see e.g. List(String) instead of bare List.
        if method.return_type.is_none()
            && !method
                .body
                .iter()
                .any(|s| matches!(s.expression, Expression::Primitive { .. }))
        {
            match &body_type {
                InferredType::Known { .. }
                | InferredType::TypeVar { .. }
                | InferredType::Singleton { .. }
                | InferredType::Negation { .. }
                | InferredType::Meta { .. }
                | InferredType::ProtocolMeta { .. }
                | InferredType::Union { .. }
                | InferredType::Never => {
                    self.method_return_types.insert(
                        (class_name.clone(), method.selector.name(), is_class_method),
                        body_type.clone(),
                    );
                }
                _ => {}
            }
        }
    }

    /// Sets parameter types in the type environment from annotations.
    ///
    /// All parameters are always registered. Typed parameters are resolved
    /// via [`type_resolver::resolve_type_annotation`]; untyped
    /// parameters are registered as `Dynamic`. Generic annotations (e.g.,
    /// `:: Result(Integer, Error)`) are resolved to `Known` with `type_args`.
    /// A method-local or class-level type variable (`:: E`, or `T` in
    /// `Result(T, E)`) resolves to its rigid placeholder `Known("E")`, not
    /// `Dynamic` (BT-4210; see the comment in the body).
    /// Registering untyped params is necessary to prevent the bare-identifier
    /// state-field fallback in `infer_expr` from mis-inferring an untyped param
    /// as `self.<field>` when the parameter name shadows a state field name.
    ///
    /// `protocol_registry` (ADR 0102 §1/§3) is passed straight
    /// through to the resolver so a parameter typed `:: P1 & P2` resolves
    /// class ∩ protocol correctly; pass `None` when no registry is available.
    ///
    /// `alias_registry` (ADR 0108) is likewise passed straight
    /// through so a parameter typed `:: RestartStrategy` expands to its
    /// declared union; pass `None` when no registry is available.
    ///
    /// `referenced_aliases` (ADR 0108 hot-reload re-check trigger)
    /// accumulates every alias name touched while resolving each typed
    /// parameter's annotation — see
    /// [`type_resolver::resolve_type_annotation_with_alias_deps`]'s
    /// doc for why this already covers the full transitive expansion walk.
    /// An associated function (not `&mut self`) since it also takes `env:
    /// &mut TypeEnv`; callers pass `&mut self.referenced_aliases` directly
    /// (a disjoint field borrow from `self.protocol_registry`/
    /// `self.alias_registry`, so no aliasing conflict).
    pub(super) fn set_param_types(
        env: &mut TypeEnv,
        parameters: &[crate::ast::ParameterDefinition],
        protocol_registry: Option<&crate::semantic_analysis::protocol_registry::ProtocolRegistry>,
        ctx: &mut type_resolver::ResolutionContext<'_>,
    ) {
        // BT-4210: inside a method body the method's own substitution is the
        // identity. Its method-local type variables (and the class's type
        // params) are bound only at call sites (`infer_method_local_params`);
        // here they are rigid. The empty map plus the `Declared`-context
        // resolver gives exactly that: an unbound `:: E` resolves to the
        // opaque placeholder `Known("E")`. That is the same type a `-> E`
        // return annotation (`check_return_type`) and `self`'s type args
        // (`receiver_type_for_class`) resolve to, so `E` flows between them
        // without a warning, and it never collapses to `Dynamic`. Mismatch
        // checks treat the placeholder as compatible with anything
        // (`detect_assignment_type_mismatch`, `assignable`).
        // Block parameter annotations share this rule
        // (`resolve_block_param_types`).
        let subst = type_resolver::SubstitutionMap::new();
        for param in parameters {
            let ty = match &param.type_annotation {
                Some(ann) => ctx.resolve_type_annotation(ann, &subst, protocol_registry),
                None => InferredType::Dynamic(DynamicReason::UnannotatedParam), // preserve parameter shadowing of state fields
            };
            env.set_local(param.name.name.clone(), ty);
        }
    }

    /// Resolves a [`TypeAnnotation`] to an [`InferredType`].
    ///
    /// Thin wrapper around
    /// [`type_resolver::resolve_type_annotation`] that supplies an
    /// empty substitution map and no protocol registry or alias registry
    /// (ADR 0108). Test-only: every production call site needs at
    /// least one of method-local / class-level type-parameter substitution,
    /// correct resolution of `&`-typed protocol intersections (ADR 0102
    /// §1/§3), or type-alias expansion, so they all call the
    /// resolver function directly with a populated
    /// [`type_resolver::SubstitutionMap`] / protocol registry / alias
    /// registry instead. Kept as a convenience for tests that only care
    /// about the "no registries" resolution path.
    ///
    /// **References:** centralised parametric type resolution.
    #[cfg(test)]
    pub(super) fn resolve_type_annotation(ann: &TypeAnnotation) -> InferredType {
        let subst = type_resolver::SubstitutionMap::new();
        type_resolver::resolve_type_annotation(ann, &subst, None, None)
    }

    /// When a method body is exactly `self delegate` (the ADR 0056 /
    /// ADR 0101 native-facade marker pattern) and the enclosing method
    /// declares an explicit return-type annotation, trust that annotation for
    /// the expression's inferred type instead of the `Dynamic` that `delegate`'s
    /// own (deliberately untyped) `sealed delegate => @intrinsic "actorDelegate"`
    /// signature would otherwise produce.
    ///
    /// `delegate` dispatches into a single generic `handle_call/3` callback
    /// shared by every selector on the native-backed class, so its own
    /// signature can never carry a per-selector return type. The author
    /// already declares the real type once, on the enclosing method
    /// (`port -> Integer => self delegate`) — this mirrors the gradual-typing
    /// "trust the annotation" model used everywhere else (ADR 0025) rather
    /// than requiring hand-written per-selector Erlang specs.
    ///
    /// Returns `body_type` unchanged when the method isn't a `self delegate`
    /// body, or when it has no return-type annotation (still whatever it
    /// inferred before — `Dynamic` for an Actor-backed class, `Never` for an
    /// Object-backed class via the `Object>>delegate -> Never` sentinel — no
    /// regression either way). Otherwise resolves the annotation and
    /// overwrites the `self delegate` expression's `type_map` entry so LSP
    /// hover and `beamtalk type-coverage` see the trusted type too.
    ///
    /// Limitation: non-`Self`/`Self class`/`X class` annotations resolve
    /// with an empty substitution map and no protocol registry — an ADR 0102
    /// intersection (`A & B`) or difference (`A \ B`) return-type annotation
    /// on a `self delegate` body won't resolve precisely. This is a narrow
    /// case with no known `self delegate` use today. Alias resolution (ADR
    /// 0108) *is* threaded through via `self.alias_registry`, so a
    /// `self delegate` method declaring `-> RestartStrategy` resolves
    /// correctly.
    pub(super) fn resolve_self_delegate_return_type(
        &mut self,
        method: &crate::ast::MethodDefinition,
        body_type: InferredType,
        class_name: &EcoString,
        hierarchy: &ClassHierarchy,
    ) -> InferredType {
        if !method.is_self_delegate() {
            return body_type;
        }
        let Some(ref declared) = method.return_type else {
            return body_type;
        };
        let resolved = match declared {
            TypeAnnotation::SelfType { .. } => {
                type_resolver::receiver_type_for_class(class_name, hierarchy)
            }
            // `Self class` / `X class` return a class object — no concrete
            // instance type to trust here, so leave the Dynamic body alone
            // (mirrors `check_return_type`'s handling of the same shapes).
            TypeAnnotation::SelfClass { .. } | TypeAnnotation::ClassOf { .. } => {
                return body_type;
            }
            TypeAnnotation::SelfApplied { arguments, span } => {
                self.self_applied_in_declaring_method(arguments, *span, class_name, hierarchy)
            }
            _ => self.resolution_context(hierarchy).resolve_type_annotation(
                declared,
                &type_resolver::SubstitutionMap::new(),
                None,
            ),
        };
        // The method body is exactly one expression (`self delegate`) per
        // `is_self_delegate`'s definition — record the trusted type against
        // that expression's own span, not just the method's cached return type.
        if let Some(delegate) = method.sole_expr() {
            self.type_map.insert(delegate.span(), resolved.clone());
        }
        resolved
    }

    /// Infer the type of an expression, emitting diagnostics for invalid sends.
    ///
    /// `in_abstract_method` suppresses warnings for `self` class-side sends in
    /// abstract classes, since subclasses may provide class-side methods.
    ///
    /// This is the dispatch skeleton: one arm per [`Expression`] variant.
    /// Small, single-concern arms are inlined here; larger ones
    /// (`Assignment`, `Cascade`, `Match`, the collection literals) delegate
    /// to a helper method in the relevant submodule.
    #[allow(clippy::too_many_lines)] // one arm per AST variant — irreducible
    pub(super) fn infer_expr(
        &mut self,
        expr: &Expression,
        hierarchy: &ClassHierarchy,
        env: &mut TypeEnv,
        in_abstract_method: bool,
    ) -> InferredType {
        // BT-4715: a send to `self` anywhere inside `expr` (including in a
        // block or `match:` arm whose child env is dropped) may have
        // reassigned a field, so `env` must not keep its `self.<field>`
        // refinements. See `infer_message_send_with_receiver_ty`.
        let epoch_before = self.self_send_epoch;
        let ty = match expr {
            // Literals have known types
            Expression::Literal(lit, _span) => Self::infer_literal(lit),
            // Identifiers look up the environment
            Expression::Identifier(ident) => {
                let name = ident.name.as_str();
                // ADR 0126 §6: record known-remote provenance at this USE
                // site, mirroring `type_map`'s span-keying. Only ordinary
                // local bindings can be known-remote — `true`/`false`/
                // `nil`/`self` never are, so this is scoped to the `_` arm
                // below by construction (the flow fact lives under
                // `EnvKey::local`, which those never populate for this
                // purpose). Persisted so a later, separate walk over the
                // already-checked module (no live `TypeEnv`) can still
                // answer "was this particular identifier use known-remote"
                // — see `TypeChecker::known_remote_spans`'s doc.
                if let Some(remote) = env.known_remote(&EnvKey::local(name)) {
                    self.known_remote_spans.insert(ident.span, remote);
                }
                match name {
                    "true" | "false" => InferredType::known(WellKnownClass::Boolean.as_str()),
                    "nil" => InferredType::known(WellKnownClass::UndefinedObject.as_str()),
                    // In a class method `self` is the class object: a bare
                    // `self` is `Meta` like a class literal (BT-6318 review).
                    "self" => match env.get_local("self") {
                        Some(InferredType::Known { class_name, .. }) if env.in_class_method => {
                            InferredType::meta(class_name)
                        }
                        Some(other) => other,
                        None => InferredType::Dynamic(DynamicReason::Unknown),
                    },
                    _ => {
                        // First check environment for local variables or parameters
                        if let Some(ty) = env.get_local(name) {
                            ty
                        } else {
                            // Bare identifier might be implicit self field access
                            // (e.g., `getValue => value` is sugar for `getValue => self.value`)
                            if let Some(InferredType::Known { class_name, .. }) =
                                env.get_local("self")
                            {
                                // Check the synthetic `self.<field>`
                                // key first so the bare and explicit spellings narrow
                                // consistently.
                                if let Some(narrowed) = env.get(&EnvKey::self_field(name)) {
                                    narrowed
                                } else if let Some(field_type) =
                                    hierarchy.state_field_type(&class_name, name)
                                {
                                    self.resolution_context(hierarchy).resolve_declared_type(
                                        &field_type,
                                        &type_resolver::SubstitutionMap::new(),
                                        self.protocol_registry.as_deref(),
                                        TypeStringContext::Declared,
                                    )
                                } else {
                                    InferredType::Dynamic(DynamicReason::Unknown)
                                }
                            } else {
                                InferredType::Dynamic(DynamicReason::Unknown)
                            }
                        }
                    }
                }
            }
            // A bare class literal `Foo` is the class *object*, whose type is the
            // metatype `Meta{Foo}` (ADR 0083) — *not* an instance of
            // `Foo`. Typing it `Meta{C}` makes a class value route class-side
            // wherever it flows (through a variable, collection, or FFI return),
            // not just when used syntactically as a direct receiver (`Foo new`).
            //
            // The syntactic class-side path (`Expression::ClassReference`
            // receiver in `infer_message_send`) still fires for direct sends, and
            // the type-driven `Meta{C}` path covers receivers reached through a
            // binding. `Meta{C} <: Class <: Behaviour` subtyping (validation/)
            // keeps `:: Class` / `:: Behaviour` parameter checks and `isKindOf:`
            // satisfied; `x class = Foo` narrowing is AST-driven (class_eq.rs) and
            // unaffected by this inference change.
            // A package-qualified reference (`json@Parser`, ADR 0070) to a class
            // the hierarchy holds under a *different* package's bare `Parser`
            // (ADR 0127 §3 "Name resolution": a provision's reference must not
            // be captured by a same-named class in the user's package) names a
            // class this hierarchy cannot describe — treat it as unknown.
            Expression::ClassReference { name, package, .. }
                if !hierarchy
                    .describes_reference(&name.name, package.as_ref().map(|p| p.name.as_str())) =>
            {
                InferredType::Dynamic(DynamicReason::Unknown)
            }
            Expression::ClassReference { name, .. } => InferredType::meta(name.name.clone()),
            // Field access — infer type from declared state type for self.field
            // Check env first for narrowed type (e.g. inside isNil ifFalse: block)
            Expression::FieldAccess {
                receiver, field, ..
            } => {
                let mut result = InferredType::Dynamic(DynamicReason::Unknown);
                if receiver.is_self() {
                    // Check for a narrowed type in the env
                    // first. Inside `self.field isNil ifFalse: [...]`, the
                    // block env will have `SelfField("field")` → narrowed
                    // non-nil type. Assign to `result` (rather than returning
                    // early) so the shared post-processing hook still runs on
                    // narrowed reads.
                    if let Some(narrowed) = env.get(&EnvKey::self_field(field.name.clone())) {
                        result = narrowed;
                    } else if let Some(InferredType::Known { class_name, .. }) =
                        env.get_local("self")
                        && let Some(field_type) =
                            hierarchy.state_field_type(&class_name, &field.name)
                    {
                        result = self.resolution_context(hierarchy).resolve_declared_type(
                            &field_type,
                            &type_resolver::SubstitutionMap::new(),
                            self.protocol_registry.as_deref(),
                            TypeStringContext::Declared,
                        );
                    }
                }
                result
            }
            // Primitives and errors — no type info available
            Expression::Primitive { .. }
            | Expression::Error { .. }
            | Expression::ExpectDirective { .. }
            | Expression::Spread { .. } => InferredType::Dynamic(DynamicReason::Unknown),
            // Cast / async send (`receiver selector!`) — the postfix `!` form is
            // fire-and-forget: it enqueues the message and evaluates to `nil`
            // rather than the (asynchronous) reply. It is checked like the same
            // send without `!` (ADR 0172 §5) and typed as `Nil`
            // (`UndefinedObject`) so a bare cast statement is `Nil`-valued
            // (ADR 0104 Phase 1).
            Expression::MessageSend {
                receiver,
                selector,
                arguments,
                is_cast: true,
                span,
                ..
            } => self.infer_cast(
                receiver,
                selector,
                arguments,
                *span,
                hierarchy,
                env,
                in_abstract_method,
            ),
            // Message sends — the core of type checking
            Expression::MessageSend {
                receiver,
                selector,
                arguments,
                is_cast: false,
                span,
                ..
            } => self.infer_message_send(
                receiver,
                selector,
                arguments,
                *span,
                hierarchy,
                env,
                in_abstract_method,
            ),
            // Assignments track the type of the value — see
            // `assignment::infer_assignment`.
            Expression::Assignment {
                target,
                value,
                type_annotation,
                span,
            } => self.infer_assignment(
                target,
                value,
                type_annotation.as_ref(),
                *span,
                hierarchy,
                env,
                in_abstract_method,
            ),
            // Returns propagate the value type
            Expression::Return { value, span } => {
                let ty = self.infer_expr(value, hierarchy, env, in_abstract_method);
                // BT-5283: every `^` answers the enclosing method. BT-5290: a
                // `^x` where `x` is known to be a `Result`'s error variant
                // (`x isError ifTrue: [^x]`) answers no success value, so it
                // is recorded as `Result(Never, E)` and fits any declared
                // `Result(U, E')` whose `E'` accepts `E`.
                let error_variant = extract_variable_name(value)
                    .is_some_and(|key| env.is_result_error_variant(&key));
                self.collected_returns.push(CollectedReturn {
                    span: *span,
                    kind: if error_variant {
                        CollectedReturnKind::ResultErrorVariant(Self::result_error_variant(&ty))
                    } else {
                        CollectedReturnKind::Value(ty.clone())
                    },
                });
                ty
            }
            // Cascades: all messages dispatch to the UNDERLYING receiver of
            // the first send, not to its return value — see
            // `cascade::infer_cascade`.
            Expression::Cascade {
                receiver, messages, ..
            } => self.infer_cascade(receiver, messages, hierarchy, env, in_abstract_method),
            // Parenthesized — unwrap
            Expression::Parenthesized { expression, .. } => {
                self.infer_expr(expression, hierarchy, env, in_abstract_method)
            }
            // Blocks — infer body but return Block type
            Expression::Block(block) => {
                // BT-4102: explicit `:: T` annotations win over a pushed-down
                // type (from a declared return type / annotated local, see
                // `block_param_pushdown`) over `Dynamic(UnannotatedParam)`.
                let pushed = self
                    .block_param_pushdown
                    .remove(&block.span)
                    .unwrap_or_default();
                self.infer_block_with_typed_params(
                    block,
                    block.span,
                    &pushed,
                    hierarchy,
                    env,
                    in_abstract_method,
                )
            }
            // Match — union of arm body types (Never arms are eliminated) —
            // see `flow::infer_match`.
            Expression::Match {
                value,
                arms,
                exhaustive,
                span,
            } => self.infer_match(
                value,
                arms,
                *exhaustive,
                *span,
                hierarchy,
                env,
                in_abstract_method,
            ),
            // Map literal → Dictionary(K, V) — see `literals::infer_map_literal`.
            Expression::MapLiteral { pairs, .. } => {
                self.infer_map_literal(pairs, hierarchy, env, in_abstract_method)
            }

            // List literal → List(E) — see `literals::infer_list_literal`.
            Expression::ListLiteral { elements, tail, .. } => self.infer_list_literal(
                elements,
                tail.as_deref(),
                hierarchy,
                env,
                in_abstract_method,
            ),

            // Array literal → Array(E) — see `literals::infer_array_literal`.
            Expression::ArrayLiteral { elements, .. } => {
                self.infer_array_literal(elements, hierarchy, env, in_abstract_method)
            }

            // Tuple literal → positional Tuple(T1, …, Tn) — see
            // `literals::infer_tuple_literal` (ADR 0136).
            Expression::TupleLiteral { elements, .. } => {
                self.infer_tuple_literal(elements, hierarchy, env, in_abstract_method)
            }

            // String interpolation → String — see
            // `literals::infer_string_interpolation`.
            Expression::StringInterpolation { segments, .. } => {
                self.infer_string_interpolation(segments, hierarchy, env, in_abstract_method)
            }

            // Binary construction (ADR 0143) — see
            // `literals::infer_binary_construction`.
            Expression::BinaryConstruction { segments, .. } => {
                self.infer_binary_construction(segments, hierarchy, env, in_abstract_method)
            }
            // Super — resolve to parent class type for method validation.
            //
            // Uses `super_receiver_type` so the parent
            // receiver threads the *child's* type-arg bindings into the
            // parent's type-param positions, mapped via the child's
            // `superclass_type_args` (`ParamRef` for `Sub(R) extends Base(R)`,
            // `Concrete` for `IntBase extends Base(Integer)`). Falls back to
            // the parent's symbolic placeholders when no extends-annotation
            // mapping is recorded.
            Expression::Super(_) if self.builder_method_depth > 0 => {
                InferredType::Dynamic(DynamicReason::Unknown)
            }
            Expression::Super(_) => {
                if let Some(InferredType::Known {
                    class_name,
                    type_args,
                    ..
                }) = env.get_local("self")
                {
                    if let Some(class_info) = hierarchy.get_class(&class_name) {
                        if let Some(ref parent) = class_info.superclass {
                            type_resolver::super_receiver_type(
                                &class_name,
                                &type_args,
                                parent,
                                hierarchy,
                                &self.resolution_context(hierarchy),
                            )
                        } else {
                            InferredType::Dynamic(DynamicReason::Unknown)
                        }
                    } else {
                        InferredType::Dynamic(DynamicReason::Unknown)
                    }
                } else {
                    InferredType::Dynamic(DynamicReason::Unknown)
                }
            }
            // Destructure assignment — infer value type, bind pattern variables into TypeEnv
            Expression::DestructureAssignment { pattern, value, .. } => {
                let value_ty = self.infer_expr(value, hierarchy, env, in_abstract_method);
                self.check_destructure_shape(pattern, value, &value_ty, pattern.span());
                self.bind_destructure_vars(pattern, &value_ty, hierarchy, env);
                self.bind_annotated_destructure_vars(pattern, &value_ty, hierarchy, env);
                self.widen_optional_map_key_types(pattern, &value_ty, hierarchy, env);
                InferredType::Dynamic(DynamicReason::Unknown)
            }
        };

        if self.self_send_epoch != epoch_before {
            env.clear_self_field_narrowings();
        }
        self.note_bare_generic_read(expr, &ty, env, hierarchy);
        self.post_process_expr_type(expr, &ty);
        ty
    }

    /// Shared tail of [`Self::infer_expr`] — record the inferred type in the
    /// LSP type map and emit the "Dynamic in typed class" warning.
    ///
    /// Factored out so the cascade fast-path can apply the same
    /// post-processing to the first-send `MessageSend` node, which it resolves
    /// via `infer_message_send_with_receiver_ty` instead of routing through
    /// `infer_expr`.
    pub(in crate::semantic_analysis::type_checker) fn post_process_expr_type(
        &mut self,
        expr: &Expression,
        ty: &InferredType,
    ) {
        // Record inferred type for the expression's full span for LSP queries.
        // Dynamic types with a known reason (e.g., UnannotatedParam) are included
        // so that hover can display "Dynamic (reason)".
        // Only Dynamic(Unknown) is skipped since it carries no useful provenance;
        // `SelfUnresolved` behaves exactly as `Unknown` (its doc), so it is too.
        if !matches!(
            ty,
            InferredType::Dynamic(DynamicReason::Unknown | DynamicReason::SelfUnresolved)
        ) {
            self.type_map.insert(expr.span(), ty.clone());
        }

        // Detecting whether this Dynamic warrants the
        // "Dynamic in typed class" warning is pure data (see
        // `detect_dynamic_in_typed_class`); rendering it as a diagnostic is
        // `validation/`'s job.
        if let Some(fact) = Self::detect_dynamic_in_typed_class(
            expr,
            ty,
            self.typed_class_context.as_ref(),
            &self.unresolved_selector_sends,
        ) {
            self.emit_dynamic_in_typed_class(&fact, expr.span());
        }
    }

    /// Detect the "Dynamic in typed class" fact for `ty` (an
    /// expression's freshly-inferred type) under `typed_class_context` (the
    /// enclosing `typed` class's name, if any) — pure data, no diagnostic
    /// construction; see `validation/emit.rs::emit_dynamic_in_typed_class` for
    /// the rendering.
    ///
    /// Only warns for root-cause Dynamic reasons: not `DynamicReceiver`
    /// (propagated from a receiver that already produced its own warning),
    /// not `Unknown` or `SelfUnresolved` (no actionable message), and not `ExplicitDynamic`
    /// (the author already wrote `Dynamic` in a type annotation,
    /// so "add a type annotation" would be nonsensical advice for something
    /// that already has one), and not `DynamicBranch` (a branch join whose
    /// `Dynamic` arm already warned at its own source, BT-4207).
    fn detect_dynamic_in_typed_class(
        expr: &Expression,
        ty: &InferredType,
        typed_class_context: Option<&EcoString>,
        unresolved_selector_sends: &std::collections::HashSet<crate::source_analysis::Span>,
    ) -> Option<DynamicInTypedClass> {
        let InferredType::Dynamic(reason) = ty else {
            return None;
        };
        if matches!(
            reason,
            DynamicReason::DynamicReceiver
                | DynamicReason::DynamicSpec
                | DynamicReason::Unknown
                | DynamicReason::SelfUnresolved
                | DynamicReason::ExplicitDynamic
                | DynamicReason::DynamicBranch
        ) {
            return None;
        }
        let class_name = typed_class_context?.clone();
        let description = reason.description()?;
        // `UnresolvedSelector` warns once, at the send that owns the
        // selector (BT-4526). The reason flows on through wrappers (`(…)`,
        // `x := …`, a cascade, whose type is its first send's) and through
        // sends that only pass a block's result along (`ifTrue:ifFalse:`,
        // `value`); none of those may repeat it, least of all under their
        // own, resolved selector. Ownership is positive: the span that
        // `check_class_side_send` recorded when it produced the reason.
        let unresolved_selector = match (reason, expr) {
            (DynamicReason::UnresolvedSelector, Expression::MessageSend { selector, span, .. })
                if unresolved_selector_sends.contains(span) =>
            {
                Some(selector.name())
            }
            (DynamicReason::UnresolvedSelector, _) => return None,
            _ => None,
        };
        Some(DynamicInTypedClass {
            class_name,
            description,
            unresolved_selector,
        })
    }

    /// Infer types for a sequence of expression statements.
    ///
    /// Skips `@expect` directive nodes so they don't reset the inferred body type
    /// to `Dynamic` and interfere with return-type checking.  Suppression of matching
    /// diagnostics is handled separately by `apply_expect_directives` in
    /// `diagnostic_provider` after all diagnostics have been collected.
    ///
    /// Returns the inferred type of the last non-directive expression, or `Dynamic`
    /// for an empty list.
    pub(super) fn infer_stmts(
        &mut self,
        stmts: &[ExpressionStatement],
        hierarchy: &ClassHierarchy,
        env: &mut TypeEnv,
        in_abstract_method: bool,
    ) -> InferredType {
        let mut body_type = InferredType::Dynamic(DynamicReason::Unknown);

        // The last non-directive statement is the body's value; every earlier
        // one is evaluated for effect only (BT-4522 `discarded-update`).
        let last_value_idx = stmts
            .iter()
            .rposition(|s| !matches!(s.expression, Expression::ExpectDirective { .. }));

        for (idx, stmt) in stmts.iter().enumerate() {
            let expr = &stmt.expression;

            // @expect directives are compile-time only; skip them so they don't
            // clobber body_type and affect return-type inference.
            if matches!(expr, Expression::ExpectDirective { .. }) {
                continue;
            }

            body_type = self.infer_expr(expr, hierarchy, env, in_abstract_method);

            if Some(idx) != last_value_idx {
                self.check_discarded_update(expr, hierarchy);
            }

            // Early-return narrowing (ADR 0068 Phase 1g):
            // After `x isNil ifTrue: [<diverge>]`, narrow x to non-nil for the
            // rest.  Divergence covers both `^` returns and calls to
            // `-> Never` methods like `self error: "..."`.
            self.apply_early_return_narrowing(expr, env, hierarchy);
            self.apply_loop_exit_narrowing(expr, env, hierarchy);

            if matches!(expr, Expression::Return { .. }) {
                break;
            }
        }

        body_type
    }
}
