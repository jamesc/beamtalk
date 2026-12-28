// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Protocol conformance, type-argument arity, and generic variance checking.
//!
//! **DDD Context:** Semantic Analysis
//!
//! This module contains the module-walking orchestration methods for:
//! - Protocol conformance checking at call sites (ADR 0068 Phase 2b)
//! - Type-argument arity validation (a generic annotation on a non-generic type)
//! - Generic variance checking (ADR 0068 Phase 2f)

use std::collections::{HashMap, HashSet};

use crate::ast::{Expression, Module, TypeAnnotation};
use crate::semantic_analysis::class_hierarchy::{ClassHierarchy, DeclaredType};
use crate::semantic_analysis::protocol_registry::ProtocolRegistry;
use crate::source_analysis::{Diagnostic, DiagnosticCategory};
use ecow::{EcoString, eco_format};

use super::assignability::{assignable_with_variance, resolve_declared_boundary};
use super::well_known::WellKnownClass;
use super::{InferredType, TypeChecker};

impl TypeChecker {
    /// Check protocol conformance for type annotations across a module.
    ///
    /// Walks all message send call sites: when a target method's parameter type
    /// annotation is a protocol name, and we have an inferred argument type,
    /// perform structural conformance checking. This is the call-site check
    /// described in ADR 0068 Phase 2b.
    pub(super) fn check_protocol_conformance_in_module(
        &mut self,
        module: &Module,
        hierarchy: &ClassHierarchy,
        protocol_registry: &ProtocolRegistry,
    ) {
        // Every message send, nested sends included (match arms and guards,
        // collection literals, string interpolation, cascade messages —
        // whatever `walk_sends` reaches).
        for (expr, in_class_method) in checked_expressions(module) {
            crate::ast_walker::walk_sends(expr, &mut |send| {
                self.check_protocol_conformance_for_send(
                    &send,
                    in_class_method,
                    hierarchy,
                    protocol_registry,
                );
            });
        }
    }

    /// The declared parameter types of the method that `send` calls, `None`
    /// when the receiver's inferred type names no one method.
    ///
    /// **Receiver resolution:** the target method whose parameter
    /// annotations drive the check is resolved from the receiver's inferred
    /// type:
    /// - `Known{C}` (instance-side receiver) → `C`'s *instance* methods;
    /// - `Meta{C}` (class-object receiver, ADR 0083 — e.g. `Json generate: x`)
    ///   → `C`'s *class-side* methods, so protocol-typed parameters of class
    ///   methods are conformance-checked too;
    /// - `self` or `super` in a class method (`in_class_method`) is recorded
    ///   as the *instance* type (`infer_send_receiver`), but the send goes to
    ///   the class side;
    /// - `Known{P}` for a protocol `P` → `P`'s entry for the selector. A
    ///   selector only `Object` answers needs no check: none of its methods takes
    ///   a protocol, and only its own file can add one (ADR 0152).
    ///
    /// Other receiver types (`Dynamic`, `Union`, …) are skipped conservatively
    /// per the checker's open-world gating conventions.
    fn param_types_of_send(
        &self,
        send: &crate::ast_walker::SendRef<'_>,
        in_class_method: bool,
        hierarchy: &ClassHierarchy,
        protocol_registry: &ProtocolRegistry,
    ) -> Option<Vec<Option<DeclaredType>>> {
        let sel_name = send.selector.name();
        match self.type_map.get(send.receiver.span())?.without_exclusion() {
            InferredType::Known { class_name, .. }
                if in_class_method && send.receiver.is_self_or_super() =>
            {
                hierarchy
                    .find_class_method(class_name, &sel_name)
                    .map(|m| m.param_types.clone())
            }
            InferredType::Known { class_name, .. }
                if Self::is_protocol_type(class_name, hierarchy, protocol_registry) =>
            {
                protocol_registry
                    .get(class_name)?
                    .find_instance_entry(&sel_name)
                    .map(|entry| entry.param_types.clone())
            }
            InferredType::Known { class_name, .. } => hierarchy
                .find_method(class_name, &sel_name)
                .map(|m| m.param_types.clone()),
            InferredType::Meta { class_name, .. } => hierarchy
                .find_class_method(class_name, &sel_name)
                .map(|m| m.param_types.clone()),
            // ADR 0144: a `P class` receiver's parameters come
            // from `P`'s matching `class` requirement.
            InferredType::ProtocolMeta { protocol_name, .. } => protocol_registry
                .get(protocol_name)
                .and_then(|info| info.find_class_requirement(&sel_name))
                .map(|req| req.param_types.clone()),
            _ => None,
        }
    }

    /// Checks the protocol-typed parameters of one send
    /// ([`Self::check_protocol_conformance_in_module`]).
    fn check_protocol_conformance_for_send(
        &mut self,
        send: &crate::ast_walker::SendRef<'_>,
        in_class_method: bool,
        hierarchy: &ClassHierarchy,
        protocol_registry: &ProtocolRegistry,
    ) {
        let arguments = send.arguments;
        let param_types =
            self.param_types_of_send(send, in_class_method, hierarchy, protocol_registry);
        if let Some(param_types) = param_types {
            for (i, arg) in arguments.iter().enumerate() {
                if let Some(Some(expected_ty)) = param_types.get(i) {
                    let Some(arg_type) = self.type_map.get(arg.span()) else {
                        continue;
                    };
                    let arg_type = arg_type.clone();
                    self.check_declared_protocols(
                        &arg_type,
                        expected_ty,
                        arg.span(),
                        hierarchy,
                        protocol_registry,
                    );
                }
            }
        }
    }

    /// Checks a value of type `value_ty` against the protocols that `declared`
    /// (a parameter's type, or a field's in `new: #{...}`) names.
    ///
    /// ADR 0068 §Protocol Composition / ADR 0102 §1/§3: a parameter declared
    /// `:: P1 & P2` requires conformance to *every* protocol operand. Each
    /// operand is resolved through its alias (chain) first, so `Animal & Noisy`
    /// with `type Noisy = Barker` checks `Barker` (BT-5364), and an alias to an
    /// intersection (`type Pet = Animal & Barker`) is split the same way
    /// (BT-5360). A union parameter, or an intersection with a union operand
    /// (which distributes), is judged by the argument check instead
    /// (`union_accepts`, BT-5363), which also reports the protocol operands
    /// itself when it reaches no verdict (`check_distributed_protocols`).
    pub(super) fn check_declared_protocols(
        &mut self,
        value_ty: &InferredType,
        declared: &DeclaredType,
        span: crate::source_analysis::Span,
        hierarchy: &ClassHierarchy,
        protocol_registry: &ProtocolRegistry,
    ) {
        if self.intersection_has_union_operand(declared) {
            return;
        }
        for protocol in self.protocol_operands(declared, hierarchy, protocol_registry) {
            self.check_protocol_argument_conformance(
                value_ty,
                &protocol,
                span,
                hierarchy,
                protocol_registry,
            );
        }
    }

    /// The protocols a value of the declared type `declared` must conform
    /// to, rendered as the names the conformance check keys on: `declared`
    /// itself when it names a protocol, or each protocol operand of an
    /// intersection (spelled, or read back from text by
    /// [`DeclaredType::parse`], which reads `&` structurally), with every alias
    /// (chain) expanded first, at any depth. Records the aliases it expands.
    /// A union contributes none.
    pub(super) fn protocol_operands(
        &mut self,
        declared: &DeclaredType,
        hierarchy: &ClassHierarchy,
        protocol_registry: &ProtocolRegistry,
    ) -> Vec<EcoString> {
        let mut out = Vec::new();
        self.collect_protocol_operands(
            declared,
            hierarchy,
            protocol_registry,
            &mut HashSet::new(),
            &mut out,
        );
        out
    }

    /// [`Self::protocol_operands`] into `out`. `seen` holds the operands (as
    /// written) collected before in this walk, which have nothing to add; it
    /// also ends the walk on an alias cycle, a reported compile error.
    fn collect_protocol_operands(
        &mut self,
        declared: &DeclaredType,
        hierarchy: &ClassHierarchy,
        protocol_registry: &ProtocolRegistry,
        seen: &mut HashSet<EcoString>,
        out: &mut Vec<EcoString>,
    ) {
        match declared {
            DeclaredType::Intersection { left, right } => {
                self.collect_protocol_operands(left, hierarchy, protocol_registry, seen, out);
                self.collect_protocol_operands(right, hierarchy, protocol_registry, seen, out);
            }
            DeclaredType::Union(_) => {}
            other => {
                if !seen.insert(eco_format!("{other}")) {
                    return;
                }
                if let Some((_, expansion)) = self.alias_expansion(other) {
                    self.collect_protocol_operands(
                        &expansion,
                        hierarchy,
                        protocol_registry,
                        seen,
                        out,
                    );
                    return;
                }
                if let Some(name) = other.base_name()
                    && Self::is_protocol_type(name, hierarchy, protocol_registry)
                    && !out.contains(name)
                {
                    out.push(name.clone());
                }
            }
        }
    }

    /// Records every alias name a protocol's declared method signatures
    /// (instance- and class-side) transitively depend on, into
    /// `self.referenced_aliases` (ADR 0108 hot-reload re-check trigger).
    ///
    /// Protocol method signatures ([`crate::ast::ProtocolMethodSignature`])
    /// have no body — unlike a class method, there is nothing for the main
    /// [`Self::check_module`] pass to type-check, so
    /// [`Self::set_param_types`]'s `referenced_aliases.extend(deps)` (the
    /// call site that normally records this for a `::`-annotated class
    /// method parameter) never runs for them. Without this dedicated walk, a
    /// live redefinition of an alias named only in a `Protocol define:`
    /// body's signature (e.g. `direction :: Direction`) would never register
    /// a dependency edge for anything, even though the identical annotation
    /// on a class method's signature works correctly.
    ///
    /// Every parameter and return-type annotation is resolved unconditionally
    /// (not just `TypeAnnotation::Generic`, unlike
    /// [`Self::check_type_arguments_in_annotation`]'s `Generic`-only walk) since an
    /// alias dependency can appear on a plain `Simple` annotation too.
    pub(super) fn record_protocol_signature_referenced_aliases(
        &mut self,
        module: &Module,
        protocol_registry: &ProtocolRegistry,
    ) {
        let subst = super::type_resolver::SubstitutionMap::new();
        for protocol in &module.protocols {
            for sig in protocol
                .method_signatures
                .iter()
                .chain(protocol.class_method_signatures.iter())
            {
                for param in &sig.parameters {
                    if let Some(ref ann) = param.type_annotation {
                        let (_, deps) =
                            super::type_resolver::resolve_type_annotation_with_alias_deps(
                                ann,
                                &subst,
                                Some(protocol_registry),
                                self.alias_registry.as_deref(),
                            );
                        self.referenced_aliases.extend(deps);
                    }
                }
                if let Some(ref ann) = sig.return_type {
                    let (_, deps) = super::type_resolver::resolve_type_annotation_with_alias_deps(
                        ann,
                        &subst,
                        Some(protocol_registry),
                        self.alias_registry.as_deref(),
                    );
                    self.referenced_aliases.extend(deps);
                }
            }
        }
    }

    /// Check the type arguments of every generic type annotation in a module.
    ///
    /// Walks class definitions, standalone methods, and protocol definitions looking for
    /// generic type annotations (e.g., `:: Logger(Integer)`). Warns when type
    /// arguments are given to a class or protocol with no type parameters.
    pub(super) fn check_type_arguments_in_module(
        &mut self,
        module: &Module,
        hierarchy: &ClassHierarchy,
        protocol_registry: &ProtocolRegistry,
    ) {
        // Check type annotations in class state declarations, method params, and return types
        for class in &module.classes {
            // Check state field type annotations
            for state_decl in &class.state {
                if let Some(ref ann) = state_decl.type_annotation {
                    self.check_type_arguments_in_annotation(ann, hierarchy, protocol_registry);
                }
                // BT-5343: block parameters and local annotations inside the
                // default expression.
                if let Some(ref default) = state_decl.default_value {
                    self.check_type_arguments_in_expression(default, hierarchy, protocol_registry);
                }
            }

            // Check method parameter and return type annotations
            for method in class.methods.iter().chain(class.class_methods.iter()) {
                self.check_type_arguments_in_method(method, hierarchy, protocol_registry);
            }

            // `uses: P(A, B)`: the count must match the protocol's declared
            // type parameters. A bare `uses: P` (no arguments written) stays
            // silent, and a package-qualified use is skipped because a bare
            // name lookup could hit a different package's protocol.
            for use_ in &class.uses {
                if use_.package.is_none() && !use_.type_args.is_empty() {
                    self.check_named_type_arguments(
                        &use_.protocol.name,
                        &use_.type_args,
                        use_.span,
                        hierarchy,
                        protocol_registry,
                    );
                }
                for arg in &use_.type_args {
                    self.check_type_arguments_in_annotation(arg, hierarchy, protocol_registry);
                }
            }

            // Check superclass type args (e.g., `Logger(Integer) subclass: SpecialLogger`):
            // the count must match the superclass's declared type parameters
            // (BT-6564). A package-qualified superclass is skipped, as for `uses:`.
            if let (Some(superclass), None) = (&class.superclass, &class.superclass_package)
                && !class.superclass_type_args.is_empty()
            {
                self.check_named_type_arguments(
                    &superclass.name,
                    &class.superclass_type_args,
                    superclass.span,
                    hierarchy,
                    protocol_registry,
                );
            }
            for arg in &class.superclass_type_args {
                // BT-6330: a bare alias argument (`Box(Small) subclass: B`) is
                // not a `Generic` node, so the walk below never resolves it;
                // resolve it here so the dependency is recorded.
                self.resolution_context(hierarchy).resolve_type_annotation(
                    arg,
                    &super::type_resolver::SubstitutionMap::new(),
                    None,
                );
                self.check_type_arguments_in_annotation(arg, hierarchy, protocol_registry);
            }
        }

        // Protocol required-method signatures (instance and class side)
        // (BT-5345): `take: b :: Boxed(X) -> Boxed(Y)` is an annotation site
        // like a class method's.
        for protocol in &module.protocols {
            for sig in protocol
                .method_signatures
                .iter()
                .chain(protocol.class_method_signatures.iter())
            {
                for param in &sig.parameters {
                    if let Some(ref ann) = param.type_annotation {
                        self.check_type_arguments_in_annotation(ann, hierarchy, protocol_registry);
                    }
                }
                if let Some(ref ann) = sig.return_type {
                    self.check_type_arguments_in_annotation(ann, hierarchy, protocol_registry);
                }
            }
        }

        // Provided methods no class carries a copy of (a protocol-only file, or
        // every user drops or overrides them): the flattener never splices them
        // into a class, so they would otherwise go unchecked.
        for method in module.unused_protocol_provided_methods() {
            self.check_type_arguments_in_method(method, hierarchy, protocol_registry);
        }

        // Top-level script / REPL statements (`b :: Boxed(X) := ...`, typed
        // block parameters)
        self.check_type_arguments_in_body_annotations(
            &module.expressions,
            hierarchy,
            protocol_registry,
        );

        // Check standalone method definitions
        for standalone in &module.method_definitions {
            self.check_type_arguments_in_method(&standalone.method, hierarchy, protocol_registry);
        }
    }

    /// Check type arguments on a method's parameter and return annotations and on the
    /// annotations in its body. The one place this per-method rule lives.
    fn check_type_arguments_in_method(
        &mut self,
        method: &crate::ast::MethodDefinition,
        hierarchy: &ClassHierarchy,
        protocol_registry: &ProtocolRegistry,
    ) {
        for param in &method.parameters {
            if let Some(ref ann) = param.type_annotation {
                self.check_type_arguments_in_annotation(ann, hierarchy, protocol_registry);
            }
        }
        if let Some(ref ann) = method.return_type {
            self.check_type_arguments_in_annotation(ann, hierarchy, protocol_registry);
        }
        self.check_type_arguments_in_body_annotations(&method.body, hierarchy, protocol_registry);
    }

    /// Check type arguments on local-variable annotations (`b :: Boxed(X) := …`) in a
    /// method body, including those in nested blocks (BT-5333).
    fn check_type_arguments_in_body_annotations(
        &mut self,
        body: &[crate::ast::ExpressionStatement],
        hierarchy: &ClassHierarchy,
        protocol_registry: &ProtocolRegistry,
    ) {
        for statement in body {
            self.check_type_arguments_in_expression(
                &statement.expression,
                hierarchy,
                protocol_registry,
            );
        }
    }

    /// Check type arguments on every assignment annotation and typed block parameter
    /// in one expression tree (BT-5333, BT-5343). Typed pattern bindings
    /// (`b :: T`) name a bare class — type arguments there are a parse error
    /// (ADR 0107) — so patterns carry nothing to check; match-arm bodies are
    /// ordinary expression children.
    fn check_type_arguments_in_expression(
        &mut self,
        expr: &crate::ast::Expression,
        hierarchy: &ClassHierarchy,
        protocol_registry: &ProtocolRegistry,
    ) {
        crate::ast_walker::walk_expression(expr, &mut |e| match e {
            crate::ast::Expression::Assignment {
                type_annotation: Some(ann),
                ..
            } => {
                self.check_type_arguments_in_annotation(ann, hierarchy, protocol_registry);
            }
            crate::ast::Expression::Block(block) => {
                for param in &block.parameters {
                    if let Some(ann) = &param.type_annotation {
                        self.check_type_arguments_in_annotation(ann, hierarchy, protocol_registry);
                    }
                }
            }
            _ => {}
        });
    }

    /// Warns that the parametric alias `name` (declared with `params`) was
    /// given `given` type arguments (ADR 0164 § Error examples): "type alias
    /// `Option` takes 1 type argument but was given 2".
    fn push_alias_arity_warning(
        &mut self,
        name: &EcoString,
        params: &[EcoString],
        given: usize,
        span: crate::source_analysis::Span,
    ) {
        self.push_arity_warning("type alias ", name, params, given, span, "type");
    }

    /// Warns that the generic class or protocol `name` (declared with
    /// `params`) was given `given` type arguments: "`Result` takes 2 type
    /// arguments but was given 1" — the alias wording without "type alias".
    fn push_class_arity_warning(
        &mut self,
        name: &EcoString,
        params: &[EcoString],
        given: usize,
        span: crate::source_analysis::Span,
    ) {
        self.push_arity_warning("", name, params, given, span, "");
    }

    /// The one type-argument count warning, shared by aliases, classes and
    /// protocols so the wording cannot drift.
    fn push_arity_warning(
        &mut self,
        kind: &str,
        name: &EcoString,
        params: &[EcoString],
        given: usize,
        span: crate::source_analysis::Span,
        declared_with: &str,
    ) {
        let takes = params.len();
        let noun = if takes == 1 {
            "type argument"
        } else {
            "type arguments"
        };
        let hint = if declared_with.is_empty() {
            format!(
                "`{name}({})` declares these type parameters",
                params.join(", ")
            )
        } else {
            format!(
                "`{name}` is declared as `{declared_with} {name}({})`",
                params.join(", ")
            )
        };
        self.diagnostics.push(
            Diagnostic::warning(
                format!("{kind}`{name}` takes {takes} {noun} but was given {given}"),
                span,
            )
            .with_category(DiagnosticCategory::Type)
            .with_hint(hint),
        );
    }

    /// Warns when a generic class or protocol (`params` non-empty) is given
    /// `given` type arguments and the count differs from `params`.
    fn check_arity(
        &mut self,
        name: &EcoString,
        params: &[EcoString],
        given: usize,
        span: crate::source_analysis::Span,
    ) {
        if !params.is_empty() && params.len() != given {
            self.push_class_arity_warning(name, params, given, span);
        }
    }

    /// Warns on a type-argument count mismatch for a class or protocol named
    /// outside an annotation (`uses: P(...)`, a superclass `C(...) subclass:`):
    /// the wrong count on a generic one, or any arguments on one that has no
    /// type parameters (the annotation form's wording). Variadic classes
    /// (`Tuple`, `Block`) and unknown names are silent.
    fn check_named_type_arguments(
        &mut self,
        name: &EcoString,
        args: &[crate::ast::TypeAnnotation],
        span: crate::source_analysis::Span,
        hierarchy: &ClassHierarchy,
        protocol_registry: &ProtocolRegistry,
    ) {
        if WellKnownClass::from_str(name).is_some_and(WellKnownClass::has_variadic_type_args) {
            return;
        }
        let params = if let Some(class_info) = hierarchy.get_class(name) {
            &class_info.type_params
        } else if let Some(proto) = protocol_registry.get(name) {
            &proto.type_params
        } else {
            return;
        };
        if params.is_empty() {
            self.push_no_type_params_warning(name, args, span);
        } else {
            self.check_arity(name, params, args.len(), span);
        }
    }

    /// Warns that `name`, which declares no type parameters, was given type
    /// arguments. Shared by the annotation, `uses:` and superclass forms.
    fn push_no_type_params_warning(
        &mut self,
        name: &str,
        args: &[crate::ast::TypeAnnotation],
        span: crate::source_analysis::Span,
    ) {
        let args_str = args
            .iter()
            .map(|p| p.type_name().to_string())
            .collect::<Vec<_>>()
            .join(", ");
        self.diagnostics.push(
            Diagnostic::warning(
                format!("{name} has no type parameters but was given type arguments"),
                span,
            )
            .with_category(DiagnosticCategory::Type)
            .with_hint(format!(
                "Remove the type arguments: use {name} instead of {name}({args_str})"
            )),
        );
    }

    /// Check the type arguments within a single type annotation.
    ///
    /// For `TypeAnnotation::Generic`, warns when the base has no type
    /// parameters; recurses into nested annotations.
    fn check_type_arguments_in_annotation(
        &mut self,
        ann: &crate::ast::TypeAnnotation,
        hierarchy: &ClassHierarchy,
        protocol_registry: &ProtocolRegistry,
    ) {
        use crate::ast::TypeAnnotation;

        match ann {
            TypeAnnotation::Generic {
                base,
                parameters,
                span,
            } => {
                // ADR 0108 hot-reload re-check trigger: the aliases a generic's
                // type arguments name are dependencies of this module (a
                // default-less `state: xs :: List(Small)` and a superclass
                // type argument have no other recorder).
                for p in parameters {
                    let (_, deps) =
                        super::type_resolver::resolve_type_annotation_with_alias_deps_in(
                            p,
                            &super::type_resolver::SubstitutionMap::new(),
                            None,
                            self.alias_registry.as_deref(),
                            Some(hierarchy),
                        );
                    self.referenced_aliases.extend(deps);
                }

                // Warn when type args are provided for a class with no type params.
                // Classes with variadic positional type args are exempt:
                // `Block(E, Boolean)` describes a closure signature, and
                // `Tuple(T1, …, Tn)` is the positional tuple type the checker
                // itself infers for tuple literals and FFI specs (BT-4220).
                let alias = self
                    .alias_registry
                    .as_deref()
                    .and_then(|registry| registry.get(&base.name))
                    .map(|info| (info.name.clone(), info.params.clone()));
                let has_type_params = if WellKnownClass::from_str(&base.name)
                    .is_some_and(WellKnownClass::has_variadic_type_args)
                {
                    true
                } else if let Some((name, params)) = &alias {
                    // ADR 0164 §5: a parametric alias given the wrong
                    // number of arguments warns (a missing one is
                    // `Dynamic`, an extra one ignored); one without
                    // parameters takes the class wording below.
                    if !params.is_empty() && params.len() != parameters.len() {
                        self.push_alias_arity_warning(name, params, parameters.len(), *span);
                    }
                    !params.is_empty()
                } else if let Some(class_info) = hierarchy.get_class(&base.name) {
                    // A generic class given the wrong number of arguments
                    // warns; a bare one (no `Generic` node) never gets here.
                    self.check_arity(&base.name, &class_info.type_params, parameters.len(), *span);
                    !class_info.type_params.is_empty()
                } else if let Some(proto_info) = protocol_registry.get(&base.name) {
                    self.check_arity(&base.name, &proto_info.type_params, parameters.len(), *span);
                    !proto_info.type_params.is_empty()
                } else {
                    true // Unknown type — don't warn (may be defined elsewhere)
                };

                if !has_type_params {
                    self.push_no_type_params_warning(&base.name, parameters, *span);
                }

                // Recurse into nested type annotations (e.g., `Result(Array(Integer), Error)`)
                for param in parameters {
                    self.check_type_arguments_in_annotation(param, hierarchy, protocol_registry);
                }
            }
            TypeAnnotation::Union { types, .. } => {
                for ty in types {
                    self.check_type_arguments_in_annotation(ty, hierarchy, protocol_registry);
                }
            }
            TypeAnnotation::Difference { base, excluded, .. } => {
                self.check_type_arguments_in_annotation(base, hierarchy, protocol_registry);
                self.check_type_arguments_in_annotation(excluded, hierarchy, protocol_registry);
            }
            TypeAnnotation::Intersection { left, right, .. } => {
                self.check_type_arguments_in_annotation(left, hierarchy, protocol_registry);
                self.check_type_arguments_in_annotation(right, hierarchy, protocol_registry);
            }
            TypeAnnotation::Shape { fields, .. } => {
                for field in fields {
                    self.check_type_arguments_in_annotation(
                        &field.value,
                        hierarchy,
                        protocol_registry,
                    );
                }
            }
            // Simple, SelfType, Singleton — no nested generics to check
            _ => {}
        }
    }

    /// Check generic type argument variance across a module (ADR 0068 Phase 2f).
    ///
    /// Walks message sends and state declarations looking for places where a generic
    /// type (e.g., `Array(Integer)`) is used where a differently-parameterized generic
    /// is expected (e.g., `Array(Printable)`). Checks variance rules:
    /// - Sealed Value classes are covariant: `Array(Integer)` assignable to `Array(Printable)`
    ///   if Integer conforms to Printable
    /// - Actor classes are invariant: type args must match exactly
    pub(super) fn check_generic_variance_in_module(
        &mut self,
        module: &Module,
        hierarchy: &ClassHierarchy,
    ) {
        // Check state field declarations with generic type annotations
        for class in &module.classes {
            for state_decl in &class.state {
                if let Some(TypeAnnotation::Generic { .. }) = state_decl.type_annotation {
                    self.check_state_variance(class, state_decl, hierarchy);
                }
            }
        }

        // Check message send arguments with generic parameter types
        // (nested sends included, as in the conformance pass).
        for (expr, in_class_method) in checked_expressions(module) {
            crate::ast_walker::walk_sends(expr, &mut |send| {
                self.check_variance_for_send(&send, in_class_method, hierarchy);
            });
        }
    }

    /// Check variance for a state field with a generic type annotation.
    ///
    /// When a state field is declared as `field: items :: Array(Printable) = Array new`,
    /// checks that the default value's type (if inferred) is compatible with variance rules.
    fn check_state_variance(
        &mut self,
        class: &crate::ast::ClassDefinition,
        state_decl: &crate::ast::StateDeclaration,
        hierarchy: &ClassHierarchy,
    ) {
        if state_decl.default_value.is_none() {
            return;
        }
        let Some(ref type_annotation) = state_decl.type_annotation else {
            return;
        };

        // Resolve the declared type through the alias table before
        // comparing against the default value's inferred type — mirroring
        // `check_state_defaults`'s alias-aware resolution (its same-file
        // sibling, ADR 0108). This method is only reached
        // for `TypeAnnotation::Generic` fields (see
        // `check_generic_variance_in_module`'s caller-side gate), so the
        // alias in question is typically a type *argument* — e.g. `field:
        // items :: Array(RestartStrategy) = Array new` — and
        // `resolve_type_annotation_with_alias_deps` recurses into `Generic`
        // parameters, expanding the alias before `assignable_with_variance`
        // ever sees it, instead of comparing against its opaque unresolved name.
        let (resolved_declared, alias_deps) =
            super::type_resolver::resolve_type_annotation_with_alias_deps_in(
                type_annotation,
                &super::type_resolver::SubstitutionMap::new(),
                None,
                self.alias_registry.as_deref(),
                Some(hierarchy),
            );
        self.referenced_aliases.extend(alias_deps);
        let declared_type = resolved_declared.display_annotation();
        // Read the pre-computed type instead of re-inferring: `inference/
        // mod.rs::check_module` (Phase 1) already inferred this same
        // default-value expression and cached it in `state_default_types`
        // (BT-3481) — the same entry `validation/construction.rs::check_state_defaults`
        // reads. Looking it up here (Phase 2f, which always runs after
        // Phase 1) keeps the module dependency direction one-way and avoids
        // inferring the same expression twice.
        let Some(inferred) = self
            .state_default_types
            .get(&(class.name.name.clone(), state_decl.name.name.clone()))
            .cloned()
        else {
            return;
        };

        let InferredType::Known {
            class_name: value_type,
            ..
        } = &inferred
        else {
            return;
        };

        if !assignable_with_variance(&inferred, &resolved_declared, &self.cx(hierarchy)) {
            // Render `UndefinedObject` as `Nil` in user-facing messages.
            let declared_display = InferredType::class_name_for_diagnostic(declared_type.as_str());
            let value_display = InferredType::class_name_for_diagnostic(value_type.as_str());
            self.diagnostics.push(
                Diagnostic::warning(
                    format!(
                        "Type mismatch: state `{}` declared as {declared_display}, default is {value_display}",
                        state_decl.name.name
                    ),
                    state_decl.span,
                )
                .with_category(DiagnosticCategory::Type)
                .with_hint(format!(
                    "Default value type {value_display} is not compatible with {declared_display}"
                )),
            );
        }
    }

    /// The declared parameter `declared` as a structured type: with the
    /// receiver's class type parameters substituted when it names any, else read
    /// through the boundary.
    fn variance_expected_type(
        declared: &DeclaredType,
        class_subst: &HashMap<EcoString, InferredType>,
        hierarchy: &ClassHierarchy,
    ) -> InferredType {
        if !class_subst.is_empty()
            && TypeChecker::declared_references_class_param(declared, class_subst)
        {
            TypeChecker::resolve_type_param(declared, class_subst, &HashMap::new(), hierarchy)
        } else {
            resolve_declared_boundary(declared, hierarchy, None, None, None).0
        }
    }

    /// Checks one send's generic arguments
    /// ([`Self::check_generic_variance_in_module`]).
    fn check_variance_for_send(
        &mut self,
        send: &crate::ast_walker::SendRef<'_>,
        in_class_method: bool,
        hierarchy: &ClassHierarchy,
    ) {
        let receiver = send.receiver;
        let selector = send.selector;
        let arguments = send.arguments;
        // Check if any argument has generic type args that need variance checking
        if let Some(receiver_type) = self.type_map.get(receiver.span())
            && let InferredType::Known {
                class_name,
                type_args: ref receiver_type_args,
                ..
            } = receiver_type.without_exclusion().clone()
        {
            let sel_name = selector.name();
            // `self` in a class method is recorded as the instance type.
            let method = if in_class_method && receiver.is_self_or_super() {
                hierarchy.find_class_method(&class_name, &sel_name)
            } else {
                hierarchy.find_method(&class_name, &sel_name)
            };
            if let Some(method) = method {
                // Substitution map from the receiver's own
                // class-level generic type-param names (e.g. `E` in
                // `List(E)`) to its concrete `receiver_type_args`
                // (e.g. `List(Integer)` gives `{E -> Integer}`).
                // Without this, a declared parameter type naming a
                // class type param (`List(E)`, `Dictionary(K, V)`)
                // never matched `class_subst`'s keys below and
                // `assignable_with_variance` compared the
                // argument against the literal unresolved param
                // name, which — like a bare `E`/`V`/`K` anywhere
                // else in the checker — is treated as a wildcard
                // and always passes.
                // Widen singleton (or union-of-singleton)
                // substitution values to `Symbol` — see the
                // identical widening and its doc in
                // `validation/`'s `check_argument_types`
                // (`widen_singleton_type_arg`). Without this, a
                // `Dictionary`/`List`/`Result` inferred from
                // symbol literals (`d1 merge: d2` with
                // differently-keyed dict literals, `#(#a, #b) ++
                // #(#c, #d)`, `Result ok: #active`) would compare
                // its narrow substituted type arg invariantly
                // against a different literal's singleton and
                // flag entirely correct code as a mismatch.
                let class_subst: HashMap<EcoString, InferredType> =
                    TypeChecker::build_inherited_substitution_map(
                        &self.resolution_context(hierarchy),
                        hierarchy,
                        &class_name,
                        receiver_type_args,
                        &method.defined_in,
                    )
                    .into_iter()
                    .map(|(param, ty)| (param, TypeChecker::widen_singleton_type_arg(&ty)))
                    .collect();
                for (i, arg) in arguments.iter().enumerate() {
                    if let Some(Some(expected_declared)) = method.param_types.get(i) {
                        // BT-4385: a list literal judged element
                        // by element is not judged again whole.
                        if self
                            .list_literal_element_expectation(
                                arg,
                                expected_declared,
                                &class_name,
                                hierarchy,
                            )
                            .is_some()
                        {
                            continue;
                        }
                        // ADR 0102: a value of `A & B` is a value of each
                        // operand, so each generic operand is checked on its
                        // own; the whole `A(X) & P` rendering is no generic
                        // type the variance rule can compare (BT-5360).
                        for expected_declared in expected_declared.intersection_operands() {
                            // The declared operand, with the receiver's class
                            // type parameters substituted, as a structured type.
                            let expected_resolved = Self::variance_expected_type(
                                expected_declared,
                                &class_subst,
                                hierarchy,
                            );
                            let expected_ty = expected_resolved.display_name();
                            // Only check when expected type is generic
                            if mentions_type_args(&expected_resolved)
                                && let Some(arg_type) = self.type_map.get(arg.span()).map(InferredType::without_exclusion)
                                && let InferredType::Known { type_args, .. } = arg_type
                                && !type_args.is_empty()
                                // A shape is judged by the shape rules at the
                                // argument check (ADR 0147), not again here.
                                && !arg_type.contains_shape(&self.cx(hierarchy))
                                && !self.declared_may_be_shape(expected_declared)
                            {
                                let arg_str = arg_type.display_annotation();
                                if !assignable_with_variance(
                                    arg_type,
                                    &expected_resolved,
                                    &self.cx(hierarchy),
                                ) {
                                    let param_pos = i + 1;
                                    // Render `UndefinedObject` as `Nil` in user-facing messages.
                                    let expected_display = InferredType::class_name_for_diagnostic(
                                        expected_ty.as_str(),
                                    );
                                    let arg_display =
                                        InferredType::class_name_for_diagnostic(arg_str.as_str());
                                    let message =
                                        super::validation::arguments::argument_type_message(
                                            param_pos,
                                            &sel_name,
                                            &class_name,
                                            &expected_display,
                                            &arg_display,
                                        );
                                    let hint = format!(
                                        "Type arguments are not compatible: expected {expected_display}, got {arg_display}"
                                    );
                                    // The argument check (`check_known_arg`) compares
                                    // a bare argument's type arguments too (BT-6350):
                                    // it judged this argument, whatever it reported.
                                    if self.judged_type_arg_spans.contains(&arg.span()) {
                                        continue;
                                    }
                                    self.diagnostics.push(
                                        Diagnostic::warning(message, arg.span())
                                            .with_category(DiagnosticCategory::Type)
                                            .with_hint(hint),
                                    );
                                }
                            }
                        }
                    }
                }
            }
        }
    }
}

/// Every expression of `module` whose sends the module-walking passes check,
/// with whether it stands in a class method, where a send to `self` or `super`
/// goes to the class side: method bodies, slot defaults and top-level
/// statements.
fn checked_expressions(module: &Module) -> impl Iterator<Item = (&Expression, bool)> {
    let class_methods = module.classes.iter().flat_map(|class| {
        let instance_side = class.methods.iter().map(|method| (method, false));
        instance_side.chain(class.class_methods.iter().map(|method| (method, true)))
    });
    let standalone = module
        .method_definitions
        .iter()
        .map(|definition| (&definition.method, definition.is_class_method));
    class_methods
        .chain(standalone)
        .flat_map(|(method, in_class_method)| {
            method
                .body
                .iter()
                .map(move |stmt| (&stmt.expression, in_class_method))
        })
        .chain(module.state_default_exprs().map(|expr| (expr, false)))
        .chain(
            module
                .expressions
                .iter()
                .map(|stmt| (&stmt.expression, false)),
        )
}

/// Whether `ty` carries type arguments anywhere at its top level: a generic
/// class, or a union with such a member. The variance rule has nothing to say
/// about a type without any.
fn mentions_type_args(ty: &InferredType) -> bool {
    match ty {
        InferredType::Known { type_args, .. } => !type_args.is_empty(),
        InferredType::Union { members, .. } => members.iter().any(mentions_type_args),
        _ => false,
    }
}
