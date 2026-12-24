// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Override compatibility checks: parameter and return types of an override against the method it overrides.
//!
//! **DDD Context:** Semantic Analysis

use crate::ast::TypeAnnotation;
use crate::semantic_analysis::class_hierarchy::{ClassHierarchy, DeclaredType};
use crate::source_analysis::{Diagnostic, DiagnosticCategory};
use ecow::EcoString;

use super::super::InferredType;
use super::super::TypeChecker;
use super::super::assignability::{
    Mode, assignable_in, resolve_declared_boundary, return_refinement,
};
use super::super::diagnostic_facts::OverrideReturnWidening;
use super::super::inference::generics::SelfAppliedTarget;
use super::super::type_resolver;

impl TypeChecker {
    /// Emit an error for any parameter annotated with `Self`.
    ///
    /// `Self` is only valid in return position (TypeScript `this` return type).
    /// Using it as a parameter type is unsound in the presence of subclassing
    /// (Eiffel's mistake) and is rejected at the semantic analysis level.
    pub(in super::super) fn check_no_self_in_params(
        &mut self,
        method: &crate::ast::MethodDefinition,
        class_name: &EcoString,
    ) {
        let selector = method.selector.name();
        for param in &method.parameters {
            if matches!(
                param.type_annotation,
                Some(TypeAnnotation::SelfType { .. } | TypeAnnotation::SelfClass { .. })
            ) {
                let label = if matches!(
                    param.type_annotation,
                    Some(TypeAnnotation::SelfClass { .. })
                ) {
                    "Self class"
                } else {
                    "Self"
                };
                self.diagnostics.push(
                    Diagnostic::error(
                        format!(
                            "`{label}` cannot be used as a parameter type in `{class_name}::{selector}` (only valid in return position)"
                        ),
                        param.name.span,
                    )
                    .with_hint(format!(
                        "Use the concrete class name instead of `{label}` for parameter types"
                    ))
                    .with_category(DiagnosticCategory::Type),
                );
            }
        }
    }

    /// The inherited method `selector` on the instance or class side
    /// (BT-5026): class-side overrides are checked against class-side parents
    /// with the same rules as instance-side ones.
    fn find_on_side<'h>(
        hierarchy: &'h ClassHierarchy,
        class_name: &str,
        selector: &str,
        is_class_method: bool,
    ) -> Option<&'h crate::semantic_analysis::class_hierarchy::MethodInfo> {
        if is_class_method {
            hierarchy.find_class_method(class_name, selector)
        } else {
            hierarchy.find_method(class_name, selector)
        }
    }

    /// Check that a child method's parameter types are compatible with its
    /// parent's: a parameter may take more than the parent's, never less, as a
    /// caller holding a parent-typed receiver passes whatever the parent takes.
    /// A protocol takes every class that conforms to it, so with `Good`
    /// conforming to `Engine` a `:: Good` may become `:: Engine`, not the
    /// other way round, and a class that does not conform may become neither
    /// (BT-7114).
    pub(in super::super) fn check_override_param_compatibility(
        &mut self,
        method: &crate::ast::MethodDefinition,
        class_name: &EcoString,
        is_class_method: bool,
        hierarchy: &ClassHierarchy,
    ) {
        let selector = method.selector.name();
        let Some(class_info) = hierarchy.get_class(class_name) else {
            return;
        };
        let Some(ref superclass) = class_info.superclass else {
            return;
        };
        let Some(parent_method) =
            Self::find_on_side(hierarchy, superclass, &selector, is_class_method)
        else {
            return;
        };
        if parent_method.param_types.is_empty() {
            return;
        }

        // Get child param types from MethodInfo
        let Some(child_method) =
            Self::find_on_side(hierarchy, class_name, &selector, is_class_method)
        else {
            return;
        };

        for (i, (child_ty, parent_ty)) in child_method
            .param_types
            .iter()
            .zip(parent_method.param_types.iter())
            .enumerate()
        {
            let (Some(child_t), Some(parent_t)) = (child_ty, parent_ty) else {
                continue;
            };
            // Both declared types read once through the boundary (aliases
            // expanded, `Self` opaque, a shape a shape), then the lenient
            // rule. Parameters are contravariant (BT-6320): the parent's
            // parameter type fits the child's, so an override may widen a
            // parameter but not narrow it.
            let read = |declared: &DeclaredType| {
                let (resolved, alias_deps) = resolve_declared_boundary(
                    declared,
                    hierarchy,
                    self.alias_registry.as_deref(),
                    self.protocol_registry.as_deref(),
                    None,
                );
                self.referenced_aliases.extend(alias_deps);
                resolved
            };
            let (child_r, parent_r) = (read(child_t), read(parent_t));
            let compatible = assignable_in(&parent_r, &child_r, &self.cx(hierarchy), Mode::Lenient);
            if !compatible {
                let param_pos = i + 1;
                let diag =
                    Diagnostic::warning(
                        format!(
                            "Parameter {param_pos} of '{selector}' in {class_name} has type {child_t}, incompatible with parent's {parent_t}"
                        ),
                        method.span,
                    )
                    .with_category(DiagnosticCategory::Type)
                    .with_hint(format!("Parent class {superclass} declares parameter type {parent_t}"));
                self.diagnostics
                    .push(self.with_missing_protocol_methods(diag, &parent_r, &child_r, hierarchy));
            }
        }
    }

    /// Check that a child method's *declared* return type refines the
    /// inherited method's declared return type (BT-4175).
    ///
    /// Return types are covariant: an override may narrow (`-> Integer` for
    /// a parent `-> Number`) but not widen or change it — a caller holding a
    /// parent-typed receiver statically sees the parent's return type. Only
    /// explicit annotations on the child are compared (an unannotated
    /// override has nothing declared to contradict), and the rule is
    /// [`return_refinement`], a protocol judged by conformance (`-> Good` for
    /// a parent `-> Engine`, not `-> Engine` for a parent `-> Good`; BT-7114)
    /// and an alias by what it stands for. Warning severity, like the
    /// parameter check (ADR 0025); suppress a deliberate widening with
    /// `@expect type` on the method.
    pub(in super::super) fn check_override_return_compatibility(
        &mut self,
        method: &crate::ast::MethodDefinition,
        class_name: &EcoString,
        is_class_method: bool,
        hierarchy: &ClassHierarchy,
    ) {
        // Judge *this* definition's own annotation: a class body and a
        // standalone `Class >> sel` can both define `sel`, and the hierarchy
        // keeps only one of them (BT-4239).
        let Some(own_rt) = method.return_type.as_ref().map(DeclaredType::from) else {
            return;
        };
        let selector = method.selector.name();
        let mut alias_deps = Vec::new();
        let mut read = |declared: &DeclaredType| {
            let (resolved, deps) = resolve_declared_boundary(
                declared,
                hierarchy,
                self.alias_registry.as_deref(),
                self.protocol_registry.as_deref(),
                None,
            );
            alias_deps.extend(deps);
            resolved
        };
        let widening = Self::override_return_widening(
            class_name,
            &selector,
            &own_rt,
            is_class_method,
            hierarchy,
            &mut |child, parent| {
                return_refinement(&read(child), &read(parent), &self.cx(hierarchy))
            },
        );
        let resolved = widening
            .as_ref()
            .map(|widening| (read(&widening.child_rt), read(&widening.parent_rt)));
        self.referenced_aliases.extend(alias_deps);
        let (Some(widening), Some((child, parent))) = (widening, resolved) else {
            return;
        };
        let OverrideReturnWidening {
            child_rt,
            parent_rt,
            parent_class,
        } = widening;
        let diag =
            Diagnostic::warning(
                format!(
                    "Return type of '{selector}' in {class_name} is {child_rt}, incompatible with parent's {parent_rt}"
                ),
                method.span,
            )
            .with_category(DiagnosticCategory::Type)
            .with_hint(format!(
                "{parent_class} declares return type {parent_rt}; an override may narrow it but not widen it"
            ));
        self.diagnostics
            .push(self.with_missing_protocol_methods(diag, &child, &parent, hierarchy));
    }

    /// `Self(arguments)` declared on `declaring_class`, as it resolves for
    /// `class_name` written with its own type parameters: `List(R)` for
    /// `List`, `Dictionary(K, R)` for `Dictionary`, `String` for an
    /// unparameterised `String`, `Collection(R)` for `Interval` (see
    /// [`SelfAppliedTarget`]).
    fn self_applied_declared(
        hierarchy: &ClassHierarchy,
        class_name: &str,
        declaring_class: &EcoString,
        arguments: &[DeclaredType],
    ) -> DeclaredType {
        match Self::self_applied_target(hierarchy, class_name, declaring_class) {
            SelfAppliedTarget::Receiver(positions) => {
                let mut parameters: Vec<DeclaredType> = hierarchy
                    .get_class(class_name)
                    .map(|info| info.type_params.iter().map(DeclaredType::simple).collect())
                    .unwrap_or_default();
                for (j, position) in positions.into_iter().enumerate() {
                    if let (Some(slot), Some(arg)) =
                        (parameters.get_mut(position), arguments.get(j))
                    {
                        *slot = arg.clone();
                    }
                }
                DeclaredType::generic(class_name, parameters)
            }
            SelfAppliedTarget::Raw => DeclaredType::simple(class_name),
            SelfAppliedTarget::Declaring => {
                DeclaredType::generic(declaring_class.clone(), arguments.to_vec())
            }
        }
    }

    /// The child's method-local type-variable names renamed to the parent's
    /// (`Block(E, T)` overriding `Block(E, R)` binds `T` to `R`), read off
    /// the two methods' parameter types position by position. A name is
    /// method-local when it names no class and the resolver reads it as a
    /// type variable.
    fn method_local_renames(
        child: &[Option<DeclaredType>],
        parent: &[Option<DeclaredType>],
        hierarchy: &ClassHierarchy,
    ) -> Vec<(EcoString, DeclaredType)> {
        fn walk(
            child: &DeclaredType,
            parent: &DeclaredType,
            hierarchy: &ClassHierarchy,
            out: &mut Vec<(EcoString, DeclaredType)>,
        ) {
            match (child, parent) {
                (DeclaredType::Simple(a), DeclaredType::Simple(b)) => {
                    let is_var = |n: &EcoString| {
                        matches!(
                            type_resolver::resolve_bare_declared_name(n, hierarchy),
                            InferredType::TypeVar { .. }
                        )
                    };
                    if a != b && is_var(a) && is_var(b) && !out.iter().any(|(n, _)| n == a) {
                        out.push((a.clone(), DeclaredType::Simple(b.clone())));
                    }
                }
                (
                    DeclaredType::Generic {
                        base: cb,
                        parameters: cp,
                    },
                    DeclaredType::Generic {
                        base: pb,
                        parameters: pp,
                    },
                ) if cb == pb => {
                    for (c, p) in cp.iter().zip(pp) {
                        walk(c, p, hierarchy, out);
                    }
                }
                _ => {}
            }
        }
        let mut out = Vec::new();
        for (c, p) in child.iter().zip(parent) {
            if let (Some(c), Some(p)) = (c, p) {
                walk(c, p, hierarchy, &mut out);
            }
        }
        out
    }

    /// The incompatible override `check_override_return_compatibility`
    /// reports for a `class_name>>selector` declared `-> child_rt`, if any:
    /// `child_rt` does not refine the return type inherited from the
    /// superclass. `None` when there is no annotated inherited declaration,
    /// either side names a class type parameter (no substitution here), or
    /// the override refines its parent, which `refines(child, parent)` judges
    /// in the caller's context. Shared with
    /// [`ProtocolRegistry::conformance_return_type_mismatches`], which leaves
    /// exactly these mismatches to the override site (BT-4175).
    pub(crate) fn override_return_widening(
        class_name: &str,
        selector: &str,
        child_rt: &DeclaredType,
        is_class_method: bool,
        hierarchy: &ClassHierarchy,
        refines: &mut dyn FnMut(&DeclaredType, &DeclaredType) -> bool,
    ) -> Option<OverrideReturnWidening> {
        let superclass = hierarchy.get_class(class_name)?.superclass.clone()?;
        let parent_method = Self::find_on_side(hierarchy, &superclass, selector, is_class_method)?;
        let parent_rt = parent_method.return_type.clone()?;
        // `Self(…)`: the override must refine the parent's `Self(…)` as it
        // resolves for this class, its method-local names (`R`) compared up
        // to renaming. Class parameters stay opaque on both sides.
        if let DeclaredType::SelfApplied(arguments) = &parent_rt {
            let child_method =
                Self::find_on_side(hierarchy, class_name, selector, is_class_method)?;
            let renamed = child_rt.substitute(&Self::method_local_renames(
                &child_method.param_types,
                &parent_method.param_types,
                hierarchy,
            ));
            let expected = Self::self_applied_declared(
                hierarchy,
                class_name,
                &parent_method.defined_in,
                arguments,
            );
            // The refinement rule passes any type naming a type variable
            // (`R` is opaque), so the classes are also compared with their
            // arguments erased: `String` is not a `Sub(R)` whatever `R` is.
            if refines(&renamed, &expected)
                && refines(
                    &erase_type_arguments(&renamed),
                    &erase_type_arguments(&expected),
                )
            {
                return None;
            }
            return Some(OverrideReturnWidening {
                child_rt: child_rt.clone(),
                parent_rt,
                parent_class: parent_method.defined_in.clone(),
            });
        }
        // Class type params (possibly multi-letter, which the shared rule's
        // single-letter heuristic would miss) have no substitution here.
        let parent_class = parent_method.defined_in.clone();
        let type_params: Vec<EcoString> = [class_name, parent_class.as_str()]
            .into_iter()
            .filter_map(|c| hierarchy.get_class(c))
            .flat_map(|c| c.type_params.iter().cloned())
            .collect();
        if child_rt.mentions_any(&type_params)
            || parent_rt.mentions_any(&type_params)
            || refines(child_rt, &parent_rt)
        {
            return None;
        }
        Some(OverrideReturnWidening {
            child_rt: child_rt.clone(),
            parent_rt,
            parent_class,
        })
    }
}

/// `ty` with the arguments of every top-level generic dropped (`List(R)` is
/// `List`, `List(R) | Nil` is `List | Nil`), for comparing classes alone.
fn erase_type_arguments(ty: &DeclaredType) -> DeclaredType {
    match ty {
        DeclaredType::Generic { base, .. } => DeclaredType::Simple(base.clone()),
        DeclaredType::Union(members) => {
            DeclaredType::Union(members.iter().map(erase_type_arguments).collect())
        }
        other => other.clone(),
    }
}
