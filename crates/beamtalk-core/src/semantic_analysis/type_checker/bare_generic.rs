// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Bare-generic provenance (ADR 0166 §3a).
//!
//! **DDD Context:** Semantic Analysis
//!
//! A declaration such as `bodies :: List` names a generic collection class
//! with no type arguments, so the element type is never substituted: a block
//! parameter of `bodies do: [:o | ...]` and the result of `bodies first` are
//! `Dynamic`, and every send to them is a dynamic send. This module records,
//! during type checking, *which* bare-generic declaration such an element
//! came from, so the `untyped-element-send` lint (`beamtalk-lint`) can name
//! the annotation to change without depending on codegen.
//!
//! The facts flow like the other `TypeEnv` flow facts (`known_remote`,
//! `raw_binary`): a binding carries a [`BareGenericFact`] until it is
//! written, and every *use* of a binding whose fact still matches its type
//! is recorded in the [`TypeMap`](super::TypeMap) by expression span:
//!
//! - a **collection** fact starts at a declaration in this module whose
//!   annotation is a bare collection class (a method parameter, an annotated
//!   local, a field read, or the result of a send to a method of this module
//!   whose return annotation is bare); it flows through plain assignment;
//! - an **element** fact starts at a collection block's parameter (`do:`,
//!   `collect:`, `inject:into:`'s element, ...) or at a send whose declared
//!   return type is the class's own type parameter (`first`, `last`, `at:`,
//!   `detect:`, ...), when the receiver carries a collection fact; it flows
//!   through plain assignment too.
//!
//! An explicit `List(Dynamic)` has a type argument, so it is not bare and
//! never starts a fact: that is the opt-out (ADR 0166, maintainer decision
//! 11).

use super::{EnvKey, InferredType, TypeChecker, TypeEnv};
use crate::ast::{Expression, Module, ParameterDefinition, TypeAnnotation};
use crate::semantic_analysis::class_hierarchy::{ClassHierarchy, DeclaredType};
use crate::source_analysis::Span;
use ecow::EcoString;
use std::collections::HashMap;

/// The collection class every bare generic the lint tracks descends from.
const COLLECTION_ROOT: &str = "Collection";

/// A declaration whose annotation names a generic collection class with no
/// type arguments (`bodies :: List`, `-> Dictionary`, `field: xs :: Set`).
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct BareGenericDeclaration {
    /// The span of the bare annotation itself (`List` in `bodies :: List`).
    pub annotation_span: Span,
    /// The declaration as written, for messages: `bodies :: List`,
    /// `items -> List`.
    pub label: EcoString,
    /// The bare class named (`List`).
    pub class_name: EcoString,
    /// The suggested annotation with the element types spelled out as the
    /// class's type parameters (`List(E)`, `Dictionary(K, V)`).
    pub parameterised: EcoString,
}

/// What a binding or expression is, with respect to a bare generic.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) enum BareGenericFact {
    /// The bare collection itself.
    Collection(BareGenericDeclaration),
    /// An element of the bare collection (an unsubstituted type parameter).
    Element(BareGenericDeclaration),
}

impl BareGenericFact {
    /// Whether the fact still describes a value of type `ty`: a collection
    /// fact needs the bare class itself, an element fact an unsubstituted
    /// (`Dynamic`, never explicitly declared) type. Anything else means a
    /// narrowing or a rebinding has replaced the value's type.
    pub(super) fn holds_for(&self, ty: &InferredType) -> bool {
        match self {
            Self::Collection(decl) => matches!(
                ty,
                InferredType::Known { class_name, type_args, .. }
                    if *class_name == decl.class_name && type_args.is_empty()
            ),
            Self::Element(_) => matches!(
                ty,
                InferredType::Dynamic(reason)
                    if *reason != super::DynamicReason::ExplicitDynamic
            ),
        }
    }
}

/// The bare-generic declarations of the module being checked that a send
/// or a field read reaches from outside the declaring method: field
/// annotations (instance side, read directly or through their getter) and
/// method return annotations, keyed by `(class, selector or field, class
/// side)`.
pub(super) type ModuleBareGenerics = HashMap<(EcoString, EcoString, bool), BareGenericDeclaration>;

/// The type parameters of `class_name` (empty for a non-generic class).
fn type_params<'h>(hierarchy: &'h ClassHierarchy, class_name: &str) -> &'h [EcoString] {
    hierarchy
        .get_class(class_name)
        .map_or(&[], |info| info.type_params.as_slice())
}

/// The bare-generic declaration `annotation` makes, if it names a generic
/// collection class with no type arguments. `name` is the declared name
/// (`bodies`) and `separator` sits between it and the type (`" :: "` or
/// `" -> "`).
pub(super) fn bare_generic_declaration(
    annotation: &TypeAnnotation,
    name: &str,
    separator: &str,
    hierarchy: &ClassHierarchy,
) -> Option<BareGenericDeclaration> {
    let TypeAnnotation::Simple(ident) = annotation else {
        return None;
    };
    let class_name = &ident.name;
    let params = type_params(hierarchy, class_name);
    if params.is_empty() {
        return None;
    }
    if class_name.as_str() != COLLECTION_ROOT
        && !hierarchy.is_subclass_of(class_name, COLLECTION_ROOT)
    {
        return None;
    }
    Some(BareGenericDeclaration {
        annotation_span: ident.span,
        label: format!("{name}{separator}{class_name}").into(),
        class_name: class_name.clone(),
        parameterised: format!("{class_name}({})", params.join(", ")).into(),
    })
}

/// Whether `declared` is one of `defining_class`'s own type parameters
/// (`E` for `List`, `K`/`V` for `Dictionary`): a block parameter or a return
/// of that type is an element of a bare receiver.
pub(super) fn is_class_type_param(
    declared: &DeclaredType,
    defining_class: &str,
    hierarchy: &ClassHierarchy,
) -> bool {
    matches!(declared, DeclaredType::Simple(name)
        if type_params(hierarchy, defining_class).contains(name))
}

/// Index the module's field and return-type bare generics
/// ([`ModuleBareGenerics`]).
pub(super) fn index_module(module: &Module, hierarchy: &ClassHierarchy) -> ModuleBareGenerics {
    let mut index = ModuleBareGenerics::new();
    for class in &module.classes {
        let class_name = &class.name.name;
        for field in &class.state {
            if let Some(ann) = &field.type_annotation
                && let Some(decl) =
                    bare_generic_declaration(ann, &field.name.name, " :: ", hierarchy)
            {
                index.insert((class_name.clone(), field.name.name.clone(), false), decl);
            }
        }
        let sides = [(&class.methods, false), (&class.class_methods, true)];
        for (methods, class_side) in sides {
            for method in methods {
                let selector = method.selector.name();
                if let Some(ann) = &method.return_type
                    && let Some(decl) = bare_generic_declaration(ann, &selector, " -> ", hierarchy)
                {
                    index.insert((class_name.clone(), selector, class_side), decl);
                }
            }
        }
    }
    index
}

impl TypeChecker {
    /// Record `fact` for the expression at `span` if it still describes the
    /// expression's type `ty` ([`BareGenericFact::holds_for`]), else forget
    /// any fact an earlier inference of the same expression recorded: the
    /// last inference wins, as it does for the expression's type.
    pub(super) fn record_bare_generic(
        &mut self,
        span: Span,
        fact: &BareGenericFact,
        ty: &InferredType,
    ) {
        if fact.holds_for(ty) {
            self.type_map.insert_bare_generic(span, fact.clone());
        } else {
            self.type_map.remove_bare_generic(span);
        }
    }

    /// Mark the method parameters whose annotation is a bare generic.
    pub(super) fn mark_bare_generic_params(
        parameters: &[ParameterDefinition],
        env: &mut TypeEnv,
        hierarchy: &ClassHierarchy,
    ) {
        for param in parameters {
            if let Some(ann) = &param.type_annotation
                && let Some(decl) =
                    bare_generic_declaration(ann, &param.name.name, " :: ", hierarchy)
            {
                env.mark_bare_generic(
                    EnvKey::local(param.name.name.clone()),
                    BareGenericFact::Collection(decl),
                );
            }
        }
    }

    /// The bare-generic declaration of `field`, read on an instance of
    /// `class_name`: declared by that class or an ancestor in this module.
    fn field_bare_generic(
        &self,
        class_name: &str,
        field: &str,
        hierarchy: &ClassHierarchy,
    ) -> Option<BareGenericDeclaration> {
        hierarchy.ancestors(class_name).find_map(|info| {
            self.module_bare_generics
                .get(&(info.name.clone(), EcoString::from(field), false))
                .cloned()
        })
    }

    /// ADR 0166 §3a: record the bare-generic provenance of an identifier or
    /// `self.field` read whose type is `ty`.
    pub(super) fn note_bare_generic_read(
        &mut self,
        expr: &Expression,
        ty: &InferredType,
        env: &TypeEnv,
        hierarchy: &ClassHierarchy,
    ) {
        let (span, field) = match expr {
            Expression::Identifier(ident) => {
                let key = EnvKey::local(ident.name.clone());
                if let Some(fact) = env.bare_generic(&key).cloned() {
                    self.record_bare_generic(ident.span, &fact, ty);
                    return;
                }
                // A bare identifier that is no local reads `self.<field>`.
                if env.get(&key).is_some()
                    || matches!(ident.name.as_str(), "self" | "true" | "false" | "nil")
                {
                    // No fact now: forget what an earlier inference recorded.
                    self.type_map.remove_bare_generic(ident.span);
                    return;
                }
                (ident.span, &ident.name)
            }
            Expression::FieldAccess {
                receiver,
                field,
                span,
            } if receiver.is_self() => (*span, &field.name),
            _ => return,
        };
        // From here the read can only carry a fact through a field
        // declaration; every other outcome clears an earlier record.
        let decl = if env.in_class_method {
            None
        } else if let Some(InferredType::Known { class_name, .. }) = env.get_local("self") {
            self.field_bare_generic(&class_name, field, hierarchy)
        } else {
            None
        };
        match decl {
            Some(decl) => self.record_bare_generic(span, &BareGenericFact::Collection(decl), ty),
            None => self.type_map.remove_bare_generic(span),
        }
    }

    /// ADR 0166 §3a: record the bare-generic provenance of a send's result,
    /// `ty`. A send to a bare collection whose declared return type is the
    /// class's own type parameter (`first`, `at:`, `detect:`) answers an
    /// element; a send to a method or field getter of this module whose
    /// annotation is bare answers the bare collection.
    #[allow(clippy::too_many_arguments)] // the send's parts, as inference holds them
    pub(super) fn note_bare_generic_send(
        &mut self,
        receiver: &Expression,
        receiver_ty: &InferredType,
        selector: &str,
        span: Span,
        ty: &InferredType,
        env: &TypeEnv,
        hierarchy: &ClassHierarchy,
    ) {
        let (class_name, class_side) = match receiver_ty {
            InferredType::Known { class_name, .. } => (
                class_name,
                Self::is_class_method_self_or_super(receiver, env),
            ),
            InferredType::Meta { class_name, .. } => (class_name, true),
            _ => return,
        };
        let method = if class_side {
            hierarchy.find_class_method(class_name, selector)
        } else {
            hierarchy.find_method(class_name, selector)
        };
        let Some(method) = method else {
            return;
        };
        if let Some(BareGenericFact::Collection(decl)) =
            self.type_map.bare_generic(receiver.span()).cloned()
            && !class_side
        {
            if method
                .return_type
                .as_ref()
                .is_some_and(|rt| is_class_type_param(rt, &method.defined_in, hierarchy))
            {
                self.record_bare_generic(span, &BareGenericFact::Element(decl), ty);
            }
            return;
        }
        let key = (
            method.defined_in.clone(),
            EcoString::from(selector),
            class_side,
        );
        if let Some(decl) = self.module_bare_generics.get(&key).cloned() {
            self.record_bare_generic(span, &BareGenericFact::Collection(decl), ty);
        }
    }

    /// ADR 0166 §3a: the bare-generic fact an assignment to a local gives
    /// its target: the annotation's own (`xs :: List := ...`), else the
    /// value's.
    pub(super) fn bare_generic_of_assignment(
        &self,
        target: &Expression,
        value: &Expression,
        annotation: Option<&TypeAnnotation>,
        hierarchy: &ClassHierarchy,
    ) -> Option<BareGenericFact> {
        let Expression::Identifier(target) = target else {
            return None;
        };
        match annotation {
            Some(ann) => bare_generic_declaration(ann, &target.name, " :: ", hierarchy)
                .map(BareGenericFact::Collection),
            None => self
                .type_map
                .bare_generic(value.unwrap_parens().span())
                .cloned(),
        }
    }

    /// ADR 0166 §3a: for each block parameter type of a collection method,
    /// the bare-generic declaration it is an element of — set when the
    /// receiver is a bare collection (`receiver`) and the parameter's
    /// declared type is one of the defining class's own type parameters that
    /// no substitution bound.
    pub(super) fn bare_generic_block_params(
        receiver: Option<&BareGenericDeclaration>,
        declared_params: &[DeclaredType],
        defining_class: &str,
        bound: &dyn Fn(&str) -> bool,
        hierarchy: &ClassHierarchy,
    ) -> Option<Vec<Option<BareGenericDeclaration>>> {
        let decl = receiver?;
        let params: Vec<Option<BareGenericDeclaration>> = declared_params
            .iter()
            .map(|p| {
                let element = is_class_type_param(p, defining_class, hierarchy)
                    && matches!(p, DeclaredType::Simple(name) if !bound(name));
                element.then(|| decl.clone())
            })
            .collect();
        params.iter().any(Option::is_some).then_some(params)
    }
}
