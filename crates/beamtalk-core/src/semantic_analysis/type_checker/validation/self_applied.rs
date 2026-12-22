// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Where `Self(T1, …, Tn)` may be written, and with how many arguments.
//!
//! **DDD Context:** Semantic Analysis
//!
//! `Self(…)` is the receiver's class with the declaring class's type
//! parameters replaced. It is only meaningful as the whole of a class
//! method's return type, on a class with type parameters, with one argument
//! per parameter. Every other use is an error:
//!
//! - anywhere other than the top level of a return type (a parameter, a
//!   field, a local, nested in a union or generic);
//! - on a class with no type parameters;
//! - with the wrong number of arguments;
//! - in a protocol, whose `Self` is a conforming class, not a declaring one;
//! - on a class-side method, whose receiver is a class object.

use std::collections::HashSet;

use crate::ast::{Expression, MethodDefinition, Module, TypeAnnotation};
use crate::ast_walker::{for_each_type_child, walk_expression};
use crate::semantic_analysis::class_hierarchy::ClassHierarchy;
use crate::source_analysis::{Diagnostic, DiagnosticCategory, MethodSide, Span};
use ecow::EcoString;

use super::super::TypeChecker;

/// The hint every misplaced `Self(…)` carries.
const PLACEMENT_HINT: &str =
    "write `-> Self(T)` as the whole return type of a method on a generic class";

impl TypeChecker {
    /// Reports every `Self(…)` written where it has no meaning (see the
    /// module docs).
    pub(in super::super) fn check_self_applied_in_module(
        &mut self,
        module: &Module,
        hierarchy: &ClassHierarchy,
    ) {
        // Provided protocol methods spliced into a class keep their span;
        // they are reported once, as the protocol's.
        let provided: HashSet<Span> = module
            .protocols
            .iter()
            .flat_map(|p| p.provided_methods.iter().map(|m| m.span))
            .collect();

        for class in &module.classes {
            for state in &class.state {
                if let Some(ann) = &state.type_annotation {
                    self.report_misplaced_self_applied(ann);
                }
                if let Some(default) = &state.default_value {
                    self.check_self_applied_in_expression(default);
                }
            }
        }
        for (class_name, side, method) in module.methods_with_owner() {
            if provided.contains(&method.span) {
                continue;
            }
            // A class-side method's receiver is the class object, which has
            // no type arguments to replace.
            let declaring = matches!(side, MethodSide::Instance).then_some(class_name);
            self.check_self_applied_in_method(method, declaring, hierarchy);
        }
        for protocol in &module.protocols {
            for sig in protocol
                .method_signatures
                .iter()
                .chain(protocol.class_method_signatures.iter())
            {
                let annotations = sig
                    .parameters
                    .iter()
                    .filter_map(|p| p.type_annotation.as_ref())
                    .chain(sig.return_type.as_ref());
                for ann in annotations {
                    self.report_misplaced_self_applied(ann);
                }
            }
            for method in &protocol.provided_methods {
                self.check_self_applied_in_method(method, None, hierarchy);
            }
        }
        for statement in &module.expressions {
            self.check_self_applied_in_expression(&statement.expression);
        }
    }

    /// One method: its return type may be `Self(…)` when `class_name` is the
    /// class whose instance method it is (`None` in a protocol or on the
    /// class side); everything else in its signature and body may not.
    fn check_self_applied_in_method(
        &mut self,
        method: &MethodDefinition,
        class_name: Option<&str>,
        hierarchy: &ClassHierarchy,
    ) {
        for param in &method.parameters {
            if let Some(ann) = &param.type_annotation {
                self.report_misplaced_self_applied(ann);
            }
        }
        match (&method.return_type, class_name) {
            (Some(TypeAnnotation::SelfApplied { arguments, span }), Some(class_name)) => {
                self.check_self_applied_arity(class_name, arguments.len(), *span, hierarchy);
                for arg in arguments {
                    self.report_misplaced_self_applied(arg);
                }
            }
            (Some(ann), _) => self.report_misplaced_self_applied(ann),
            (None, _) => {}
        }
        for statement in &method.body {
            self.check_self_applied_in_expression(&statement.expression);
        }
    }

    /// `Self(…)` on `class_name` needs a generic class and one argument per
    /// type parameter.
    fn check_self_applied_arity(
        &mut self,
        class_name: &str,
        given: usize,
        span: Span,
        hierarchy: &ClassHierarchy,
    ) {
        let Some(info) = hierarchy.get_class(class_name) else {
            return;
        };
        let expected = info.type_params.len();
        let message = if expected == 0 {
            format!("`Self(...)` needs a generic class; `{class_name}` has no type parameters")
        } else if given != expected {
            let plural = if expected == 1 { "" } else { "s" };
            format!("`Self(...)` takes {expected} type argument{plural} for `{class_name}`")
        } else {
            return;
        };
        self.diagnostics.push(
            Diagnostic::error(message, span)
                .with_hint(if expected == 0 {
                    "use plain `Self`, or declare type parameters on the class".to_string()
                } else {
                    let params: Vec<&str> =
                        info.type_params.iter().map(EcoString::as_str).collect();
                    format!("`{class_name}` declares ({})", params.join(", "))
                })
                .with_category(DiagnosticCategory::Type),
        );
    }

    /// Local-variable annotations and typed block parameters in `expr`.
    fn check_self_applied_in_expression(&mut self, expr: &Expression) {
        let mut found: Vec<Span> = Vec::new();
        walk_expression(expr, &mut |e| match e {
            Expression::Assignment {
                type_annotation: Some(ann),
                ..
            } => collect_self_applied(ann, &mut found),
            Expression::Block(block) => {
                for param in &block.parameters {
                    if let Some(ann) = &param.type_annotation {
                        collect_self_applied(ann, &mut found);
                    }
                }
            }
            _ => {}
        });
        for span in found {
            self.push_misplaced_self_applied(span);
        }
    }

    /// Reports every `Self(…)` anywhere inside `ann`.
    fn report_misplaced_self_applied(&mut self, ann: &TypeAnnotation) {
        let mut found = Vec::new();
        collect_self_applied(ann, &mut found);
        for span in found {
            self.push_misplaced_self_applied(span);
        }
    }

    fn push_misplaced_self_applied(&mut self, span: Span) {
        self.diagnostics.push(
            Diagnostic::error(
                "`Self(...)` is only allowed as the whole return type of a class's method",
                span,
            )
            .with_hint(PLACEMENT_HINT)
            .with_category(DiagnosticCategory::Type),
        );
    }
}

/// The span of every `Self(…)` in `ann`, outermost first.
fn collect_self_applied(ann: &TypeAnnotation, found: &mut Vec<Span>) {
    if let TypeAnnotation::SelfApplied { span, .. } = ann {
        found.push(*span);
    }
    for_each_type_child(ann, &mut |child| collect_self_applied(child, found));
}
