// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Semantic-token provider: what each name in a file refers to.
//!
//! **DDD Context:** Language Service
//!
//! A grammar can see that `T` is a capitalised word; only the semantic model
//! knows that it is a type parameter here and a class there. This module
//! answers that question for every name in a file, from the parsed module and
//! the registries the other providers use; it never lexes the source again:
//!
//! - a name in type position, or a class reference, is looked up in the
//!   enclosing declaration's type parameters, the class hierarchy, the file's
//!   protocol registry and the alias registry;
//! - a variable is resolved by
//!   [`resolve_variable_names`](beamtalk_core::semantic_analysis::resolve_variable_names),
//!   the scoping rules the "undefined variable" check applies.
//!
//! A name that resolves to nothing gets no token, so the editor keeps the
//! colour its grammar gave it. The same goes for keywords, literals, selectors,
//! `self`, package qualifiers and the type keywords that name no class
//! (`Never`, `Dynamic`). `nil`, `true` and `false` written as types are spelled
//! like the literals and keep their colour; `Nil` is marked as the class it names.
//!
//! # Delta and range requests
//!
//! Only whole files are answered. A range request is
//! [`compute_semantic_tokens`] filtered by span. A delta request needs the LSP
//! layer to keep the last encoded answer per file under a `result_id` and send
//! the difference; nothing here has to change, since the list is sorted and
//! does not depend on earlier requests.

use std::cell::RefCell;
use std::collections::HashMap;

use beamtalk_core::ast::{
    Expression, Identifier, MethodDefinition, Module, ParameterDefinition, Pattern,
    ProtocolMethodSignature, ProtocolUse, TypeAnnotation, TypeParamDecl,
};
use beamtalk_core::ast_walker::{
    WalkNode, for_each_expr_type_annotation, for_each_type_child, walk_expression_and_patterns,
};
use beamtalk_core::semantic_analysis::{
    BindingKind, ClassHierarchy, ProtocolRegistry, is_generic_type_param, resolve_variable_names,
    type_keyword_class,
};
use beamtalk_core::source_analysis::Span;
use ecow::EcoString;

use crate::project_index::{ProjectIndex, STDLIB_PACKAGE_MARKER};
use crate::value_objects::{SemanticToken, SemanticTokenKind};

/// Computes the semantic tokens of `module`, in source order and without
/// overlaps.
///
/// `extension_targets` are the class names written in the file's
/// `Name >> selector` headers: folding a same-file extension into its class
/// (`fold_same_file_extensions`) drops them from `module`.
#[must_use]
pub fn compute_semantic_tokens(
    module: &Module,
    source: &str,
    extension_targets: &[Identifier],
    index: &ProjectIndex,
    protocols: &ProtocolRegistry,
    is_stdlib_file: bool,
) -> Vec<SemanticToken> {
    let mut collector = Collector {
        source,
        names: Names {
            module,
            index,
            protocols,
            is_stdlib_file,
            resolved: RefCell::default(),
        },
        tokens: Vec::new(),
    };
    collector.module(module, extension_targets);
    let mut tokens = collector.tokens;
    tokens.sort_by_key(|t| (t.span.start(), t.span.end()));
    // Two tokens never cover one name, but a client may drop the whole answer
    // over an overlap, so recovered syntax must not be able to cause one.
    let mut end = 0;
    tokens.retain(|t| {
        let keep = t.span.start() >= end;
        if keep {
            end = t.span.end();
        }
        keep
    });
    tokens
}

/// Resolves the names of classes, protocols and type aliases.
struct Names<'a> {
    module: &'a Module,
    index: &'a ProjectIndex,
    protocols: &'a ProtocolRegistry,
    is_stdlib_file: bool,
    /// Every name looked up so far: a file uses few names, many times.
    resolved: RefCell<HashMap<EcoString, Option<(SemanticTokenKind, bool)>>>,
}

impl Names<'_> {
    /// What `name` names, and whether the standard library declares it.
    fn resolve(&self, name: &EcoString) -> Option<(SemanticTokenKind, bool)> {
        if let Some(known) = self.resolved.borrow().get(name) {
            return *known;
        }
        let found = self.look_up(name);
        self.resolved.borrow_mut().insert(name.clone(), found);
        found
    }

    /// [`Self::resolve`] for a name in type position, where a keyword such as
    /// `Nil` names a class under another name.
    fn resolve_type(&self, name: &EcoString) -> Option<(SemanticTokenKind, bool)> {
        match type_keyword_class(name) {
            Some(_) if name.starts_with(char::is_lowercase) => None,
            Some(class) => self.resolve(&class.into()),
            None => self.resolve(name),
        }
    }

    fn look_up(&self, name: &str) -> Option<(SemanticTokenKind, bool)> {
        let hierarchy = self.index.hierarchy();
        // Every protocol is in the hierarchy too, as a synthetic class.
        let is_protocol = hierarchy.is_protocol_class(name);
        if hierarchy.has_class(name) && !is_protocol {
            return Some((SemanticTokenKind::Class, self.is_stdlib(name)));
        }
        if is_protocol || self.protocols.has_protocol(name) {
            return Some((SemanticTokenKind::Interface, self.is_stdlib(name)));
        }
        if let Some(alias) = self.index.alias_registry().get(name) {
            let is_stdlib = alias.package.as_deref() == Some(STDLIB_PACKAGE_MARKER);
            return Some((SemanticTokenKind::Type, is_stdlib));
        }
        // Known without the standard library's source, like its classes.
        ClassHierarchy::generated_stdlib_aliases_shared()
            .iter()
            .any(|alias| alias.name == name)
            .then_some((SemanticTokenKind::Type, true))
    }

    fn is_stdlib(&self, name: &str) -> bool {
        let declared_here = self.module.classes.iter().any(|c| c.name.name == name)
            || self.module.protocols.iter().any(|p| p.name.name == name);
        if declared_here {
            self.is_stdlib_file
        } else {
            self.index.is_stdlib_class_or_protocol(name)
        }
    }
}

struct Collector<'a> {
    source: &'a str,
    names: Names<'a>,
    tokens: Vec<SemanticToken>,
}

impl Collector<'_> {
    /// Adds a token for `name`, unless the source does not spell it at its
    /// span: error recovery makes up names (`Error`, `<error>`).
    fn push(&mut self, name: &str, span: Span, kind: SemanticTokenKind, flags: Flags) {
        if self.source.get(span.as_range()) == Some(name) {
            self.tokens.push(SemanticToken {
                span,
                kind,
                is_declaration: flags.declaration,
                is_default_library: flags.default_library,
            });
        }
    }

    /// A class, protocol or alias where it is declared.
    fn type_declaration(&mut self, name: &Identifier, kind: SemanticTokenKind) {
        let flags = Flags {
            declaration: true,
            default_library: self.names.is_stdlib_file,
        };
        self.push(&name.name, name.span, kind, flags);
    }

    /// A reference to a class, protocol or alias.
    fn type_reference(&mut self, name: &Identifier) {
        let resolved = self.names.resolve(&name.name);
        self.push_reference(name, resolved);
    }

    /// [`Self::type_reference`] for a name in type position: in an annotation
    /// or a type pattern.
    fn type_position_reference(&mut self, name: &Identifier) {
        let resolved = self.names.resolve_type(&name.name);
        self.push_reference(name, resolved);
    }

    fn push_reference(&mut self, name: &Identifier, resolved: Option<(SemanticTokenKind, bool)>) {
        if let Some((kind, default_library)) = resolved {
            let flags = Flags {
                declaration: false,
                default_library,
            };
            self.push(&name.name, name.span, kind, flags);
        }
    }

    fn module(&mut self, module: &Module, extension_targets: &[Identifier]) {
        for occurrence in resolve_variable_names(module) {
            let kind = match occurrence.kind {
                BindingKind::Local | BindingKind::Pattern => SemanticTokenKind::Variable,
                BindingKind::Parameter => SemanticTokenKind::Parameter,
                BindingKind::InstanceField | BindingKind::ClassField => SemanticTokenKind::Property,
            };
            let flags = Flags {
                declaration: occurrence.is_declaration,
                default_library: false,
            };
            self.push(&occurrence.name, occurrence.span, kind, flags);
        }

        for class in &module.classes {
            self.type_declaration(&class.name, SemanticTokenKind::Class);
            self.type_params(&class.type_params);
            if let Some(superclass) = &class.superclass {
                self.type_reference(superclass);
            }
            self.type_annotations(&class.superclass_type_args, &class.type_params);
            for protocol_use in &class.uses {
                self.protocol_use(protocol_use, &class.type_params);
            }
            for state in &class.state {
                let name = &state.name;
                self.push(
                    &name.name,
                    name.span,
                    SemanticTokenKind::Property,
                    Flags::DECLARATION,
                );
                if let Some(annotation) = &state.type_annotation {
                    self.type_annotation(annotation, &class.type_params);
                }
                if let Some(default) = &state.default_value {
                    self.expression(default, &class.type_params);
                }
            }
            for method in class.methods.iter().chain(&class.class_methods) {
                self.method(method, &class.type_params);
            }
        }

        for protocol in &module.protocols {
            self.type_declaration(&protocol.name, SemanticTokenKind::Interface);
            self.type_params(&protocol.type_params);
            for signature in protocol
                .method_signatures
                .iter()
                .chain(&protocol.class_method_signatures)
            {
                self.signature(signature, &protocol.type_params);
            }
            for method in &protocol.provided_methods {
                self.method(method, &protocol.type_params);
            }
        }

        for alias in &module.type_aliases {
            self.type_declaration(&alias.name, SemanticTokenKind::Type);
            self.type_params(&alias.params);
            self.type_annotation(&alias.annotation, &alias.params);
        }

        for declaration in &module.native_declarations {
            for signature in &declaration.method_signatures {
                self.signature(signature, &[]);
            }
        }

        for target in extension_targets {
            self.type_reference(target);
        }
        for extension in &module.method_definitions {
            self.method(&extension.method, &[]);
        }
        for statement in &module.expressions {
            self.expression(&statement.expression, &[]);
        }
    }

    fn type_params(&mut self, params: &[TypeParamDecl]) {
        for TypeParamDecl { name, .. } in params {
            self.push(
                &name.name,
                name.span,
                SemanticTokenKind::TypeParameter,
                Flags::DECLARATION,
            );
        }
    }

    fn protocol_use(&mut self, protocol_use: &ProtocolUse, type_params: &[TypeParamDecl]) {
        self.type_reference(&protocol_use.protocol);
        self.type_annotations(&protocol_use.type_args, type_params);
    }

    /// The types in a method. Its parameters are among the variable names.
    fn method(&mut self, method: &MethodDefinition, type_params: &[TypeParamDecl]) {
        self.signature_types(&method.parameters, method.return_type.as_ref(), type_params);
        for statement in &method.body {
            self.expression(&statement.expression, type_params);
        }
    }

    /// A method signature with no body, whose parameters therefore have no
    /// scope and are not among the variable names.
    fn signature(&mut self, signature: &ProtocolMethodSignature, type_params: &[TypeParamDecl]) {
        for ParameterDefinition { name, .. } in &signature.parameters {
            self.push(
                &name.name,
                name.span,
                SemanticTokenKind::Parameter,
                Flags::DECLARATION,
            );
        }
        self.signature_types(
            &signature.parameters,
            signature.return_type.as_ref(),
            type_params,
        );
    }

    fn signature_types(
        &mut self,
        parameters: &[ParameterDefinition],
        return_type: Option<&TypeAnnotation>,
        type_params: &[TypeParamDecl],
    ) {
        let annotations = parameters.iter().filter_map(|p| p.type_annotation.as_ref());
        for annotation in annotations.chain(return_type) {
            self.type_annotation(annotation, type_params);
        }
    }

    /// The class references, field names and types in `expr`. Its variables
    /// are among the variable names.
    fn expression(&mut self, expr: &Expression, type_params: &[TypeParamDecl]) {
        walk_expression_and_patterns(expr, &mut |node| match node {
            WalkNode::Expr(expr) => {
                match expr {
                    Expression::ClassReference { name, .. } => self.type_reference(name),
                    Expression::FieldAccess { field, .. } => self.push(
                        &field.name,
                        field.span,
                        SemanticTokenKind::Property,
                        Flags::default(),
                    ),
                    _ => {}
                }
                for_each_expr_type_annotation(expr, &mut |annotation| {
                    self.type_annotation(annotation, type_params);
                });
            }
            WalkNode::Pattern(Pattern::Constructor { class, .. }) => self.type_reference(class),
            WalkNode::Pattern(Pattern::Type { class, .. }) => self.type_position_reference(class),
            WalkNode::Pattern(_) => {}
        });
    }

    fn type_annotations(&mut self, annotations: &[TypeAnnotation], type_params: &[TypeParamDecl]) {
        for annotation in annotations {
            self.type_annotation(annotation, type_params);
        }
    }

    fn type_annotation(&mut self, annotation: &TypeAnnotation, type_params: &[TypeParamDecl]) {
        if let TypeAnnotation::Simple(name)
        | TypeAnnotation::Generic { base: name, .. }
        | TypeAnnotation::ClassOf {
            class_name: name, ..
        } = annotation
        {
            // A declared parameter hides a class of the same name. A single
            // letter that names nothing is a method's own, undeclared one
            // (ADR 0068).
            if type_params.iter().any(|p| p.name.name == name.name)
                || (is_generic_type_param(&name.name) && self.names.resolve(&name.name).is_none())
            {
                self.push(
                    &name.name,
                    name.span,
                    SemanticTokenKind::TypeParameter,
                    Flags::default(),
                );
            } else {
                self.type_position_reference(name);
            }
        }
        for_each_type_child(annotation, &mut |child| {
            self.type_annotation(child, type_params);
        });
    }
}

/// A token's modifiers.
#[derive(Clone, Copy, Default)]
struct Flags {
    declaration: bool,
    default_library: bool,
}

impl Flags {
    const DECLARATION: Self = Self {
        declaration: true,
        default_library: false,
    };
}
