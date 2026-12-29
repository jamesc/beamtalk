// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Name resolution for semantic analysis.
//!
//! **DDD Context:** Semantic Analysis
//!
//! This module implements the `NameResolver` domain service from the DDD model.
//! The `NameResolver` is responsible for:
//! - Managing scope hierarchy (module → class → method → block)
//! - Defining bindings (variables, parameters, fields)
//! - Looking up identifiers and resolving them to bindings
//! - Detecting undefined variables and emitting diagnostics
//!
//! **References:**
//! - `docs/beamtalk-ddd-model.md` - Semantic Analysis Context

use crate::ast::{
    BinarySegment, Block, CascadeMessage, ClassDefinition, Expression, Literal, MatchArm,
    MessageSelector, MethodDefinition, Module, Pattern,
};
use crate::ast_walker::cascade_shared_receiver;
use crate::semantic_analysis::ClassHierarchy;
use crate::semantic_analysis::scope::{BindingKind, Scope};
use crate::source_analysis::{Diagnostic, DiagnosticCategory, Span, is_fixed_word};
use ecow::EcoString;
use std::collections::{HashMap, HashSet};

/// Where a `super` occurrence sits (BT-4258, [`NameResolver::resolve_super`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum SuperUse {
    /// The receiver of a message send: `super foo`.
    Receiver,
    /// The receiver of a field access: `super.count`.
    FieldAccess,
    /// Anywhere else: `(super) foo`, `x := super`, `^ super`, an argument.
    Value,
    /// The receiver of a cast: `super foo!` (BT-4318).
    CastReceiver,
}

/// One occurrence of a variable name in the source and what it resolves to
/// ([`resolve_variable_names`]).
///
/// **DDD Context:** Semantic Analysis - Value Object
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NameOccurrence {
    /// The name.
    pub name: EcoString,
    /// Where the name is written.
    pub span: Span,
    /// The kind of binding it resolves to.
    pub kind: BindingKind,
    /// This occurrence introduces the binding.
    pub is_declaration: bool,
}

/// Every variable name in `module` that resolves to a declared parameter,
/// local or field, with what it resolves to, by the scoping rules
/// [`NameResolver`] checks. `self`, `true`, `false`, `nil` and undefined
/// names are left out. A field's own declaration is not a use of a variable
/// and is not reported.
#[must_use]
pub fn resolve_variable_names(module: &Module) -> Vec<NameOccurrence> {
    let mut resolver = NameResolver::new();
    resolver.occurrences = Some(Vec::new());
    resolver.resolve_module(module);
    resolver.occurrences.unwrap_or_default()
}

/// Name resolution domain service.
///
/// **DDD Context:** Semantic Analysis - Domain Service
///
/// Resolves identifiers to bindings and manages scope hierarchy. This is a
/// stateful service that owns and manages the `Scope` domain object and
/// accumulates diagnostics during name resolution.
#[derive(Debug)]
pub struct NameResolver {
    scope: Scope,
    diagnostics: Vec<Diagnostic>,
    /// ADR 0084: depth of nesting inside a programmatic `ClassBuilder`
    /// `classMethods:` block body. While > 0, `super` is permitted regardless of
    /// lexical scope depth — such a block IS a class-method body even though it
    /// appears as a cascade argument (possibly at the REPL top level).
    builder_class_method_depth: usize,
    /// BT-4665: names of module-level bindings hidden from method bodies while
    /// methods are resolved; used to tailor the `Undefined variable` hint.
    hidden_module_names: HashSet<String>,
    /// The class of the method being resolved, and whether it is a class method.
    method_of: Option<(EcoString, bool)>,
    /// The undefined names in methods that [`Self::name_sends_to_self`] looks at.
    undefined_in_methods: Vec<UndefinedInMethod>,
    /// What each variable name resolves to, when [`resolve_variable_names`]
    /// asks for it; `None` in an ordinary diagnostics run.
    occurrences: Option<Vec<NameOccurrence>>,
    /// `(class, selector)` to protocol, for the instance methods that are
    /// flattened provisions; see [`Self::attribute_provisions`].
    provisions: HashMap<(EcoString, EcoString), EcoString>,
}

/// An undefined name in a method.
#[derive(Debug)]
struct UndefinedInMethod {
    /// The index of its error in [`NameResolver::diagnostics`].
    diagnostic: usize,
    name: EcoString,
    class: EcoString,
    class_side: bool,
}

impl NameResolver {
    /// Creates a new name resolver.
    #[must_use]
    pub fn new() -> Self {
        Self {
            scope: Scope::new(),
            diagnostics: Vec::new(),
            builder_class_method_depth: 0,
            hidden_module_names: HashSet::new(),
            method_of: None,
            undefined_in_methods: Vec::new(),
            occurrences: None,
            provisions: HashMap::new(),
        }
    }

    /// Defines `name`, written at `span`, in the current scope.
    fn declare(&mut self, name: &str, span: Span, kind: BindingKind) {
        self.scope.define(name, span, kind);
        self.record_occurrence(name, span, true);
    }

    /// Whether assigning to `name` starts a local that hides a field: a bare
    /// name reads the field, but only `self.name :=` writes it.
    ///
    /// Only answered while recording occurrences. The diagnostics treat such
    /// an assignment as one to the field, so they never call the local unused.
    fn starts_recorded_local_over_field(&self, name: &str) -> bool {
        self.occurrences.is_some()
            && self
                .scope
                .lookup_immut(name)
                .is_some_and(|binding| binding.kind == BindingKind::InstanceField)
    }

    /// Records what `name` at `span` resolves to in the current scope.
    fn record_occurrence(&mut self, name: &str, span: Span, is_declaration: bool) {
        let Some(occurrences) = &mut self.occurrences else {
            return;
        };
        if name == "self" || Scope::BUILTINS.contains(&name) {
            return;
        }
        if let Some(binding) = self.scope.lookup_immut(name) {
            occurrences.push(NameOccurrence {
                name: name.into(),
                span,
                kind: binding.kind,
                is_declaration,
            });
        }
    }

    /// Returns all diagnostics collected during name resolution.
    #[must_use]
    pub fn diagnostics(&self) -> &[Diagnostic] {
        &self.diagnostics
    }

    /// Takes ownership of diagnostics, leaving an empty vec.
    pub fn take_diagnostics(&mut self) -> Vec<Diagnostic> {
        std::mem::take(&mut self.diagnostics)
    }

    /// Consumes the name resolver and returns ownership of the scope.
    ///
    /// This allows the scope to be passed to other analysis phases (e.g., Analyser)
    /// without duplicating scope construction.
    #[must_use]
    pub(crate) fn into_scope(self) -> Scope {
        self.scope
    }

    /// Resolves a module, defining bindings and detecting undefined variables.
    pub fn resolve_module(&mut self, module: &Module) {
        // Define built-in identifiers that are always available
        // These are special values in Beamtalk (true, false, nil)
        for name in Scope::BUILTINS {
            self.scope.define(name, module.span, BindingKind::Local);
        }

        // Resolve top-level expressions
        for (i, stmt) in module.expressions.iter().enumerate() {
            let diagnostics_before = self.diagnostics.len();
            self.resolve_expression(&stmt.expression);
            self.refine_undefined_identifier_hint(
                &stmt.expression,
                i > 0,
                stmt.preceding_blank_line,
                diagnostics_before,
            );
        }

        // BT-4665: method bodies (in-class and extension) cannot read
        // top-level bindings or REPL `known_vars`, so hide them while the
        // methods are resolved. Restored below for later phases.
        let hidden_module_bindings = self.scope.hide_module_bindings();
        self.hidden_module_names = hidden_module_bindings.keys().cloned().collect();

        // Resolve classes
        for class in &module.classes {
            self.resolve_class(class);
        }

        // Resolve extension methods (`Foo >> sel =>`, `Foo class >> sel =>`)
        // (BT-4658). No class scope: an extension cannot see the target
        // class's declared state as bare names (it uses `self.field`), so only
        // `self`, parameters and the built-ins (`true`/`false`/`nil`) are meant
        // to be in scope. An empty class-level scope keeps the method at depth 2, which
        // `resolve_super` relies on.
        for standalone in &module.method_definitions {
            self.scope.push();
            self.method_of = Some((
                standalone.class_name.name.clone(),
                standalone.is_class_method,
            ));
            self.resolve_method(&standalone.method);
            self.method_of = None;
            self.scope.pop();
        }

        // BT-5026: provided methods with no flattened copy
        // (`Module::unused_protocol_provided_methods`); the rest are resolved
        // as the copies spliced into each user. Same shape as an extension
        // method.
        for method in module.unused_protocol_provided_methods() {
            self.scope.push();
            self.resolve_method(method);
            self.scope.pop();
        }

        self.scope.restore_module_bindings(hidden_module_bindings);
        self.hidden_module_names.clear();

        // Note: No unused variable warnings at module scope (depth 0).
        // Module-level variables include built-in identifiers (true, false, nil)
        // and REPL known vars, which would produce false positives.
    }

    /// Records which of `module`'s methods are provisions flattened in from a
    /// protocol (ADR 0127), so what is found in one is attributed to it: its
    /// spans lie in the protocol's file.
    pub fn attribute_provisions(&mut self, hierarchy: &ClassHierarchy, module: &Module) {
        self.provisions = super::provided_methods(hierarchy, module);
    }

    /// Says for an undefined name in a method that `self` answers it, when it does: the
    /// usual mistake is a forgotten `self` (BT-7377). Call it after
    /// [`Self::resolve_module`].
    pub fn name_sends_to_self(&mut self, hierarchy: &ClassHierarchy) {
        for undefined in std::mem::take(&mut self.undefined_in_methods) {
            let UndefinedInMethod {
                diagnostic,
                name,
                class,
                class_side,
            } = undefined;
            let answered = if class_side {
                hierarchy.resolves_class_selector(&class, &name)
            } else {
                hierarchy.resolves_selector(&class, &name)
            };
            if answered {
                let diagnostic = &mut self.diagnostics[diagnostic];
                diagnostic.message =
                    format!("Nothing is called `{name}` here. Did you mean `self {name}`?").into();
                diagnostic.hint = None;
            }
        }
    }

    /// Pre-defines known variables (for REPL context).
    ///
    /// Variables passed in `known_vars` are treated as already defined,
    /// preventing "Undefined variable" errors for REPL session variables.
    pub fn define_known_vars(&mut self, known_vars: &[&str], span: Span) {
        for var_name in known_vars {
            self.scope.define(var_name, span, BindingKind::Local);
        }
    }

    /// Resolves a class definition, entering class scope and resolving methods.
    fn resolve_class(&mut self, class: &ClassDefinition) {
        self.scope.push(); // Enter class scope (depth 1)

        // BT-5026: resolve state defaults *before* the
        // state names are defined. A default is evaluated at construction, so
        // it sees neither `self` nor sibling fields — only built-ins and
        // literals — and a name in it is undefined, not a field.
        for default in class.state_default_exprs() {
            self.resolve_expression(default);
        }

        // Define state variables in class scope
        for state in &class.state {
            self.scope
                .define(&state.name.name, state.span, BindingKind::InstanceField);
        }

        // Resolve instance methods
        self.method_of = Some((class.name.name.clone(), false));
        for method in &class.methods {
            let diagnostics_before = self.diagnostics.len();
            self.resolve_method(method);
            let key = (class.name.name.clone(), method.selector.name());
            if let Some(protocol) = self.provisions.get(&key) {
                for diagnostic in &mut self.diagnostics[diagnostics_before..] {
                    diagnostic.set_provision_origin(protocol.clone(), key.0.clone());
                }
            }
        }

        // Resolve class methods
        self.method_of = Some((class.name.name.clone(), true));
        for method in &class.class_methods {
            self.resolve_method(method);
        }
        self.method_of = None;

        self.scope.pop(); // Exit class scope
    }

    /// Resolves a method definition, entering method scope and resolving parameters and body.
    fn resolve_method(&mut self, method: &MethodDefinition) {
        self.scope.push(); // Enter method scope (depth 2)

        // Define 'self' - implicitly available in all method bodies.
        //
        // Although 'self' is conceptually the receiver *parameter*, we classify it
        // as a `Local` binding rather than `Parameter` for two reasons:
        //   - Consistency with other implicit bindings (true, false, nil), which
        //     are also modeled as locals that are always in scope.
        //   - It maintains a semantic distinction between explicit user-declared
        //     parameters (marked as `Parameter`) and implicit bindings provided
        //     by the language runtime.
        //
        // If future type checking or code generation needs to treat 'self' as a
        // formal parameter, this BindingKind choice can be revisited, but the
        // current behavior is intentional.
        self.scope.define("self", method.span, BindingKind::Local);

        // Define method parameters
        for param in &method.parameters {
            self.declare(&param.name.name, param.name.span, BindingKind::Parameter);
            if param.recovered {
                // Header already reported as malformed: no "unused" follow-up.
                let _ = self.scope.lookup(&param.name.name);
            }
        }

        // `@unchecked(param)` names a parameter without reading it.
        for param in &method.unchecked_params {
            self.record_occurrence(&param.name, param.span, false);
        }

        // Resolve method body, checking for dead code after early return
        self.resolve_body(&method.body);

        // Collect unused variable warnings before exiting scope
        self.collect_unused_warnings();

        // Warn on unused method parameters — but suppress for @primitive /
        // @intrinsic bodies. A sole `Primitive` expression means all declared
        // parameters are forwarded implicitly to the underlying Erlang function;
        // none of them appear as identifiers in the AST, so the normal
        // "never referenced" heuristic produces false positives.
        //
        // Also suppress for `self delegate` bodies — parameters are
        // used by the generated dispatch function, not the Beamtalk body.
        if !method.is_primitive_body() && !method.is_self_delegate() {
            self.collect_unused_param_warnings();
        }

        self.scope.pop(); // Exit method scope
    }

    /// Checks one occurrence of `super` at `span`, used as `kind`.
    ///
    /// `super` can only be used inside a method body (depth >= 2; depth 0 is
    /// the module, 1 a class, 2+ a method or block). ADR 0084: a
    /// `classMethods:` block IS a class-method body even when it appears as a
    /// cascade argument (possibly at the REPL top level, depth < 2), so
    /// `super` is allowed there.
    ///
    /// BT-4258: inside a method, `super` is only the receiver of a message
    /// send, where it picks where the method lookup starts. It is not a value:
    /// parenthesised, assigned, returned, passed as an argument or used as a
    /// field-access receiver there is nothing for it to evaluate to, and code
    /// generation has no lowering for it.
    fn resolve_super(&mut self, span: Span, kind: SuperUse) {
        if self.scope.current_depth() < 2 && self.builder_class_method_depth == 0 {
            self.diagnostics.push(Diagnostic::error(
                "super can only be used inside a method body",
                span,
            ).with_hint("Move this code into a method — `super` sends the same message to the parent class implementation"));
            return;
        }
        let hint = match kind {
            SuperUse::Receiver => return,
            // BT-4318: a cast posts to a mailbox, but `super` names no process:
            // it runs the parent class's method in this one, synchronously.
            SuperUse::CastReceiver => {
                self.diagnostics.push(
                    Diagnostic::error("a cast (`!`) cannot be sent to `super`", span).with_hint(
                        "`super` runs the parent class's method here, synchronously: \
                         send it without `!` (`super foo`), or cast to `self` \
                         (`self foo!`) to post it asynchronously",
                    ),
                );
                return;
            }
            SuperUse::FieldAccess => {
                "Fields are read and written through `self`, e.g. `self.count`"
            }
            SuperUse::Value => {
                "Send the message to `super` directly, e.g. `super printString` \
                 rather than `(super) printString`; to use the receiver itself \
                 as a value, write `self`"
            }
        };
        self.diagnostics.push(
            Diagnostic::error(
                "`super` can only be used as the receiver of a message send",
                span,
            )
            .with_hint(hint),
        );
    }

    /// Resolves an expression, checking for undefined variables and defining new bindings.
    #[allow(clippy::too_many_lines)] // one arm per Expression variant; irreducible
    fn resolve_expression(&mut self, expr: &Expression) {
        #[allow(clippy::enum_glob_use)] // cleaner match arms
        use Expression::*;

        match expr {
            Identifier(id) => {
                self.record_occurrence(&id.name, id.span, false);
                // Check if variable is defined in scope
                if self.scope.lookup(&id.name).is_none() {
                    if expr.is_self() {
                        self.diagnostics.push(Diagnostic::error(
                            "self can only be used inside a method body",
                            id.span,
                        ).with_hint("Move this code into a method definition, or use a class method for class-level logic"));
                    } else {
                        let hint = if self.hidden_module_names.contains(id.name.as_str()) {
                            format!(
                                "`{}` is a top-level binding; method bodies cannot see top-level \
                                 or REPL variables. Pass it as an argument or store it in a field",
                                id.name
                            )
                        } else {
                            if let Some((class, class_side)) = &self.method_of {
                                self.undefined_in_methods.push(UndefinedInMethod {
                                    diagnostic: self.diagnostics.len(),
                                    name: id.name.clone(),
                                    class: class.clone(),
                                    class_side: *class_side,
                                });
                            }
                            format!(
                                "Check the spelling of `{}`, or assign it with `:=` before use",
                                id.name
                            )
                        };
                        self.diagnostics.push(
                            Diagnostic::error(format!("Undefined variable: {}", id.name), id.span)
                                .with_hint(hint),
                        );
                    }
                }
            }

            Assignment { target, value, .. } => {
                if let Identifier(id) = target.as_ref() {
                    // The value comes first: a first assignment does not
                    // define its name for its own value.
                    self.resolve_expression(value);
                    // Use lookup_immut: assigning to a variable is not a "read"
                    if self.scope.lookup_immut(&id.name).is_none()
                        || self.starts_recorded_local_over_field(&id.name)
                    {
                        self.declare(&id.name, id.span, BindingKind::Local);
                    } else {
                        self.record_occurrence(&id.name, id.span, false);
                    }
                } else {
                    // For field access, analyze the target (especially the receiver)
                    self.resolve_expression(target);
                    self.resolve_expression(value);
                }
            }

            Block(block) => {
                self.resolve_block(block);
            }

            MessageSend {
                receiver,
                arguments,
                is_cast,
                ..
            } => {
                // BT-4258: the receiver of a send is the one place `super` means
                // something (it picks where the method lookup starts).
                if let Super(span) = receiver.as_ref() {
                    let kind = if *is_cast {
                        SuperUse::CastReceiver
                    } else {
                        SuperUse::Receiver
                    };
                    self.resolve_super(*span, kind);
                } else {
                    self.resolve_expression(receiver);
                }
                for arg in arguments {
                    self.resolve_expression(arg);
                }
            }

            FieldAccess { receiver, .. } => {
                if let Super(span) = receiver.as_ref() {
                    self.resolve_super(*span, SuperUse::FieldAccess);
                } else {
                    self.resolve_expression(receiver);
                }
            }

            Cascade {
                receiver,
                messages,
                span,
            } => {
                // BT-4251: a cascade re-sends to its shared receiver, and
                // `super` is not a value that can be bound and re-sent to —
                // each `super` send names its own lookup. Reject the shape
                // here rather than let codegen fail on it.
                if matches!(cascade_shared_receiver(receiver), Super(_)) {
                    self.diagnostics.push(
                        Diagnostic::error("a cascade cannot be sent to `super`", *span).with_hint(
                            "Send each message to `super` separately, e.g. \
                                 `super a.` then `super b.`",
                        ),
                    );
                }
                // ADR 0084: in a `classBuilder … classMethods: #{…};
                // register` cascade, resolve each `classMethods:` block value as a
                // class-method body so `super`/`self` resolve
                // (they would otherwise be plain blocks at the enclosing depth).
                let is_builder = Self::cascade_is_class_builder(receiver, messages);
                self.resolve_expression(receiver);
                for msg in messages {
                    match msg.selector.name().as_str() {
                        "classMethods:" if is_builder => {
                            self.resolve_class_methods_argument(&msg.arguments);
                        }
                        // The incremental counterpart of `classMethods:`.
                        // Resolve its selector argument normally and its block
                        // body argument as a class-method body.
                        "addClassMethod:body:" if is_builder => {
                            self.resolve_add_class_method_argument(&msg.arguments);
                        }
                        _ => {
                            for arg in &msg.arguments {
                                self.resolve_expression(arg);
                            }
                        }
                    }
                }
            }

            Return { value, .. } => {
                self.resolve_expression(value);
            }

            Parenthesized { expression, .. } => {
                self.resolve_expression(expression);
            }

            Match { value, arms, .. } => {
                self.resolve_expression(value);
                for arm in arms {
                    self.resolve_match_arm(arm);
                }
            }

            MapLiteral { pairs, .. } => {
                // Resolve key and value expressions in map literals
                for pair in pairs {
                    self.resolve_expression(&pair.key);
                    self.resolve_expression(&pair.value);
                }
            }

            ListLiteral { elements, tail, .. } => {
                for elem in elements {
                    self.resolve_expression(elem);
                }
                if let Some(t) = tail {
                    self.resolve_expression(t);
                }
            }

            ArrayLiteral { elements, .. } | TupleLiteral { elements, .. } => {
                for elem in elements {
                    self.resolve_expression(elem);
                }
            }

            // Reached only where `super` is used as a value: a send's or field
            // access's receiver is handled in its own arm above.
            Super(span) => {
                self.resolve_super(*span, SuperUse::Value);
            }

            Literal(..)
            | Error { .. }
            | ClassReference { .. }
            | Primitive { .. }
            | ExpectDirective { .. }
            | Spread { .. } => {
                // No name resolution needed
            }

            StringInterpolation { segments, .. } => {
                for segment in segments {
                    if let crate::ast::StringSegment::Interpolation(expr) = segment {
                        self.resolve_expression(expr);
                    }
                }
            }
            BinaryConstruction { segments, .. } => {
                for expr in segments.iter().flat_map(BinarySegment::sub_expressions) {
                    self.resolve_expression(expr);
                }
            }

            DestructureAssignment { pattern, value, .. } => {
                self.resolve_expression(value);
                // Use extract_pattern_bindings for consistency with match arms:
                // this both collects bindings AND emits duplicate-binding diagnostics.
                let (bindings, pattern_diagnostics) =
                    crate::semantic_analysis::extract_pattern_bindings(pattern);
                self.diagnostics.extend(pattern_diagnostics);
                for binding in bindings {
                    if self.scope.lookup_immut(&binding.name).is_none()
                        || self.starts_recorded_local_over_field(&binding.name)
                    {
                        self.declare(&binding.name, binding.span, BindingKind::Local);
                    } else {
                        self.record_occurrence(&binding.name, binding.span, false);
                    }
                }
                // Segment sizes count as uses here too (BT-4097).
                self.resolve_pattern_sizes(pattern);
            }
        }
    }

    /// Resolves a block expression, entering block scope and resolving parameters and body.
    fn resolve_block(&mut self, block: &Block) {
        self.scope.push(); // Enter block scope (depth 3+)

        // Define block parameters, checking for shadowing
        for param in &block.parameters {
            self.check_shadowing(&param.name, param.span);
            self.declare(&param.name, param.span, BindingKind::Parameter);
        }

        // Resolve block body, checking for dead code after early return
        self.resolve_body(&block.body);

        // Collect unused variable warnings before exiting scope
        self.collect_unused_warnings();

        self.scope.pop(); // Exit block scope
    }

    /// ADR 0084: Resolve the `classMethods:` argument of a `ClassBuilder`
    /// cascade — a map literal whose values are class-method block literals — by
    /// resolving each block value as a class-method body.
    fn resolve_class_methods_argument(&mut self, args: &[Expression]) {
        if let [Expression::MapLiteral { pairs, .. }] = args {
            for pair in pairs {
                self.resolve_expression(&pair.key);
                if let Expression::Block(block) = &pair.value {
                    self.resolve_builder_class_method_block(block);
                } else {
                    self.resolve_expression(&pair.value);
                }
            }
        } else {
            for arg in args {
                self.resolve_expression(arg);
            }
        }
    }

    /// Resolve the arguments of an incremental
    /// `addClassMethod: #sel body: [block]` setter — the selector symbol normally
    /// and the block body as a class-method body (so `super`/`self`
    /// resolve, matching `classMethods:`).
    ///
    /// The block is only resolved as a class-method body when the
    /// selector is a **literal symbol** — that is exactly when codegen lowers it
    /// as a class-method fun (`generate_class_method_single_arg`, gated on
    /// `[Literal::Symbol, Block]`). For a non-literal selector, codegen falls
    /// back to ordinary cascade lowering, so the block must resolve as an
    /// ordinary block here too (rejecting `super`), keeping the resolver and
    /// codegen in agreement.
    fn resolve_add_class_method_argument(&mut self, args: &[Expression]) {
        if let [
            sel_arg @ Expression::Literal(Literal::Symbol(_), _),
            Expression::Block(block),
        ] = args
        {
            self.resolve_expression(sel_arg);
            self.resolve_builder_class_method_block(block);
        } else {
            for arg in args {
                self.resolve_expression(arg);
            }
        }
    }

    /// Resolve a `classMethods:` block literal as a class-method body: the block
    /// parameters (the receiver `self` plus any selector arguments) bind without a
    /// `self`-shadows-outer warning, and `super` is permitted (the body is a
    /// class-method body even if it lexically sits at the REPL top level).
    fn resolve_builder_class_method_block(&mut self, block: &Block) {
        self.scope.push();
        self.builder_class_method_depth += 1;

        // Bind the block parameters as method parameters. Skip check_shadowing:
        // the receiver parameter is conventionally `self`, which legitimately
        // "shadows" the enclosing method's self here (it IS the class receiver).
        for param in &block.parameters {
            self.declare(&param.name, param.span, BindingKind::Parameter);
        }

        self.resolve_body(&block.body);
        self.collect_unused_warnings();

        self.builder_class_method_depth -= 1;
        self.scope.pop();
    }

    /// Returns `true` if a cascade is a `ClassBuilder` construction terminating in
    /// `register` with a **literal** `name:` (so its `classMethods:` blocks should
    /// resolve as class methods).
    ///
    /// The literal-`name:` requirement deliberately matches the codegen recogniser
    /// (`class_builder_source::builder_class_method_context`): both must agree, or
    /// the resolver would permit `super` in a block that codegen then lowers as an
    /// ordinary block (producing an instance-`super` call with unbound `Self`).
    fn cascade_is_class_builder(receiver: &Expression, messages: &[CascadeMessage]) -> bool {
        // The parser keeps the first cascade message inside `receiver` (the outer
        // MessageSend); the constructed object is that send's receiver.
        let (underlying, first_msg): (&Expression, Option<(&MessageSelector, &[Expression])>) =
            match receiver {
                Expression::MessageSend {
                    receiver: inner,
                    selector,
                    arguments,
                    ..
                } => (inner.as_ref(), Some((selector, arguments.as_slice()))),
                other => (other, None),
            };
        if !underlying.is_class_builder_construction() {
            return false;
        }
        if messages
            .last()
            .is_none_or(|m| m.selector.name().as_str() != "register")
        {
            return false;
        }
        // Require the *effective* (last) `name:` setter to be a literal symbol —
        // matches the codegen recogniser, where a later non-literal `name:`
        // clears an earlier literal one. Using the last occurrence (not "any")
        // keeps the two recognisers in lockstep.
        let mut last_name_is_literal = false;
        for (selector, args) in first_msg.into_iter().chain(
            messages
                .iter()
                .map(|m| (&m.selector, m.arguments.as_slice())),
        ) {
            if selector.name().as_str() == "name:" {
                last_name_is_literal = matches!(args, [Expression::Literal(Literal::Symbol(_), _)]);
            }
        }
        last_name_is_literal
    }

    /// Resolves a match arm, entering arm scope and defining pattern variables.
    fn resolve_match_arm(&mut self, arm: &MatchArm) {
        // Create a new scope for this match arm
        self.scope.push();

        // Extract and define all pattern variables, collect duplicate diagnostics.
        // Use extract_match_arm_bindings so that duplicate variable names in
        // Pattern::Array are allowed (they become equality constraints in codegen).
        let (bindings, pattern_diagnostics) =
            crate::semantic_analysis::extract_match_arm_bindings(&arm.pattern);
        self.diagnostics.extend(pattern_diagnostics);

        for binding in bindings {
            // Not `Local`: they're introduced by syntax, not by explicit
            // assignment (:=), so they're exempt from unused warnings.
            self.declare(&binding.name, binding.span, BindingKind::Pattern);
        }

        // Resolve binary segment sizes (BT-4097): a size names a parameter, a
        // local, or a variable bound by an earlier segment — all defined by
        // now — and counts as a use, so a variable used only as a size warns
        // nothing.
        self.resolve_pattern_sizes(&arm.pattern);

        // Resolve guard expression (if present) - can see pattern variables
        if let Some(guard) = &arm.guard {
            self.resolve_expression(guard);
        }

        // Resolve body expression - can see pattern variables
        self.resolve_expression(&arm.body);

        // Collect unused variable warnings before exiting scope
        self.collect_unused_warnings();

        // Exit match arm scope
        self.scope.pop();
    }

    /// Resolves the size expressions of every binary segment in `pattern`.
    ///
    /// Sizes are ordinary use positions (BT-4097): resolving them marks the
    /// named parameters/locals/fields used and surfaces typos as undefined
    /// variables. Callers define the pattern's own bindings first, so a size
    /// naming a variable bound elsewhere in the pattern resolves.
    fn resolve_pattern_sizes(&mut self, pattern: &Pattern) {
        match pattern {
            Pattern::Binary { segments, .. } => {
                for seg in segments {
                    if let Some(size) = &seg.size {
                        self.resolve_expression(size);
                    }
                    // Segment values are variables, wildcards, or literals
                    // from the parser, but recurse defensively.
                    self.resolve_pattern_sizes(&seg.value);
                }
            }
            Pattern::Tuple { elements, .. } | Pattern::List { elements, .. } => {
                for elem in elements {
                    self.resolve_pattern_sizes(elem);
                }
                if let Pattern::List { tail: Some(t), .. } = pattern {
                    self.resolve_pattern_sizes(t);
                }
            }
            Pattern::Array { elements, rest, .. } => {
                for elem in elements {
                    self.resolve_pattern_sizes(elem);
                }
                if let Some(rest_pat) = rest {
                    self.resolve_pattern_sizes(rest_pat);
                }
            }
            Pattern::Map { pairs, .. } => {
                for pair in pairs {
                    self.resolve_pattern_sizes(&pair.value);
                }
            }
            Pattern::Constructor { keywords, .. } => {
                for (_, binding) in keywords {
                    self.resolve_pattern_sizes(binding);
                }
            }
            Pattern::Wildcard(_)
            | Pattern::Literal(..)
            | Pattern::Nil(_)
            | Pattern::Variable(_)
            | Pattern::Type { .. } => {}
        }
    }

    /// Checks if defining a variable with the given name would shadow an outer variable.
    ///
    /// Emits a warning if the name exists in an outer scope. Variables prefixed
    /// with `_` are exempt (conventional "I know what I'm doing" signal).
    fn check_shadowing(&mut self, name: &str, span: Span) {
        if name.starts_with('_') {
            return;
        }
        // `nil`, `true` and `false` are predefined names, not outer variables,
        // and are refused as a parameter (BT-7322). `[:self | …]` is legal.
        if is_fixed_word(name) && name != "self" {
            return;
        }

        // Check if this name exists in an outer scope (different depth)
        if let Some(outer) = self.scope.lookup_immut(name) {
            // Only warn if the existing binding is at a strictly outer scope depth.
            // Same-depth duplicates (e.g., [:x :x |]) are not shadowing.
            if outer.depth < self.scope.current_depth() {
                let outer_span = outer.defined_at;
                self.diagnostics.push(
                    Diagnostic::warning(format!("Variable `{name}` shadows outer variable"), span)
                        .with_hint(format!(
                            "Outer variable defined at offset {}. Use a different name to avoid confusion",
                            outer_span.start()
                        ))
                        .with_category(DiagnosticCategory::Lint),
                );
            }
        }
    }

    /// Resolves a body (method or block), detecting unreachable code after early return.
    ///
    /// Iterates through expressions, resolving each one. If a `Return` expression
    /// is encountered and there are subsequent expressions, emits a warning for the
    /// first unreachable expression only (avoids diagnostic spam).
    fn resolve_body(&mut self, body: &[crate::ast::ExpressionStatement]) {
        let mut saw_return = false;
        let mut warned = false;

        for (i, stmt) in body.iter().enumerate() {
            let expr = &stmt.expression;
            if saw_return && !warned {
                // First unreachable expression after early return — warn once
                self.diagnostics.push(
                    Diagnostic::warning("Unreachable code after early return", expr.span())
                        .with_hint("Code after an early return (^) will never execute")
                        .with_category(DiagnosticCategory::Lint),
                );
                warned = true;
            }

            let diagnostics_before = self.diagnostics.len();
            self.resolve_expression(expr);
            self.refine_undefined_identifier_hint(
                expr,
                i > 0,
                stmt.preceding_blank_line,
                diagnostics_before,
            );

            if matches!(expr, Expression::Return { .. }) {
                saw_return = true;
            }
        }
    }

    /// Refines the hint on an "Undefined variable" diagnostic when a
    /// bare identifier statement looks like an attempted unary-message
    /// continuation split across lines, e.g.:
    ///
    /// ```text
    /// result := "abc"
    ///   asList
    /// ```
    ///
    /// The parser deliberately treats a unary selector alone on its own line
    /// as the start of a *new* statement rather than a continuation of the
    /// receiver above (see `parse_unary_message`): unlike a keyword
    /// part (which can never validly start a statement, making `foo\n  bar:
    /// 1` unambiguous), a bare identifier like `asList` IS a valid statement
    /// on its own — so the parser cannot safely rejoin it with the previous
    /// line without risking silently swallowing an intentional new statement.
    ///
    /// When that identifier then fails to resolve, "Check the spelling" is
    /// misleading — the far more likely mistake is a message send that
    /// should have stayed on one line. We only refine the hint when the
    /// statement is a bare identifier immediately following another
    /// statement with no blank line between them — the same adjacency that
    /// makes the ambiguity possible in the first place, so this stays
    /// targeted rather than firing on every unrelated undefined-variable typo.
    fn refine_undefined_identifier_hint(
        &mut self,
        expr: &Expression,
        has_predecessor: bool,
        preceding_blank_line: bool,
        diagnostics_before: usize,
    ) {
        if !has_predecessor || preceding_blank_line {
            return;
        }
        let Expression::Identifier(id) = expr else {
            return;
        };
        if let Some(at) = (diagnostics_before..self.diagnostics.len()).find(|&at| {
            let d = &self.diagnostics[at];
            d.span == id.span && d.message.starts_with("Undefined variable")
        }) {
            // This hint is nearer than "self" would be.
            self.undefined_in_methods.retain(|u| u.diagnostic != at);
            self.diagnostics[at].hint = Some(
                format!(
                    "A unary message must stay on the same line as its receiver — \
                     if `{name}` was meant to be sent to the expression on the line \
                     above, join them onto one line (e.g. `... {name}`); otherwise, \
                     define `{name}` with `:=` before use",
                    name = id.name
                )
                .into(),
            );
        }
    }

    /// Collects warnings for unused local variables in the current scope.
    ///
    /// A variable is considered unused if:
    /// - It is a `Local` binding (not a parameter or field)
    /// - It was never looked up (referenced) after definition
    /// - Its name does not start with `_` (underscore prefix suppresses the warning)
    /// - It is not the implicit `self` binding
    fn collect_unused_warnings(&mut self) {
        let unused: Vec<_> = self
            .scope
            .unused_locals()
            .iter()
            // Refused as a name (BT-7322), so "unused" is no news.
            .filter(|b| !is_fixed_word(&b.name))
            .map(|b| (b.name.clone(), b.defined_at))
            .collect();
        for (name, span) in unused {
            self.diagnostics.push(
                Diagnostic::warning(format!("Unused variable `{name}`"), span)
                    .with_category(DiagnosticCategory::Unused)
                    .with_hint(format!(
                        "If this is intentional, prefix with underscore: _{name}"
                    )),
            );
        }
    }

    /// Collects warnings for unused method parameters in the current scope.
    ///
    /// A parameter is considered unused if:
    /// - It is a `Parameter` binding
    /// - It was never looked up (referenced) in the method body
    /// - Its name does not start with `_` (underscore prefix suppresses the warning)
    fn collect_unused_param_warnings(&mut self) {
        let unused: Vec<_> = self
            .scope
            .unused_params()
            .iter()
            // Refused as a name (BT-7322), so "unused" is no news.
            .filter(|b| !is_fixed_word(&b.name))
            .map(|b| (b.name.clone(), b.defined_at))
            .collect();
        for (name, span) in unused {
            self.diagnostics.push(
                Diagnostic::warning(format!("Unused parameter `{name}`"), span)
                    .with_category(DiagnosticCategory::Unused)
                    .with_hint(format!(
                        "If this is intentional, prefix with underscore: _{name}"
                    )),
            );
        }
    }
}

impl Default for NameResolver {
    fn default() -> Self {
        Self::new()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::source_analysis::{Severity, Span};
    use crate::test_helpers::test_support::parse_bt;

    fn run(src: &str) -> NameResolver {
        let module = parse_bt(src);
        let mut resolver = NameResolver::new();
        resolver.resolve_module(&module);
        resolver
    }

    #[test]
    fn builder_class_method_block_allows_super() {
        // super inside a classMethods: block of a classBuilder cascade
        // is a class-method body, so super must be allowed even at module depth.
        let resolver = run("Object classBuilder name: #BT2267T; superclass: Object; \
             classMethods: #{ #greeting => [:self | super greeting] }; register");
        let super_errors: Vec<_> = resolver
            .diagnostics()
            .iter()
            .filter(|d| d.message.contains("super can only be used"))
            .collect();
        assert!(
            super_errors.is_empty(),
            "super should be allowed in a classMethods: block, got: {super_errors:?}"
        );
    }

    #[test]
    fn incremental_add_class_method_block_allows_super() {
        // The incremental `addClassMethod:body:` setter's block is a
        // class-method body just like a `classMethods:` map value, so super is
        // allowed even at module depth.
        let resolver = run("Object classBuilder name: #BT2269T; superclass: Object; \
             addClassMethod: #greeting body: [:self | super greeting]; register");
        let super_errors: Vec<_> = resolver
            .diagnostics()
            .iter()
            .filter(|d| d.message.contains("super can only be used"))
            .collect();
        assert!(
            super_errors.is_empty(),
            "super should be allowed in an addClassMethod:body: block, got: {super_errors:?}"
        );
    }

    #[test]
    fn incremental_add_class_method_self_param_no_shadow_warning() {
        // The receiver `self` parameter of an addClassMethod:body: block
        // must not warn about shadowing when nested in a method body.
        let resolver = run(
            "Counter subclass: BT2269Host\n  build =>\n    Object classBuilder name: #BT2269N; \
             superclass: Object; addClassMethod: #bump body: [:self | self]; register",
        );
        let shadow: Vec<_> = resolver
            .diagnostics()
            .iter()
            .filter(|d| d.message.contains("shadows outer"))
            .collect();
        assert!(
            shadow.is_empty(),
            "self param in an addClassMethod:body: block must not warn shadowing, got: {shadow:?}"
        );
    }

    #[test]
    fn incremental_add_class_method_non_literal_selector_rejects_super() {
        // When the addClassMethod:body: selector is NOT a literal
        // symbol, codegen lowers the block as an ordinary block (not a
        // class-method fun), so the resolver must treat it as an ordinary block
        // too — `super` is rejected, keeping resolver and codegen in agreement.
        // (Resolving it as a class-method body would let `super` compile but then
        // lower with an unbound Self.)
        let resolver = run("Object classBuilder name: #BT2279T; superclass: Object; \
             addClassMethod: someSel body: [:self | super greeting]; register");
        let super_errors: Vec<_> = resolver
            .diagnostics()
            .iter()
            .filter(|d| d.message.contains("super can only be used"))
            .collect();
        assert!(
            !super_errors.is_empty(),
            "super must be rejected in an addClassMethod:body: block with a non-literal selector"
        );
    }

    #[test]
    fn builder_without_literal_name_does_not_permit_super() {
        // The resolver must require a literal name: to match the codegen
        // recogniser — otherwise super would be allowed here but codegen would
        // lower the block as an ordinary block (instance-super, unbound Self).
        let resolver = run("Object classBuilder superclass: Object; \
             classMethods: #{ #greeting => [:self | super greeting] }; register");
        let super_errors: Vec<_> = resolver
            .diagnostics()
            .iter()
            .filter(|d| d.message.contains("super can only be used"))
            .collect();
        assert!(
            !super_errors.is_empty(),
            "super in a name-less builder cascade must still error (codegen cannot lower it)"
        );
    }

    #[test]
    fn builder_with_later_non_literal_name_does_not_permit_super() {
        // A later non-literal name: is the effective setter, so the
        // recogniser must NOT enable class-method semantics (kept in lockstep
        // with codegen, which clears the class name on a non-literal name:).
        let resolver = run("n := someName. Object classBuilder name: #X; name: n; \
             classMethods: #{ #greeting => [:self | super greeting] }; register");
        let super_errors: Vec<_> = resolver
            .diagnostics()
            .iter()
            .filter(|d| d.message.contains("super can only be used"))
            .collect();
        assert!(
            !super_errors.is_empty(),
            "a later non-literal name: must not enable super (effective name is non-literal)"
        );
    }

    #[test]
    fn builder_class_method_block_self_param_no_shadow_warning() {
        // The receiver `self` parameter of a classMethods: block must not
        // warn about shadowing when the cascade is nested in a method body.
        let resolver = run(
            "Counter subclass: BT2267Host\n  build =>\n    Object classBuilder name: #BT2267N; \
             superclass: Object; classMethods: #{ #bump => [:self | self] }; register",
        );
        let shadow: Vec<_> = resolver
            .diagnostics()
            .iter()
            .filter(|d| d.message.contains("shadows outer"))
            .collect();
        assert!(
            shadow.is_empty(),
            "self param in a classMethods: block must not warn shadowing, got: {shadow:?}"
        );
    }

    #[test]
    fn defined_variable_produces_no_undefined_error() {
        let resolver = run("x := 42. x + 1");
        let errors: Vec<_> = resolver
            .diagnostics()
            .iter()
            .filter(|d| d.severity == Severity::Error && d.message.contains("Undefined variable"))
            .collect();
        assert!(
            errors.is_empty(),
            "Expected no undefined errors, got: {errors:?}"
        );
    }

    #[test]
    fn undefined_variable_produces_error() {
        let resolver = run("undeclared_var");
        assert!(
            resolver
                .diagnostics()
                .iter()
                .any(|d| d.message.contains("Undefined variable: undeclared_var")),
            "Expected undefined variable error, got: {:?}",
            resolver.diagnostics()
        );
    }

    /// BT-7157: a first assignment does not define its name for its own value.
    #[test]
    fn value_of_a_first_assignment_cannot_read_the_target() {
        for source in [
            "a := a + 1",
            "b := [a := 1. a] value. a := a match: [_ -> 1]. a + b",
            "a := [a value]. a value",
            "a := true ifTrue: [a] ifFalse: [0]. a",
            "a := [:k | k > 0 ifTrue: [a value: k - 1]]. a value: 1",
            "a := [a := a + 1] value. a",
            "a := [true] whileTrue: [a]. a",
            "a := #(1) inject: 0 into: [:s :x | s + x + a]. a",
            "{a, b} := {a, 2}. a + b",
        ] {
            let resolver = run(source);
            let undefined: Vec<_> = resolver
                .diagnostics()
                .iter()
                .filter(|d| d.message == "Undefined variable: a")
                .collect();
            assert_eq!(undefined.len(), 1, "{source}: {:?}", resolver.diagnostics());
            // At the read, not at the target.
            assert_ne!(undefined[0].span.start(), 0, "{source}");
        }
    }

    #[test]
    fn value_may_define_what_its_target_then_rebinds() {
        for source in [
            "a := (a := 1) + 1. a",
            "a := [a := 1. a] value. a",
            "a := 1. a := a + 1. a",
            "{b, c} := {(a := 1), 2}. a + b + c",
        ] {
            let resolver = run(source);
            let errors: Vec<_> = resolver
                .diagnostics()
                .iter()
                .filter(|d| d.severity == Severity::Error)
                .collect();
            assert!(errors.is_empty(), "{source}: {errors:?}");
        }
    }

    #[test]
    fn unary_selector_on_own_line_gets_continuation_hint() {
        // `asList` on its own line right after `result := "abc"` is
        // parsed as a new bare-identifier statement (a bare
        // identifier can validly start a statement, so the parser cannot
        // safely rejoin it with the receiver above). The identifier then
        // fails to resolve; the hint should explain the real newline
        // constraint instead of suggesting a spelling mistake.
        let resolver =
            run("Object subclass: Foo\n  testIt =>\n    result := \"abc\"\n      asList");
        let diag = resolver
            .diagnostics()
            .iter()
            .find(|d| d.message.contains("Undefined variable: asList"))
            .unwrap_or_else(|| {
                panic!(
                    "Expected undefined variable error, got: {:?}",
                    resolver.diagnostics()
                )
            });
        let hint = diag.hint.as_deref().unwrap_or_default();
        assert!(
            hint.contains("same line as its receiver"),
            "Expected a hint explaining the newline constraint, got: {hint:?}"
        );
        assert!(
            !hint.contains("Check the spelling"),
            "Hint should no longer be the generic spelling hint, got: {hint:?}"
        );
    }

    #[test]
    fn unary_selector_after_blank_line_keeps_generic_hint() {
        // Guard against over-firing: when a blank line separates the
        // undefined identifier from the previous statement, it reads as an
        // intentional new statement rather than a split message send, so the
        // generic "check spelling" hint remains appropriate.
        let resolver =
            run("Object subclass: Foo\n  testIt =>\n    result := \"abc\"\n\n    asList");
        let diag = resolver
            .diagnostics()
            .iter()
            .find(|d| d.message.contains("Undefined variable: asList"))
            .unwrap_or_else(|| {
                panic!(
                    "Expected undefined variable error, got: {:?}",
                    resolver.diagnostics()
                )
            });
        let hint = diag.hint.as_deref().unwrap_or_default();
        assert!(
            hint.contains("Check the spelling"),
            "Expected the generic spelling hint after a blank line, got: {hint:?}"
        );
    }

    #[test]
    fn method_parameter_visible_in_body() {
        let resolver = run("Object subclass: Foo\n  bar: x => x + 1");
        let errors: Vec<_> = resolver
            .diagnostics()
            .iter()
            .filter(|d| {
                d.severity == Severity::Error && d.message.contains("Undefined variable: x")
            })
            .collect();
        assert!(
            errors.is_empty(),
            "Parameter x should be in scope, got: {errors:?}"
        );
    }

    #[test]
    fn block_parameter_shadowing_outer_produces_warning() {
        let resolver = run("x := 1.\n[:x | x + 1]");
        assert!(
            resolver
                .diagnostics()
                .iter()
                .any(|d| d.severity == Severity::Warning && d.message.contains("shadows")),
            "Expected shadowing warning, got: {:?}",
            resolver.diagnostics()
        );
    }

    #[test]
    fn define_known_vars_prevents_undefined_error() {
        let module = parse_bt("sessionVar");
        let mut resolver = NameResolver::new();
        resolver.define_known_vars(&["sessionVar"], Span::new(0, 0));
        resolver.resolve_module(&module);
        let errors: Vec<_> = resolver
            .diagnostics()
            .iter()
            .filter(|d| d.message.contains("Undefined variable: sessionVar"))
            .collect();
        assert!(
            errors.is_empty(),
            "sessionVar should be defined via known_vars, got: {errors:?}"
        );
    }

    #[test]
    fn known_vars_are_hidden_from_method_bodies() {
        // BT-4665: REPL `known_vars` are readable at top level, not in methods.
        let module = parse_bt(
            "sessionVar\nObject subclass: W\n  run => sessionVar\n\nW >> foo => sessionVar\n",
        );
        let mut resolver = NameResolver::new();
        resolver.define_known_vars(&["sessionVar"], Span::new(0, 0));
        resolver.resolve_module(&module);
        let errors = resolver
            .diagnostics()
            .iter()
            .filter(|d| d.message.contains("Undefined variable: sessionVar"))
            .count();
        assert_eq!(errors, 2, "got: {:?}", resolver.diagnostics());
        assert!(
            resolver
                .diagnostics()
                .iter()
                .filter(|d| d.message.contains("Undefined variable: sessionVar"))
                .all(|d| d
                    .hint
                    .as_deref()
                    .is_some_and(|h| h.contains("top-level binding"))),
            "hint should explain the hidden binding: {:?}",
            resolver.diagnostics()
        );
    }

    #[test]
    fn self_outside_method_produces_error() {
        let resolver = run("self foo");
        assert!(
            resolver
                .diagnostics()
                .iter()
                .any(|d| d.message.contains("self can only be used")),
            "Expected self-outside-method error, got: {:?}",
            resolver.diagnostics()
        );
    }

    /// Each occurrence in `src`, as `line:name kind`, `!` marking a
    /// declaration.
    fn occurrences(src: &str) -> Vec<String> {
        let mut found = resolve_variable_names(&parse_bt(src));
        found.sort_by_key(|o| o.span.start());
        found
            .iter()
            .map(|o| {
                let line = src[..o.span.start() as usize].matches('\n').count();
                assert_eq!(&src[o.span.as_range()], o.name.as_str());
                let mark = if o.is_declaration { "!" } else { "" };
                format!("{line}:{} {:?}{mark}", o.name, o.kind)
            })
            .collect()
    }

    #[test]
    fn occurrences_follow_parameters_locals_and_block_scopes() {
        let src = "Object subclass: Foo\n  run: a =>\n    b := a\n    [:c | b := c]\n    self with: true\n";
        assert_eq!(
            occurrences(src),
            [
                "1:a Parameter!",
                "2:b Local!",
                "2:a Parameter",
                "3:c Parameter!",
                "3:b Local",
                "3:c Parameter",
            ]
        );
    }

    #[test]
    fn occurrences_leave_out_undefined_names() {
        let src = "Object subclass: Foo\n  run => missing\n";
        assert_eq!(occurrences(src), Vec::<String>::new());
    }

    #[test]
    fn occurrences_in_a_match_arm_are_pattern_variables() {
        let src = "Object subclass: Foo\n  run: a =>\n    a match: [{#ok, v} -> v; _ -> a]\n";
        assert_eq!(
            occurrences(src),
            [
                "1:a Parameter!",
                "2:a Parameter",
                "2:v Pattern!",
                "2:v Pattern",
                "2:a Parameter",
            ]
        );
    }

    #[test]
    fn assigning_a_bare_field_name_starts_a_local() {
        let src =
            "Value subclass: Foo\n  field: x = 1\n  run =>\n    x := x + 1\n    x\n  other => x\n";
        assert_eq!(
            occurrences(src),
            [
                "3:x Local!",
                "3:x InstanceField",
                "4:x Local",
                "5:x InstanceField",
            ]
        );
    }

    #[test]
    fn destructuring_into_a_bare_field_name_starts_a_local() {
        let src = "Value subclass: Foo\n  field: x = 1\n  run: t =>\n    {x, y} := t\n    x + y\n";
        assert_eq!(
            occurrences(src),
            [
                "2:t Parameter!",
                "3:x Local!",
                "3:y Local!",
                "3:t Parameter",
                "4:x Local",
                "4:y Local",
            ]
        );
    }

    #[test]
    fn diagnostics_do_not_call_a_local_over_a_field_unused() {
        let src = "Value subclass: Foo\n  field: x = 1\n  run =>\n    x := 5\n    2\n";
        assert!(run(src).diagnostics().is_empty());
    }
}
