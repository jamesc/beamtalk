// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Method-specific semantic validation framework.
//!
//! **DDD Context:** Semantic Analysis
//!
//! This module provides a registry of validators that check method arguments
//! during semantic analysis. Each validator is associated with one or more
//! message selectors and can produce diagnostics when arguments don't meet
//! expected constraints.
//!
//! Additionally, receiver-based validators check the receiver expression
//! for known anti-patterns like instantiating primitive classes or mutating
//! immutable literals.
//!
//! ## Example
//!
//! The `ReflectionMethodValidator` checks that reflection methods like
//! `respondsTo:`, `fieldAt:`, `fieldAt:put:`, and `classNamed:` receive
//! symbol arguments. All four also accept identifier (variable) arguments
//! for dynamic dispatch.

use crate::ast::{Expression, Literal, MessageSelector};
use crate::construct_descriptors::{CONSTRUCTS, Construct, ConstructKind};
#[cfg(test)]
use crate::semantic_analysis::type_checker::DynamicReason;
use crate::semantic_analysis::type_checker::InferredType;
use crate::source_analysis::{Diagnostic, DiagnosticCategory, Severity, Span};
use std::collections::HashMap;

/// A validator for method-specific argument constraints.
pub(crate) trait MethodValidator {
    /// Validate the arguments of a message send.
    ///
    /// `receiver_type` is the inferred type of the receiver expression,
    /// if available. Validators can use this to disambiguate polymorphic
    /// methods (e.g., `at:` on List vs Dictionary).
    ///
    /// Returns diagnostics for any invalid arguments.
    fn validate(
        &self,
        selector: &MessageSelector,
        arguments: &[Expression],
        receiver_type: Option<&InferredType>,
        span: Span,
    ) -> Vec<Diagnostic>;

    /// Validate the receiver expression of a message send. Most validators
    /// only constrain arguments, so the default accepts any receiver.
    fn validate_receiver(
        &self,
        _selector: &MessageSelector,
        _receiver: &Expression,
    ) -> Vec<Diagnostic> {
        vec![]
    }
}

/// Selectors whose arguments must be integer literals. Not control constructs,
/// so not rows of the construct table; `argument_selector_lists_match_the_stdlib_signatures`
/// pins each to a stdlib definition taking an `Integer` parameter.
const INTEGER_ARG_SELECTORS: &[&str] = &["take:", "drop:", "repeat:", "from:to:"];
/// Polymorphic selectors that take an integer only on [`INTEGER_AT_CLASSES`].
const TYPE_AWARE_INTEGER_SELECTORS: &[&str] = &["at:", "at:put:"];
/// Selectors whose first argument must be a string literal.
const STRING_ARG_SELECTORS: &[&str] = &["startsWith:", "endsWith:", "splitOn:"];
/// Polymorphic selectors that take a string only on `String` receivers.
const TYPE_AWARE_STRING_SELECTORS: &[&str] = &["includes:", "indexOf:"];

/// Registry mapping message selectors to their validators.
pub(crate) struct MethodValidatorRegistry {
    validators: HashMap<&'static str, Box<dyn MethodValidator>>,
}

impl MethodValidatorRegistry {
    /// Create a new registry with all built-in validators.
    pub(crate) fn new() -> Self {
        let mut registry = Self {
            validators: HashMap::new(),
        };
        registry.register_builtins();
        registry
    }

    /// Look up a validator for the given selector name.
    pub(crate) fn get(&self, selector_name: &str) -> Option<&dyn MethodValidator> {
        self.validators.get(selector_name).map(AsRef::as_ref)
    }

    fn register_builtins(&mut self) {
        // Allow variable (identifier) arguments for dynamic dispatch use cases
        // (BT-1168, BT-3622).
        self.validators
            .insert("respondsTo:", Box::new(ReflectionMethodValidator));
        self.validators
            .insert("fieldAt:", Box::new(ReflectionMethodValidator));
        self.validators
            .insert("fieldAt:put:", Box::new(ReflectionMethodValidator));
        self.validators
            .insert("classNamed:", Box::new(ReflectionMethodValidator));

        // Block arity validators: the construct table says how many parameters
        // each construct's primary block takes (`block_arity`), and
        // `block_arity_matches_the_stdlib_signature` pins that to the stdlib
        // `.bt` signatures. A loop's condition (receiver) block is evaluated
        // with no arguments, like its body (BT-4617).
        for row in CONSTRUCTS {
            let (Some(arity), Some(&arg_index)) = (row.block_arity, row.block_args.first()) else {
                continue;
            };
            let mut validator = BlockArityValidator::new(arity, arg_index);
            if row.kind == ConstructKind::WhileLoop {
                validator = validator.with_receiver_arity(0);
            }
            self.validators.insert(row.selector, Box::new(validator));
        }
        // `sortWith:` is not a control construct: it is a plain two-parameter sort.
        self.validators
            .insert("sortWith:", Box::new(BlockArityValidator::new(2, 0)));

        // Integer argument validators
        for selector in INTEGER_ARG_SELECTORS {
            self.validators
                .insert(selector, Box::new(IntegerArgumentValidator));
        }

        // Type-aware integer validators (polymorphic methods)
        // at: and at:put: require integer args on List/Tuple/String, but
        // Dictionary uses any key type. Only validate when receiver type is known.
        for selector in TYPE_AWARE_INTEGER_SELECTORS {
            self.validators
                .insert(selector, Box::new(TypeAwareIntegerArgValidator));
        }

        // String argument validators
        for selector in STRING_ARG_SELECTORS {
            self.validators
                .insert(selector, Box::new(StringArgumentValidator));
        }

        // Type-aware string validators (polymorphic methods)
        // includes: and indexOf: require string args on String, but
        // List/Collection accepts any element type.
        for selector in TYPE_AWARE_STRING_SELECTORS {
            self.validators
                .insert(selector, Box::new(TypeAwareStringArgValidator));
        }
    }
}

/// Validates that reflection methods receive symbol arguments.
///
/// Methods like `respondsTo:`, `fieldAt:`, `fieldAt:put:`, and `classNamed:`
/// expect symbol arguments (e.g., `#increment`). A symbol literal or a bare
/// identifier (variable) holding a symbol at runtime are both accepted —
/// the runtime handles symbol values correctly. Reserved pseudo-literals
/// (`true`, `false`, `nil`, `self`) are never symbol variables and are
/// always rejected.
struct ReflectionMethodValidator;

impl MethodValidator for ReflectionMethodValidator {
    fn validate(
        &self,
        selector: &MessageSelector,
        arguments: &[Expression],
        _receiver_type: Option<&InferredType>,
        _span: Span,
    ) -> Vec<Diagnostic> {
        if arguments.is_empty() {
            return vec![];
        }

        let first_arg = &arguments[0];
        let selector_name = selector.name();

        match first_arg {
            // Symbol literal is correct usage
            Expression::Literal(Literal::Symbol(_), _) => vec![],

            // `Beamtalk classNamed:` takes a Symbol or a String (BT-6290); the
            // other reflection selectors stay symbol-only.
            Expression::Literal(Literal::String(_), _) if selector_name == "classNamed:" => vec![],

            // Bare identifier (variable) — allowed for dynamic dispatch,
            // except for reserved pseudo-literals that are never symbol variables.
            Expression::Identifier(id)
                if !matches!(id.name.as_str(), "true" | "false" | "nil" | "self") =>
            {
                vec![]
            }

            // Reserved pseudo-literal identifier, or another mistaken use
            Expression::Identifier(id) => {
                let message = format!(
                    "{selector_name} expects a symbol literal, not an identifier\n\
                     \n\
                     = note: {selector_name} {}",
                    method_description(&selector_name),
                );
                vec![
                    Diagnostic::error(message, id.span)
                        .with_hint(format!("Use #{} instead of {}", id.name, id.name))
                        .with_category(DiagnosticCategory::Type),
                ]
            }

            // Class reference (e.g., `classNamed: Counter` instead of `classNamed: #Counter`)
            Expression::ClassReference { name, span, .. } => {
                let message = format!(
                    "{selector_name} expects a symbol literal, not a class reference\n\
                     \n\
                     = note: {selector_name} {}",
                    method_description(&selector_name),
                );
                vec![
                    Diagnostic::error(message, *span)
                        .with_hint(format!("Use #{} instead of {}", name.name, name.name))
                        .with_category(DiagnosticCategory::Type),
                ]
            }

            // Other expression types (numbers, strings, blocks, etc.)
            other => {
                let message = format!(
                    "{selector_name} expects a symbol literal\n\
                     \n\
                     = note: {selector_name} {}",
                    method_description(&selector_name),
                );
                vec![
                    Diagnostic::error(message, other.span())
                        .with_hint("Use a symbol literal like #methodName")
                        .with_category(DiagnosticCategory::Type),
                ]
            }
        }
    }
}

/// Returns a human-readable description of what a reflection method does.
fn method_description(selector: &str) -> &'static str {
    match selector {
        "respondsTo:" => "checks if an object understands a message",
        "fieldAt:" => "accesses a field by name",
        "fieldAt:put:" => "sets a field by name",
        "classNamed:" => "looks up a class by name in the system dictionary",
        _ => "requires a symbol argument",
    }
}

/// Primitive class names that cannot be instantiated with `new` or `new:`.
const PRIMITIVE_CLASS_NAMES: &[&str] = &[
    "Integer",
    "String",
    "Float",
    "True",
    "False",
    "UndefinedObject",
    "Symbol",
    "Block",
    "CompiledMethod",
];

/// Check if the receiver of `new` or `new:` is a known primitive class.
///
/// Returns a diagnostic if `Integer new`, `String new:`, etc. is detected.
pub(crate) fn validate_primitive_instantiation(
    receiver: &Expression,
    selector_name: &str,
    span: Span,
) -> Option<Diagnostic> {
    if selector_name != "new" && selector_name != "new:" {
        return None;
    }

    let class_name = match receiver {
        Expression::ClassReference { name, .. } => &name.name,
        _ => return None,
    };

    if !PRIMITIVE_CLASS_NAMES
        .iter()
        .any(|&p| p == class_name.as_str())
    {
        return None;
    }

    let hint = match class_name.as_str() {
        "Integer" => "Integer values are created with literals (e.g., 42)",
        "Float" => "Float values are created with literals (e.g., 3.14)",
        "String" => "String values are created with literals (e.g., \"hello\")",
        "Symbol" => "Symbol values are created with literals (e.g., #name)",
        "True" => "Use the literal `true` instead",
        "False" => "Use the literal `false` instead",
        "UndefinedObject" => "Use the literal `nil` instead",
        "Block" => "Block values are created with block literals (e.g., [:x | x + 1])",
        "CompiledMethod" => {
            "CompiledMethod instances are created by the compiler when defining methods"
        }
        _ => "Primitive values are created with literals",
    };

    Some(
        Diagnostic::error(
            format!("Cannot instantiate primitive class `{class_name}`"),
            span,
        )
        .with_hint(hint)
        .with_category(DiagnosticCategory::Type),
    )
}

/// Check if the receiver of `fieldAt:put:` is an immutable literal.
///
/// Returns a diagnostic if `42 fieldAt: #x put: 99` is detected.
pub(crate) fn validate_immutable_mutation(
    receiver: &Expression,
    selector_name: &str,
    span: Span,
) -> Option<Diagnostic> {
    if selector_name != "fieldAt:put:" {
        return None;
    }

    let type_name = match receiver {
        Expression::Literal(Literal::Integer(_) | Literal::BigInteger(_), _) => "Integer literal",
        Expression::Literal(Literal::Float(_), _) => "Float literal",
        Expression::Literal(Literal::String(_), _) => "String literal",
        Expression::Literal(Literal::Symbol(_), _) => "Symbol literal",
        Expression::Literal(Literal::Character(_), _) => "Character literal",
        Expression::Literal(Literal::List(_), _) | Expression::ListLiteral { .. } => "List literal",
        Expression::TupleLiteral { .. } => "Tuple literal",
        Expression::Identifier(id) if matches!(id.name.as_str(), "true" | "false") => {
            "Boolean literal"
        }
        Expression::Identifier(id) if id.name.as_str() == "nil" => "nil",
        _ => return None,
    };

    Some(
        Diagnostic::warning(format!("Cannot mutate immutable value ({type_name})"), span)
            .with_hint("Primitive values like integers, strings, and booleans are immutable")
            .with_category(DiagnosticCategory::Type),
    )
}

// ── Block arity validator ───────────────────────────────────────────────

/// Expected block arity for a method, with the argument position (0-based).
struct BlockArityExpectation {
    arity: usize,
    arg_index: usize,
}

/// Validates that literal block arguments have the expected number of parameters.
///
/// Only fires when the argument is a literal `Block` expression.
/// Variables and other expressions are skipped (runtime handles those).
struct BlockArityValidator {
    expectation: BlockArityExpectation,
    /// Expected arity of a literal block receiver, for selectors whose
    /// receiver block is evaluated too (`whileTrue:`'s condition).
    receiver_arity: Option<usize>,
}

impl BlockArityValidator {
    const fn new(arity: usize, arg_index: usize) -> Self {
        Self {
            expectation: BlockArityExpectation { arity, arg_index },
            receiver_arity: None,
        }
    }

    const fn with_receiver_arity(mut self, arity: usize) -> Self {
        self.receiver_arity = Some(arity);
        self
    }
}

/// The diagnostic for a literal block of the wrong arity, shared by the
/// argument and receiver checks and by the type checker's `then:` rule
/// (BT-4620). `None` when the arity matches.
pub(crate) fn block_arity_diagnostic(
    block: &crate::ast::Block,
    expected: usize,
    message_prefix: &str,
    hint: String,
    severity: Severity,
) -> Option<Diagnostic> {
    let actual = block.arity();
    if actual == expected {
        return None;
    }
    let params_word = if expected == 1 {
        "parameter"
    } else {
        "parameters"
    };
    let mut diagnostic = Diagnostic::error(
        format!("{message_prefix} a block with {expected} {params_word}, but got {actual}"),
        block.span,
    )
    .with_hint(hint)
    .with_category(DiagnosticCategory::Type);
    diagnostic.severity = severity;
    Some(diagnostic)
}

impl MethodValidator for BlockArityValidator {
    fn validate(
        &self,
        selector: &MessageSelector,
        arguments: &[Expression],
        _receiver_type: Option<&InferredType>,
        _span: Span,
    ) -> Vec<Diagnostic> {
        let idx = self.expectation.arg_index;
        let expected = self.expectation.arity;

        let Some(arg) = arguments.get(idx) else {
            return vec![];
        };

        let Expression::Block(block) = arg else {
            return vec![];
        };

        let selector_name = selector.name();
        block_arity_diagnostic(
            block,
            expected,
            &format!("{selector_name} expects"),
            block_arity_hint(&selector_name, expected),
            Severity::Error,
        )
        .into_iter()
        .collect()
    }

    fn validate_receiver(
        &self,
        selector: &MessageSelector,
        receiver: &Expression,
    ) -> Vec<Diagnostic> {
        let (Some(expected), Expression::Block(block)) = (self.receiver_arity, receiver) else {
            return vec![];
        };
        let selector_name = selector.name();
        block_arity_diagnostic(
            block,
            expected,
            &format!("{selector_name} expects its receiver to be"),
            format!("Use a {expected}-parameter condition block: [...] {selector_name} [...]"),
            Severity::Error,
        )
        .into_iter()
        .collect()
    }
}

fn block_arity_hint(selector: &str, expected: usize) -> String {
    match (Construct::from_selector(selector), selector, expected) {
        (Some(c), _, 1) if c.descriptor().block_arity == Some(1) => {
            format!("Use a 1-parameter block: list {selector} [:item | ...]")
        }
        (Some(Construct::EachWithIndex), _, 2) => {
            "Use a 2-parameter block: list eachWithIndex: [:item :index | ...]".into()
        }
        (Some(Construct::Sort), _, 2) | (_, "sortWith:", 2) => {
            "Use a 2-parameter block: list sort: [:a :b | a < b]".into()
        }
        (Some(Construct::InjectInto), _, 2) => {
            "Use a 2-parameter block: list inject: 0 into: [:acc :item | ...]".into()
        }
        (Some(Construct::KeysAndValuesDo), _, 2) => {
            "Use a 2-parameter block: dict keysAndValuesDo: [:key :value | ...]".into()
        }
        (_, _, 0) => format!("Use a 0-parameter block: receiver {selector} [...]"),
        _ => format!("Use a block with {expected} parameters"),
    }
}

// ── Integer argument validator ──────────────────────────────────────────

/// Validates that methods expecting integer arguments receive integer literals.
///
/// Only flags literal non-integer arguments. Variables and other expressions
/// are skipped (runtime type guards handle those).
struct IntegerArgumentValidator;

impl MethodValidator for IntegerArgumentValidator {
    fn validate(
        &self,
        selector: &MessageSelector,
        arguments: &[Expression],
        _receiver_type: Option<&InferredType>,
        _span: Span,
    ) -> Vec<Diagnostic> {
        if arguments.is_empty() {
            return vec![];
        }

        let selector_name = selector.name();
        // from:to: has two integer bounds; other methods have one
        let indices: &[usize] = if selector_name == "from:to:" {
            &[0, 1]
        } else {
            &[0]
        };
        let mut diags = Vec::new();

        for &idx in indices {
            let Some(arg) = arguments.get(idx) else {
                continue;
            };
            match arg {
                Expression::Literal(Literal::Integer(_) | Literal::BigInteger(_), _) => {}
                Expression::Literal(lit, lit_span) => {
                    let type_name = literal_type_name(lit);
                    diags.push(
                        Diagnostic::warning(
                            format!("{selector_name} expects an integer argument, got {type_name}"),
                            *lit_span,
                        )
                        .with_hint(integer_arg_hint(&selector_name))
                        .with_category(DiagnosticCategory::Type),
                    );
                }
                _ => {}
            }
        }

        diags
    }
}

fn literal_type_name(lit: &Literal) -> &'static str {
    match lit {
        Literal::Integer(_) | Literal::BigInteger(_) => "an integer",
        Literal::Float(_) => "a float",
        Literal::String(_) => "a string",
        Literal::Symbol(_) => "a symbol",
        Literal::Character(_) => "a character",
        Literal::List(_) => "a list",
    }
}

fn integer_arg_hint(selector: &str) -> String {
    match selector {
        "take:" => "Use an integer count: list take: 3".into(),
        "drop:" => "Use an integer count: list drop: 2".into(),
        "repeat:" => "Use an integer count: string repeat: 3".into(),
        "from:to:" => "Use integer bounds: list from: 1 to: 3".into(),
        _ => format!("Use an integer argument: receiver {selector} 1"),
    }
}

// ── String argument validator ───────────────────────────────────────────

/// Validates that methods expecting string arguments receive string literals.
///
/// Only flags literal non-string arguments. Variables and other expressions
/// are skipped (runtime type guards handle those).
struct StringArgumentValidator;

impl MethodValidator for StringArgumentValidator {
    fn validate(
        &self,
        selector: &MessageSelector,
        arguments: &[Expression],
        _receiver_type: Option<&InferredType>,
        _span: Span,
    ) -> Vec<Diagnostic> {
        if arguments.is_empty() {
            return vec![];
        }

        let first_arg = &arguments[0];
        match first_arg {
            // String literal — correct
            Expression::Literal(Literal::String(_), _) => vec![],

            // Other literal types — definitely wrong
            Expression::Literal(lit, lit_span) => {
                let type_name = literal_type_name(lit);
                let selector_name = selector.name();
                vec![
                    Diagnostic::error(
                        format!("{selector_name} expects a string argument, got {type_name}"),
                        *lit_span,
                    )
                    .with_hint(string_arg_hint(&selector_name))
                    .with_category(DiagnosticCategory::Type),
                ]
            }

            // Non-literal — skip (runtime handles)
            _ => vec![],
        }
    }
}

fn string_arg_hint(selector: &str) -> String {
    match selector {
        "includes:" => r#"Use a string argument: "hello" includes: "ell""#.into(),
        "startsWith:" => r#"Use a string argument: "hello" startsWith: "hel""#.into(),
        "endsWith:" => r#"Use a string argument: "hello" endsWith: "llo""#.into(),
        "indexOf:" => r#"Use a string argument: "hello" indexOf: "ell""#.into(),
        "splitOn:" => r#"Use a string argument: "a,b,c" splitOn: ",""#.into(),
        _ => format!(r#"Use a string argument: receiver {selector} "text""#),
    }
}

// ── Type-aware validators (polymorphic methods) ─────────────────────────

/// Classes where `at:` and `at:put:` require integer arguments.
const INTEGER_AT_CLASSES: &[&str] = &["List", "Tuple", "String"];

/// Validates `at:` and `at:put:` with receiver type awareness.
///
/// When the receiver is a List, Tuple, or String, requires integer arguments.
/// When the receiver is a Dictionary or unknown, skips validation.
struct TypeAwareIntegerArgValidator;

impl MethodValidator for TypeAwareIntegerArgValidator {
    fn validate(
        &self,
        selector: &MessageSelector,
        arguments: &[Expression],
        receiver_type: Option<&InferredType>,
        _span: Span,
    ) -> Vec<Diagnostic> {
        if arguments.is_empty() {
            return vec![];
        }

        // Only validate when receiver type is a known integer-indexed class
        let is_integer_indexed = match receiver_type {
            Some(InferredType::Known { class_name, .. }) => {
                INTEGER_AT_CLASSES.iter().any(|&c| c == class_name.as_str())
            }
            _ => false,
        };

        if !is_integer_indexed {
            return vec![];
        }

        let first_arg = &arguments[0];
        match first_arg {
            Expression::Literal(Literal::Integer(_) | Literal::BigInteger(_), _) => vec![],
            Expression::Literal(lit, lit_span) => {
                let type_name = literal_type_name(lit);
                let selector_name = selector.name();
                vec![
                    Diagnostic::error(
                        format!("{selector_name} expects an integer argument, got {type_name}"),
                        *lit_span,
                    )
                    .with_hint("Use a 1-based integer index: list at: 1")
                    .with_category(DiagnosticCategory::Type),
                ]
            }
            _ => vec![],
        }
    }
}

/// Classes where `includes:` and `indexOf:` require string arguments.
const STRING_INCLUDES_CLASSES: &[&str] = &["String"];

/// Validates `includes:` and `indexOf:` with receiver type awareness.
///
/// When the receiver is a String, requires string arguments.
/// When the receiver is a List/Collection or unknown, skips validation.
struct TypeAwareStringArgValidator;

impl MethodValidator for TypeAwareStringArgValidator {
    fn validate(
        &self,
        selector: &MessageSelector,
        arguments: &[Expression],
        receiver_type: Option<&InferredType>,
        _span: Span,
    ) -> Vec<Diagnostic> {
        if arguments.is_empty() {
            return vec![];
        }

        // Only validate when receiver is known to be String
        let is_string_receiver = match receiver_type {
            Some(InferredType::Known { class_name, .. }) => STRING_INCLUDES_CLASSES
                .iter()
                .any(|&c| c == class_name.as_str()),
            _ => false,
        };

        if !is_string_receiver {
            return vec![];
        }

        let first_arg = &arguments[0];
        match first_arg {
            Expression::Literal(Literal::String(_), _) => vec![],
            Expression::Literal(lit, lit_span) => {
                let type_name = literal_type_name(lit);
                let selector_name = selector.name();
                vec![
                    Diagnostic::error(
                        format!("{selector_name} expects a string argument, got {type_name}"),
                        *lit_span,
                    )
                    .with_hint(string_arg_hint(&selector_name))
                    .with_category(DiagnosticCategory::Type),
                ]
            }
            _ => vec![],
        }
    }
}

#[cfg(test)]
mod tests {
    //! Tests for method-specific semantic validators (responds-to, inst-var-at, primitives, mutations).
    use super::*;
    use crate::ast::{Block, BlockParameter, ExpressionStatement, Identifier, KeywordPart};
    use crate::semantic_analysis::test_helpers::test_span;
    use crate::source_analysis::Span;

    /// BT-5912: the integer and string argument lists restate what the stdlib
    /// signatures declare. Each listed selector must have a stdlib definition
    /// with an `Integer` (resp. `String`) parameter, and the type-aware `at:`
    /// classes must each define `at:` with an `Integer` parameter.
    #[test]
    fn argument_selector_lists_match_the_stdlib_signatures() {
        use crate::semantic_analysis::class_hierarchy::{ClassHierarchy, DeclaredType};
        let hierarchy = ClassHierarchy::with_builtins();
        let takes = |selector: &str, class: Option<&str>, ty: &str| {
            hierarchy.iter_classes().any(|(name, info)| {
                class.is_none_or(|c| c == name.as_str())
                    && info.methods.iter().any(|m| {
                        m.selector == selector
                            && m.param_types
                                .iter()
                                .flatten()
                                .any(|p| matches!(p, DeclaredType::Simple(n) if n == ty))
                    })
            })
        };
        for sel in INTEGER_ARG_SELECTORS {
            assert!(
                takes(sel, None, "Integer"),
                "no stdlib `{sel}` takes an Integer"
            );
        }
        // BT-6210: `startsWith:`, `endsWith:` and `splitOn:` are declared `Binary`
        // (a `String` is a `Binary`; the runtime already took a bare binary), so a
        // string-literal selector may be declared with either.
        for sel in STRING_ARG_SELECTORS {
            assert!(
                takes(sel, Some("String"), "String") || takes(sel, Some("String"), "Binary"),
                "`String` declares no `{sel}` taking a String or a Binary"
            );
        }
        // The type-aware selectors are declared `Object` in the stdlib (they are
        // polymorphic); the validator narrows by receiver class, so what must
        // hold is that the receiver classes it narrows on define the selector.
        // `at:` is on every integer-indexed class; `at:put:` only where the
        // class is mutable, so it need only exist somewhere.
        for class in INTEGER_AT_CLASSES {
            assert!(
                hierarchy.find_method(class, "at:").is_some(),
                "`{class}` must define at:"
            );
        }
        for sel in TYPE_AWARE_INTEGER_SELECTORS {
            assert!(
                takes(sel, None, "Object") || takes(sel, None, "Integer"),
                "{sel}"
            );
        }
        for sel in TYPE_AWARE_STRING_SELECTORS {
            assert!(
                hierarchy.find_method("String", sel).is_some(),
                "`String` must define {sel}"
            );
        }
    }

    /// BT-5912: the block parameter counts in the construct table restate what
    /// the stdlib `.bt` signatures declare (`Block(E, Object)` is a one-parameter
    /// block: the last type argument is the result). Every selector with a
    /// validator must exist in the hierarchy, and every definition that takes a
    /// `Block(...)` at the construct's block position must agree with the table.
    #[test]
    fn block_arity_matches_the_stdlib_signature() {
        use crate::semantic_analysis::class_hierarchy::{ClassHierarchy, DeclaredType};
        let hierarchy = ClassHierarchy::with_builtins();
        for row in CONSTRUCTS {
            let (Some(expected), Some(&arg_index)) = (row.block_arity, row.block_args.first())
            else {
                continue;
            };
            let mut checked = 0;
            for (class, info) in hierarchy.iter_classes() {
                for method in info.methods.iter().filter(|m| m.selector == row.selector) {
                    assert_eq!(method.arity, row.arity, "{class}>>{}", row.selector);
                    if let Some(Some(DeclaredType::Generic { base, parameters })) =
                        method.param_types.get(arg_index)
                        && base == "Block"
                    {
                        assert_eq!(
                            parameters.len() - 1,
                            expected,
                            "{class}>>{} declares a {}-parameter block; the construct table says {expected}",
                            row.selector,
                            parameters.len() - 1,
                        );
                        checked += 1;
                    }
                }
            }
            assert!(
                checked > 0,
                "no stdlib definition of `{}` declares a `Block(...)` parameter at position {arg_index}",
                row.selector
            );
        }
    }

    fn responds_to_selector() -> MessageSelector {
        MessageSelector::Keyword(vec![KeywordPart::new("respondsTo:", test_span())])
    }

    fn class_named_selector() -> MessageSelector {
        MessageSelector::Keyword(vec![KeywordPart::new("classNamed:", test_span())])
    }

    #[test]
    fn test_symbol_literal_is_valid() {
        let validator = ReflectionMethodValidator;
        let args = vec![Expression::Literal(
            Literal::Symbol("increment".into()),
            test_span(),
        )];

        let diagnostics = validator.validate(&responds_to_selector(), &args, None, test_span());
        assert!(diagnostics.is_empty());
    }

    #[test]
    fn test_identifier_allowed_for_responds_to() {
        // respondsTo: allows identifier args (dynamic dispatch use case)
        let validator = ReflectionMethodValidator;
        let args = vec![Expression::Identifier(Identifier::new(
            "sel",
            Span::new(15, 18),
        ))];
        let diagnostics = validator.validate(&responds_to_selector(), &args, None, test_span());
        assert!(diagnostics.is_empty());
    }

    #[test]
    fn test_identifier_allowed_for_class_named() {
        // BT-3622: classNamed: allows identifier args (dynamic dispatch use case)
        let validator = ReflectionMethodValidator;
        let args = vec![Expression::Identifier(Identifier::new(
            "aVariable",
            Span::new(15, 24),
        ))];

        let diagnostics = validator.validate(&class_named_selector(), &args, None, test_span());
        assert!(diagnostics.is_empty());
    }

    #[test]
    fn test_string_literal_allowed_for_class_named_only() {
        // BT-6290: classNamed: accepts a String literal; respondsTo: does not.
        let validator = ReflectionMethodValidator;
        let args = vec![Expression::Literal(
            Literal::String("Integer".into()),
            test_span(),
        )];
        assert!(
            validator
                .validate(&class_named_selector(), &args, None, test_span())
                .is_empty()
        );
        assert!(
            !validator
                .validate(&responds_to_selector(), &args, None, test_span())
                .is_empty()
        );
    }

    #[test]
    fn test_class_reference_produces_error() {
        let validator = ReflectionMethodValidator;
        let args = vec![Expression::ClassReference {
            name: Identifier::new("Counter", Span::new(12, 19)),
            span: Span::new(12, 19),
            package: None,
        }];

        let diagnostics = validator.validate(&class_named_selector(), &args, None, test_span());
        assert_eq!(diagnostics.len(), 1);
        assert!(
            diagnostics[0]
                .message
                .contains("expects a symbol literal, not a class reference")
        );
        let hint = diagnostics[0].hint.as_ref().unwrap();
        assert!(hint.contains("#Counter"));
    }

    #[test]
    fn test_integer_literal_produces_error() {
        let validator = ReflectionMethodValidator;
        let args = vec![Expression::Literal(Literal::Integer(42), test_span())];

        let diagnostics = validator.validate(&responds_to_selector(), &args, None, test_span());
        assert_eq!(diagnostics.len(), 1);
        assert!(diagnostics[0].message.contains("expects a symbol literal"));
    }

    #[test]
    fn test_empty_arguments_no_error() {
        let validator = ReflectionMethodValidator;
        let diagnostics = validator.validate(&responds_to_selector(), &[], None, test_span());
        assert!(diagnostics.is_empty());
    }

    #[test]
    fn test_registry_finds_responds_to() {
        let registry = MethodValidatorRegistry::new();
        assert!(registry.get("respondsTo:").is_some());
    }

    #[test]
    fn test_registry_finds_inst_var_at() {
        let registry = MethodValidatorRegistry::new();
        assert!(registry.get("fieldAt:").is_some());
    }

    #[test]
    fn test_registry_finds_class_named() {
        let registry = MethodValidatorRegistry::new();
        assert!(registry.get("classNamed:").is_some());
    }

    #[test]
    fn test_registry_unknown_selector_returns_none() {
        let registry = MethodValidatorRegistry::new();
        assert!(registry.get("unknownMethod:").is_none());
    }

    #[test]
    fn test_hint_contains_fix_suggestion() {
        // Reserved pseudo-literal identifier should still produce a hint
        let validator = ReflectionMethodValidator;
        let args = vec![Expression::Identifier(Identifier::new("nil", test_span()))];

        let diagnostics = validator.validate(&class_named_selector(), &args, None, test_span());
        assert_eq!(diagnostics.len(), 1);
        let hint = diagnostics[0].hint.as_ref().unwrap();
        assert!(hint.contains("#nil"));
    }

    #[test]
    fn test_method_description_responds_to() {
        assert_eq!(
            method_description("respondsTo:"),
            "checks if an object understands a message"
        );
    }

    #[test]
    fn test_method_description_class_named() {
        assert_eq!(
            method_description("classNamed:"),
            "looks up a class by name in the system dictionary"
        );
    }

    #[test]
    fn test_method_description_inst_var_at() {
        assert_eq!(method_description("fieldAt:"), "accesses a field by name");
    }

    #[test]
    fn test_method_description_inst_var_at_put() {
        assert_eq!(method_description("fieldAt:put:"), "sets a field by name");
    }

    #[test]
    fn test_registry_finds_inst_var_at_put() {
        let registry = MethodValidatorRegistry::new();
        assert!(registry.get("fieldAt:put:").is_some());
    }

    #[test]
    fn test_inst_var_at_put_symbol_is_valid() {
        let validator = ReflectionMethodValidator;
        let selector = MessageSelector::Keyword(vec![
            KeywordPart::new("fieldAt:", test_span()),
            KeywordPart::new("put:", test_span()),
        ]);
        let args = vec![
            Expression::Literal(Literal::Symbol("x".into()), test_span()),
            Expression::Literal(Literal::Integer(99), test_span()),
        ];
        let diagnostics = validator.validate(&selector, &args, None, test_span());
        assert!(diagnostics.is_empty());
    }

    #[test]
    fn test_inst_var_at_put_identifier_allowed() {
        // fieldAt:put: now allows identifier (variable) arguments
        let validator = ReflectionMethodValidator;
        let selector = MessageSelector::Keyword(vec![
            KeywordPart::new("fieldAt:", test_span()),
            KeywordPart::new("put:", test_span()),
        ]);
        let args = vec![
            Expression::Identifier(Identifier::new("x", Span::new(15, 16))),
            Expression::Literal(Literal::Integer(99), test_span()),
        ];
        let diagnostics = validator.validate(&selector, &args, None, test_span());
        assert!(diagnostics.is_empty());
    }

    #[test]
    fn test_field_at_identifier_allowed() {
        // fieldAt: now allows identifier (variable) arguments
        let validator = ReflectionMethodValidator;
        let selector = MessageSelector::Keyword(vec![KeywordPart::new("fieldAt:", test_span())]);
        let args = vec![Expression::Identifier(Identifier::new(
            "name",
            Span::new(10, 14),
        ))];
        let diagnostics = validator.validate(&selector, &args, None, test_span());
        assert!(diagnostics.is_empty());
    }

    #[test]
    fn test_reserved_pseudo_literals_rejected() {
        // true, false, nil, self are never symbol variables — still reject them
        let validator = ReflectionMethodValidator;
        for name in &["true", "false", "nil", "self"] {
            let args = vec![Expression::Identifier(Identifier::new(*name, test_span()))];
            let diagnostics = validator.validate(&responds_to_selector(), &args, None, test_span());
            assert_eq!(
                diagnostics.len(),
                1,
                "Expected error for reserved identifier `{name}`, got none"
            );
            assert!(diagnostics[0].message.contains("expects a symbol literal"));
        }
    }

    // ── Primitive instantiation validator tests ──────────────────────────

    #[test]
    fn test_primitive_instantiation_integer_new() {
        let receiver = Expression::ClassReference {
            name: Identifier::new("Integer", test_span()),
            span: test_span(),
            package: None,
        };
        let diag = validate_primitive_instantiation(&receiver, "new", test_span());
        assert!(diag.is_some());
        let diag = diag.unwrap();
        assert!(
            diag.message
                .contains("Cannot instantiate primitive class `Integer`")
        );
        assert!(diag.hint.as_ref().unwrap().contains("42"));
    }

    /// BT-6329: the example in each primitive-instantiation hint is code a user
    /// will copy, so it must compile (the hint once showed a retired
    /// single-quoted string). Parses the `(e.g., <code>)` part of every hint.
    #[test]
    fn primitive_instantiation_hint_examples_parse_cleanly() {
        let mut checked = 0;
        for class in PRIMITIVE_CLASS_NAMES {
            let receiver = Expression::ClassReference {
                name: Identifier::new(*class, test_span()),
                span: test_span(),
                package: None,
            };
            let diag = validate_primitive_instantiation(&receiver, "new", test_span())
                .expect("primitive class must be rejected");
            let hint = diag.hint.expect("hint present").to_string();
            if let Some(rest) = hint.split("(e.g., ").nth(1) {
                let example = rest.strip_suffix(')').expect("example closes with `)`");
                // `parse_ok` fails the test on any Error or Warning diagnostic.
                crate::test_helpers::test_support::parse_ok(example);
                checked += 1;
            }
            assert!(
                !hint.contains("'hello'"),
                "{class} hint shows a retired single-quoted string: {hint}"
            );
        }
        assert!(
            checked >= 4,
            "expected several hints with examples, got {checked}"
        );
    }

    #[test]
    fn test_primitive_instantiation_string_new() {
        let receiver = Expression::ClassReference {
            name: Identifier::new("String", test_span()),
            span: test_span(),
            package: None,
        };
        let diag = validate_primitive_instantiation(&receiver, "new", test_span());
        assert!(diag.is_some());
        assert!(diag.unwrap().message.contains("`String`"));
    }

    #[test]
    fn test_primitive_instantiation_true_new() {
        let receiver = Expression::ClassReference {
            name: Identifier::new("True", test_span()),
            span: test_span(),
            package: None,
        };
        let diag = validate_primitive_instantiation(&receiver, "new", test_span());
        assert!(diag.is_some());
        assert!(diag.unwrap().hint.as_ref().unwrap().contains("`true`"));
    }

    #[test]
    fn test_primitive_instantiation_symbol_new_colon() {
        let receiver = Expression::ClassReference {
            name: Identifier::new("Symbol", test_span()),
            span: test_span(),
            package: None,
        };
        let diag = validate_primitive_instantiation(&receiver, "new:", test_span());
        assert!(diag.is_some());
        assert!(diag.unwrap().message.contains("`Symbol`"));
    }

    #[test]
    fn test_primitive_instantiation_actor_new_is_ok() {
        let receiver = Expression::ClassReference {
            name: Identifier::new("Actor", test_span()),
            span: test_span(),
            package: None,
        };
        let diag = validate_primitive_instantiation(&receiver, "new", test_span());
        assert!(diag.is_none());
    }

    #[test]
    fn test_primitive_instantiation_non_class_receiver_is_ok() {
        let receiver = Expression::Identifier(Identifier::new("x", test_span()));
        let diag = validate_primitive_instantiation(&receiver, "new", test_span());
        assert!(diag.is_none());
    }

    #[test]
    fn test_primitive_instantiation_other_selector_is_ok() {
        let receiver = Expression::ClassReference {
            name: Identifier::new("Integer", test_span()),
            span: test_span(),
            package: None,
        };
        let diag = validate_primitive_instantiation(&receiver, "spawn", test_span());
        assert!(diag.is_none());
    }

    // ── Immutable mutation validator tests ───────────────────────────────

    #[test]
    fn test_immutable_mutation_integer_literal() {
        let receiver = Expression::Literal(Literal::Integer(42), test_span());
        let diag = validate_immutable_mutation(&receiver, "fieldAt:put:", test_span());
        assert!(diag.is_some());
        let diag = diag.unwrap();
        assert!(
            diag.message
                .contains("Cannot mutate immutable value (Integer literal)")
        );
        assert!(diag.hint.as_ref().unwrap().contains("immutable"));
    }

    #[test]
    fn test_immutable_mutation_string_literal() {
        let receiver = Expression::Literal(Literal::String("hello".into()), test_span());
        let diag = validate_immutable_mutation(&receiver, "fieldAt:put:", test_span());
        assert!(diag.is_some());
        assert!(diag.unwrap().message.contains("String literal"));
    }

    #[test]
    fn test_immutable_mutation_float_literal() {
        let receiver = Expression::Literal(Literal::Float(1.5), test_span());
        let diag = validate_immutable_mutation(&receiver, "fieldAt:put:", test_span());
        assert!(diag.is_some());
        assert!(diag.unwrap().message.contains("Float literal"));
    }

    #[test]
    fn test_immutable_mutation_symbol_literal() {
        let receiver = Expression::Literal(Literal::Symbol("x".into()), test_span());
        let diag = validate_immutable_mutation(&receiver, "fieldAt:put:", test_span());
        assert!(diag.is_some());
        assert!(diag.unwrap().message.contains("Symbol literal"));
    }

    #[test]
    fn test_immutable_mutation_character_literal() {
        let receiver = Expression::Literal(Literal::Character('a'), test_span());
        let diag = validate_immutable_mutation(&receiver, "fieldAt:put:", test_span());
        assert!(diag.is_some());
        assert!(diag.unwrap().message.contains("Character literal"));
    }

    #[test]
    fn test_immutable_mutation_true_identifier() {
        let receiver = Expression::Identifier(Identifier::new("true", test_span()));
        let diag = validate_immutable_mutation(&receiver, "fieldAt:put:", test_span());
        assert!(diag.is_some());
        assert!(diag.unwrap().message.contains("Boolean literal"));
    }

    #[test]
    fn test_immutable_mutation_false_identifier() {
        let receiver = Expression::Identifier(Identifier::new("false", test_span()));
        let diag = validate_immutable_mutation(&receiver, "fieldAt:put:", test_span());
        assert!(diag.is_some());
        assert!(diag.unwrap().message.contains("Boolean literal"));
    }

    #[test]
    fn test_immutable_mutation_nil_identifier() {
        let receiver = Expression::Identifier(Identifier::new("nil", test_span()));
        let diag = validate_immutable_mutation(&receiver, "fieldAt:put:", test_span());
        assert!(diag.is_some());
        assert!(diag.unwrap().message.contains("nil"));
    }

    #[test]
    fn test_immutable_mutation_variable_is_ok() {
        let receiver = Expression::Identifier(Identifier::new("obj", test_span()));
        let diag = validate_immutable_mutation(&receiver, "fieldAt:put:", test_span());
        assert!(diag.is_none());
    }

    #[test]
    fn test_immutable_mutation_other_selector_is_ok() {
        let receiver = Expression::Literal(Literal::Integer(42), test_span());
        let diag = validate_immutable_mutation(&receiver, "respondsTo:", test_span());
        assert!(diag.is_none());
    }

    #[test]
    fn test_immutable_mutation_list_literal() {
        let receiver = Expression::Literal(Literal::List(vec![Literal::Integer(1)]), test_span());
        let diag = validate_immutable_mutation(&receiver, "fieldAt:put:", test_span());
        assert!(diag.is_some());
        assert!(diag.unwrap().message.contains("List literal"));
    }

    #[test]
    fn test_immutable_mutation_list_literal_expression() {
        let receiver = Expression::ListLiteral {
            elements: vec![Expression::Literal(Literal::Integer(1), test_span())],
            tail: None,
            span: test_span(),
        };
        let diag = validate_immutable_mutation(&receiver, "fieldAt:put:", test_span());
        assert!(diag.is_some());
        assert!(diag.unwrap().message.contains("List literal"));
    }

    #[test]
    fn test_primitive_instantiation_block_new() {
        let receiver = Expression::ClassReference {
            name: Identifier::new("Block", test_span()),
            span: test_span(),
            package: None,
        };
        let diag = validate_primitive_instantiation(&receiver, "new", test_span());
        assert!(diag.is_some());
        assert!(
            diag.unwrap()
                .hint
                .as_ref()
                .unwrap()
                .contains("block literal")
        );
    }

    #[test]
    fn test_primitive_instantiation_compiled_method_new() {
        let receiver = Expression::ClassReference {
            name: Identifier::new("CompiledMethod", test_span()),
            span: test_span(),
            package: None,
        };
        let diag = validate_primitive_instantiation(&receiver, "new", test_span());
        assert!(diag.is_some());
        assert!(diag.unwrap().hint.as_ref().unwrap().contains("compiler"));
    }

    #[test]
    fn test_primitive_instantiation_undefined_object_new() {
        let receiver = Expression::ClassReference {
            name: Identifier::new("UndefinedObject", test_span()),
            span: test_span(),
            package: None,
        };
        let diag = validate_primitive_instantiation(&receiver, "new", test_span());
        assert!(diag.is_some());
        assert!(diag.unwrap().hint.as_ref().unwrap().contains("`nil`"));
    }

    // ── Block arity validator tests ─────────────────────────────────────

    fn make_block(arity: usize) -> Expression {
        let params: Vec<BlockParameter> = (0..arity)
            .map(|i| BlockParameter {
                name: format!("p{i}").into(),
                type_annotation: None,
                span: test_span(),
            })
            .collect();
        Expression::Block(Block::new(
            params,
            vec![ExpressionStatement::bare(Expression::Literal(
                Literal::Integer(1),
                test_span(),
            ))],
            test_span(),
        ))
    }

    fn keyword_selector(name: &str) -> MessageSelector {
        MessageSelector::Keyword(vec![KeywordPart::new(name, test_span())])
    }

    fn multi_keyword_selector(parts: &[&str]) -> MessageSelector {
        MessageSelector::Keyword(
            parts
                .iter()
                .map(|p| KeywordPart::new(*p, test_span()))
                .collect(),
        )
    }

    #[test]
    fn test_block_arity_correct_single_param() {
        let validator = BlockArityValidator::new(1, 0);
        let args = vec![make_block(1)];
        let diags = validator.validate(&keyword_selector("collect:"), &args, None, test_span());
        assert!(diags.is_empty());
    }

    #[test]
    fn test_block_arity_wrong_single_param() {
        let validator = BlockArityValidator::new(1, 0);
        let args = vec![make_block(2)];
        let diags = validator.validate(&keyword_selector("collect:"), &args, None, test_span());
        assert_eq!(diags.len(), 1);
        assert!(
            diags[0]
                .message
                .contains("expects a block with 1 parameter, but got 2")
        );
        assert!(
            diags[0]
                .hint
                .as_ref()
                .unwrap()
                .contains("1-parameter block")
        );
    }

    #[test]
    fn test_block_arity_zero_param_correct() {
        let validator = BlockArityValidator::new(0, 0);
        let args = vec![make_block(0)];
        let diags = validator.validate(&keyword_selector("timesRepeat:"), &args, None, test_span());
        assert!(diags.is_empty());
    }

    #[test]
    fn test_block_arity_zero_param_wrong() {
        let validator = BlockArityValidator::new(0, 0);
        let args = vec![make_block(1)];
        let diags = validator.validate(&keyword_selector("timesRepeat:"), &args, None, test_span());
        assert_eq!(diags.len(), 1);
        assert!(
            diags[0]
                .message
                .contains("expects a block with 0 parameters, but got 1")
        );
    }

    #[test]
    fn test_while_condition_block_arity_wrong() {
        // BT-4617: the loop evaluates its condition with no arguments.
        let registry = MethodValidatorRegistry::new();
        for selector in ["whileTrue:", "whileFalse:"] {
            let validator = registry.get(selector).unwrap();
            let diags = validator.validate_receiver(&keyword_selector(selector), &make_block(1));
            assert_eq!(diags.len(), 1, "{selector}");
            assert!(
                diags[0]
                    .message
                    .contains("expects its receiver to be a block with 0 parameters, but got 1"),
                "{}",
                diags[0].message
            );
        }
    }

    #[test]
    fn test_while_condition_block_arity_correct_or_not_a_block() {
        let registry = MethodValidatorRegistry::new();
        let validator = registry.get("whileTrue:").unwrap();
        let selector = keyword_selector("whileTrue:");
        assert!(
            validator
                .validate_receiver(&selector, &make_block(0))
                .is_empty()
        );
        let variable = Expression::Identifier(crate::ast::Identifier::new("cond", test_span()));
        assert!(validator.validate_receiver(&selector, &variable).is_empty());
    }

    #[test]
    fn test_receiver_arity_unchecked_by_default() {
        // `timesRepeat:`'s receiver is an Integer; only the loops check it.
        let registry = MethodValidatorRegistry::new();
        let validator = registry.get("timesRepeat:").unwrap();
        let diags = validator.validate_receiver(&keyword_selector("timesRepeat:"), &make_block(1));
        assert!(diags.is_empty());
    }

    #[test]
    fn test_block_arity_two_param_correct() {
        let validator = BlockArityValidator::new(2, 0);
        let args = vec![make_block(2)];
        let diags = validator.validate(
            &keyword_selector("eachWithIndex:"),
            &args,
            None,
            test_span(),
        );
        assert!(diags.is_empty());
    }

    #[test]
    fn test_block_arity_two_param_wrong() {
        let validator = BlockArityValidator::new(2, 0);
        let args = vec![make_block(1)];
        let diags = validator.validate(
            &keyword_selector("eachWithIndex:"),
            &args,
            None,
            test_span(),
        );
        assert_eq!(diags.len(), 1);
        assert!(
            diags[0]
                .message
                .contains("expects a block with 2 parameters, but got 1")
        );
    }

    #[test]
    fn test_block_arity_non_block_arg_skipped() {
        let validator = BlockArityValidator::new(1, 0);
        let args = vec![Expression::Identifier(Identifier::new(
            "myBlock",
            test_span(),
        ))];
        let diags = validator.validate(&keyword_selector("collect:"), &args, None, test_span());
        assert!(diags.is_empty());
    }

    #[test]
    fn test_block_arity_empty_args_skipped() {
        let validator = BlockArityValidator::new(1, 0);
        let diags = validator.validate(&keyword_selector("collect:"), &[], None, test_span());
        assert!(diags.is_empty());
    }

    #[test]
    fn test_block_arity_inject_into_second_arg() {
        let validator = BlockArityValidator::new(2, 1);
        let selector = multi_keyword_selector(&["inject:", "into:"]);
        let args = vec![
            Expression::Literal(Literal::Integer(0), test_span()),
            make_block(2),
        ];
        let diags = validator.validate(&selector, &args, None, test_span());
        assert!(diags.is_empty());
    }

    #[test]
    fn test_block_arity_inject_into_wrong_arity() {
        let validator = BlockArityValidator::new(2, 1);
        let selector = multi_keyword_selector(&["inject:", "into:"]);
        let args = vec![
            Expression::Literal(Literal::Integer(0), test_span()),
            make_block(1),
        ];
        let diags = validator.validate(&selector, &args, None, test_span());
        assert_eq!(diags.len(), 1);
        assert!(
            diags[0]
                .message
                .contains("expects a block with 2 parameters, but got 1")
        );
        assert!(diags[0].hint.as_ref().unwrap().contains("inject"));
    }

    #[test]
    fn test_block_arity_registry_has_all_selectors() {
        let registry = MethodValidatorRegistry::new();
        for selector in &[
            "do:",
            "collect:",
            "select:",
            "reject:",
            "detect:",
            "anySatisfy:",
            "allSatisfy:",
            "groupBy:",
            "partition:",
            "takeWhile:",
            "dropWhile:",
            "sort:",
            "eachWithIndex:",
            "sortWith:",
            "keysAndValuesDo:",
            "whileTrue:",
            "whileFalse:",
            "timesRepeat:",
            "inject:into:",
        ] {
            assert!(
                registry.get(selector).is_some(),
                "Registry missing validator for {selector}"
            );
        }
    }

    // ── Integer argument validator tests ─────────────────────────────────

    #[test]
    fn test_integer_arg_integer_literal_ok() {
        let validator = IntegerArgumentValidator;
        let args = vec![Expression::Literal(Literal::Integer(1), test_span())];
        let diags = validator.validate(&keyword_selector("take:"), &args, None, test_span());
        assert!(diags.is_empty());
    }

    #[test]
    fn test_integer_arg_string_literal_error() {
        let validator = IntegerArgumentValidator;
        let args = vec![Expression::Literal(
            Literal::String("hello".into()),
            test_span(),
        )];
        let diags = validator.validate(&keyword_selector("take:"), &args, None, test_span());
        assert_eq!(diags.len(), 1);
        assert!(
            diags[0]
                .message
                .contains("expects an integer argument, got a string")
        );
        assert!(diags[0].hint.as_ref().unwrap().contains("integer count"));
    }

    #[test]
    fn test_integer_arg_float_literal_error() {
        let validator = IntegerArgumentValidator;
        let args = vec![Expression::Literal(Literal::Float(2.72), test_span())];
        let diags = validator.validate(&keyword_selector("take:"), &args, None, test_span());
        assert_eq!(diags.len(), 1);
        assert!(diags[0].message.contains("got a float"));
    }

    #[test]
    fn test_integer_arg_symbol_literal_error() {
        let validator = IntegerArgumentValidator;
        let args = vec![Expression::Literal(
            Literal::Symbol("x".into()),
            test_span(),
        )];
        let diags = validator.validate(&keyword_selector("drop:"), &args, None, test_span());
        assert_eq!(diags.len(), 1);
        assert!(diags[0].message.contains("got a symbol"));
    }

    #[test]
    fn test_integer_arg_variable_skipped() {
        let validator = IntegerArgumentValidator;
        let args = vec![Expression::Identifier(Identifier::new("idx", test_span()))];
        let diags = validator.validate(&keyword_selector("take:"), &args, None, test_span());
        assert!(diags.is_empty());
    }

    #[test]
    fn test_integer_arg_empty_args_skipped() {
        let validator = IntegerArgumentValidator;
        let diags = validator.validate(&keyword_selector("take:"), &[], None, test_span());
        assert!(diags.is_empty());
    }

    #[test]
    fn test_integer_arg_from_to_both_valid() {
        let validator = IntegerArgumentValidator;
        let selector = multi_keyword_selector(&["from:", "to:"]);
        let args = vec![
            Expression::Literal(Literal::Integer(1), test_span()),
            Expression::Literal(Literal::Integer(3), test_span()),
        ];
        let diags = validator.validate(&selector, &args, None, test_span());
        assert!(diags.is_empty());
    }

    #[test]
    fn test_integer_arg_from_to_second_arg_error() {
        let validator = IntegerArgumentValidator;
        let selector = multi_keyword_selector(&["from:", "to:"]);
        let args = vec![
            Expression::Literal(Literal::Integer(1), test_span()),
            Expression::Literal(Literal::String("end".into()), Span::new(20, 25)),
        ];
        let diags = validator.validate(&selector, &args, None, test_span());
        assert_eq!(diags.len(), 1);
        assert!(
            diags[0]
                .message
                .contains("expects an integer argument, got a string")
        );
        assert_eq!(diags[0].span, Span::new(20, 25));
    }

    #[test]
    fn test_integer_arg_from_to_both_args_error() {
        let validator = IntegerArgumentValidator;
        let selector = multi_keyword_selector(&["from:", "to:"]);
        let args = vec![
            Expression::Literal(Literal::String("start".into()), test_span()),
            Expression::Literal(Literal::String("end".into()), test_span()),
        ];
        let diags = validator.validate(&selector, &args, None, test_span());
        assert_eq!(diags.len(), 2);
    }

    #[test]
    fn test_integer_arg_from_to_second_arg_variable_skipped() {
        let validator = IntegerArgumentValidator;
        let selector = multi_keyword_selector(&["from:", "to:"]);
        let args = vec![
            Expression::Literal(Literal::Integer(1), test_span()),
            Expression::Identifier(Identifier::new("n", test_span())),
        ];
        let diags = validator.validate(&selector, &args, None, test_span());
        assert!(diags.is_empty());
    }

    #[test]
    fn test_integer_arg_registry_has_selectors() {
        let registry = MethodValidatorRegistry::new();
        for selector in &["take:", "drop:", "repeat:", "from:to:", "at:", "at:put:"] {
            assert!(
                registry.get(selector).is_some(),
                "Registry missing validator for {selector}"
            );
        }
    }

    // ── String argument validator tests ──────────────────────────────────

    #[test]
    fn test_string_arg_string_literal_ok() {
        let validator = StringArgumentValidator;
        let args = vec![Expression::Literal(
            Literal::String("ell".into()),
            test_span(),
        )];
        let diags = validator.validate(&keyword_selector("startsWith:"), &args, None, test_span());
        assert!(diags.is_empty());
    }

    #[test]
    fn test_string_arg_integer_literal_error() {
        let validator = StringArgumentValidator;
        let args = vec![Expression::Literal(Literal::Integer(42), test_span())];
        let diags = validator.validate(&keyword_selector("startsWith:"), &args, None, test_span());
        assert_eq!(diags.len(), 1);
        assert!(
            diags[0]
                .message
                .contains("expects a string argument, got an integer")
        );
        assert!(diags[0].hint.as_ref().unwrap().contains("startsWith:"));
    }

    #[test]
    fn test_string_arg_symbol_literal_error() {
        let validator = StringArgumentValidator;
        let args = vec![Expression::Literal(
            Literal::Symbol("x".into()),
            test_span(),
        )];
        let diags = validator.validate(&keyword_selector("endsWith:"), &args, None, test_span());
        assert_eq!(diags.len(), 1);
        assert!(diags[0].message.contains("got a symbol"));
    }

    #[test]
    fn test_string_arg_variable_skipped() {
        let validator = StringArgumentValidator;
        let args = vec![Expression::Identifier(Identifier::new("s", test_span()))];
        let diags = validator.validate(&keyword_selector("startsWith:"), &args, None, test_span());
        assert!(diags.is_empty());
    }

    #[test]
    fn test_string_arg_empty_args_skipped() {
        let validator = StringArgumentValidator;
        let diags = validator.validate(&keyword_selector("startsWith:"), &[], None, test_span());
        assert!(diags.is_empty());
    }

    #[test]
    fn test_string_arg_registry_has_selectors() {
        let registry = MethodValidatorRegistry::new();
        for selector in &[
            "startsWith:",
            "endsWith:",
            "splitOn:",
            "includes:",
            "indexOf:",
        ] {
            assert!(
                registry.get(selector).is_some(),
                "Registry missing validator for {selector}"
            );
        }
    }

    #[test]
    fn test_string_arg_block_skipped() {
        let validator = StringArgumentValidator;
        let args = vec![make_block(0)];
        let diags = validator.validate(&keyword_selector("startsWith:"), &args, None, test_span());
        assert!(diags.is_empty());
    }

    #[test]
    fn test_integer_arg_block_skipped() {
        let validator = IntegerArgumentValidator;
        let args = vec![make_block(0)];
        let diags = validator.validate(&keyword_selector("take:"), &args, None, test_span());
        assert!(diags.is_empty());
    }

    // ── Type-aware integer validator tests ───────────────────────────────

    fn known_type(name: &str) -> InferredType {
        InferredType::known(name)
    }

    #[test]
    fn test_type_aware_at_list_integer_ok() {
        let validator = TypeAwareIntegerArgValidator;
        let ty = known_type("List");
        let args = vec![Expression::Literal(Literal::Integer(1), test_span())];
        let diags = validator.validate(&keyword_selector("at:"), &args, Some(&ty), test_span());
        assert!(diags.is_empty());
    }

    #[test]
    fn test_type_aware_at_list_string_error() {
        let validator = TypeAwareIntegerArgValidator;
        let ty = known_type("List");
        let args = vec![Expression::Literal(
            Literal::String("key".into()),
            test_span(),
        )];
        let diags = validator.validate(&keyword_selector("at:"), &args, Some(&ty), test_span());
        assert_eq!(diags.len(), 1);
        assert!(
            diags[0]
                .message
                .contains("expects an integer argument, got a string")
        );
    }

    #[test]
    fn test_type_aware_at_dictionary_symbol_ok() {
        let validator = TypeAwareIntegerArgValidator;
        let ty = known_type("Dictionary");
        let args = vec![Expression::Literal(
            Literal::Symbol("key".into()),
            test_span(),
        )];
        let diags = validator.validate(&keyword_selector("at:"), &args, Some(&ty), test_span());
        assert!(
            diags.is_empty(),
            "Dictionary at: should accept non-integer keys"
        );
    }

    #[test]
    fn test_type_aware_at_unknown_receiver_skips() {
        let validator = TypeAwareIntegerArgValidator;
        let args = vec![Expression::Literal(
            Literal::String("key".into()),
            test_span(),
        )];
        let diags = validator.validate(&keyword_selector("at:"), &args, None, test_span());
        assert!(diags.is_empty(), "Unknown receiver should skip validation");
    }

    #[test]
    fn test_type_aware_at_dynamic_receiver_skips() {
        let validator = TypeAwareIntegerArgValidator;
        let ty = InferredType::Dynamic(DynamicReason::Unknown);
        let args = vec![Expression::Literal(
            Literal::String("key".into()),
            test_span(),
        )];
        let diags = validator.validate(&keyword_selector("at:"), &args, Some(&ty), test_span());
        assert!(diags.is_empty(), "Dynamic receiver should skip validation");
    }

    #[test]
    fn test_type_aware_at_tuple_string_error() {
        let validator = TypeAwareIntegerArgValidator;
        let ty = known_type("Tuple");
        let args = vec![Expression::Literal(
            Literal::String("key".into()),
            test_span(),
        )];
        let diags = validator.validate(&keyword_selector("at:"), &args, Some(&ty), test_span());
        assert_eq!(diags.len(), 1);
    }

    #[test]
    fn test_type_aware_at_string_receiver_error() {
        let validator = TypeAwareIntegerArgValidator;
        let ty = known_type("String");
        let args = vec![Expression::Literal(
            Literal::Symbol("x".into()),
            test_span(),
        )];
        let diags = validator.validate(&keyword_selector("at:"), &args, Some(&ty), test_span());
        assert_eq!(diags.len(), 1);
    }

    // ── Type-aware string validator tests ────────────────────────────────

    #[test]
    fn test_type_aware_includes_string_receiver_string_ok() {
        let validator = TypeAwareStringArgValidator;
        let ty = known_type("String");
        let args = vec![Expression::Literal(
            Literal::String("ell".into()),
            test_span(),
        )];
        let diags = validator.validate(
            &keyword_selector("includes:"),
            &args,
            Some(&ty),
            test_span(),
        );
        assert!(diags.is_empty());
    }

    #[test]
    fn test_type_aware_includes_string_receiver_integer_error() {
        let validator = TypeAwareStringArgValidator;
        let ty = known_type("String");
        let args = vec![Expression::Literal(Literal::Integer(42), test_span())];
        let diags = validator.validate(
            &keyword_selector("includes:"),
            &args,
            Some(&ty),
            test_span(),
        );
        assert_eq!(diags.len(), 1);
        assert!(
            diags[0]
                .message
                .contains("expects a string argument, got an integer")
        );
    }

    #[test]
    fn test_type_aware_includes_list_receiver_integer_ok() {
        let validator = TypeAwareStringArgValidator;
        let ty = known_type("List");
        let args = vec![Expression::Literal(Literal::Integer(42), test_span())];
        let diags = validator.validate(
            &keyword_selector("includes:"),
            &args,
            Some(&ty),
            test_span(),
        );
        assert!(
            diags.is_empty(),
            "List includes: should accept any element type"
        );
    }

    #[test]
    fn test_type_aware_includes_unknown_receiver_skips() {
        let validator = TypeAwareStringArgValidator;
        let args = vec![Expression::Literal(Literal::Integer(42), test_span())];
        let diags = validator.validate(&keyword_selector("includes:"), &args, None, test_span());
        assert!(diags.is_empty(), "Unknown receiver should skip validation");
    }

    #[test]
    fn test_type_aware_includes_dynamic_receiver_skips() {
        let validator = TypeAwareStringArgValidator;
        let ty = InferredType::Dynamic(DynamicReason::Unknown);
        let args = vec![Expression::Literal(Literal::Integer(42), test_span())];
        let diags = validator.validate(
            &keyword_selector("includes:"),
            &args,
            Some(&ty),
            test_span(),
        );
        assert!(diags.is_empty(), "Dynamic receiver should skip validation");
    }

    #[test]
    fn test_type_aware_indexof_string_receiver_symbol_error() {
        let validator = TypeAwareStringArgValidator;
        let ty = known_type("String");
        let args = vec![Expression::Literal(
            Literal::Symbol("x".into()),
            test_span(),
        )];
        let diags =
            validator.validate(&keyword_selector("indexOf:"), &args, Some(&ty), test_span());
        assert_eq!(diags.len(), 1);
        assert!(diags[0].message.contains("got a symbol"));
    }

    #[test]
    fn test_type_aware_at_variable_skipped() {
        let validator = TypeAwareIntegerArgValidator;
        let ty = known_type("List");
        let args = vec![Expression::Identifier(Identifier::new("idx", test_span()))];
        let diags = validator.validate(&keyword_selector("at:"), &args, Some(&ty), test_span());
        assert!(diags.is_empty());
    }
}
