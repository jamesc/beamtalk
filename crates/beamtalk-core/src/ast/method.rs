// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Method definition AST nodes for Beamtalk.
//!
//! This module contains [`MethodDefinition`] and [`ParameterDefinition`].

use crate::span::Span;
use ecow::EcoString;

use super::CommentAttachment;
use super::ExpressionStatement;
use super::expression::{
    ExpectCategory, Expression, Identifier, Literal, MessageSelector, TypeAnnotation,
};

/// A literal a method body can be exactly, and that a class-literal send of
/// the method may answer in place (BT-4363, BT-4504): every literal kind with
/// a single typed Core Erlang leaf. Compound literals (`#(...)` lists, maps,
/// arrays) are not constants here.
///
/// The runtime certifies a folded send by exact equality (`=:=`) of the
/// value the call site answers with the one the class's metadata row
/// publishes, so the value is compared as the term it compiles to: `Float`
/// compares by bit pattern (`1.0` is not `1`, and `0.0` is not `-0.0`).
#[derive(Debug, Clone)]
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
pub enum ConstantValue {
    /// `42`
    Integer(i64),
    /// `1.5`
    Float(f64),
    /// `"text"`
    String(EcoString),
    /// `#name`
    Symbol(EcoString),
    /// `$a`
    Character(char),
    /// `nil`
    Nil,
    /// `true`
    True,
    /// `false`
    False,
}

impl PartialEq for ConstantValue {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::Integer(a), Self::Integer(b)) => a == b,
            (Self::Float(a), Self::Float(b)) => a.to_bits() == b.to_bits(),
            (Self::String(a), Self::String(b)) | (Self::Symbol(a), Self::Symbol(b)) => a == b,
            (Self::Character(a), Self::Character(b)) => a == b,
            (Self::Nil, Self::Nil) | (Self::True, Self::True) | (Self::False, Self::False) => true,
            _ => false,
        }
    }
}

// Bit-pattern float equality is reflexive, so this is a full equivalence.
impl Eq for ConstantValue {}

impl ConstantValue {
    /// The constant a scalar literal is; `None` for a compound literal.
    #[must_use]
    pub fn from_literal(literal: &Literal) -> Option<Self> {
        match literal {
            Literal::Integer(value) => Some(Self::Integer(*value)),
            Literal::Float(value) => Some(Self::Float(*value)),
            Literal::String(value) => Some(Self::String(value.clone())),
            Literal::Symbol(value) => Some(Self::Symbol(value.clone())),
            Literal::Character(value) => Some(Self::Character(*value)),
            // A bignum literal has no single-leaf constant row; its sends
            // are not folded (an optimisation only, never a behaviour change).
            Literal::BigInteger(_) | Literal::List(_) => None,
        }
    }

    /// The constant a reserved pseudo-variable (`nil`, `true`, `false`) is.
    #[must_use]
    pub fn from_pseudo_variable(name: &str) -> Option<Self> {
        match name {
            "nil" => Some(Self::Nil),
            "true" => Some(Self::True),
            "false" => Some(Self::False),
            _ => None,
        }
    }

    /// The literal this constant is written as, so codegen lowers it through
    /// the one literal lowering, or `Err` with the name of the reserved
    /// pseudo-variable (`nil`, `true`, `false`) it is written as.
    ///
    /// # Errors
    ///
    /// `Err(name)` for [`Self::Nil`], [`Self::True`] and [`Self::False`],
    /// which are pseudo-variables rather than literals.
    pub fn as_literal(&self) -> Result<Literal, &'static str> {
        match self {
            Self::Integer(value) => Ok(Literal::Integer(*value)),
            Self::Float(value) => Ok(Literal::Float(*value)),
            Self::String(value) => Ok(Literal::String(value.clone())),
            Self::Symbol(value) => Ok(Literal::Symbol(value.clone())),
            Self::Character(value) => Ok(Literal::Character(*value)),
            Self::Nil => Err("nil"),
            Self::True => Err("true"),
            Self::False => Err("false"),
        }
    }
}

/// Modifier flags for a method definition.
///
/// All flags default to `false`,
/// so callers can use struct update syntax:
/// ```ignore
/// MethodModifiers { is_sealed: true, ..Default::default() }
/// ```
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Default)]
pub struct MethodModifiers {
    /// Whether this method is sealed (cannot be overridden).
    pub is_sealed: bool,
    /// Whether this method is internal (package-scoped visibility, ADR 0071).
    pub is_internal: bool,
    /// Whether this is a class-side method (the `class ` modifier).
    pub is_class_method: bool,
}

/// A method parameter definition with optional type annotation.
///
/// Example: `amount: Integer` in `deposit: amount: Integer => ...`
#[derive(Debug, Clone, PartialEq)]
pub struct ParameterDefinition {
    /// The parameter name.
    pub name: Identifier,
    /// Optional type annotation (e.g., `Integer` in `amount: Integer`).
    pub type_annotation: Option<TypeAnnotation>,
    /// The header was malformed and already reported (e.g. a single-colon
    /// type). The name is real, but no "unused parameter" warning follows.
    pub recovered: bool,
}

impl ParameterDefinition {
    /// Creates an untyped parameter definition.
    #[must_use]
    pub fn new(name: Identifier) -> Self {
        Self {
            name,
            type_annotation: None,
            recovered: false,
        }
    }

    /// Creates a typed parameter definition.
    #[must_use]
    pub fn with_type(name: Identifier, type_annotation: TypeAnnotation) -> Self {
        Self {
            name,
            type_annotation: Some(type_annotation),
            recovered: false,
        }
    }

    /// Returns the span of the parameter name.
    #[must_use]
    pub const fn span(&self) -> Span {
        self.name.span
    }
}

/// A method definition.
///
/// Example: `getValue -> Integer => ^self.value`
#[derive(Debug, Clone, PartialEq)]
pub struct MethodDefinition {
    /// The method selector (name).
    pub selector: MessageSelector,
    /// Method parameters with optional type annotations.
    pub parameters: Vec<ParameterDefinition>,
    /// The method body expressions.
    pub body: Vec<ExpressionStatement>,
    /// Optional return type annotation.
    pub return_type: Option<TypeAnnotation>,
    /// Parameters named by the method-level `@unchecked(p)` markers, one
    /// parameter per marker, repeated for several (ADR 0160 §9), in source
    /// order: the stdlib opts these out of the
    /// generated argument type check while keeping their declared types for
    /// the compile-time checker. Empty when the marker is absent. Valid on any
    /// body kind (`@primitive` or Beamtalk).
    pub unchecked_params: Vec<Identifier>,
    /// Whether this method is sealed (cannot be overridden).
    pub is_sealed: bool,
    /// Whether this method is internal (package-scoped visibility, ADR 0071).
    pub is_internal: bool,
    /// Whether this is a class-side method (declared with the `class ` modifier).
    ///
    /// Carried on the method itself — rather than implied only by living in a
    /// class's `class_methods` — so that the per-method source [`unparse_method`]
    /// produces re-emits the `class ` prefix. That keeps the stored/compiled
    /// `source_ref` byte-identical to the on-disk method span for class-side
    /// methods (ADR 0082). Whole-file unparse adds the prefix from its
    /// own context, so it ignores this flag.
    pub is_class_method: bool,
    /// Optional `@expect` directive attached to this method declaration.
    ///
    /// When present, diagnostics matching any of these categories that fire
    /// on the method declaration are suppressed (a single directive
    /// may list more than one category, e.g. `@expect unresolved_ffi, type`).
    /// If none of the categories match a diagnostic, a "stale @expect"
    /// warning is emitted. The span is the source location of the
    /// `@expect category` directive itself (for stale warnings). The
    /// optional reason string is included in stale warnings for context.
    pub expect: Option<(Vec<ExpectCategory>, Option<EcoString>, Span)>,
    /// Non-doc comments (`//`) appearing before this method.
    pub comments: CommentAttachment,
    /// Doc comment attached to this method (`///` lines).
    pub doc_comment: Option<String>,
    /// Comments inside the header (BT-7059): entry `i` holds those after
    /// keyword part `i`, the last entry's standing before the `=>`. A unary or
    /// binary header has one entry. Empty when the header has no comment.
    pub header_comments: Vec<super::GapComments>,
    /// `//` comments on lines of their own after the last body statement that
    /// belong to this method: those indented deeper than its header, or, for a
    /// method parsed on its own, all of them (BT-7059). The method's `span`
    /// covers them, so they are part of its edit unit.
    pub end_comments: Vec<super::Comment>,
    /// The sends in this method's body that were written with `|>`
    /// (ADR 0145), so the unparser can print the body as written.
    pub pipeline_sends: super::PipelineSends,
    /// The comments inside collection literals in this method's body
    /// (BT-3983), so the unparser can print them back.
    pub literal_comments: super::LiteralComments,
    /// Source location.
    pub span: Span,
}

/// The statements of `body` that compile to code: every one but the
/// compile-time-only `@expect` directives. The one filter codegen's
/// `collect_body_exprs`, the type checker's `ends_with_self_field_write` and
/// [`sole_body_expr`] share, so they always agree on what a body holds.
pub fn body_exprs(body: &[ExpressionStatement]) -> impl DoubleEndedIterator<Item = &Expression> {
    body.iter()
        .map(|stmt| &stmt.expression)
        .filter(|expr| !matches!(expr, Expression::ExpectDirective { .. }))
}

/// The expression of a body that is exactly one expression, not counting
/// `@expect` directives (BT-7218); `None` for any other body.
///
/// A check of the form "the body is exactly this" asks this, never
/// `body.len() == 1`: a directive must not change what a body means.
#[must_use]
pub fn sole_body_expr(body: &[ExpressionStatement]) -> Option<&Expression> {
    let mut exprs = body_exprs(body);
    exprs.next().filter(|_| exprs.next().is_none())
}

impl MethodDefinition {
    /// The expression this method's body consists of ([`sole_body_expr`]).
    #[must_use]
    pub fn sole_expr(&self) -> Option<&Expression> {
        sole_body_expr(&self.body)
    }

    /// Whether the method body is exactly one `@primitive` / `@intrinsic`
    /// pragma, of any kind.
    #[must_use]
    pub fn is_primitive_body(&self) -> bool {
        matches!(self.sole_expr(), Some(Expression::Primitive { .. }))
    }

    /// Returns `true` if the method body is exactly `self delegate`.
    ///
    /// This is the marker pattern for native facade classes (ADR 0056): the method
    /// body delegates to the backing `gen_server` rather than containing Beamtalk logic.
    #[must_use]
    pub fn is_self_delegate(&self) -> bool {
        matches!(
            self.sole_expr(),
            Some(Expression::MessageSend {
                receiver,
                selector: MessageSelector::Unary(sel),
                arguments,
                ..
            }) if arguments.is_empty()
                && sel.as_str() == "delegate"
                && receiver.is_self()
        )
    }

    /// The span of the declaration head: from the start of the method up to
    /// its first body statement, or the whole method when the body is empty.
    ///
    /// [`Self::span`] covers the body too, which for a multi-line body
    /// underlines far more than a declaration-site diagnostic is about.
    /// Narrowing to the head puts the caret on the selector.
    #[must_use]
    pub fn head_span(&self) -> Span {
        self.body.first().map_or(self.span, |first| {
            Span::new(self.span.start(), first.expression.span().start())
        })
    }

    /// The primitive name when the method body is exactly one quoted
    /// `@primitive "<name>"` pragma (e.g. `class signal: msg => @primitive
    /// "classSignal:"`), else `None`.
    ///
    /// Bare structural intrinsics (`@primitive basicNew`) answer `None`: only
    /// a quoted name identifies a selector-keyed runtime primitive.
    #[must_use]
    pub fn quoted_primitive_name(&self) -> Option<&EcoString> {
        match self.sole_expr() {
            Some(Expression::Primitive {
                name,
                is_quoted: true,
                ..
            }) => Some(name),
            _ => None,
        }
    }

    /// Whether the method body is exactly `self subclassResponsibility` (or
    /// `^ self subclassResponsibility`): an abstract method every concrete
    /// subclass must define (BT-6635). Recorded as
    /// `MethodInfo::is_abstract`, which the inherited-abstract-method check
    /// reads.
    #[must_use]
    pub fn is_abstract_body(&self) -> bool {
        fn is_subclass_responsibility(expr: &Expression) -> bool {
            match expr {
                Expression::MessageSend {
                    receiver,
                    selector: super::MessageSelector::Unary(sel),
                    ..
                } => receiver.is_self() && sel.as_str() == "subclassResponsibility",
                Expression::Return { value, .. } => is_subclass_responsibility(value),
                _ => false,
            }
        }
        self.sole_expr().is_some_and(is_subclass_responsibility)
    }

    /// The literal when the method body is exactly one literal of a kind
    /// [`ConstantValue`] covers (the named-constant idiom, `class
    /// protocolError => 1`, `class tag => #tag`, `class name => "x"`), else
    /// `None`.
    ///
    /// Codegen certifies it in the defining module's `__beamtalk_meta/0`
    /// (`constant_class_methods`) and a class-literal send of the selector
    /// answers it behind a static call key that the runtime installs only
    /// while that metadata still maps the selector to this value (BT-4363,
    /// generalised from integers in BT-4504). A string of
    /// [`LARGE_TEXT_BYTES`](beamtalk_cerl_doc::leaf::LARGE_TEXT_BYTES) or more
    /// is not one.
    #[must_use]
    pub fn literal_constant_body(&self) -> Option<ConstantValue> {
        match self.sole_expr()? {
            // A large string is no constant: the term would sit in the
            // module's metadata, a segment per byte (BT-6786).
            Expression::Literal(Literal::String(text), _)
                if text.len() >= beamtalk_cerl_doc::leaf::LARGE_TEXT_BYTES =>
            {
                None
            }
            Expression::Literal(literal, _) => ConstantValue::from_literal(literal),
            Expression::Identifier(id) => ConstantValue::from_pseudo_variable(&id.name),
            _ => None,
        }
    }

    /// Whether this method answers its own receiver on every path
    /// (BT-4739): the last statement is `self` (or `^ self`), and every `^`
    /// anywhere in the body — including inside blocks, where it is a
    /// non-local return — returns `self` or raises (`^ self error: "…"`,
    /// `^ … signal`), and no field is assigned (`self.x := …`, legal in
    /// `TestCase`, makes the trailing `self` an updated copy).
    ///
    /// A `Value` method cannot mutate its receiver, so one that answers
    /// `self` does its work through a side effect (process dictionary,
    /// socket, logger, telemetry) or only to raise; the answer is the
    /// receiver, never an updated copy. The `discarded-update` lint uses this
    /// to stay silent on such calls. Bodies that are a bare `@primitive`
    /// answer `false`: the runtime decides what they return.
    #[must_use]
    pub fn answers_receiver(&self) -> bool {
        use super::visitor::{Visitor, walk_block, walk_expr};

        // `^ self error: "…"` / `^ … signal` raise, so they answer nothing.
        // Selector-based heuristic: `error:` only on `self`, `signal`/`signal:`
        // on any receiver (a false negative at worst).
        fn raises(expr: &Expression) -> bool {
            match expr {
                Expression::MessageSend {
                    receiver, selector, ..
                } => match selector.name().as_str() {
                    "error:" => receiver.is_self(),
                    "signal" | "signal:" => true,
                    _ => false,
                },
                _ => false,
            }
        }

        struct OnlyReturnsSelf(bool);
        impl<'ast> Visitor<'ast> for OnlyReturnsSelf {
            fn visit_expr(&mut self, expr: &'ast Expression) {
                match expr {
                    Expression::Return { value, .. } => {
                        self.0 &= value.is_self() || raises(value);
                    }
                    // `self.x := …` (legal in `TestCase`) makes a trailing
                    // `self` answer the updated copy, not the receiver.
                    Expression::Assignment { target, .. }
                        if matches!(target.as_ref(), Expression::FieldAccess { .. }) =>
                    {
                        self.0 = false;
                    }
                    _ => {}
                }
                walk_expr(self, expr);
            }
            fn visit_block(&mut self, block: &'ast super::Block) {
                walk_block(self, block);
            }
        }

        let Some(last) = self.body.last() else {
            return false;
        };
        let ends_with_self = last.expression.is_self()
            || matches!(&last.expression, Expression::Return { value, .. } if value.is_self());
        if !ends_with_self {
            return false;
        }
        let mut check = OnlyReturnsSelf(true);
        for stmt in &self.body {
            check.visit_expr(&stmt.expression);
        }
        check.0
    }

    /// Test fixture: a primary, instance-side method with a unary `selector`, no
    /// parameters, an empty body and a zero-length span.
    ///
    /// Tests override the fields they care about with struct-update syntax:
    /// `MethodDefinition { is_sealed: true, ..MethodDefinition::test("area") }`.
    /// Compiled only for tests and the `test` feature (dependent crates'
    /// dev-dependencies).
    #[cfg(any(test, feature = "test"))]
    #[must_use]
    pub fn test(selector: &str) -> Self {
        Self::test_at(selector, Span::new(0, 0))
    }

    /// [`MethodDefinition::test`] with `span` as the method's span, for tests
    /// whose assertions depend on a non-zero-length span.
    #[cfg(any(test, feature = "test"))]
    #[must_use]
    pub fn test_at(selector: &str, span: Span) -> Self {
        Self::new(
            MessageSelector::Unary(selector.into()),
            Vec::new(),
            Vec::new(),
            span,
        )
    }

    /// Creates a new method definition.
    #[must_use]
    pub fn new(
        selector: MessageSelector,
        parameters: Vec<ParameterDefinition>,
        body: Vec<ExpressionStatement>,
        span: Span,
    ) -> Self {
        Self {
            selector,
            parameters,
            body,
            return_type: None,
            unchecked_params: Vec::new(),
            is_sealed: false,
            is_internal: false,
            is_class_method: false,
            expect: None,
            comments: CommentAttachment::default(),
            doc_comment: None,
            header_comments: Vec::new(),
            end_comments: Vec::new(),
            pipeline_sends: super::PipelineSends::default(),
            literal_comments: super::LiteralComments::default(),
            span,
        }
    }

    /// Creates a method definition with a return type.
    #[must_use]
    pub fn with_return_type(
        selector: MessageSelector,
        parameters: Vec<ParameterDefinition>,
        body: Vec<ExpressionStatement>,
        return_type: TypeAnnotation,
        span: Span,
    ) -> Self {
        Self {
            return_type: Some(return_type),
            ..Self::new(selector, parameters, body, span)
        }
    }

    /// Creates a method definition with full options.
    #[must_use]
    pub fn with_options(
        selector: MessageSelector,
        parameters: Vec<ParameterDefinition>,
        body: Vec<ExpressionStatement>,
        return_type: Option<TypeAnnotation>,
        modifiers: MethodModifiers,
        span: Span,
    ) -> Self {
        Self {
            return_type,
            is_sealed: modifiers.is_sealed,
            is_internal: modifiers.is_internal,
            is_class_method: modifiers.is_class_method,
            ..Self::new(selector, parameters, body, span)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::{ConstantValue, EcoString};
    use crate::source_analysis::{lex_with_eof, parse};

    /// `literal_constant_body` of the class-side `selector` of the one class in `src`.
    fn class_method_constant(src: &str, selector: &str) -> Option<ConstantValue> {
        let (module, diagnostics) = parse(lex_with_eof(src));
        assert!(diagnostics.is_empty(), "{diagnostics:?}");
        module.classes[0]
            .class_methods
            .iter()
            .find(|m| m.selector.name() == selector)
            .expect("method")
            .literal_constant_body()
    }

    /// BT-7218: a body that is one expression stays that below any number of
    /// `@expect`s, for every question asked of such a body.
    #[test]
    fn expect_directives_are_no_part_of_a_one_expression_body() {
        for above in [
            "",
            "@expect all\n    ",
            "@expect all\n    @expect type \"why\"\n    ",
        ] {
            let src = format!(
                "Object subclass: D native: m\n  \
                 a =>\n    {above}self delegate\n  \
                 b =>\n    {above}@primitive \"b\"\n  \
                 c =>\n    {above}self subclassResponsibility\n  \
                 d =>\n    {above}7\n  \
                 e =>\n    {above}self delegate\n    1\n"
            );
            let (module, diagnostics) = parse(lex_with_eof(&src));
            assert!(diagnostics.is_empty(), "{diagnostics:?}");
            let [delegate, primitive, abstract_body, constant, two] =
                module.classes[0].methods.as_slice()
            else {
                panic!("five methods: {src}");
            };
            assert!(delegate.is_self_delegate(), "{src}");
            assert_eq!(
                primitive.quoted_primitive_name().map(EcoString::as_str),
                Some("b")
            );
            assert!(
                primitive.is_primitive_body() && !delegate.is_primitive_body(),
                "{src}"
            );
            assert!(abstract_body.is_abstract_body(), "{src}");
            assert_eq!(
                constant.literal_constant_body(),
                Some(ConstantValue::Integer(7))
            );
            assert!(
                !two.is_self_delegate() && two.sole_expr().is_none(),
                "{src}"
            );
        }
    }

    /// BT-6786: a string up to the size the metadata holds, none from there on.
    #[test]
    fn a_large_string_is_no_literal_constant_body() {
        let limit = beamtalk_cerl_doc::leaf::LARGE_TEXT_BYTES;
        let constant = |bytes: usize| {
            let text = "x".repeat(bytes);
            let src = format!("Object subclass: Errs\n  class str => \"{text}\"\n");
            class_method_constant(&src, "str").is_some()
        };
        assert!(constant(limit - 1));
        assert!(!constant(limit));
    }

    #[test]
    fn literal_constant_body_is_only_a_lone_scalar_literal() {
        let src = "Object subclass: Errs\n  \
                   class one => 1\n  \
                   class minus => -7\n  \
                   class sum => 1 + 1\n  \
                   class float => 1.5\n  \
                   class str => \"hi\"\n  \
                   class sym => #one\n  \
                   class char => $a\n  \
                   class none => nil\n  \
                   class yes => true\n  \
                   class no => false\n  \
                   class list => #(1, 2)\n  \
                   class interp => \"a{1}\"\n  \
                   class selfish => self\n  \
                   class two =>\n    1\n    2\n";
        assert_eq!(
            class_method_constant(src, "one"),
            Some(ConstantValue::Integer(1))
        );
        assert_eq!(
            class_method_constant(src, "minus"),
            Some(ConstantValue::Integer(-7))
        );
        assert_eq!(class_method_constant(src, "sum"), None);
        assert_eq!(
            class_method_constant(src, "float"),
            Some(ConstantValue::Float(1.5))
        );
        assert_eq!(
            class_method_constant(src, "str"),
            Some(ConstantValue::String("hi".into()))
        );
        assert_eq!(
            class_method_constant(src, "sym"),
            Some(ConstantValue::Symbol("one".into()))
        );
        assert_eq!(
            class_method_constant(src, "char"),
            Some(ConstantValue::Character('a'))
        );
        assert_eq!(class_method_constant(src, "none"), Some(ConstantValue::Nil));
        assert_eq!(class_method_constant(src, "yes"), Some(ConstantValue::True));
        assert_eq!(class_method_constant(src, "no"), Some(ConstantValue::False));
        assert_eq!(class_method_constant(src, "list"), None);
        assert_eq!(class_method_constant(src, "interp"), None);
        assert_eq!(class_method_constant(src, "selfish"), None);
        assert_eq!(class_method_constant(src, "two"), None);
    }

    #[test]
    fn constant_values_compare_as_the_terms_they_compile_to() {
        assert_ne!(ConstantValue::Integer(1), ConstantValue::Float(1.0));
        assert_ne!(ConstantValue::Float(0.0), ConstantValue::Float(-0.0));
        assert_eq!(ConstantValue::Float(1.5), ConstantValue::Float(1.5));
        assert_ne!(
            ConstantValue::String("a".into()),
            ConstantValue::Symbol("a".into())
        );
    }
}

/// A method that repeats an earlier definition's `(selector, kind)` in one
/// method list (BT-4811).
#[derive(Debug, Clone, Copy)]
pub struct DuplicateMethod<'a> {
    /// The repeated (later) definition.
    pub method: &'a MethodDefinition,
    /// Span of the first definition with the same `(selector, kind)`.
    pub first_span: Span,
}

/// Every method in `methods` (one class side's list) that repeats an earlier
/// `(selector, kind)`, in source order.
///
/// The one rule for "duplicate method": semantic analysis reports each result
/// as a diagnostic and codegen refuses the first one as a backstop.
#[must_use]
pub fn duplicate_methods(methods: &[MethodDefinition]) -> Vec<DuplicateMethod<'_>> {
    let mut seen: std::collections::HashMap<EcoString, Span> = std::collections::HashMap::new();
    let mut dups = Vec::new();
    for method in methods {
        match seen.entry(method.selector.name()) {
            std::collections::hash_map::Entry::Occupied(first) => dups.push(DuplicateMethod {
                method,
                first_span: *first.get(),
            }),
            std::collections::hash_map::Entry::Vacant(slot) => {
                slot.insert(method.span);
            }
        }
    }
    dups
}
