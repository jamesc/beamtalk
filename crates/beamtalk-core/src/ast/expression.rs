// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Expression AST nodes for Beamtalk.
//!
//! This module contains the [`Expression`] enum and its supporting types:
//! literals, identifiers, message selectors, blocks, cascades, and map pairs.

use crate::span::Span;
use ecow::{EcoString, eco_format};

use super::ExpressionStatement;
use super::pattern::{BinarySegment, MatchArm, Pattern};

/// Declares [`ExpectCategory`] and every table derived from it from one list:
/// the `@expect` name of each variant, and whether that name is advertised in
/// error messages (`listed`) or is deprecated and parse-only (`hidden`).
macro_rules! expect_categories {
    ($(
        $(#[$meta:meta])*
        $variant:ident => $name:literal, $listed:literal;
    )+) => {
        /// The diagnostic category that an `@expect` directive suppresses.
        #[derive(Debug, Clone, Copy, PartialEq, Eq)]
        pub enum ExpectCategory {
            $($(#[$meta])* $variant,)+
        }

        impl ExpectCategory {
            /// Every variant, in declaration order: the one list tests iterate
            /// when they must cover every `ExpectCategory`.
            pub const ALL: &'static [Self] = &[$(Self::$variant,)+];

            /// Parses a category name from a Beamtalk identifier string.
            #[must_use]
            pub fn from_name(s: &str) -> Option<Self> {
                match s {
                    $($name => Some(Self::$variant),)+
                    _ => None,
                }
            }

            /// Returns the canonical string representation of this category.
            #[must_use]
            pub const fn as_str(self) -> &'static str {
                match self {
                    $(Self::$variant => $name,)+
                }
            }

            /// Returns the list of valid category name strings, for use in error
            /// messages. Omits the deprecated parse-only names (`hidden` in the
            /// declaration) so they are not advertised.
            #[must_use]
            pub const fn valid_names() -> &'static [&'static str] {
                const COUNT: usize = 0 $(+ $listed as usize)+;
                const NAMES: [&str; COUNT] = {
                    let mut names = [""; COUNT];
                    let mut next = 0;
                    $(
                        if $listed {
                            names[next] = $name;
                            next += 1;
                        }
                    )+
                    assert!(next == COUNT);
                    names
                };
                &NAMES
            }
        }
    };
}

expect_categories! {
    /// Suppress does-not-understand (DNU) hints.
    Dnu => "dnu", true;
    /// Suppress type-related warnings/hints.
    Type => "type", true;
    /// Suppress unused-variable warnings.
    Unused => "unused", true;
    /// Suppress dead-block-assignment warnings.
    DeadAssignment => "dead_assignment", true;
    /// Suppress style/redundancy lint findings (`DiagnosticCategory::Lint`):
    /// `beamtalk lint`'s dedicated passes (unnecessary parentheses,
    /// redundant trailing `^`, cascade candidates, …) plus the few
    /// `Lint`-category advisories semantic analysis itself emits
    /// (unreachable code after `^`, shadowed variables, unattached doc
    /// comments). Intended for test fixtures that deliberately pin a
    /// codegen shape the style lint would otherwise rewrite away.
    Lint => "lint", true;
    /// Accepted for existing directives, suppresses nothing: using `new`/`new:`
    /// on an Actor subclass is always an error, and `@expect` never removes an
    /// error (BT-5725); such a directive reports `@expect cannot suppress an error`.
    ActorNew => "actor_new", true;
    /// Suppress visibility warnings — cross-package internal method access
    /// (ADR 0071). The visibility errors are not suppressible (BT-5725).
    Visibility => "visibility", true;
    /// Suppress unresolved class warnings.
    UnresolvedClass => "unresolved_class", true;
    /// Suppress unresolved FFI module warnings.
    UnresolvedFfi => "unresolved_ffi", true;
    /// Suppress arity mismatch warnings.
    ArityMismatch => "arity_mismatch", true;
    /// Suppress missing type annotation warnings in typed classes.
    TypeAnnotation => "type_annotation", true;
    /// Accepted for existing directives, suppresses nothing: the inheritance
    /// constraint violations (sealed subclass/method) are errors, and `@expect`
    /// never removes an error (BT-5725).
    Inheritance => "inheritance", true;
    /// Suppress sendability advisories — scoped handle crossing a process
    /// boundary or undeclared handle-wrapping class (ADR 0103).
    Sendability => "sendability", true;
    /// Suppress match-arm-block warnings — a `match:` arm whose body is a
    /// bare block literal answers the Block without running it (BT-4028).
    MatchArmBlock => "match_arm_block", true;
    /// Suppress class-method-process-resource warnings — a class-side method
    /// that is direct-called in the caller's process directly creates a
    /// resource tied to, or acts on, the calling process (BT-4302).
    ClassMethodProcessResource => "class_method_process_resource", true;
    /// Deprecated, parse-only (ADR 0153, BT-5155): the
    /// `class-var-reflection-shadowing` lint was removed, because a class
    /// method named `fieldAt:` etc. now answers on every route; reported as
    /// a stale expectation.
    ClassVarReflectionShadowing => "class_var_reflection_shadowing", false;
    /// Suppress actor-state-abroad warnings — a block literal that touches
    /// its actor's state used where it runs outside the actor's process
    /// (ADR 0137).
    ActorStateAbroad => "actor_state_abroad", true;
    /// Suppress ffi-nested-string hints — a `String` nested in a collection
    /// argument to a stock Erlang call reaches it tagged (BT-4243).
    FfiNestedString => "ffi_nested_string", true;
    /// Suppress binary-string-compare hints — a provable raw `Binary`
    /// compared with, or looked up against, a `String` (BT-4257).
    BinaryStringCompare => "binary_string_compare", true;
    /// Suppress cascade-drops-update warnings — a non-final cascade message
    /// on a value receiver whose updated copy the cascade discards
    /// (ADR 0145 § 3, BT-4512).
    CascadeDropsUpdate => "cascade_drops_update", true;
    /// Suppress discarded-update warnings — a non-final statement-level send
    /// on a value receiver whose updated copy is thrown away (ADR 0145 § 3,
    /// BT-4522).
    DiscardedUpdate => "discarded_update", true;
    /// Deprecated, parse-only (ADR 0130 §Migration Path): the stored-closure
    /// advisory it suppressed no longer exists, so nothing produces a matching
    /// diagnostic. The name is still accepted so existing
    /// `@expect stored_closure` annotations keep compiling; the directive
    /// then falls through the ordinary unused-`@expect` path and is reported
    /// as a stale-expectation warning. New code must not use it.
    StoredClosure => "stored_closure", false;
    /// Deprecated, parse-only (ADR 0153): the `class-state-abroad` lint was
    /// removed with class variables. Like [`Self::StoredClosure`], an
    /// existing `@expect class_state_abroad` keeps compiling and is reported
    /// as a stale expectation.
    ClassStateAbroad => "class_state_abroad", false;
    /// Deprecated, parse-only (ADR 0153): the `class-process-ffi` lint was
    /// removed with class variables; reported as a stale expectation.
    ClassProcessFfi => "class_process_ffi", false;
    /// Deprecated, parse-only (BT-5196): the `deprecation` diagnostic was
    /// never emitted; reported as a stale expectation.
    Deprecation => "deprecation", false;
    /// Deprecated, parse-only (BT-5196): the shadowed-class diagnostic was
    /// never emitted; reported as a stale expectation.
    ShadowedClass => "shadowed_class", false;
    /// Suppress any diagnostic on the following expression.
    All => "all", true;
}

/// A Beamtalk expression.
///
/// Expressions are the fundamental building blocks of Beamtalk programs.
/// Everything is an expression, including assignments and returns.
#[derive(Debug, Clone, PartialEq)]
pub enum Expression {
    /// A literal value.
    Literal(Literal, Span),

    /// An identifier (variable name).
    Identifier(Identifier),

    /// A class reference (uppercase identifier), optionally package-qualified.
    ///
    /// Class references are global and resolve to module names.
    /// Example: `Counter`, `Array`, `MyCustomClass`, `json@Parser`
    /// Compiles to module calls: `Counter spawn` → `call 'counter':'spawn'()`
    ClassReference {
        /// The class name (as written in source).
        name: Identifier,
        /// Optional package qualifier (e.g., `json` in `json@Parser`).
        /// See ADR 0070, Section 4.
        package: Option<Identifier>,
        /// Source location.
        span: Span,
    },

    /// The `super` keyword for superclass method dispatch.
    ///
    /// When used as a message receiver, calls the superclass implementation.
    /// Example: `super increment` or `super at: 1 put: value`
    Super(Span),

    /// Field access (`self.value`).
    ///
    /// This is direct field access within an actor, not a message send.
    /// Compiles to direct map access in BEAM.
    FieldAccess {
        /// The receiver (typically `self`).
        receiver: Box<Expression>,
        /// The field name being accessed.
        field: Identifier,
        /// Source location of the entire field access.
        span: Span,
    },

    /// A message send (method call).
    MessageSend {
        /// The receiver of the message.
        receiver: Box<Expression>,
        /// The message selector (method name).
        selector: MessageSelector,
        /// Arguments to the message.
        arguments: Vec<Expression>,
        /// Whether this is a cast (fire-and-forget, terminated with `!`).
        ///
        /// `false` means a synchronous call (terminated with `.` or newline).
        /// `true` means a cast — no return value; codegen uses `gen_server:cast`.
        is_cast: bool,
        /// Source location of the entire message send.
        span: Span,
    },

    /// A block (closure/lambda).
    Block(Block),

    /// An assignment statement (`x := value` or `x :: Type := value`).
    Assignment {
        /// The target being assigned to (identifier or field access).
        target: Box<Expression>,
        /// The value being assigned.
        value: Box<Expression>,
        /// Optional type annotation (e.g., `x :: Integer := 5`).
        ///
        /// When present, the type checker uses this as the binding's type
        /// rather than the inferred RHS type. Codegen ignores it (erased).
        type_annotation: Option<TypeAnnotation>,
        /// Source location of the entire assignment.
        span: Span,
    },

    /// A destructuring assignment (`{a, b} := expr` or `#[a, b] := expr`).
    ///
    /// Binds multiple variables from a tuple or array in a single statement.
    ///
    /// Examples:
    /// ```beamtalk
    /// {a, b} := someTuple
    /// #[first, second] := someArray
    /// {#ok, val} := erlangResult
    /// ```
    DestructureAssignment {
        /// The destructuring pattern.
        pattern: Pattern,
        /// The value being destructured.
        value: Box<Expression>,
        /// Source location.
        span: Span,
    },

    /// A return statement.
    Return {
        /// The value being returned.
        value: Box<Expression>,
        /// Source location of the return statement.
        span: Span,
    },

    /// A cascade (multiple messages to the same receiver).
    ///
    /// Syntax: `receiver message1; message2; message3`
    Cascade {
        /// The receiver (evaluated once).
        receiver: Box<Expression>,
        /// The sequence of messages to send.
        messages: Vec<CascadeMessage>,
        /// Source location of the entire cascade.
        span: Span,
    },

    /// A parenthesized expression (for precedence override).
    Parenthesized {
        /// The inner expression.
        expression: Box<Expression>,
        /// Source location including parentheses.
        span: Span,
    },

    /// A pattern match expression.
    ///
    /// Example: `value match: [{#ok, x} -> x; {#error, e} -> nil]`
    ///
    /// ADR 0106: `value matchExhaustive: [...]` is the same shape
    /// with `exhaustive: true` — an opt-in assertion that the checker must
    /// *prove* the match covers every case (asserted `Error` severity),
    /// rather than merely warn when it happens to notice a gap (the
    /// advisory path, `exhaustive: false`).
    Match {
        /// The value being matched against.
        value: Box<Expression>,
        /// The match arms.
        arms: Vec<MatchArm>,
        /// `true` when written as `matchExhaustive:` rather than `match:` —
        /// an opt-in, asserted exhaustiveness check (ADR 0106).
        exhaustive: bool,
        /// Source location of the entire match.
        span: Span,
    },

    /// A map literal (dictionary/hash map).
    ///
    /// Example: `#{#name => 'Alice', #age => 30}`
    MapLiteral {
        /// The key-value pairs in the map.
        pairs: Vec<MapPair>,
        /// Source location of the entire map literal.
        span: Span,
    },

    /// A list literal.
    ///
    /// Example: `#(1, 2, 3)` or `#(head | tail)` (cons)
    ListLiteral {
        /// The elements of the list.
        elements: Vec<Expression>,
        /// Optional tail expression (cons syntax: `#(head | tail)`).
        tail: Option<Box<Expression>>,
        /// Source location of the entire list literal.
        span: Span,
    },

    /// An array literal.
    ///
    /// Example: `#[1, 2, 3]`
    ArrayLiteral {
        /// The elements of the array.
        elements: Vec<Expression>,
        /// Source location of the entire array literal.
        span: Span,
    },

    /// A tuple literal — a raw Erlang tuple (class `Tuple`).
    ///
    /// Example: `{#active, false}`, `{x}`, `{}` (ADR 0136)
    TupleLiteral {
        /// The elements of the tuple, in order.
        elements: Vec<Expression>,
        /// Source location of the entire tuple literal.
        span: Span,
    },

    /// A primitive pragma (`@primitive "selector"` or `@primitive intrinsicName`).
    ///
    /// Declares that a method body delegates to a runtime primitive or
    /// structural intrinsic. Only valid inside method bodies in stdlib code
    /// (see ADR 0007).
    ///
    /// Example: `+ other => @primitive "+"`
    /// Example: `new => @primitive basicNew`
    Primitive {
        /// The primitive name (selector string or intrinsic identifier).
        ///
        /// When `is_inferred` is true, this was filled in from the enclosing
        /// method's selector rather than written in source.
        name: EcoString,
        /// Whether the name was quoted (`"+"`) vs bare (`basicNew`).
        ///
        /// Inferred selectors set this to `true` so that codegen treats them
        /// identically to an explicit quoted selector.
        is_quoted: bool,
        /// Whether the original source used `@intrinsic` instead of `@primitive`.
        is_intrinsic: bool,
        /// Whether the selector was inferred from the enclosing method because
        /// the source wrote a bare `@primitive` with no selector string.
        /// Only affects unparsing (round-tripping back to bare
        /// form); codegen and analysis use `name`/`is_quoted` unchanged.
        is_inferred: bool,
        /// Whether the pragma is marked `no_user_code` (`@primitive "size"
        /// no_user_code`, ADR 0137 §4): the primitive can never dispatch to user
        /// code for any argument, so a call to it needs no cell bracket. The
        /// stdlib build rejects the mark on a method with a parameter that is not
        /// a primitive or sealed value type.
        no_user_code: bool,
        /// Source location of the entire `@primitive name` expression.
        span: Span,
    },

    /// A string interpolation expression (ADR 0023).
    ///
    /// Produced when a string contains `{expr}` interpolation segments.
    /// Plain strings without interpolation remain as `Literal(String(...))`.
    ///
    /// Example: `"Hello, {name}!"` produces segments:
    /// `[Literal("Hello, "), Expression(name), Literal("!")]`
    StringInterpolation {
        /// The segments of the interpolated string.
        segments: Vec<StringSegment>,
        /// Source location of the entire interpolated string.
        span: Span,
    },

    /// A binary construction (ADR 0143): `<<16:8, len:24, payload/binary>>`.
    ///
    /// Parsed from a leading `<<` in operand position; the segments share the
    /// match side's grammar and specifier vocabulary
    /// ([`BinarySegment`], with an [`Expression`] value). A segment value is
    /// a variable, a literal (integer, float, character or string, optionally
    /// negated) or a parenthesised expression; a size is an integer literal,
    /// a variable or a parenthesised expression.
    BinaryConstruction {
        /// The segments, in source order.
        segments: Vec<BinarySegment<Expression>>,
        /// Source location of the entire `<<...>>` expression.
        span: Span,
    },

    /// A diagnostic suppression directive (`@expect category` or
    /// `@expect category1, category2, ...`).
    ///
    /// Suppresses diagnostics of any of the given categories on the
    /// immediately following expression in the same expression list.
    ///
    /// Example: `@expect dnu` before a message send that may produce a DNU
    /// hint. `@expect unresolved_ffi, type` suppresses both
    /// categories on a single following expression.
    ExpectDirective {
        /// The categories of diagnostic to suppress (non-empty).
        categories: Vec<ExpectCategory>,
        /// Optional human-readable reason for the suppression.
        ///
        /// Parsed from `@expect category "reason string"`. When present, the
        /// reason is included in stale `@expect` warnings for better diagnostics.
        reason: Option<EcoString>,
        /// Source location of the entire `@expect category` expression.
        span: Span,
    },

    /// Spread/rest element inside an array literal: `...ident`
    ///
    /// Only valid inside array destructuring patterns (`#[a, ...rest] := expr`).
    /// Parsed as an expression so that the array literal parser can accept it,
    /// then converted to a rest pattern during destructure assignment lowering.
    Spread {
        /// The identifier being spread into (e.g. `rest` in `...rest`).
        name: Identifier,
        /// Source location covering `...ident`.
        span: Span,
    },

    /// An error node for unparseable code.
    ///
    /// This allows the parser to recover from errors and continue.
    Error {
        /// A description of what went wrong.
        message: EcoString,
        /// Source location of the erroneous code.
        span: Span,
    },
}

impl Expression {
    /// Returns the span of this expression.
    #[must_use]
    pub const fn span(&self) -> Span {
        match self {
            Self::Literal(_, span)
            | Self::ClassReference { span, .. }
            | Self::Super(span)
            | Self::FieldAccess { span, .. }
            | Self::MessageSend { span, .. }
            | Self::Assignment { span, .. }
            | Self::DestructureAssignment { span, .. }
            | Self::Return { span, .. }
            | Self::Cascade { span, .. }
            | Self::Parenthesized { span, .. }
            | Self::Match { span, .. }
            | Self::MapLiteral { span, .. }
            | Self::ListLiteral { span, .. }
            | Self::ArrayLiteral { span, .. }
            | Self::TupleLiteral { span, .. }
            | Self::Primitive { span, .. }
            | Self::StringInterpolation { span, .. }
            | Self::BinaryConstruction { span, .. }
            | Self::ExpectDirective { span, .. }
            | Self::Spread { span, .. }
            | Self::Error { span, .. } => *span,
            Self::Identifier(id) => id.span,
            Self::Block(block) => block.span,
        }
    }

    /// Returns true if this expression is an error node.
    #[must_use]
    pub const fn is_error(&self) -> bool {
        matches!(self, Self::Error { .. })
    }

    /// Peels any number of `Parenthesized` wrappers, returning the inner
    /// expression. `(Erlang lists)` and `Erlang lists`, or `(x)` and `x`,
    /// must be recognized identically by any shape-matching code.
    ///
    /// Single authority for "unwrap parens" — `ffi_receiver.rs`,
    /// `codegen::core_erlang` (`CoreErlangGenerator::peel_parens`),
    /// `queries::ffi_sites_query`, and
    /// `semantic_analysis::type_checker::narrowing::extract` must call this
    /// rather than reimplementing the loop. Lives on
    /// `Expression` itself, in `ast` — the bottom of the dependency graph —
    /// so every consumer above it (codegen, queries, `semantic_analysis`) can
    /// call it directly instead of duplicating the loop.
    #[must_use]
    pub fn unwrap_parens(&self) -> &Expression {
        let mut current = self;
        while let Self::Parenthesized { expression, .. } = current {
            current = expression;
        }
        current
    }

    /// Whether this expression is the `self` pseudo-variable, looking through
    /// any `Parenthesized` wrappers (`(self)` is `self`).
    ///
    /// Single authority for "is this `self`": every front-end pass that asks
    /// the question must call this rather than matching
    /// `Identifier(id) if id.name == "self"` itself.
    #[must_use]
    pub fn is_self(&self) -> bool {
        matches!(self.unwrap_parens(), Self::Identifier(id) if id.name == "self")
    }

    /// Whether this expression names the `ClassBuilder` class — either as a
    /// `ClassReference` (the usual parse for a capitalised name) or a bare
    /// identifier.
    ///
    /// Single authority for "is this `ClassBuilder`": the name resolver and
    /// codegen's builder-source pass must call this rather than re-matching
    /// the name themselves.
    #[must_use]
    pub fn is_class_builder_name(&self) -> bool {
        match self {
            Self::ClassReference { name, .. } => name.name == "ClassBuilder",
            Self::Identifier(id) => id.name == "ClassBuilder",
            _ => false,
        }
    }

    /// Whether this expression constructs a fresh `ClassBuilder`:
    /// `ClassBuilder new` or `<receiver> classBuilder`, looking through
    /// `Parenthesized` wrappers.
    ///
    /// Single authority, shared by the name resolver and codegen (see
    /// [`Self::is_class_builder_name`]).
    #[must_use]
    pub fn is_class_builder_construction(&self) -> bool {
        match self {
            Self::Parenthesized { expression, .. } => expression.is_class_builder_construction(),
            Self::MessageSend {
                receiver,
                selector,
                arguments,
                ..
            } => match selector {
                MessageSelector::Unary(name) if name == "classBuilder" => true,
                MessageSelector::Unary(name) if name == "new" => {
                    arguments.is_empty() && receiver.is_class_builder_name()
                }
                _ => false,
            },
            _ => false,
        }
    }

    /// Whether this expression is `super`. Deliberately *not*
    /// paren-transparent: `(super) foo` is not a super send (`ast::normalize`
    /// keeps `(super)` whole).
    #[must_use]
    pub fn is_super(&self) -> bool {
        matches!(self, Self::Super(_))
    }

    /// Whether this expression is `self` (parentheses looked through, see
    /// [`Self::is_self`]) or a bare `super` (see [`Self::is_super`]): the
    /// receivers whose sends run the object's own methods.
    #[must_use]
    pub fn is_self_or_super(&self) -> bool {
        self.is_self() || self.is_super()
    }

    /// The reserved boolean this expression names, if any: `Some(true)` for
    /// the identifier `true`, `Some(false)` for `false`, `None` for anything
    /// else — through any number of `Parenthesized` wrappers.
    ///
    /// `true`/`false` are reserved identifiers, not `Literal`s (codegen's
    /// `generate_identifier` compiles them unconditionally to `'true'`/
    /// `'false'`, so no binding can shadow them). Single authority for
    /// "literal boolean" — the literal-condition lint and codegen's
    /// Character-typed-conditional recognition must call this rather than
    /// re-matching the identifier names.
    #[must_use]
    pub fn as_literal_bool(&self) -> Option<bool> {
        match self.reserved_identifier()? {
            "true" => Some(true),
            "false" => Some(false),
            _ => None,
        }
    }

    /// Whether this expression is the reserved `nil` identifier, through any
    /// number of `Parenthesized` wrappers (BT-4712).
    ///
    /// Like `true`/`false`, `nil` is a reserved identifier rather than a
    /// `Literal`. Single authority for "literal nil" in the type checker's
    /// narrowing rules.
    #[must_use]
    pub fn is_literal_nil(&self) -> bool {
        self.reserved_identifier() == Some("nil")
    }

    /// The identifier name of this expression through any number of
    /// `Parenthesized` wrappers, or `None` if it is not a bare identifier.
    /// The one place `as_literal_bool` and `is_literal_nil` peel parens.
    fn reserved_identifier(&self) -> Option<&str> {
        match self.unwrap_parens() {
            Self::Identifier(Identifier { name, .. }) => Some(name.as_str()),
            _ => None,
        }
    }
}

/// A literal value.
#[derive(Debug, Clone, PartialEq)]
pub enum Literal {
    /// An integer literal.
    ///
    /// Examples: `42`, `16rFF`, `2r1010`
    Integer(i64),

    /// An integer literal too large for `i64` (BT-5182). Holds the value's
    /// canonical decimal digits, with a leading `-` when negative; the BEAM
    /// represents it as a bignum.
    ///
    /// Example: `100000000000000000000`, `16rFFFFFFFFFFFFFFFFFF`
    BigInteger(EcoString),

    /// A floating-point literal.
    ///
    /// Examples: `3.14`, `1.5e10`, `2.0e-5`
    Float(f64),

    /// A string literal (double-quoted in source).
    ///
    /// Example: `"hello, world"`
    /// Escapes: `""` for an embedded double quote
    String(EcoString),

    /// A symbol literal (compile-time constant).
    ///
    /// Example: `#symbol`, `#'symbol with spaces'`
    Symbol(EcoString),

    /// A list literal (compile-time constant list).
    ///
    /// Example: `#(1, 2, 3)`
    ///
    /// The parser builds this only empty, as the `#()` default of an optional
    /// map-pattern key (`MapPatternDefault::Literal`); source list literals
    /// are `Expression::ListLiteral`. The general form stays for now because
    /// replacing it with a `MapPatternDefault::EmptyList` also edits the
    /// `unparse/` match arms, which the formatter series (BT-6303) owns.
    /// Delete it together with those arms once that series lands (BT-6338, F9).
    List(Vec<Literal>),

    /// A character literal.
    ///
    /// Example: `$a`, `$\n`
    Character(char),
}

impl Literal {
    /// The integer literal whose value is `decimal`: canonical decimal digits
    /// (no leading zeros) with an optional leading `-`. A value that fits
    /// `i64` is [`Literal::Integer`], any other [`Literal::BigInteger`], so
    /// each integer has exactly one representation (BT-5182).
    #[must_use]
    pub fn integer_from_decimal(decimal: &str) -> Self {
        decimal.parse::<i64>().map_or_else(
            |_| Self::BigInteger(EcoString::from(decimal)),
            Self::Integer,
        )
    }

    /// The `f64` that equals an integer literal's decimal `digits` exactly,
    /// or `None` when there is none (more than 53 significant bits, or a
    /// bignum of about 309 digits or more). Only an exact value is folded
    /// into a `float` binary segment: the BEAM's `float/1` on a bignum may
    /// round differently from Rust's parse for an inexact one (BT-5239), so
    /// that is left to the runtime. The one rule the parser's warning and
    /// codegen share.
    #[must_use]
    pub fn bignum_as_f64(digits: &str) -> Option<f64> {
        let f = digits.parse::<f64>().ok().filter(|f| f.is_finite())?;
        // `{:.0}` prints the float's exact integer value.
        (format!("{f:.0}") == digits).then_some(f)
    }

    /// The literal with its sign flipped, for a `-` written before a numeric
    /// literal (negative patterns). An integer that overflows `i64` on
    /// negation (`- -9223372036854775808`) becomes a [`Literal::BigInteger`];
    /// a non-numeric literal is returned unchanged.
    #[must_use]
    pub fn negated(self) -> Self {
        match self {
            Self::Integer(n) => n.checked_neg().map_or_else(
                || Self::integer_from_decimal(&n.unsigned_abs().to_string()),
                Self::Integer,
            ),
            Self::BigInteger(digits) => match digits.strip_prefix('-') {
                Some(magnitude) => Self::integer_from_decimal(magnitude),
                None => Self::integer_from_decimal(&format!("-{digits}")),
            },
            Self::Float(f) => Self::Float(-f),
            other => other,
        }
    }
}

/// A segment of an interpolated string (ADR 0023).
///
/// String interpolation breaks a string into alternating literal text
/// and embedded expressions. For example, `"Hello, {name}!"` becomes:
/// `[Literal("Hello, "), Interpolation(name_expr), Literal("!")]`
#[derive(Debug, Clone, PartialEq)]
pub enum StringSegment {
    /// A literal text segment.
    Literal(EcoString),

    /// An interpolated expression segment (`{expr}`).
    Interpolation(Expression),
}

/// An identifier (variable or class name).
#[derive(Clone, PartialEq, Eq, Hash)]
pub struct Identifier {
    /// The name of the identifier.
    pub name: EcoString,
    /// Source location of the name itself, without a package qualifier.
    pub span: Span,
    /// The package written before a class name in a type annotation or a type
    /// pattern: `json` in `x :: json@Parser` (ADR 0070 §4). `None` everywhere
    /// else: an expression keeps its qualifier in
    /// [`Expression::ClassReference`]'s `package`.
    ///
    /// The type is still the class `name`, since a running system has one class
    /// per name, so a pass that asks only which class it is can ignore this.
    pub package: Option<Box<Identifier>>,
}

/// Prints `package` only when there is one, as few names have it.
impl std::fmt::Debug for Identifier {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let mut out = f.debug_struct("Identifier");
        out.field("name", &self.name).field("span", &self.span);
        if let Some(package) = &self.package {
            out.field("package", package);
        }
        out.finish()
    }
}

impl Identifier {
    /// Name given to a parameter whose name failed to parse. It cannot be
    /// written in source, so no diagnostic should ever name it.
    pub const RECOVERY_NAME: &'static str = "<error>";

    /// Placeholder for a parameter name that failed to parse.
    #[must_use]
    pub fn recovery(span: Span) -> Self {
        Self::new(Self::RECOVERY_NAME, span)
    }

    /// Creates a new identifier.
    #[must_use]
    pub fn new(name: impl Into<EcoString>, span: Span) -> Self {
        Self {
            name: name.into(),
            span,
            package: None,
        }
    }

    /// The source location including a package qualifier: `json@Parser`.
    #[must_use]
    pub const fn qualified_span(&self) -> Span {
        match &self.package {
            Some(package) => package.span.merge(self.span),
            None => self.span,
        }
    }

    /// The name as written: `json@Parser` with a package qualifier.
    #[must_use]
    pub fn qualified_name(&self) -> EcoString {
        match &self.package {
            Some(package) => eco_format!("{}@{}", package.name, self.name),
            None => self.name.clone(),
        }
    }

    /// The qualifier's name, if there is one.
    #[must_use]
    pub fn package_name(&self) -> Option<&str> {
        self.package.as_ref().map(|package| package.name.as_str())
    }
}

/// A type parameter declaration (`T` in `Result(T, E)`).
///
/// A type parameter accepts any type. A protocol bound (`T :: Printable`) was
/// removed from the language (BT-5347, ADR 0068 Phase 2d amendment): annotate
/// the parameter or method argument with the protocol instead.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct TypeParamDecl {
    /// The type parameter name (e.g., `T`, `E`, `K`, `V`).
    pub name: Identifier,
    /// Source location of the declaration.
    pub span: Span,
}

impl TypeParamDecl {
    /// Creates a type parameter declaration.
    #[must_use]
    pub fn new(name: Identifier) -> Self {
        let span = name.span;
        Self { name, span }
    }
}

/// A message selector (method name).
///
/// Beamtalk has three types of message selectors corresponding
/// to different syntactic forms and precedence levels.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum MessageSelector {
    /// A unary message (no arguments).
    ///
    /// Example: `object size`
    /// Selector: `size`
    Unary(EcoString),

    /// A binary message (one argument, operator syntax).
    ///
    /// Example: `3 + 4`
    /// Selector: `+`
    Binary(EcoString),

    /// A keyword message (one or more named arguments).
    ///
    /// Example: `array at: 1 put: 'x'`
    /// Selector: `at:put:` (concatenated keywords)
    Keyword(Vec<KeywordPart>),
}

impl MessageSelector {
    /// Returns the full selector name.
    ///
    /// For keyword messages, this concatenates all keyword parts.
    /// For unary and binary messages, returns the operator/name directly.
    ///
    /// This is the single authority for selector → string text:
    /// codegen also uses it directly (e.g. `leaf::atom(selector.name())`) as
    /// the Erlang atom's textual content — Beamtalk selector characters
    /// (letters, digits, `:`, operator symbols) never need escaping to be
    /// valid atom *content*; `leaf::atom` (the sanctioned funnel, see
    /// `beamtalk_cerl_doc::escape::escape_atom_chars`) is what decides
    /// whether/how the text gets quoted for Core Erlang output. There is no
    /// separate "mangling" step.
    #[must_use]
    pub fn name(&self) -> EcoString {
        match self {
            Self::Unary(name) | Self::Binary(name) => name.clone(),
            Self::Keyword(parts) => {
                let mut result = String::new();
                for part in parts {
                    result.push_str(&part.keyword);
                }
                result.into()
            }
        }
    }

    /// The selector's "leading word" — the bare unary/binary selector text,
    /// or a keyword selector's *first* keyword with its trailing colon
    /// stripped.
    ///
    /// `select: pred` → `select`; `inject: i into: b` → `inject`; unary
    /// `asList` → `asList`; binary `+` → `+`. Distinct from [`name()`](Self::name),
    /// which concatenates *all* keyword parts (`at:put:` stays `at:put:`
    /// there) — this takes only the first.
    ///
    /// This is the naming convention `native: self delegate` methods use to
    /// name their backing Erlang function (ADR 0101,
    /// `docs/beamtalk-native-erlang.md`). Single authority for a
    /// rule shared by both
    /// `codegen::core_erlang::value_type_codegen::native_delegate_fn_name`
    /// and `semantic_analysis::validators::native_validators`'s
    /// reserved-word check — it lives on `MessageSelector` itself (the
    /// bottom of the dependency graph) since neither of those two modules
    /// may depend on the other (`semantic_analysis` must not depend on
    /// `codegen`).
    ///
    /// Note this is a distinct concept from
    /// [`erlang_function_name`](crate::semantic_analysis::validators::erlang_function_name):
    /// that function is scoped to the `Erlang <module> <selector>` FFI-proxy
    /// call shape and deliberately returns `None` for a binary selector
    /// (there is no `(Erlang mod) + arg` FFI-call syntax); this method has
    /// no such exclusion because the `native: self delegate` mechanism *can*
    /// legitimately delegate a binary operator like `+` to a same-named
    /// native function.
    #[must_use]
    pub fn leading_word(&self) -> &str {
        match self {
            Self::Unary(name) | Self::Binary(name) => name.as_str(),
            Self::Keyword(parts) => parts
                .first()
                .map_or("", |kp| kp.keyword.trim_end_matches(':')),
        }
    }

    /// Returns the number of arguments this selector expects.
    #[must_use]
    pub fn arity(&self) -> usize {
        match self {
            Self::Unary(_) => 0,
            Self::Binary(_) => 1,
            Self::Keyword(parts) => parts.len(),
        }
    }

    /// Classifies this selector as a well-known selector, if it matches one.
    ///
    /// Returns `None` for user-defined selectors.
    ///
    /// This is a convenience wrapper around
    /// [`WellKnownSelector::from_selector`].
    #[must_use]
    pub fn well_known(&self) -> Option<super::well_known::WellKnownSelector> {
        super::well_known::WellKnownSelector::from_selector(self)
    }

    /// BT-6640: whether semantic analysis found the receiver of this send
    /// can never be a `Block`, making a Block-intrinsic selector
    /// (`on:do:`, `ensure:`, `whileTrue:`, `whileFalse:`) an ordinary message
    /// send. The one fact every state-threading classifier and the code
    /// generator read; see [`BlockReceiver::Never`].
    #[must_use]
    pub fn is_ordinary_send(&self) -> bool {
        self.block_receiver() == BlockReceiver::Never
    }

    /// BT-6664: whether semantic analysis could not tell if the receiver of
    /// this Block-intrinsic send is a `Block` ([`BlockReceiver::Unknown`]). It
    /// is classified as the intrinsic (a block that writes an outer local is
    /// threaded), and codegen tests the receiver at run time: a block runs
    /// the intrinsic, anything else gets the ordinary message.
    #[must_use]
    pub fn needs_block_guard(&self) -> bool {
        self.block_receiver() == BlockReceiver::Unknown
    }

    /// What semantic analysis knows of this send's receiver, for a
    /// Block-intrinsic selector.
    #[must_use]
    pub fn block_receiver(&self) -> BlockReceiver {
        match self {
            Self::Keyword(parts) => parts
                .first()
                .map_or(BlockReceiver::Assumed, |p| p.block_receiver),
            Self::Unary(_) | Self::Binary(_) => BlockReceiver::Assumed,
        }
    }

    /// Records what semantic analysis knows of this send's receiver.
    pub(crate) fn set_block_receiver(&mut self, fact: BlockReceiver) {
        if let Self::Keyword(parts) = self
            && let Some(first) = parts.first_mut()
        {
            first.block_receiver = fact;
        }
    }

    /// Whether this selector evaluates a block: the `value` family
    /// ([`WellKnownSelector::is_block_value`](super::well_known::WellKnownSelector::is_block_value))
    /// or `valueWithArguments:`. `valueWithArguments:` has no
    /// `WellKnownSelector` variant, so it is named here, once, for every caller
    /// that needs "this send invokes a block".
    #[must_use]
    pub fn is_block_invocation(&self) -> bool {
        self.well_known()
            .is_some_and(super::well_known::WellKnownSelector::is_block_value)
            || self.name() == "valueWithArguments:"
    }
}

/// A keyword part in a keyword message.
///
/// Example: In `at: 1 put: 'x'`, there are two keyword parts:
/// - `KeywordPart { keyword: "at:", span: ... }`
/// - `KeywordPart { keyword: "put:", span: ... }`
#[derive(Clone, PartialEq, Eq, Hash)]
pub struct KeywordPart {
    /// The keyword (including trailing colon).
    pub keyword: EcoString,
    /// Source location of this keyword.
    pub span: Span,
    /// Set on the first keyword of a Block-intrinsic send by semantic
    /// analysis, after type checking: what is known of the send's receiver.
    /// Read it through [`MessageSelector::is_ordinary_send`] and
    /// [`MessageSelector::needs_block_guard`].
    pub block_receiver: BlockReceiver,
}

/// What semantic analysis knows of the receiver of a Block-intrinsic send
/// (`on:do:`, `ensure:`, `whileTrue:`, `whileFalse:`), whose selector a user
/// class may also define.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Hash)]
pub enum BlockReceiver {
    /// A `Block` (a block literal, or a receiver of trusted static type
    /// `Block`), or not analysed yet: the intrinsic applies as it is.
    #[default]
    Assumed,
    /// BT-6664: may or may not be a `Block` (untyped, `Object`, a protocol, a
    /// union, ...): the intrinsic applies behind a run-time guard.
    Unknown,
    /// BT-6640: can never be a `Block` (`r on: k do: [...]` with
    /// `r :: Registry`): an ordinary send to a user-defined method. No Block
    /// intrinsic and no state-threading construct applies.
    Never,
}

/// `Debug` omits [`KeywordPart::block_receiver`]: it is an analysis result,
/// not syntax, so the parser AST dumps the snapshot tests pin do not change
/// with it.
#[allow(
    clippy::missing_fields_in_debug,
    reason = "block_receiver is analysis output; leaving it out keeps the pinned parser AST dumps stable"
)]
impl std::fmt::Debug for KeywordPart {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("KeywordPart")
            .field("keyword", &self.keyword)
            .field("span", &self.span)
            .finish()
    }
}

impl KeywordPart {
    /// Creates a new keyword part.
    #[must_use]
    pub fn new(keyword: impl Into<EcoString>, span: Span) -> Self {
        Self {
            keyword: keyword.into(),
            span,
            block_receiver: BlockReceiver::default(),
        }
    }
}

/// Identity of one [`Block`] node: distinct for every block the parser or a
/// later pass constructs, even when two nodes share a span (a desugared
/// `inject:into:` fold reuses its user block's span for diagnostics).
/// [`SemanticFacts::block_profiles`](crate::semantic_analysis::SemanticFacts::block_profiles)
/// is keyed by this, so a synthetic block never aliases its user's cached
/// profile (BT-4122). A clone keeps its source's id: identical content has an
/// identical profile. Never rendered: [`Block`]'s `Debug` and `PartialEq`
/// ignore it, so AST snapshots and structural equality are unaffected.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct BlockId(u64);

impl BlockId {
    /// Mints a fresh id. Process-wide atomic counter: parsing and codegen
    /// run on many threads, and ids only ever serve as map keys.
    fn fresh() -> Self {
        static COUNTER: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
        Self(COUNTER.fetch_add(1, std::sync::atomic::Ordering::Relaxed))
    }
}

/// A block (closure/lambda).
///
/// Example: `[:x :y | x + y]`
#[derive(Clone)]
pub struct Block {
    /// Block parameters.
    pub parameters: Vec<BlockParameter>,
    /// The expressions in the block body.
    pub body: Vec<ExpressionStatement>,
    /// Source location of the entire block (including brackets).
    pub span: Span,
    /// Node identity (see [`BlockId`]). Assigned by [`Block::new`]; construct
    /// blocks through it, never as struct literals.
    pub id: BlockId,
    /// Whether this block is an arm of an `ifFalse:ifTrue:` send that
    /// [`desugar_if_false_if_true`](super::normalize::desugar_if_false_if_true)
    /// rewrote to `ifTrue:ifFalse:` (BT-4991). Only that pass sets it, and the
    /// restore clears it: a send built any other way (a parsed
    /// `ifTrue:ifFalse:`, a guard rewrite's synthesised one) never carries it,
    /// so it is the one test for "this was written `ifFalse:ifTrue:`".
    pub if_false_if_true_arm: bool,
}

// Manual `Debug`/`PartialEq`: the id is identity, not content — it is
// excluded so AST snapshots stay deterministic and structural equality keeps
// comparing what the block says, not when it was built. The
// `if_false_if_true_arm` mark is likewise a note on the node, not part of what
// it says: a re-parse of the unparsed rewritten send is the same program.
#[allow(clippy::missing_fields_in_debug)]
impl std::fmt::Debug for Block {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Block")
            .field("parameters", &self.parameters)
            .field("body", &self.body)
            .field("span", &self.span)
            .finish()
    }
}

impl PartialEq for Block {
    fn eq(&self, other: &Self) -> bool {
        self.parameters == other.parameters && self.body == other.body && self.span == other.span
    }
}

impl Block {
    /// Creates a new block.
    #[must_use]
    pub fn new(
        parameters: Vec<BlockParameter>,
        body: Vec<ExpressionStatement>,
        span: Span,
    ) -> Self {
        Self {
            parameters,
            body,
            span,
            id: BlockId::fresh(),
            if_false_if_true_arm: false,
        }
    }

    /// Returns the number of parameters.
    #[must_use]
    pub fn arity(&self) -> usize {
        self.parameters.len()
    }
}

/// A block parameter.
///
/// Example: In `[:x :y | ...]`, `x` and `y` are block parameters.
/// Parameters may carry an optional type annotation (`:x :: Integer`).
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct BlockParameter {
    /// The parameter name.
    pub name: EcoString,
    /// Optional type annotation (e.g. `Integer` in `[:x :: Integer | ...]`).
    pub type_annotation: Option<TypeAnnotation>,
    /// Source location.
    pub span: Span,
}

impl BlockParameter {
    /// Creates a new untyped block parameter.
    #[must_use]
    pub fn new(name: impl Into<EcoString>, span: Span) -> Self {
        Self {
            name: name.into(),
            type_annotation: None,
            span,
        }
    }

    /// Creates a typed block parameter.
    #[must_use]
    pub fn with_type(
        name: impl Into<EcoString>,
        type_annotation: TypeAnnotation,
        span: Span,
    ) -> Self {
        Self {
            name: name.into(),
            type_annotation: Some(type_annotation),
            span,
        }
    }
}

/// A key-value pair in a map literal.
///
/// Example: In `#{#name => 'Alice', #age => 30}`, each pair is a `MapPair`.
#[derive(Debug, Clone, PartialEq)]
pub struct MapPair {
    /// The key expression.
    pub key: Expression,
    /// The value expression.
    pub value: Expression,
    /// Source location of this key-value pair.
    pub span: Span,
}

impl MapPair {
    /// Creates a new map pair.
    #[must_use]
    pub fn new(key: Expression, value: Expression, span: Span) -> Self {
        Self { key, value, span }
    }
}

/// A message in a cascade.
///
/// Cascades send multiple messages to the same receiver.
/// Example: `Transcript show: 'Hello'; cr; show: 'World'`
#[derive(Debug, Clone, PartialEq)]
pub struct CascadeMessage {
    /// The message selector.
    pub selector: MessageSelector,
    /// Arguments to the message.
    pub arguments: Vec<Expression>,
    /// Source location of this message in the cascade.
    pub span: Span,
}

impl CascadeMessage {
    /// Creates a new cascade message.
    #[must_use]
    pub fn new(selector: MessageSelector, arguments: Vec<Expression>, span: Span) -> Self {
        Self {
            selector,
            arguments,
            span,
        }
    }
}

/// A type annotation for optional typing.
///
/// Beamtalk supports gradual typing - add types where helpful.
/// All variants carry a [`Span`] for error reporting and IDE features.
///
/// Examples:
/// - `Integer`
/// - `String`
/// - `Counter` (custom class)
/// - `Integer | String` (union)
/// - `#north | #south | #east | #west` (singleton/enum)
/// - `Self` (return type resolves to the static receiver class)
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum TypeAnnotation {
    /// A simple named type (e.g., `Integer`, `String`, `Counter`).
    Simple(Identifier),
    /// A union type (e.g., `Integer | String`).
    Union {
        /// The types in the union.
        types: Vec<TypeAnnotation>,
        /// Source location of the entire union type.
        span: Span,
    },
    /// A singleton/literal type (e.g., `#north`).
    Singleton {
        /// The singleton value name.
        name: EcoString,
        /// Source location.
        span: Span,
    },
    /// A generic type (e.g., `Collection(Integer)`, `Result(T, E)`).
    Generic {
        /// The base type name.
        base: Identifier,
        /// Type parameters.
        parameters: Vec<TypeAnnotation>,
        /// Source location of the entire generic type.
        span: Span,
    },
    /// A difference/negation type (e.g., `Symbol \ #foo`) — ADR 0102 §1.
    ///
    /// Denotes the values of `base` that are *not* values of `excluded`.
    /// The `\` operator binds tighter than `|` and shares a precedence tier
    /// with `&` (left-associative), so `Integer | Symbol \ #foo` parses as
    /// `Integer | (Symbol \ #foo)` (ADR 0102 §3). Resolves through
    /// [`InferredType::difference`] during type resolution.
    ///
    /// [`InferredType::difference`]: crate::semantic_analysis::type_checker::types
    Difference {
        /// The base type being narrowed.
        base: Box<TypeAnnotation>,
        /// The type removed from `base`.
        excluded: Box<TypeAnnotation>,
        /// Source location of the entire difference type.
        span: Span,
    },
    /// An intersection type (e.g., `Collection(Object) & Comparable`) — ADR
    /// 0068 §Protocol Composition, ADR 0102 §1/§3.
    ///
    /// Denotes the values that are members of *both* `left` and `right`. The
    /// `&` operator binds tighter than `|` and shares a precedence tier with
    /// `\` (left-associative), so `Integer | Collection(Object) & Comparable`
    /// parses as `Integer | (Collection(Object) & Comparable)` (ADR 0102 §3).
    /// Resolves through [`InferredType::intersect`] during type resolution —
    /// class ∩ class reduces via the hierarchy (subclass, or `Never`), while
    /// class ∩ protocol is the irreducible case stored as
    /// [`InferredType::Intersection`].
    ///
    /// [`InferredType::intersect`]: crate::semantic_analysis::type_checker::types
    /// [`InferredType::Intersection`]: crate::semantic_analysis::type_checker::types
    Intersection {
        /// The left-hand operand.
        left: Box<TypeAnnotation>,
        /// The right-hand operand.
        right: Box<TypeAnnotation>,
        /// Source location of the entire intersection type.
        span: Span,
    },
    /// The `Self` return type — resolves to the static receiver class at call sites.
    ///
    /// Only valid in return position. Placing `Self` in parameter position is an error.
    ///
    /// Example: `collect: block: Block -> Self`
    SelfType {
        /// Source location.
        span: Span,
    },
    /// The `Self class` metatype — resolves to the metaclass of the receiver at call sites.
    ///
    /// Only valid in return position. Indicates a method returns the class object
    /// (metaclass) of the receiver, not an instance.
    ///
    /// Example: `class -> Self class`
    SelfClass {
        /// Source location.
        span: Span,
    },
    /// `Self(T1, …, Tn)` — the receiver's class with the *declaring* class's
    /// type parameters replaced, positionally, by `T1…Tn`.
    ///
    /// Only valid as the whole of a method's return type. Resolved at call
    /// sites through the inheritance substitution (ADR 0068 Phase 1b): the
    /// receiver's own parameters that the declaring class's parameters land
    /// in are replaced, the rest keep their arguments.
    ///
    /// Example: `collect: block :: Block(E, R) -> Self(R)`
    SelfApplied {
        /// The type arguments, positional against the declaring class's
        /// type parameters.
        arguments: Vec<TypeAnnotation>,
        /// Source location of the whole `Self( … )` form.
        span: Span,
    },
    /// The `<ClassName> class` metatype — resolves to the metaclass of a specific class.
    ///
    /// Denotes a class object whose instance protocol is the class-side of `class_name`
    /// (or any subclass). Valid in any type position. Example use:
    /// `field: actorClass :: Actor class | Nil = nil` — the field holds the class object
    /// of `Actor` or any subclass, and class-side methods defined on that hierarchy
    /// (e.g. `isSupervisor`) are in its method set.
    ///
    /// Example: `actorClass :: Actor class | Nil`
    ClassOf {
        /// The class whose metaclass is being referenced.
        class_name: Identifier,
        /// Source location of the whole `<ClassName> class` form.
        span: Span,
    },
    /// A map-shape type (ADR 0147), written like the map literal it describes.
    ///
    /// `#{#name => String, ?#age => Integer, ...}` — `#k => T` is a required
    /// key, `?#k => T` an optional key, and a trailing `...` makes the shape
    /// open. `#{}` is the closed empty shape; `#{...}` the open empty shape.
    Shape {
        /// The named fields, in source order. Keys are unique.
        fields: Vec<ShapeField>,
        /// `true` when the shape ends in `...` (other keys may be present).
        open: bool,
        /// Source location of the whole `#{ ... }` form.
        span: Span,
    },
}

/// One `[?]#key => Type` entry of a [`TypeAnnotation::Shape`] (ADR 0147).
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct ShapeField {
    /// The symbol key name, without the leading `#`.
    pub key: EcoString,
    /// Source location of the key symbol.
    pub key_span: Span,
    /// The value type.
    pub value: TypeAnnotation,
    /// `true` for `?#key => T` (the key may be absent).
    pub optional: bool,
    /// Source location of the whole field (including a leading `?`).
    pub span: Span,
}

/// Renders a map-shape type (ADR 0147) in source syntax:
/// `#{#a => Integer, ?#b => String, ...}`.
///
/// The single renderer behind [`TypeAnnotation::type_name`],
/// `DeclaredType`'s `Display` and `InferredType`'s display, so the three
/// cannot drift. Each item is `(optional, key, rendered value type)`; keys use
/// the formatter's symbol-quoting rule so the printed form re-parses
/// (`#'first name'`).
///
/// `elided` > 0 appends `… +N more` after the listed fields, for diagnostic
/// and hover display of a long shape (the listed prefix is the caller's
/// choice); the non-truncated forms pass `0`.
pub fn render_shape<'a>(
    fields: impl IntoIterator<Item = (bool, &'a EcoString, EcoString)>,
    open: bool,
    elided: usize,
) -> EcoString {
    let mut parts: Vec<EcoString> = fields
        .into_iter()
        .map(|(optional, key, value)| {
            eco_format!(
                "{}{} => {}",
                if optional { "?" } else { "" },
                crate::unparse::unparse_literal_display(&crate::ast::Literal::Symbol(key.clone())),
                value
            )
        })
        .collect();
    if elided > 0 {
        parts.push(eco_format!("… +{elided} more"));
    }
    if open {
        parts.push("...".into());
    }
    eco_format!("#{{{}}}", parts.join(", "))
}

impl TypeAnnotation {
    /// Returns the span of this type annotation.
    #[must_use]
    pub const fn span(&self) -> Span {
        match self {
            Self::Simple(id) => id.qualified_span(),
            Self::Union { span, .. }
            | Self::Singleton { span, .. }
            | Self::Generic { span, .. }
            | Self::Difference { span, .. }
            | Self::Intersection { span, .. }
            | Self::SelfType { span }
            | Self::SelfClass { span }
            | Self::SelfApplied { span, .. }
            | Self::ClassOf { span, .. }
            | Self::Shape { span, .. } => *span,
        }
    }

    /// Returns this annotation with its span widened to `span`, preserving
    /// the variant and all its contents unchanged.
    ///
    /// Used to fold grouping parentheses in type-annotation position
    /// (e.g. `(A & B) \ C`) into the inner annotation transparently:
    /// the parsed shape is exactly what the parens contained, but the span
    /// grows to cover the parens themselves so diagnostics/hover point at the
    /// whole written group.
    #[must_use]
    pub fn with_span(mut self, span: Span) -> Self {
        match &mut self {
            Self::Simple(id) => id.span = span,
            Self::Union { span: s, .. }
            | Self::Singleton { span: s, .. }
            | Self::Generic { span: s, .. }
            | Self::Difference { span: s, .. }
            | Self::Intersection { span: s, .. }
            | Self::SelfType { span: s }
            | Self::SelfClass { span: s }
            | Self::SelfApplied { span: s, .. }
            | Self::ClassOf { span: s, .. }
            | Self::Shape { span: s, .. } => *s = span,
        }
        self
    }

    /// Creates a simple type annotation.
    #[must_use]
    pub fn simple(name: impl Into<EcoString>, span: Span) -> Self {
        Self::Simple(Identifier::new(name, span))
    }

    /// Creates a singleton type annotation.
    #[must_use]
    pub fn singleton(name: impl Into<EcoString>, span: Span) -> Self {
        Self::Singleton {
            name: name.into(),
            span,
        }
    }

    /// Creates a union type annotation.
    #[must_use]
    pub fn union(types: Vec<TypeAnnotation>, span: Span) -> Self {
        Self::Union { types, span }
    }

    /// Creates a generic type annotation.
    #[must_use]
    pub fn generic(base: Identifier, parameters: Vec<TypeAnnotation>, span: Span) -> Self {
        Self::Generic {
            base,
            parameters,
            span,
        }
    }

    /// Creates a difference type annotation (`base \ excluded`, ADR 0102 §1).
    #[must_use]
    pub fn difference(base: TypeAnnotation, excluded: TypeAnnotation, span: Span) -> Self {
        Self::Difference {
            base: Box::new(base),
            excluded: Box::new(excluded),
            span,
        }
    }

    /// Creates an intersection type annotation (`left & right`, ADR 0068
    /// §Protocol Composition, ADR 0102 §1/§3).
    #[must_use]
    pub fn intersection(left: TypeAnnotation, right: TypeAnnotation, span: Span) -> Self {
        Self::Intersection {
            left: Box::new(left),
            right: Box::new(right),
            span,
        }
    }

    /// Returns a human-readable name for this type annotation.
    ///
    /// Used by the class hierarchy to store declared state field types
    /// and method parameter/return types.
    ///
    /// This is the single text renderer: `DeclaredType`'s `Display` rebuilds
    /// an annotation and calls it. The `Document`-based pretty-printer
    /// `unparse::unparse_type_annotation_display` is a separate mechanism and
    /// is kept byte-identical by the `assert_display_parity` fixture tests in
    /// `declared_type`'s test module.
    #[must_use]
    pub fn type_name(&self) -> EcoString {
        match self {
            Self::Simple(id) => id.name.clone(),
            Self::Singleton { name, .. } => eco_format!("#{name}"),
            Self::Union { types, .. } => {
                let mut result = EcoString::new();
                for (i, ty) in types.iter().enumerate() {
                    if i > 0 {
                        result.push_str(" | ");
                    }
                    result.push_str(&ty.type_name());
                }
                result
            }
            Self::Generic {
                base, parameters, ..
            } => {
                let mut result = eco_format!("{}(", base.name);
                for (i, ty) in parameters.iter().enumerate() {
                    if i > 0 {
                        result.push_str(", ");
                    }
                    result.push_str(&ty.type_name());
                }
                result.push(')');
                result
            }
            Self::Difference { base, excluded, .. } => {
                // `\` binds tighter than `|` and shares a tier with `&`, so a
                // union or intersection operand (only reachable via explicit
                // grouping) is parenthesised to preserve meaning. The right
                // operand additionally needs parens when it is itself a
                // difference: `\` is left-associative, so `Symbol \ (#a \ #b)`
                // must not print as `Symbol \ #a \ #b` (which re-parses as
                // `(Symbol \ #a) \ #b`).
                let base_name = if base.needs_parens_in_difference(false) {
                    eco_format!("({})", base.type_name())
                } else {
                    base.type_name()
                };
                let excluded_name = if excluded.needs_parens_in_difference(true) {
                    eco_format!("({})", excluded.type_name())
                } else {
                    excluded.type_name()
                };
                eco_format!("{base_name} \\ {excluded_name}")
            }
            Self::Intersection { left, right, .. } => {
                // `&` binds tighter than `|` and shares a tier with `\`; a
                // union or difference operand (only reachable via explicit
                // grouping) is parenthesised to preserve meaning. The right
                // operand additionally needs parens when it is itself an
                // intersection: `&` is left-associative, so `A & (B & C)`
                // must not print as `A & B & C` (which re-parses as
                // `(A & B) & C`).
                let left_name = if left.needs_parens_in_intersection(false) {
                    eco_format!("({})", left.type_name())
                } else {
                    left.type_name()
                };
                let right_name = if right.needs_parens_in_intersection(true) {
                    eco_format!("({})", right.type_name())
                } else {
                    right.type_name()
                };
                eco_format!("{left_name} & {right_name}")
            }
            Self::SelfType { .. } => "Self".into(),
            Self::SelfClass { .. } => "Self class".into(),
            Self::SelfApplied { arguments, .. } => {
                let mut result = EcoString::from("Self(");
                for (i, ty) in arguments.iter().enumerate() {
                    if i > 0 {
                        result.push_str(", ");
                    }
                    result.push_str(&ty.type_name());
                }
                result.push(')');
                result
            }
            Self::ClassOf { class_name, .. } => eco_format!("{} class", class_name.name),
            Self::Shape { fields, open, .. } => render_shape(
                fields
                    .iter()
                    .map(|f| (f.optional, &f.key, f.value.type_name())),
                *open,
                0,
            ),
        }
    }

    /// `true` when `self`, used as an operand of `\`, must be parenthesised
    /// for the printed form to re-parse to the same AST.
    ///
    /// `\` binds tighter than `|` and shares a tier with `&`, so a grouped
    /// union or intersection operand keeps its parens. The *excluded* (right)
    /// operand additionally needs parens when it is itself a difference:
    /// `\` is left-associative, so `Symbol \ (#a \ #b)` must not print as
    /// `Symbol \ #a \ #b`.
    ///
    /// Single source of truth for both [`type_name`](Self::type_name) and the
    /// formatter's `unparse_type_annotation` — keep them in sync by calling
    /// this, not by duplicating the match.
    pub(crate) fn needs_parens_in_difference(&self, is_excluded: bool) -> bool {
        match self {
            Self::Union { .. } | Self::Intersection { .. } => true,
            Self::Difference { .. } => is_excluded,
            _ => false,
        }
    }

    /// `true` when `self`, used as an operand of `&`, must be parenthesised
    /// for the printed form to re-parse to the same AST.
    ///
    /// Mirror image of [`needs_parens_in_difference`](Self::needs_parens_in_difference):
    /// grouped union/difference operands keep parens, and the *right* operand
    /// of the left-associative `&` keeps them when it is itself an
    /// intersection (`A & (B & C)`).
    pub(crate) fn needs_parens_in_intersection(&self, is_right: bool) -> bool {
        match self {
            Self::Union { .. } | Self::Difference { .. } => true,
            Self::Intersection { .. } => is_right,
            _ => false,
        }
    }

    /// `true` when `self`, used as a block parameter's `:: Type` annotation,
    /// must be parenthesised for the printed form to re-parse to the same
    /// AST.
    ///
    /// Block parameter annotations are read with
    /// `parse_single_type_annotation`, which stops at a top-level `|` (the
    /// block's own parameter separator) and does not consume the `&`/`\`
    /// tier — so a top-level [`Self::Union`], [`Self::Difference`] or
    /// [`Self::Intersection`] (only reachable via explicit grouping parens
    /// in the source) keeps its parens:
    /// `:x :: (Integer | String)`. Grouping parens re-parse transparently,
    /// so the round-tripped AST is identical.
    ///
    /// Single source of truth for the formatter's block-parameter rendering —
    /// keep them in sync by calling this, not by duplicating the match.
    pub(crate) fn needs_parens_in_block_param(&self) -> bool {
        matches!(
            self,
            Self::Union { .. } | Self::Difference { .. } | Self::Intersection { .. }
        )
    }
}

#[cfg(test)]
mod tests {
    use super::Expression;

    fn parse_expr(src: &str) -> Expression {
        let tokens = crate::source_analysis::lex_with_eof(src);
        let (module, diagnostics) = crate::source_analysis::parse(tokens);
        assert!(diagnostics.is_empty(), "{src}: {diagnostics:?}");
        module
            .expressions
            .into_iter()
            .next()
            .expect("one expression")
            .expression
    }

    #[test]
    fn class_builder_construction_recognises_builder_shapes() {
        for src in [
            "ClassBuilder new",
            "(ClassBuilder new)",
            "((ClassBuilder new))",
            "Object classBuilder",
            "(Object classBuilder)",
        ] {
            assert!(parse_expr(src).is_class_builder_construction(), "{src}");
        }
    }

    #[test]
    fn class_builder_construction_rejects_other_sends() {
        for src in [
            "ClassBuilder new: 3",
            "Foo new",
            "ClassBuilder",
            "ClassBuilder foo",
            "x new",
        ] {
            assert!(!parse_expr(src).is_class_builder_construction(), "{src}");
        }
    }

    #[test]
    fn class_builder_name_matches_only_class_builder() {
        assert!(parse_expr("ClassBuilder").is_class_builder_name());
        assert!(!parse_expr("Foo").is_class_builder_name());
        assert!(!parse_expr("ClassBuilder new").is_class_builder_name());
    }
}
