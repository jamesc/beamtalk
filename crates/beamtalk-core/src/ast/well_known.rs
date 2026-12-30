// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Well-known message selectors used throughout the compiler.
//!
//! Centralises the fixed set of selector-name string literals that codegen,
//! narrowing rules, lint, and state-threading compare against. Using an enum
//! instead of ad-hoc string comparisons eliminates typo risks and makes it
//! trivial to add new well-known selectors: just add a variant and its string
//! mapping.
//!
//! **DDD Context:** Shared Kernel (AST layer — consumed by Semantic Analysis,
//! Code Generation, and Language Service)

use super::MessageSelector;
use crate::construct_descriptors::Construct;

/// A message selector that the compiler recognises and may intrinsify.
///
/// Adding a new well-known selector is a two-step change:
/// 1. Add the variant here.
/// 2. Add the string mapping in [`from_name`](Self::from_name).
///
/// All call sites that match on the enum automatically get exhaustiveness
/// checking — no string grep required.
///
/// # Block application modelling
///
/// Block `value`/`value:`/`value:value:`/`value:value:value:` are modelled as
/// separate variants rather than a `BlockValue { arity: u8 }` struct variant.
/// This keeps downstream `match` arms flat and avoids a nested guard for the
/// common case of matching a specific arity (e.g. codegen inlining `value`
/// differently from `value:value:`).
#[derive(Debug, Clone, Copy, Eq, PartialEq, Hash)]
pub enum WellKnownSelector {
    // --- Nil testing / conditional ---
    /// `isNil` — returns `true` if the receiver is nil.
    IsNil,
    /// `notNil` — returns `true` if the receiver is not nil.
    NotNil,
    /// `ifNil:` — evaluate block if receiver is nil.
    IfNil,
    /// `ifNotNil:` — evaluate block if receiver is not nil.
    IfNotNil,
    /// `ifNil:ifNotNil:` — two-arm nil conditional.
    IfNilIfNotNil,
    /// `ifNotNil:ifNil:` — two-arm nil conditional (reversed argument order).
    IfNotNilIfNil,

    // --- Type testing ---
    /// `isKindOf:` — runtime type test against a class.
    IsKindOf,
    /// `class` — returns the receiver's class object.
    Class,
    /// `respondsTo:` — checks if the receiver implements a selector.
    RespondsTo,

    // --- Boolean conditionals ---
    /// `ifTrue:` — evaluate block if receiver is `true`.
    IfTrue,
    /// `ifFalse:` — evaluate block if receiver is `false`.
    IfFalse,
    /// `ifTrue:ifFalse:` — two-arm boolean conditional.
    IfTrueIfFalse,

    // --- Exception handling ---
    /// `on:do:` — evaluate receiver block, catch matching exceptions.
    OnDo,

    // --- Block application (one variant per arity) ---
    /// `value` — evaluate a zero-argument block.
    Value,
    /// `value:` — evaluate a one-argument block.
    ValueColon,
    /// `value:value:` — evaluate a two-argument block.
    ValueValue,
    /// `value:value:value:` — evaluate a three-argument block.
    ValueValueValue,

    // --- Result testing ---
    /// `isOk` — returns `true` if the result/tuple is an ok variant.
    IsOk,
    /// `isError` — returns `true` if the result/tuple is an error variant.
    IsError,
    /// `isOk:` — keyword form for result ok testing (reserved for future use).
    IsOkColon,
    /// `isError:` — keyword form for result error testing (reserved for future use).
    IsErrorColon,

    // --- Block loops (Block >> @intrinsic) ---
    /// `whileTrue:` — evaluate the block argument while the receiver block returns `true`.
    WhileTrue,
    /// `whileFalse:` — evaluate the block argument while the receiver block returns `false`.
    WhileFalse,
    /// `repeat` — evaluate the receiver block in an infinite loop.
    Repeat,

    // --- Block cleanup (Block >> @intrinsic) ---
    /// `ensure:` — evaluate the receiver block, then unconditionally run the cleanup block.
    Ensure,

    // --- Object universal ---
    /// `hash` — return an integer hash of the receiver via `erlang:phash2/1`.
    Hash,
    /// `error:` — Smalltalk-style error signaling on the receiver.
    ///
    /// **Dual-use caveat:** `error:` is also a `Logger` class-side log-level method
    /// (`Logger error: "boom"`). The well-known interpretation only applies when the
    /// receiver is *not* a class literal that defines its own class-side `error:`.
    /// `try_generate_error_signaling` already short-circuits on
    /// `Expression::ClassReference { .. }`, leaving the `Logger` codegen path intact.
    /// Any other receiver not known to be an instance (`self` in a class method,
    /// a variable) is a class-side send when, at run time, it is a class object
    /// whose class side understands `error:` (BT-4075).
    Error,

    // --- Object reflection ---
    /// `fieldAt:` — read an actor instance variable by name.
    FieldAt,
    /// `fieldAt:put:` — write an actor instance variable by name.
    FieldAtPut,
    /// `fieldNames` — return the list of instance variable names of the receiver.
    FieldNames,
    /// `hasField:` — presence test for a named field (ADR 0124 §1/B4). Never
    /// raises, unlike `fieldAt:`.
    HasField,
    /// `clearField:` — returns a `late` slot to unassigned (ADR 0124 §1/B4).
    /// A write; lowers exactly as `fieldAt:put:` does.
    ClearField,

    // --- ProtoObject dynamic dispatch ---
    /// `perform:` — send the named selector to the receiver with no arguments.
    Perform,
    /// `perform:withArguments:` — send the named selector with an argument list.
    PerformWithArgs,

    // --- Actor timeout ---
    /// `withTimeout:` — an `Actor` (or subclass) send wrapped with an
    /// explicit reply timeout. Only the type checker's transparency rule
    /// (`inference.rs`) special-cases this selector by name today; it is not
    /// codegen-intrinsified.
    WithTimeout,

    // --- Indexed access ---
    /// `at:` — indexed/keyed element access. Recognised by the type
    /// checker for `Tuple`'s literal-index element-type narrowing
    /// (`infer_literal_index_tuple_at`); every receiver class implements its
    /// own `at:` primitive in codegen (`List`, `Dictionary`, `String`, …), so
    /// this variant only classifies the selector *name*, not a single
    /// universal codegen lowering.
    At,
}

impl WellKnownSelector {
    /// Returns the canonical selector-name string for this variant.
    #[must_use]
    pub fn as_str(self) -> &'static str {
        match self {
            Self::IsNil => "isNil",
            Self::NotNil => "notNil",
            Self::IfNil => Construct::IfNil.selector(),
            Self::IfNotNil => Construct::IfNotNil.selector(),
            Self::IfNilIfNotNil => Construct::IfNilIfNotNil.selector(),
            Self::IfNotNilIfNil => Construct::IfNotNilIfNil.selector(),
            Self::IsKindOf => "isKindOf:",
            Self::Class => "class",
            Self::RespondsTo => "respondsTo:",
            Self::IfTrue => Construct::IfTrue.selector(),
            Self::IfFalse => Construct::IfFalse.selector(),
            Self::IfTrueIfFalse => Construct::IfTrueIfFalse.selector(),
            Self::OnDo => Construct::OnDo.selector(),
            Self::Value => "value",
            Self::ValueColon => "value:",
            Self::ValueValue => "value:value:",
            Self::ValueValueValue => "value:value:value:",
            Self::IsOk => "isOk",
            Self::IsError => "isError",
            Self::IsOkColon => "isOk:",
            Self::IsErrorColon => "isError:",
            Self::WhileTrue => Construct::WhileTrue.selector(),
            Self::WhileFalse => Construct::WhileFalse.selector(),
            Self::Repeat => "repeat",
            Self::Ensure => Construct::Ensure.selector(),
            Self::Hash => "hash",
            Self::Error => "error:",
            Self::FieldAt => "fieldAt:",
            Self::FieldAtPut => "fieldAt:put:",
            Self::FieldNames => "fieldNames",
            Self::HasField => "hasField:",
            Self::ClearField => "clearField:",
            Self::Perform => "perform:",
            Self::PerformWithArgs => "perform:withArguments:",
            Self::WithTimeout => "withTimeout:",
            Self::At => "at:",
        }
    }

    /// Attempts to classify a selector name string as a well-known selector.
    ///
    /// Returns `None` for user-defined selectors (e.g., `"increment"`, `"at:put:"`).
    #[must_use]
    pub fn from_name(name: &str) -> Option<Self> {
        // The control constructs' selectors are spelled once, in the
        // construct descriptor table (BT-5912).
        if let Some(construct) = Construct::from_selector(name) {
            return Self::from_construct(construct);
        }
        match name {
            "isNil" => Some(Self::IsNil),
            "notNil" => Some(Self::NotNil),
            "isKindOf:" => Some(Self::IsKindOf),
            "class" => Some(Self::Class),
            "respondsTo:" => Some(Self::RespondsTo),
            "value" => Some(Self::Value),
            "value:" => Some(Self::ValueColon),
            "value:value:" => Some(Self::ValueValue),
            "value:value:value:" => Some(Self::ValueValueValue),
            "isOk" => Some(Self::IsOk),
            "isError" => Some(Self::IsError),
            "isOk:" => Some(Self::IsOkColon),
            "isError:" => Some(Self::IsErrorColon),
            "repeat" => Some(Self::Repeat),
            "hash" => Some(Self::Hash),
            "error:" => Some(Self::Error),
            "fieldAt:" => Some(Self::FieldAt),
            "fieldAt:put:" => Some(Self::FieldAtPut),
            "fieldNames" => Some(Self::FieldNames),
            "hasField:" => Some(Self::HasField),
            "clearField:" => Some(Self::ClearField),
            "perform:" => Some(Self::Perform),
            "perform:withArguments:" => Some(Self::PerformWithArgs),
            "withTimeout:" => Some(Self::WithTimeout),
            "at:" => Some(Self::At),
            _ => None,
        }
    }

    /// The well-known selector of a control construct, for the constructs the
    /// type checker intrinsifies; `None` for the loops, folds and collection
    /// messages that are constructs of the descriptor table only.
    #[must_use]
    pub fn from_construct(construct: Construct) -> Option<Self> {
        match construct {
            Construct::IfNil => Some(Self::IfNil),
            Construct::IfNotNil => Some(Self::IfNotNil),
            Construct::IfNilIfNotNil => Some(Self::IfNilIfNotNil),
            Construct::IfNotNilIfNil => Some(Self::IfNotNilIfNil),
            Construct::IfTrue => Some(Self::IfTrue),
            Construct::IfFalse => Some(Self::IfFalse),
            Construct::IfTrueIfFalse => Some(Self::IfTrueIfFalse),
            Construct::OnDo => Some(Self::OnDo),
            Construct::WhileTrue => Some(Self::WhileTrue),
            Construct::WhileFalse => Some(Self::WhileFalse),
            Construct::Ensure => Some(Self::Ensure),
            _ => None,
        }
    }

    /// Whether this is one of the block-evaluation selectors a `Block` actually
    /// answers: `value`, `value:`, `value:value:`, `value:value:value:` (there is
    /// no four-argument `value:value:value:value:` on `Block`). The one
    /// predicate for that family (the per-variant tables, such as
    /// [`Self::arity`], and code that deliberately matches a different subset
    /// list their variants themselves); see also
    /// [`MessageSelector::is_block_invocation`](super::MessageSelector::is_block_invocation),
    /// which adds `valueWithArguments:`.
    #[must_use]
    pub const fn is_block_value(self) -> bool {
        matches!(
            self,
            Self::Value | Self::ValueColon | Self::ValueValue | Self::ValueValueValue
        )
    }

    /// Whether the compiler answers every send of this selector itself, without
    /// asking the receiver. See
    /// [`MessageSelector::is_answered_by_compiler`](super::MessageSelector::is_answered_by_compiler),
    /// which is the whole list.
    const fn is_answered_by_compiler(self) -> bool {
        matches!(
            self,
            Self::IsNil
                | Self::NotNil
                | Self::IfNil
                | Self::IfNotNil
                | Self::IfNilIfNotNil
                | Self::IfNotNilIfNil
                | Self::Class
                | Self::RespondsTo
                | Self::Hash
        )
    }

    /// Whether this is one of the four instance-field reflection selectors
    /// (`fieldAt:`, `fieldAt:put:`, `hasField:`, `clearField:`).
    ///
    /// THE one list the static side keeps of them: since ADR 0153 decision 7 a
    /// class has no fields, so the runtime refuses these for a class object
    /// unless the class defines a class method of that name
    /// (`beamtalk_object_class:is_field_reflection_selector/1`, BT-5155). The
    /// runtime's list is pinned to this one by the
    /// `field_reflection_selectors_match_runtime` test (BT-5241).
    #[must_use]
    pub const fn is_field_reflection(self) -> bool {
        matches!(
            self,
            Self::FieldAt | Self::FieldAtPut | Self::HasField | Self::ClearField
        )
    }

    /// The expected number of arguments for this selector.
    ///
    /// Equivalent to the arity that a parser-produced [`MessageSelector`] would
    /// have (`arity == number of keyword parts` for keywords, `0` for unary).
    #[must_use]
    pub fn arity(self) -> usize {
        match self {
            Self::IsNil
            | Self::NotNil
            | Self::Class
            | Self::IsOk
            | Self::IsError
            | Self::Value
            | Self::Repeat
            | Self::Hash
            | Self::FieldNames => 0,
            Self::IfNil
            | Self::IfNotNil
            | Self::IsKindOf
            | Self::RespondsTo
            | Self::IfTrue
            | Self::IfFalse
            | Self::ValueColon
            | Self::IsOkColon
            | Self::IsErrorColon
            | Self::WhileTrue
            | Self::WhileFalse
            | Self::Ensure
            | Self::Error
            | Self::FieldAt
            | Self::HasField
            | Self::ClearField
            | Self::Perform
            | Self::WithTimeout
            | Self::At => 1,
            Self::IfNilIfNotNil
            | Self::IfNotNilIfNil
            | Self::IfTrueIfFalse
            | Self::OnDo
            | Self::ValueValue
            | Self::FieldAtPut
            | Self::PerformWithArgs => 2,
            Self::ValueValueValue => 3,
        }
    }

    /// Classifies a [`MessageSelector`] as a well-known selector.
    ///
    /// This is the primary entry point. Both the selector's *kind* (unary vs
    /// keyword) and its *arity* must match the variant's expectations — a
    /// `MessageSelector::Binary("class")` or a `Keyword([KeywordPart("ifTrue:ifFalse:")])`
    /// (one part containing the whole flattened name) is not classified, even
    /// though the name matches, because the parser could never produce such a
    /// shape.
    ///
    /// Returns `None` for user-defined selectors and for shape/name mismatches.
    #[must_use]
    pub fn from_selector(selector: &MessageSelector) -> Option<Self> {
        let known = Self::from_name(&selector.name())?;
        let expected_arity = known.arity();
        let kind_ok = match (selector, expected_arity) {
            (MessageSelector::Unary(_), 0) => true,
            (MessageSelector::Keyword(_), n) if n > 0 => true,
            _ => false,
        };
        if kind_ok && selector.arity() == expected_arity {
            Some(known)
        } else {
            None
        }
    }
}

impl MessageSelector {
    /// Whether the compiler answers every send of this selector itself, without
    /// asking the receiver, so that a class's own method of that name would
    /// never be used: `yourself`, `class`, `hash`, `respondsTo:`, the nil tests
    /// and the four equality operators.
    ///
    /// `actor_reference_selectors_drift` compares this with what codegen does,
    /// and through its fixture with the runtime's lists.
    #[must_use]
    pub fn is_answered_by_compiler(&self) -> bool {
        is_name_answered_by_compiler(&self.name())
    }

    /// Whether the compiler answers a send of this selector to an instance
    /// itself, but asks a class: `error:`, which raises at the send unless a
    /// class defines it (`Result error: #x`). An instance's own method would
    /// never be used (BT-7410).
    ///
    /// Pinned to what codegen does and to the runtime's list as
    /// [`Self::is_answered_by_compiler`] is.
    #[must_use]
    pub fn is_answered_by_compiler_for_instances(&self) -> bool {
        matches!(self.well_known(), Some(WellKnownSelector::Error))
    }
}

/// [`MessageSelector::is_answered_by_compiler`] of a selector known by its name,
/// such as the one in `x perform: #class`.
#[must_use]
pub fn is_name_answered_by_compiler(selector: &str) -> bool {
    selector == "yourself"
        || crate::source_analysis::is_equality_operator(selector)
        || WellKnownSelector::from_name(selector)
            .is_some_and(WellKnownSelector::is_answered_by_compiler)
}

/// Returns `true` if a block-literal argument at `arg_index` for
/// `selector` forms a *nested loop/fold shape* that
/// `beamtalk-codegen`'s `block_arg_for_selector`/`nested_loop_or_fold_body`
/// (`core_erlang/control_flow/mod.rs`) recognizes for its own nested-mutation
/// detection — deliberately narrower than, and NOT derived
/// from, `beamtalk_core::state_threading_selectors::state_threaded_block_arg_indices`
/// (the canonical "which selectors thread which block-argument positions"
/// table, ADR 0118 §7): that broader table also covers
/// conditionals (`ifTrue:`/`ifNotNil:`/`and:`/`or:`/…) and exception
/// selectors (`on:do:`/`ensure:`), each of which has its own dedicated
/// `_with_mutations`/`_with_mutations`-style generator reached through a
/// different codegen path, never through `nested_loop_or_fold_body`'s
/// generic loop/fold walk — widening THIS function to match would change
/// what `nested_loop_or_fold_body` classifies as a nested loop/fold, which
/// is exactly the kind of codegen-shape change a decision-only refactor
/// must not make.
///
/// The `ifTrue:`/`ifFalse:`/`ifTrue:ifFalse:` entries exist here (despite
/// the caveat above) only because `block_arg_for_selector` excludes them
/// explicitly before ever consulting this table — see its doc comment.
/// Their own threading is dedicated codegen in
/// `value_type_codegen.rs`, not this lookup; conformance instead rests on
/// the existing runtime test corpus that exercises exactly this shape
/// (`stdlib/test/conditional_local_mutation_test.bt`,
/// `stdlib/test/value_type_mutation_matrix_test.bt`): if that codegen ever
/// regressed, those tests would fail independently of this table.
pub fn is_loop_or_fold_block_arg(selector: &str, arg_index: usize) -> bool {
    crate::construct_descriptors::descriptor_of(selector)
        .is_some_and(|row| row.nested_loop_or_fold_args.contains(&arg_index))
}

/// BT-4075: whether an `error:` send to `receiver` can be statically known to
/// be the `Object>>error:` raise, which never returns and runs no user code.
///
/// Only `self` (parentheses looked through, see [`super::Expression::is_self`]) or a
/// literal (`0 error: "boom"`) can be: any other
/// receiver may be a class object whose class side defines `error:`
/// (`Result class>>error:`, `Logger class>>error:`), and then `error:` is an
/// ordinary send that answers a value. This is the syntactic half of the rule,
/// and every consumer that needs to know whether `error:` returns starts from
/// it. Code generation refines it with the method context, since `self` in a
/// class method or a top-level REPL `self` may also be a class object
/// (`CoreErlangGenerator::error_signal_receiver_kind`).
///
/// `block_facts::operands_not_sequenced` does not ask: it stops at the operands
/// of every `error:` send, whatever the receiver
/// (`UnsequencedOperand::ErrorSend`). That over-approximation is safe, because
/// the `error:` lowering sequences its own operands for every receiver kind.
#[must_use]
pub fn is_error_signal_instance_receiver(receiver: &super::Expression) -> bool {
    receiver.is_self() || matches!(receiver, super::Expression::Literal(..))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ast::KeywordPart;
    use crate::span::Span;

    /// BT-5241: the runtime refuses exactly these selectors for a class object
    /// (`beamtalk_object_class:is_field_reflection_selector/1`); the two lists
    /// must agree. Read from the Erlang source, so an edit on either side fails
    /// here (architecture-principles § Duplication).
    #[test]
    fn field_reflection_selectors_match_runtime() {
        let erl =
            include_str!("../../../../runtime/apps/beamtalk_runtime/src/beamtalk_object_class.erl");
        let mut runtime: Vec<&str> = erl
            .lines()
            .filter_map(|l| {
                let rest = l.strip_prefix("is_field_reflection_selector('")?;
                let (sel, tail) = rest.split_once("') -> ")?;
                (tail == "true;").then_some(sel)
            })
            .collect();
        runtime.sort_unstable();
        let mut rust: Vec<&str> = ALL_VARIANTS
            .iter()
            .filter(|v| v.is_field_reflection())
            .map(|v| v.as_str())
            .collect();
        rust.sort_unstable();
        assert_eq!(rust, runtime);
        assert_eq!(rust.len(), 4);
    }

    /// All variants, used for exhaustive round-trip testing.
    const ALL_VARIANTS: &[WellKnownSelector] = &[
        WellKnownSelector::IsNil,
        WellKnownSelector::NotNil,
        WellKnownSelector::IfNil,
        WellKnownSelector::IfNotNil,
        WellKnownSelector::IfNilIfNotNil,
        WellKnownSelector::IfNotNilIfNil,
        WellKnownSelector::IsKindOf,
        WellKnownSelector::Class,
        WellKnownSelector::RespondsTo,
        WellKnownSelector::IfTrue,
        WellKnownSelector::IfFalse,
        WellKnownSelector::IfTrueIfFalse,
        WellKnownSelector::OnDo,
        WellKnownSelector::Value,
        WellKnownSelector::ValueColon,
        WellKnownSelector::ValueValue,
        WellKnownSelector::ValueValueValue,
        WellKnownSelector::IsOk,
        WellKnownSelector::IsError,
        WellKnownSelector::IsOkColon,
        WellKnownSelector::IsErrorColon,
        WellKnownSelector::WhileTrue,
        WellKnownSelector::WhileFalse,
        WellKnownSelector::Repeat,
        WellKnownSelector::Ensure,
        WellKnownSelector::Hash,
        WellKnownSelector::Error,
        WellKnownSelector::FieldAt,
        WellKnownSelector::FieldAtPut,
        WellKnownSelector::FieldNames,
        WellKnownSelector::HasField,
        WellKnownSelector::ClearField,
        WellKnownSelector::Perform,
        WellKnownSelector::PerformWithArgs,
        WellKnownSelector::WithTimeout,
        WellKnownSelector::At,
    ];

    #[test]
    fn round_trip_all_variants() {
        for &v in ALL_VARIANTS {
            let s = v.as_str();
            let parsed = WellKnownSelector::from_name(s);
            assert_eq!(parsed, Some(v), "round-trip failed for {s}");
        }
    }

    #[test]
    fn from_name_returns_none_for_unknown() {
        assert_eq!(WellKnownSelector::from_name("increment"), None);
        assert_eq!(WellKnownSelector::from_name("at:put:"), None);
        assert_eq!(WellKnownSelector::from_name(""), None);
        assert_eq!(WellKnownSelector::from_name("doSomething:"), None);
    }

    #[test]
    fn from_selector_unary() {
        let sel = MessageSelector::Unary("isNil".into());
        assert_eq!(
            WellKnownSelector::from_selector(&sel),
            Some(WellKnownSelector::IsNil)
        );

        let sel = MessageSelector::Unary("notNil".into());
        assert_eq!(
            WellKnownSelector::from_selector(&sel),
            Some(WellKnownSelector::NotNil)
        );

        let sel = MessageSelector::Unary("class".into());
        assert_eq!(
            WellKnownSelector::from_selector(&sel),
            Some(WellKnownSelector::Class)
        );

        let sel = MessageSelector::Unary("value".into());
        assert_eq!(
            WellKnownSelector::from_selector(&sel),
            Some(WellKnownSelector::Value)
        );

        let sel = MessageSelector::Unary("isOk".into());
        assert_eq!(
            WellKnownSelector::from_selector(&sel),
            Some(WellKnownSelector::IsOk)
        );

        let sel = MessageSelector::Unary("isError".into());
        assert_eq!(
            WellKnownSelector::from_selector(&sel),
            Some(WellKnownSelector::IsError)
        );
    }

    #[test]
    fn from_selector_keyword_single() {
        let span = Span::new(0, 1);

        let sel = MessageSelector::Keyword(vec![KeywordPart::new("ifTrue:", span)]);
        assert_eq!(
            WellKnownSelector::from_selector(&sel),
            Some(WellKnownSelector::IfTrue)
        );

        let sel = MessageSelector::Keyword(vec![KeywordPart::new("ifFalse:", span)]);
        assert_eq!(
            WellKnownSelector::from_selector(&sel),
            Some(WellKnownSelector::IfFalse)
        );

        let sel = MessageSelector::Keyword(vec![KeywordPart::new("isKindOf:", span)]);
        assert_eq!(
            WellKnownSelector::from_selector(&sel),
            Some(WellKnownSelector::IsKindOf)
        );

        let sel = MessageSelector::Keyword(vec![KeywordPart::new("respondsTo:", span)]);
        assert_eq!(
            WellKnownSelector::from_selector(&sel),
            Some(WellKnownSelector::RespondsTo)
        );

        let sel = MessageSelector::Keyword(vec![KeywordPart::new("value:", span)]);
        assert_eq!(
            WellKnownSelector::from_selector(&sel),
            Some(WellKnownSelector::ValueColon)
        );

        let sel = MessageSelector::Keyword(vec![KeywordPart::new("ifNil:", span)]);
        assert_eq!(
            WellKnownSelector::from_selector(&sel),
            Some(WellKnownSelector::IfNil)
        );

        let sel = MessageSelector::Keyword(vec![KeywordPart::new("ifNotNil:", span)]);
        assert_eq!(
            WellKnownSelector::from_selector(&sel),
            Some(WellKnownSelector::IfNotNil)
        );
    }

    #[test]
    fn from_selector_keyword_multi() {
        let span = Span::new(0, 1);

        let sel = MessageSelector::Keyword(vec![
            KeywordPart::new("ifTrue:", span),
            KeywordPart::new("ifFalse:", span),
        ]);
        assert_eq!(
            WellKnownSelector::from_selector(&sel),
            Some(WellKnownSelector::IfTrueIfFalse)
        );

        let sel = MessageSelector::Keyword(vec![
            KeywordPart::new("ifNil:", span),
            KeywordPart::new("ifNotNil:", span),
        ]);
        assert_eq!(
            WellKnownSelector::from_selector(&sel),
            Some(WellKnownSelector::IfNilIfNotNil)
        );

        let sel = MessageSelector::Keyword(vec![
            KeywordPart::new("ifNotNil:", span),
            KeywordPart::new("ifNil:", span),
        ]);
        assert_eq!(
            WellKnownSelector::from_selector(&sel),
            Some(WellKnownSelector::IfNotNilIfNil)
        );

        let sel = MessageSelector::Keyword(vec![
            KeywordPart::new("on:", span),
            KeywordPart::new("do:", span),
        ]);
        assert_eq!(
            WellKnownSelector::from_selector(&sel),
            Some(WellKnownSelector::OnDo)
        );

        let sel = MessageSelector::Keyword(vec![
            KeywordPart::new("value:", span),
            KeywordPart::new("value:", span),
        ]);
        assert_eq!(
            WellKnownSelector::from_selector(&sel),
            Some(WellKnownSelector::ValueValue)
        );

        let sel = MessageSelector::Keyword(vec![
            KeywordPart::new("value:", span),
            KeywordPart::new("value:", span),
            KeywordPart::new("value:", span),
        ]);
        assert_eq!(
            WellKnownSelector::from_selector(&sel),
            Some(WellKnownSelector::ValueValueValue)
        );
    }

    #[test]
    fn from_selector_binary_returns_none() {
        // Binary selectors (e.g., `+`, `=:=`) are never well-known selectors.
        let sel = MessageSelector::Binary("+".into());
        assert_eq!(WellKnownSelector::from_selector(&sel), None);

        let sel = MessageSelector::Binary("=:=".into());
        assert_eq!(WellKnownSelector::from_selector(&sel), None);
    }

    #[test]
    fn from_selector_rejects_keyword_arity_mismatches() {
        let span = Span::new(0, 1);

        // One part containing the whole flattened name — name matches a 2-arity
        // variant but the actual arity is 1. Parser would never produce this.
        let sel = MessageSelector::Keyword(vec![KeywordPart::new("ifTrue:ifFalse:", span)]);
        assert_eq!(WellKnownSelector::from_selector(&sel), None);

        let sel = MessageSelector::Keyword(vec![KeywordPart::new("ifNil:ifNotNil:", span)]);
        assert_eq!(WellKnownSelector::from_selector(&sel), None);

        let sel = MessageSelector::Keyword(vec![KeywordPart::new("on:do:", span)]);
        assert_eq!(WellKnownSelector::from_selector(&sel), None);

        let sel = MessageSelector::Keyword(vec![KeywordPart::new("value:value:", span)]);
        assert_eq!(WellKnownSelector::from_selector(&sel), None);
    }

    #[test]
    fn from_selector_rejects_kind_name_mismatches() {
        // A binary selector whose name happens to match a unary well-known name
        // (e.g., constructed by hand bypassing the parser) must not classify.
        let sel = MessageSelector::Binary("class".into());
        assert_eq!(WellKnownSelector::from_selector(&sel), None);

        // A unary selector whose name matches a keyword well-known name.
        let sel = MessageSelector::Unary("ifTrue:".into());
        assert_eq!(WellKnownSelector::from_selector(&sel), None);

        // A keyword selector whose flattened name matches a unary well-known name.
        let sel = MessageSelector::Keyword(vec![KeywordPart::new("class", Span::new(0, 1))]);
        assert_eq!(WellKnownSelector::from_selector(&sel), None);
    }

    #[test]
    fn from_selector_unknown_keyword_returns_none() {
        let span = Span::new(0, 1);

        let sel = MessageSelector::Keyword(vec![
            KeywordPart::new("at:", span),
            KeywordPart::new("put:", span),
        ]);
        assert_eq!(WellKnownSelector::from_selector(&sel), None);
    }

    #[test]
    fn from_selector_unknown_unary_returns_none() {
        let sel = MessageSelector::Unary("increment".into());
        assert_eq!(WellKnownSelector::from_selector(&sel), None);

        let sel = MessageSelector::Unary("size".into());
        assert_eq!(WellKnownSelector::from_selector(&sel), None);
    }

    #[test]
    fn arity_boundaries_value_selectors() {
        // `value` (unary, arity 0) is distinct from `value:` (keyword, arity 1)
        let unary = MessageSelector::Unary("value".into());
        let keyword_1 = MessageSelector::Keyword(vec![KeywordPart::new("value:", Span::new(0, 1))]);
        let keyword_2 = MessageSelector::Keyword(vec![
            KeywordPart::new("value:", Span::new(0, 1)),
            KeywordPart::new("value:", Span::new(0, 1)),
        ]);
        let keyword_3 = MessageSelector::Keyword(vec![
            KeywordPart::new("value:", Span::new(0, 1)),
            KeywordPart::new("value:", Span::new(0, 1)),
            KeywordPart::new("value:", Span::new(0, 1)),
        ]);

        assert_eq!(
            WellKnownSelector::from_selector(&unary),
            Some(WellKnownSelector::Value)
        );
        assert_eq!(
            WellKnownSelector::from_selector(&keyword_1),
            Some(WellKnownSelector::ValueColon)
        );
        assert_eq!(
            WellKnownSelector::from_selector(&keyword_2),
            Some(WellKnownSelector::ValueValue)
        );
        assert_eq!(
            WellKnownSelector::from_selector(&keyword_3),
            Some(WellKnownSelector::ValueValueValue)
        );

        // Four `value:` parts is NOT a well-known selector
        let keyword_4 = MessageSelector::Keyword(vec![
            KeywordPart::new("value:", Span::new(0, 1)),
            KeywordPart::new("value:", Span::new(0, 1)),
            KeywordPart::new("value:", Span::new(0, 1)),
            KeywordPart::new("value:", Span::new(0, 1)),
        ]);
        assert_eq!(WellKnownSelector::from_selector(&keyword_4), None);
    }

    #[test]
    fn from_selector_block_loops_and_cleanup() {
        let span = Span::new(0, 1);

        let sel = MessageSelector::Unary("repeat".into());
        assert_eq!(
            WellKnownSelector::from_selector(&sel),
            Some(WellKnownSelector::Repeat)
        );

        let sel = MessageSelector::Keyword(vec![KeywordPart::new("whileTrue:", span)]);
        assert_eq!(
            WellKnownSelector::from_selector(&sel),
            Some(WellKnownSelector::WhileTrue)
        );

        let sel = MessageSelector::Keyword(vec![KeywordPart::new("whileFalse:", span)]);
        assert_eq!(
            WellKnownSelector::from_selector(&sel),
            Some(WellKnownSelector::WhileFalse)
        );

        let sel = MessageSelector::Keyword(vec![KeywordPart::new("ensure:", span)]);
        assert_eq!(
            WellKnownSelector::from_selector(&sel),
            Some(WellKnownSelector::Ensure)
        );
    }

    #[test]
    fn from_selector_object_universal_and_reflection() {
        let span = Span::new(0, 1);

        let sel = MessageSelector::Unary("hash".into());
        assert_eq!(
            WellKnownSelector::from_selector(&sel),
            Some(WellKnownSelector::Hash)
        );

        let sel = MessageSelector::Keyword(vec![KeywordPart::new("error:", span)]);
        assert_eq!(
            WellKnownSelector::from_selector(&sel),
            Some(WellKnownSelector::Error)
        );

        let sel = MessageSelector::Keyword(vec![KeywordPart::new("fieldAt:", span)]);
        assert_eq!(
            WellKnownSelector::from_selector(&sel),
            Some(WellKnownSelector::FieldAt)
        );

        let sel = MessageSelector::Keyword(vec![
            KeywordPart::new("fieldAt:", span),
            KeywordPart::new("put:", span),
        ]);
        assert_eq!(
            WellKnownSelector::from_selector(&sel),
            Some(WellKnownSelector::FieldAtPut)
        );

        let sel = MessageSelector::Unary("fieldNames".into());
        assert_eq!(
            WellKnownSelector::from_selector(&sel),
            Some(WellKnownSelector::FieldNames)
        );
    }

    #[test]
    fn from_selector_perform_variants() {
        let span = Span::new(0, 1);

        let sel = MessageSelector::Keyword(vec![KeywordPart::new("perform:", span)]);
        assert_eq!(
            WellKnownSelector::from_selector(&sel),
            Some(WellKnownSelector::Perform)
        );

        let sel = MessageSelector::Keyword(vec![
            KeywordPart::new("perform:", span),
            KeywordPart::new("withArguments:", span),
        ]);
        assert_eq!(
            WellKnownSelector::from_selector(&sel),
            Some(WellKnownSelector::PerformWithArgs)
        );

        // ADR 0153 (BT-5155): `performLocally:withArguments:` was removed;
        // it is an ordinary selector now.
        let sel = MessageSelector::Keyword(vec![
            KeywordPart::new("performLocally:", span),
            KeywordPart::new("withArguments:", span),
        ]);
        assert_eq!(WellKnownSelector::from_selector(&sel), None);

        // Flattened single-part forms must NOT classify (parser would not produce these).
        let sel = MessageSelector::Keyword(vec![KeywordPart::new("perform:withArguments:", span)]);
        assert_eq!(WellKnownSelector::from_selector(&sel), None);

        let sel = MessageSelector::Keyword(vec![KeywordPart::new("fieldAt:put:", span)]);
        assert_eq!(WellKnownSelector::from_selector(&sel), None);
    }

    #[test]
    fn message_selector_well_known_accessor() {
        // Verify the `MessageSelector::well_known()` convenience method works
        let sel = MessageSelector::Unary("isNil".into());
        assert_eq!(sel.well_known(), Some(WellKnownSelector::IsNil));

        let sel = MessageSelector::Keyword(vec![
            KeywordPart::new("ifTrue:", Span::new(0, 1)),
            KeywordPart::new("ifFalse:", Span::new(0, 1)),
        ]);
        assert_eq!(sel.well_known(), Some(WellKnownSelector::IfTrueIfFalse));

        let sel = MessageSelector::Unary("customMethod".into());
        assert_eq!(sel.well_known(), None);
    }
}

/// Which members of the constructor-selector family a call site accepts.
///
/// The family is `spawn`, `spawnWith:`, `new` and `new:`. Sites
/// differ on purpose in which of them count, so each membership is a named
/// variant here rather than a hand-typed `matches!` at the site.
#[derive(Debug, Clone, Copy, Eq, PartialEq)]
pub enum ConstructorSelectors {
    /// `spawn`, `spawnWith:`, `new`, `new:`: the selectors that instantiate a
    /// class (the abstract-instantiation check), and whose result on a class
    /// or metatype receiver is an instance of that class (ADR 0083).
    Instantiation,
    /// `spawn`, `spawnWith:`: actor instantiation only.
    ActorSpawn,
    /// `new`, `new:`: what the runtime answers for a concrete class that
    /// declares neither.
    Implicit,
}

impl ConstructorSelectors {
    /// Whether `selector` is a member of this set.
    #[must_use]
    pub fn contains(self, selector: &str) -> bool {
        match self {
            Self::Instantiation => matches!(selector, "spawn" | "spawnWith:" | "new" | "new:"),
            Self::ActorSpawn => matches!(selector, "spawn" | "spawnWith:"),
            Self::Implicit => matches!(selector, "new" | "new:"),
        }
    }
}

#[cfg(test)]
mod constructor_selectors_tests {
    use super::ConstructorSelectors::{ActorSpawn, Implicit, Instantiation};

    #[test]
    fn memberships() {
        for s in ["spawn", "spawnWith:", "new", "new:"] {
            assert!(Instantiation.contains(s), "{s}");
        }
        assert!(!Instantiation.contains("supervise"));
        assert!(ActorSpawn.contains("spawn") && ActorSpawn.contains("spawnWith:"));
        assert!(!ActorSpawn.contains("new"));
        assert!(Implicit.contains("new") && Implicit.contains("new:"));
        assert!(!Implicit.contains("spawn"));
        // An intrinsic name, not a selector (BT-7046).
        assert!(!Instantiation.contains("basicNew") && !Implicit.contains("basicNew"));
    }
}
