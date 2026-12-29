// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Well-known class names used throughout the type checker.
//!
//! Centralises the fixed set of class-name string literals that the type checker,
//! narrowing rules, and type resolver compare against. Using an enum instead of
//! ad-hoc string comparisons eliminates typo risks (e.g., `"undefined_object"`
//! silently under-narrowing) and makes it trivial to add new well-known classes:
//! just add a variant and its string mapping.
//!
//! **DDD Context:** Semantic Analysis
//!
//! `Nil` and `UndefinedObject` are kept as distinct variants below because
//! some code paths and BEAM metadata produce `"Nil"` instead of the
//! canonical `"UndefinedObject"`; both must be treated as the nil type.

/// A class name that the type checker recognises and dispatches on.
///
/// Adding a new well-known class is a two-step change:
/// 1. Add the variant here.
/// 2. Add the `&'static str` mapping in [`as_str`](Self::as_str).
///
/// All call sites that match on the enum automatically get exhaustiveness
/// checking — no string grep required.
#[derive(Debug, Clone, Copy, Eq, PartialEq, Hash)]
pub(crate) enum WellKnownClass {
    /// The canonical nil class — `UndefinedObject`.
    UndefinedObject,
    /// Legacy alias for nil. Some code paths and BEAM metadata
    /// produce `"Nil"` instead of `"UndefinedObject"`; both must be treated
    /// as the nil type.
    Nil,
    /// Block (closure) type — parameterised as `Block(P1, ..., Pn, R)`.
    Block,
    /// Positional tuple type — `Tuple(T1, ..., Tn)` for any `n >= 0`
    /// (variadic, not a fixed type-param list; BT-2254, ADR 0136, BT-4220).
    Tuple,
    /// Linked list type — `List(T)` (BT-5301: list patterns type from it).
    List,
    /// Indexed array type — `Array(T)` (BT-5843: a positional destructure
    /// reads it, a tuple or cons pattern does not).
    Array,
    /// Integer literal type.
    Integer,
    /// String literal type.
    String,
    /// Boolean type.
    Boolean,
    /// Bottom type name (used in annotation resolution).
    Never,
    /// Root of the class hierarchy.
    Object,
    /// Generic result type — `Result(T, E)`.
    Result,
    /// Proxy type for Erlang module references (`Erlang lists` etc.).
    ErlangModule,
    /// Top type / unknown — used as a fallback display name.
    Dynamic,
    /// Root of the value-class hierarchy (`Value subclass:`).
    Value,
    /// Root of the actor hierarchy.
    Actor,
    /// Root of the static supervisor hierarchy.
    Supervisor,
    /// The handle of a message sent later (ADR 0172).
    Timer,
    /// Why a watched actor has ended (ADR 0172 §3).
    ExitReason,
    /// The handle of a message whose answer comes later (ADR 0172 §4).
    PendingCall,
    /// An Erlang process, which is no actor reference.
    Pid,
}

impl WellKnownClass {
    /// Returns the canonical string representation of this class name.
    #[must_use]
    pub(crate) fn as_str(self) -> &'static str {
        match self {
            Self::UndefinedObject => "UndefinedObject",
            Self::Nil => "Nil",
            Self::Block => "Block",
            Self::Tuple => "Tuple",
            Self::List => "List",
            Self::Array => "Array",
            Self::Integer => "Integer",
            Self::String => "String",
            Self::Boolean => "Boolean",
            Self::Never => "Never",
            Self::Object => "Object",
            Self::Result => "Result",
            Self::ErlangModule => "ErlangModule",
            Self::Dynamic => "Dynamic",
            Self::Value => "Value",
            Self::Actor => "Actor",
            Self::Supervisor => "Supervisor",
            Self::Timer => "Timer",
            Self::ExitReason => "ExitReason",
            Self::PendingCall => "PendingCall",
            Self::Pid => "Pid",
        }
    }

    /// Whether `name` is this well-known class's name: the comparison form of
    /// [`Self::as_str`], for sites that hold a bare class-name string.
    #[must_use]
    pub(crate) fn is(self, name: &str) -> bool {
        self.as_str() == name
    }

    /// Attempts to match a string against well-known class names.
    ///
    /// Returns `None` for user-defined class names (e.g., `"Counter"`,
    /// `"MyActor"`).
    #[must_use]
    pub(crate) fn from_str(s: &str) -> Option<Self> {
        match s {
            "UndefinedObject" => Some(Self::UndefinedObject),
            "Nil" => Some(Self::Nil),
            "Block" => Some(Self::Block),
            "Tuple" => Some(Self::Tuple),
            "List" => Some(Self::List),
            "Array" => Some(Self::Array),
            "Integer" => Some(Self::Integer),
            "String" => Some(Self::String),
            "Boolean" => Some(Self::Boolean),
            "Never" => Some(Self::Never),
            "Object" => Some(Self::Object),
            "Result" => Some(Self::Result),
            "ErlangModule" => Some(Self::ErlangModule),
            "Dynamic" => Some(Self::Dynamic),
            "Value" => Some(Self::Value),
            "Actor" => Some(Self::Actor),
            "Supervisor" => Some(Self::Supervisor),
            "Timer" => Some(Self::Timer),
            "ExitReason" => Some(Self::ExitReason),
            "PendingCall" => Some(Self::PendingCall),
            "Pid" => Some(Self::Pid),
            _ => None,
        }
    }

    /// Returns `true` if this class represents the nil type.
    ///
    /// Both `UndefinedObject` (canonical) and `Nil` (legacy alias)
    /// are considered nil classes. This replaces the fragile pattern:
    /// ```text
    /// class_name.as_str() == "UndefinedObject" || class_name.as_str() == "Nil"
    /// ```
    #[must_use]
    pub(crate) fn is_nil_class(self) -> bool {
        matches!(self, Self::UndefinedObject | Self::Nil)
    }

    /// Returns `true` if this class takes a *variadic* positional type-argument
    /// list rather than a fixed, declared type-param list — `Block(P1, …, R)`
    /// and `Tuple(T1, …, Tn)`. Such classes declare no `type_params`, so the
    /// generic-arity check must not reject their type arguments.
    #[must_use]
    pub(crate) fn has_variadic_type_args(self) -> bool {
        matches!(self, Self::Block | Self::Tuple)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn round_trip_all_variants() {
        let variants = [
            WellKnownClass::UndefinedObject,
            WellKnownClass::Nil,
            WellKnownClass::Block,
            WellKnownClass::Tuple,
            WellKnownClass::List,
            WellKnownClass::Array,
            WellKnownClass::Integer,
            WellKnownClass::String,
            WellKnownClass::Boolean,
            WellKnownClass::Never,
            WellKnownClass::Object,
            WellKnownClass::Result,
            WellKnownClass::ErlangModule,
            WellKnownClass::Dynamic,
            WellKnownClass::Value,
            WellKnownClass::Actor,
            WellKnownClass::Supervisor,
        ];
        for v in variants {
            let s = v.as_str();
            let parsed = WellKnownClass::from_str(s);
            assert_eq!(parsed, Some(v), "round-trip failed for {s}");
        }
    }

    #[test]
    fn from_str_returns_none_for_unknown() {
        assert_eq!(WellKnownClass::from_str("Counter"), None);
        assert_eq!(WellKnownClass::from_str("MyActor"), None);
        assert_eq!(WellKnownClass::from_str(""), None);
    }

    #[test]
    fn is_nil_class_matches_both_spellings() {
        assert!(WellKnownClass::UndefinedObject.is_nil_class());
        assert!(WellKnownClass::Nil.is_nil_class());
        assert!(!WellKnownClass::Block.is_nil_class());
        assert!(!WellKnownClass::Integer.is_nil_class());
        assert!(!WellKnownClass::Dynamic.is_nil_class());
    }
}
