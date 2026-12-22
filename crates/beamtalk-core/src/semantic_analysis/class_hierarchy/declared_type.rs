// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! A span-free, structured representation of a declared type.
//!
//! **DDD Context:** Semantic Analysis — Value Object
//!
//! [`MethodInfo::return_type`](super::MethodInfo::return_type) and
//! `param_types` store this type directly, rather than the flattened
//! `EcoString` (see [`crate::ast::TypeAnnotation::type_name`]) a hand-rolled
//! consumer-side parser would otherwise have to re-derive structure from.
//! Every call site resolves a `DeclaredType` directly via
//! [`resolve_declared_type`](crate::semantic_analysis::type_checker::type_resolver::resolve_declared_type).
//! `DeclaredType` gives that structure a proper value type: a span-free
//! mirror of [`TypeAnnotation`] that can be built directly from an AST
//! annotation ([`From<&TypeAnnotation>`](#impl-From<%26TypeAnnotation>-for-DeclaredType)),
//! parsed back out of a stored string ([`DeclaredType::parse`] — still used
//! for legacy artifacts and a handful of string-keyed helpers not worth
//! restructuring), or partially recovered from an already-resolved
//! [`InferredType`] ([`DeclaredType::from_inferred`]).
//!
//! Lives in the `class_hierarchy` layer (not `type_checker`) because
//! `MethodInfo` — the field this type is stored in — lives here, and
//! `type_checker` already depends downward on `class_hierarchy`, never the
//! reverse.

use std::fmt;

use ecow::EcoString;

use crate::ast::{Identifier, TypeAnnotation};
use crate::semantic_analysis::type_checker::InferredType;
use crate::source_analysis::Span;

/// A span-free, structured type signature — the value-object counterpart to
/// [`TypeAnnotation`], with every [`crate::source_analysis::Span`] and
/// [`crate::ast::Identifier`] stripped down to a bare [`EcoString`].
///
/// Mirrors every `TypeAnnotation` variant. See the module docs for how a
/// value is produced (`From<&TypeAnnotation>`, [`DeclaredType::parse`],
/// [`DeclaredType::from_inferred`]) and displayed ([`Display`](fmt::Display),
/// byte-identical to [`TypeAnnotation::type_name`]).
#[derive(Debug, Clone, PartialEq, Eq)]
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
pub enum DeclaredType {
    /// A simple named type (e.g., `Integer`, `String`, `Counter`). Also the
    /// degrade-to fallback for any string [`DeclaredType::parse`] cannot
    /// otherwise make sense of — see that method's doc.
    Simple(EcoString),
    /// A union type (e.g., `Integer | String`).
    Union(Vec<DeclaredType>),
    /// A singleton/literal type (e.g., `#north`, stored without the `#`).
    Singleton(EcoString),
    /// A generic type (e.g., `Collection(Integer)`, `Result(T, E)`).
    Generic {
        /// The base type name.
        base: EcoString,
        /// Type parameters.
        parameters: Vec<DeclaredType>,
    },
    /// A difference/negation type (e.g., `Symbol \ #foo`) — ADR 0102 §1.
    Difference {
        /// The base type being narrowed.
        base: Box<DeclaredType>,
        /// The type removed from `base`.
        excluded: Box<DeclaredType>,
    },
    /// An intersection type (e.g., `Collection(Object) & Comparable`) — ADR
    /// 0068 §Protocol Composition, ADR 0102 §1/§3.
    Intersection {
        /// The left-hand operand.
        left: Box<DeclaredType>,
        /// The right-hand operand.
        right: Box<DeclaredType>,
    },
    /// The `Self` return type.
    SelfType,
    /// The `Self class` metatype.
    SelfClass,
    /// `Self(T1, …, Tn)`: the receiver's class with the declaring class's
    /// type parameters replaced, positionally, by the arguments. Only valid
    /// as the whole of a method's return type.
    SelfApplied(Vec<DeclaredType>),
    /// The `<ClassName> class` metatype, carrying the named class.
    ClassOf(EcoString),
    /// A map-shape type (ADR 0147): `#{#name => String, ?#age => Integer, ...}`.
    ///
    /// Fields keep their source order (it drives display); the resolved
    /// [`InferredType::Shape`] compares them order-independently.
    Shape {
        /// The named fields, in source order.
        fields: Vec<DeclaredShapeField>,
        /// `true` when the shape ends in `...` (other keys may be present).
        open: bool,
    },
}

/// One `[?]#key => Type` entry of a [`DeclaredType::Shape`] — the span-free
/// mirror of [`crate::ast::ShapeField`].
#[derive(Debug, Clone, PartialEq, Eq)]
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
pub struct DeclaredShapeField {
    /// The symbol key name, without the leading `#`.
    pub key: EcoString,
    /// The value type.
    pub value: DeclaredType,
    /// `true` for `?#key => T` (the key may be absent).
    pub optional: bool,
}

impl DeclaredType {
    /// Parse a legacy flattened type-signature string into a structured
    /// `DeclaredType`.
    ///
    /// [`MethodInfo::return_type`](super::MethodInfo::return_type) /
    /// `param_types` and `ClassHierarchy::state_field_type` are structured
    /// `DeclaredType`s directly — built via `DeclaredType::from(&TypeAnnotation)`
    /// at the AST boundary, never stringified and reparsed. This parser
    /// instead serves the boundaries that still only have a flat string in
    /// hand: a compiled `.beam` artifact's ETF metadata
    /// (`beamtalk-compiler-port`'s `term_to_declared_type`), and a handful of
    /// string-keyed helpers elsewhere in the type checker not worth
    /// restructuring (documented at their own call sites).
    ///
    /// Grammar: split on top-level `|` (respecting parenthesis nesting) for
    /// unions, then
    /// `Base(Arg1, Arg2)` for generics (args themselves split on top-level
    /// `,`, respecting nesting), with `#name` recognised as a
    /// [`DeclaredType::Singleton`]. This is **parse only** — no keyword
    /// resolution: `Never`, `Dynamic`, `nil`, `true`, `false` all come back
    /// as plain `Simple`/`Singleton` names, exactly as written. That
    /// normalisation is the resolver's job, not the parser's (see
    /// `resolve_declared_type` in `type_resolver`).
    ///
    /// The self-type shapes rendered flat by [`TypeAnnotation::type_name`]
    /// (and by codegen's `MetaTypeRepr::Atom` fallback for method-signature
    /// metadata) are recognised structurally: bare `Self` →
    /// [`DeclaredType::SelfType`], `Self class` → [`DeclaredType::SelfClass`],
    /// `Self(T1, …)` → [`DeclaredType::SelfApplied`], and `<Name> class` (identifier followed by the single word `class`) →
    /// [`DeclaredType::ClassOf`]. This keeps a `-> Self` return type that
    /// crosses a string boundary (ETF compiler-port metadata, extension-method
    /// type info) behaving like its AST-built counterpart instead of decaying
    /// to an opaque nominal name.
    ///
    /// `\` (difference) and `&` (intersection) bind tighter than `|`, share
    /// one tier and are left-associative, exactly as in the parser
    /// (`parse_difference_type`); grouping parentheses are transparent and a
    /// grouped union is spliced into the enclosing one. So
    /// `parse(t.to_string()) == t` for every canonical `t` (no union
    /// directly inside a union), which a property test pins.
    ///
    /// Never panics. Text this grammar cannot read — malformed/unbalanced
    /// input (e.g. `"Array(Integer"`, no closing paren), a chain mixing `&`
    /// and `\` without parentheses, or an operator with an empty operand
    /// (`"& A"`, `"A && B"`; each a parse error in source too) — degrades to
    /// an opaque `Simple(whole_string)`, never to an operand named `""`.
    #[must_use]
    pub fn parse(s: &str) -> DeclaredType {
        let trimmed = s.trim();

        // Split on top-level `|` first (respecting parens), matching
        // `resolve_type_string`'s union-first ordering.
        let union_parts = union_members(trimmed);
        if union_parts.len() > 1 {
            // A grouped union member — `(A | B) | C` — is spliced into the
            // enclosing union, as the parser does, so the value is canonical.
            let mut members = Vec::new();
            for part in union_parts {
                match DeclaredType::parse(part) {
                    DeclaredType::Union(inner) => members.extend(inner),
                    other => members.push(other),
                }
            }
            return DeclaredType::Union(members);
        }

        // Difference / intersection: `A \ B`, `A & B`. Same tier as the
        // parser's `parse_difference_type`: tighter than `|`, one
        // left-associative chain per operator. A chain mixing the two
        // operators without grouping is a parse error there, so it is
        // unreadable here too (opaque `Simple`, below).
        let and_parts = intersection_parts(trimmed);
        let diff_parts = difference_parts(trimmed);
        // An empty operand (`& A`, `A && B`) is a parse error there too: opaque.
        let has_empty_operand = |parts: &[&str]| parts.iter().any(|p| p.trim().is_empty());
        if (and_parts.len() > 1 && has_empty_operand(&and_parts))
            || (diff_parts.len() > 1 && has_empty_operand(&diff_parts))
        {
            return DeclaredType::Simple(trimmed.into());
        }
        match (and_parts.len() > 1, diff_parts.len() > 1) {
            (true, false) => {
                return Self::fold_chain(and_parts, |left, right| DeclaredType::Intersection {
                    left: Box::new(left),
                    right: Box::new(right),
                });
            }
            (false, true) => {
                return Self::fold_chain(diff_parts, |base, excluded| DeclaredType::Difference {
                    base: Box::new(base),
                    excluded: Box::new(excluded),
                });
            }
            (true, true) => return DeclaredType::Simple(trimmed.into()),
            (false, false) => {}
        }

        // Grouping parentheses are transparent, as in the parser: `(A | B)`
        // is the union. Reached only when no operator is at the top level.
        if let Some(inner) = strip_grouping_parens(trimmed) {
            return DeclaredType::parse(inner);
        }

        // Map shape: `#{#a => T, ?#b => U, ...}` (ADR 0147). Checked before
        // the generic split so a `(` inside a field's value type is never
        // mistaken for the head of a generic.
        if trimmed.starts_with("#{") {
            return Self::parse_shape(trimmed)
                .unwrap_or_else(|| DeclaredType::Simple(trimmed.into()));
        }

        // Generic: `Base(Arg1, Arg2)`, nesting-aware. `split_generic_base`
        // only knows about the first top-level `(` — it has no notion of
        // what a valid class/generic base name looks like, so it will
        // happily hand back a "base" like `"A &"` for malformed input such as
        // `"A & (B | C"`. Reject any base that isn't a
        // bare identifier before committing to `Generic` — anything else
        // falls through to the opaque `Simple` fallback below, which is what
        // this grammar promises for constructs it can't parse.
        let (base_str, args) = split_generic_base(trimmed);
        if let Some(inner) = args {
            let base_trimmed = base_str.trim();
            if base_trimmed == "Self" {
                return DeclaredType::SelfApplied(
                    split_top_level(inner, ',')
                        .into_iter()
                        .map(DeclaredType::parse)
                        .collect(),
                );
            }
            if !base_trimmed.is_empty()
                && base_trimmed
                    .chars()
                    .all(|c| c.is_alphanumeric() || c == '_')
            {
                let parameters = split_top_level(inner, ',')
                    .into_iter()
                    .map(DeclaredType::parse)
                    .collect();
                return DeclaredType::Generic {
                    base: base_trimmed.into(),
                    parameters,
                };
            }
        }

        // Singleton: `#name`.
        if let Some(rest) = trimmed
            .strip_prefix('#')
            .filter(|_| is_symbol_singleton_name(trimmed))
            && !rest.is_empty()
        {
            return DeclaredType::Singleton(rest.into());
        }

        // Self-type shapes rendered flat by `TypeAnnotation::type_name` /
        // codegen's `MetaTypeRepr::Atom` fallback. `Self class` must win
        // over the generic `<Name> class` suffix strip below, or it would
        // come back as `ClassOf("Self")`.
        if trimmed == "Self" {
            return DeclaredType::SelfType;
        }
        if trimmed == "Self class" {
            return DeclaredType::SelfClass;
        }
        if let Some(base) = trimmed.strip_suffix(" class")
            && !base.is_empty()
            && base.chars().all(|c| c.is_alphanumeric() || c == '_')
        {
            return DeclaredType::ClassOf(base.into());
        }

        // Fallback: opaque nominal name, for malformed input.
        DeclaredType::Simple(trimmed.into())
    }

    /// Left-associative fold of the operands of one `&`/`\` chain.
    fn fold_chain(
        parts: Vec<&str>,
        combine: impl Fn(DeclaredType, DeclaredType) -> DeclaredType,
    ) -> DeclaredType {
        let mut operands = parts.into_iter().map(DeclaredType::parse);
        let first = operands
            .next()
            .unwrap_or_else(|| DeclaredType::Simple("".into()));
        operands.fold(first, combine)
    }

    /// Parses the string form of a map shape (ADR 0147) — the inverse of the
    /// shape arm of [`fmt::Display`]. `None` for anything malformed (the
    /// caller degrades to an opaque `Simple`, as for every other
    /// unparseable string).
    ///
    /// Field splitting uses the shared brace-aware [`split_top_level`], so
    /// nested shapes and generic arguments are never split internally. A
    /// quoted key containing a delimiter (`#'a,b'`) is not representable in
    /// the string form and degrades to opaque.
    fn parse_shape(s: &str) -> Option<DeclaredType> {
        let inner = s.strip_prefix("#{")?.strip_suffix('}')?;
        let mut fields: Vec<DeclaredShapeField> = Vec::new();
        let mut open = false;
        for part in split_top_level(inner, ',') {
            if open {
                // `...` must be the last entry.
                return None;
            }
            if part == "..." {
                open = true;
                continue;
            }
            let (optional, rest) = match part.strip_prefix('?') {
                Some(rest) => (true, rest.trim_start()),
                None => (false, part),
            };
            let (key_text, value_text) = rest.split_once("=>")?;
            let key_text = key_text.trim();
            let key = match key_text.strip_prefix("#'") {
                Some(quoted) => quoted.strip_suffix('\'')?,
                None => key_text.strip_prefix('#')?,
            };
            if key.is_empty() || fields.iter().any(|f| f.key == key) {
                return None;
            }
            fields.push(DeclaredShapeField {
                key: key.into(),
                value: DeclaredType::parse(value_text),
                optional,
            });
        }
        Some(DeclaredType::Shape { fields, open })
    }

    /// Partially convert an already-resolved [`InferredType`] back into a
    /// `DeclaredType`, for writeback-style call sites that only have an
    /// `InferredType` in hand.
    ///
    /// Matches the current writeback filter in
    /// [`ClassHierarchy::apply_inferred_return_types`](super::ClassHierarchy::apply_inferred_return_types)
    /// (only `Known` and `Never` are ever written back today):
    /// - [`InferredType::Known`] → [`DeclaredType::Simple`] (no type args) or
    ///   [`DeclaredType::Generic`] (with type args, converted via
    ///   [`Self::from_inferred_nested`]; `None` if any argument is
    ///   unconvertible).
    /// - [`InferredType::Never`] → `Simple("Never")`.
    /// - [`InferredType::Union`] → `Union` of converted members (also via
    ///   `from_inferred_nested`), `None` if any member is unconvertible.
    /// - Everything else (`Dynamic`, `Meta`, `Negation`, `Intersection`) →
    ///   `None` — these don't have a single canonical declared-type spelling
    ///   the writeback path should commit to. Note the top-level/nested
    ///   asymmetry for `Dynamic`: a bare `Dynamic` return is *not* written
    ///   back (only `Known`/`Never` are), but a `Dynamic` nested inside a
    ///   `Known`/`Union` converts to `Simple("Dynamic")` so
    ///   partially-inferred generics like `List(Dynamic)` still write back —
    ///   matching the `display_name()` string path, which renders exactly
    ///   `"List(Dynamic)"`. Lossy cases that remain: a nested
    ///   `Meta`/`Negation`/`Intersection` still aborts the whole conversion.
    #[must_use]
    pub fn from_inferred(ty: &InferredType) -> Option<DeclaredType> {
        match ty {
            InferredType::Known {
                class_name,
                type_args,
                ..
            } if type_args.is_empty() => Some(DeclaredType::Simple(class_name.clone())),
            InferredType::Known {
                class_name,
                type_args,
                ..
            } => {
                let parameters = type_args
                    .iter()
                    .map(DeclaredType::from_inferred_nested)
                    .collect::<Option<Vec<_>>>()?;
                Some(DeclaredType::Generic {
                    base: class_name.clone(),
                    parameters,
                })
            }
            InferredType::Never => Some(DeclaredType::Simple("Never".into())),
            InferredType::Union { members, .. } => {
                let converted = members
                    .iter()
                    .map(DeclaredType::from_inferred_nested)
                    .collect::<Option<Vec<_>>>()?;
                Some(DeclaredType::Union(converted))
            }
            _ => None,
        }
    }

    /// [`Self::from_inferred`] for *nested* positions (generic type args,
    /// union members), where `Dynamic` additionally converts to
    /// `Simple("Dynamic")` — the resolver normalises that name back to
    /// `Dynamic`, so the round-trip is faithful. Kept out of `from_inferred`
    /// itself so a bare top-level `Dynamic` return type still skips
    /// writeback entirely (see its doc).
    fn from_inferred_nested(ty: &InferredType) -> Option<DeclaredType> {
        match ty {
            InferredType::Dynamic(_) => Some(DeclaredType::Simple("Dynamic".into())),
            other => DeclaredType::from_inferred(other),
        }
    }

    /// The operands of an intersection (`A & B & C`), flattened; any other
    /// type is its own single operand. A value of an intersection type is a
    /// value of each operand, so a per-operand check applies to each.
    #[must_use]
    pub fn intersection_operands(&self) -> Vec<&DeclaredType> {
        match self {
            DeclaredType::Intersection { left, right } => {
                let mut operands = left.intersection_operands();
                operands.extend(right.intersection_operands());
                operands
            }
            other => vec![other],
        }
    }

    /// The class (or protocol) a plain or generic reference names:
    /// `Dictionary` for `Dictionary(K, V)`, `Integer` for `Integer`. `None`
    /// for every other form (union, singleton, shape, set operator).
    #[must_use]
    pub fn base_name(&self) -> Option<&EcoString> {
        match self {
            DeclaredType::Simple(name) => Some(name),
            DeclaredType::Generic { base, .. } => Some(base),
            _ => None,
        }
    }

    /// Compact constructor for [`DeclaredType::Simple`] — takes anything
    /// convertible to an [`EcoString`] so call sites can write
    /// `DeclaredType::simple("Integer")` instead of
    /// `DeclaredType::Simple("Integer".into())`.
    #[must_use]
    pub fn simple(name: impl Into<EcoString>) -> DeclaredType {
        DeclaredType::Simple(name.into())
    }

    /// Compact constructor for [`DeclaredType::Singleton`] (stored without
    /// the leading `#`, matching the variant's own convention).
    #[must_use]
    pub fn singleton(name: impl Into<EcoString>) -> DeclaredType {
        DeclaredType::Singleton(name.into())
    }

    /// Compact constructor for [`DeclaredType::Generic`].
    #[must_use]
    pub fn generic(base: impl Into<EcoString>, parameters: Vec<DeclaredType>) -> DeclaredType {
        DeclaredType::Generic {
            base: base.into(),
            parameters,
        }
    }

    /// Compact constructor for [`DeclaredType::Union`].
    #[must_use]
    pub fn union(members: Vec<DeclaredType>) -> DeclaredType {
        DeclaredType::Union(members)
    }

    /// Compact constructor for a [`DeclaredShapeField`].
    #[must_use]
    pub fn shape_field(
        key: impl Into<EcoString>,
        value: DeclaredType,
        optional: bool,
    ) -> DeclaredShapeField {
        DeclaredShapeField {
            key: key.into(),
            value,
            optional,
        }
    }

    /// Compact constructor for [`DeclaredType::Shape`].
    #[must_use]
    pub fn shape(fields: Vec<DeclaredShapeField>, open: bool) -> DeclaredType {
        DeclaredType::Shape { fields, open }
    }

    /// This type with every map shape (ADR 0147), at any depth, replaced by
    /// the bare `Dictionary` it erases to at runtime.
    ///
    /// For the flat, atom-valued encodings that cannot carry a shape's field
    /// list — class metadata (a shape lists every key, so its text can exceed
    /// Erlang's 255-byte atom limit). The checker never erases: it resolves
    /// the structured [`DeclaredType::Shape`]. Metadata therefore does not
    /// preserve a shape across a compiled-artifact boundary (the reader gets
    /// `Dictionary`); carrying it needs a structured metadata encoding.
    #[must_use]
    pub fn erase_shapes(&self) -> DeclaredType {
        match self {
            Self::Shape { .. } => Self::Simple("Dictionary".into()),
            Self::Simple(_)
            | Self::Singleton(_)
            | Self::SelfType
            | Self::SelfClass
            | Self::ClassOf(_) => self.clone(),
            Self::Union(members) => Self::Union(members.iter().map(Self::erase_shapes).collect()),
            Self::SelfApplied(arguments) => {
                Self::SelfApplied(arguments.iter().map(Self::erase_shapes).collect())
            }
            Self::Generic { base, parameters } => Self::Generic {
                base: base.clone(),
                parameters: parameters.iter().map(Self::erase_shapes).collect(),
            },
            Self::Difference { base, excluded } => Self::Difference {
                base: Box::new(base.erase_shapes()),
                excluded: Box::new(excluded.erase_shapes()),
            },
            Self::Intersection { left, right } => Self::Intersection {
                left: Box::new(left.erase_shapes()),
                right: Box::new(right.erase_shapes()),
            },
        }
    }

    /// Replaces every bare [`Simple`](Self::Simple) name bound in `bindings`
    /// with its bound type, simultaneously: a bound type is never itself
    /// rewritten, so a replacement that happens to mention a bound name is
    /// not captured (ADR 0164 §4, §5: a type alias's parameters on its
    /// declared right-hand side). A generic base and a singleton are not type
    /// positions a parameter can stand in.
    ///
    /// A bound name's metaclass (`T class`) becomes the bound class's
    /// metaclass when the binding is a plain class name (`Integer class`),
    /// and `Dynamic` otherwise: the metaclass of `Dynamic` or of a union is
    /// no single class, and leaving `T class` would name the metaclass of a
    /// class `T` that does not exist.
    #[must_use]
    pub fn substitute(&self, bindings: &[(EcoString, DeclaredType)]) -> DeclaredType {
        if bindings.is_empty() {
            return self.clone();
        }
        match self {
            Self::Simple(name) => bindings
                .iter()
                .find(|(bound, _)| bound == name)
                .map_or_else(|| self.clone(), |(_, ty)| ty.clone()),
            Self::ClassOf(name) => match bindings.iter().find(|(bound, _)| bound == name) {
                None => self.clone(),
                Some((_, Self::Simple(class))) if class != "Dynamic" => {
                    Self::ClassOf(class.clone())
                }
                Some(_) => Self::simple("Dynamic"),
            },
            Self::Singleton(_) | Self::SelfType | Self::SelfClass => self.clone(),
            Self::Union(members) => {
                Self::Union(members.iter().map(|m| m.substitute(bindings)).collect())
            }
            Self::SelfApplied(arguments) => {
                Self::SelfApplied(arguments.iter().map(|a| a.substitute(bindings)).collect())
            }
            Self::Generic { base, parameters } => Self::Generic {
                base: base.clone(),
                parameters: parameters.iter().map(|p| p.substitute(bindings)).collect(),
            },
            Self::Difference { base, excluded } => Self::Difference {
                base: Box::new(base.substitute(bindings)),
                excluded: Box::new(excluded.substitute(bindings)),
            },
            Self::Intersection { left, right } => Self::Intersection {
                left: Box::new(left.substitute(bindings)),
                right: Box::new(right.substitute(bindings)),
            },
            Self::Shape { fields, open } => Self::Shape {
                fields: fields
                    .iter()
                    .map(|f| DeclaredShapeField {
                        key: f.key.clone(),
                        value: f.value.substitute(bindings),
                        optional: f.optional,
                    })
                    .collect(),
                open: *open,
            },
        }
    }

    /// `true` when any bare name anywhere inside this type (a `Simple`
    /// name or a generic base) is one of `names` — e.g. a class's or
    /// protocol's own type parameters, which a caller without a substitution
    /// context must not judge nominally (BT-4175).
    #[must_use]
    pub fn mentions_any(&self, names: &[EcoString]) -> bool {
        if names.is_empty() {
            return false;
        }
        match self {
            Self::Simple(name) => names.contains(name),
            Self::Generic { base, parameters } => {
                names.contains(base) || parameters.iter().any(|p| p.mentions_any(names))
            }
            Self::Union(members) | Self::SelfApplied(members) => {
                members.iter().any(|m| m.mentions_any(names))
            }
            Self::Difference { base, excluded } => {
                base.mentions_any(names) || excluded.mentions_any(names)
            }
            Self::Intersection { left, right } => {
                left.mentions_any(names) || right.mentions_any(names)
            }
            Self::Shape { fields, .. } => fields.iter().any(|f| f.value.mentions_any(names)),
            Self::Singleton(_) | Self::SelfType | Self::SelfClass | Self::ClassOf(_) => false,
        }
    }

    /// Rebuilds a [`TypeAnnotation`] from this value, every node carrying
    /// `span` — the inverse of [`From<&TypeAnnotation>`] up to spans, which a
    /// span-free `DeclaredType` no longer has. Used where a rewritten type must
    /// go back into an AST (BT-4707).
    #[must_use]
    pub fn to_annotation(&self, span: Span) -> TypeAnnotation {
        match self {
            Self::Simple(name) => TypeAnnotation::Simple(Identifier::new(name.clone(), span)),
            Self::Union(members) => TypeAnnotation::union(
                members.iter().map(|m| m.to_annotation(span)).collect(),
                span,
            ),
            Self::Singleton(name) => TypeAnnotation::singleton(name.clone(), span),
            Self::Generic { base, parameters } => TypeAnnotation::generic(
                Identifier::new(base.clone(), span),
                parameters.iter().map(|p| p.to_annotation(span)).collect(),
                span,
            ),
            Self::Difference { base, excluded } => TypeAnnotation::difference(
                base.to_annotation(span),
                excluded.to_annotation(span),
                span,
            ),
            Self::Intersection { left, right } => TypeAnnotation::intersection(
                left.to_annotation(span),
                right.to_annotation(span),
                span,
            ),
            Self::SelfType => TypeAnnotation::SelfType { span },
            Self::SelfClass => TypeAnnotation::SelfClass { span },
            Self::SelfApplied(arguments) => TypeAnnotation::SelfApplied {
                arguments: arguments.iter().map(|a| a.to_annotation(span)).collect(),
                span,
            },
            Self::ClassOf(name) => TypeAnnotation::ClassOf {
                class_name: Identifier::new(name.clone(), span),
                span,
            },
            Self::Shape { fields, open } => TypeAnnotation::Shape {
                fields: fields
                    .iter()
                    .map(|f| crate::ast::ShapeField {
                        key: f.key.clone(),
                        key_span: span,
                        value: f.value.to_annotation(span),
                        optional: f.optional,
                        span,
                    })
                    .collect(),
                open: *open,
                span,
            },
        }
    }
}

/// Renders via [`TypeAnnotation::type_name`] (the single renderer) by
/// rebuilding a span-free annotation with [`DeclaredType::to_annotation`], so
/// the two cannot drift. Parity with the `Document`-based
/// `unparse::unparse_type_annotation_display` is enforced by the
/// `assert_display_parity` fixture tests below.
impl fmt::Display for DeclaredType {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.to_annotation(Span::default()).type_name())
    }
}

impl From<&TypeAnnotation> for DeclaredType {
    /// Span-strip conversion: every `TypeAnnotation` variant maps to its
    /// `DeclaredType` counterpart 1:1, dropping spans and unwrapping
    /// `Identifier`s down to their bare `EcoString` name.
    fn from(ann: &TypeAnnotation) -> Self {
        match ann {
            TypeAnnotation::Simple(id) => DeclaredType::Simple(id.name.clone()),
            TypeAnnotation::Union { types, .. } => {
                DeclaredType::Union(types.iter().map(DeclaredType::from).collect())
            }
            TypeAnnotation::Singleton { name, .. } => DeclaredType::Singleton(name.clone()),
            TypeAnnotation::Generic {
                base, parameters, ..
            } => DeclaredType::Generic {
                base: base.name.clone(),
                parameters: parameters.iter().map(DeclaredType::from).collect(),
            },
            TypeAnnotation::Difference { base, excluded, .. } => DeclaredType::Difference {
                base: Box::new(DeclaredType::from(base.as_ref())),
                excluded: Box::new(DeclaredType::from(excluded.as_ref())),
            },
            TypeAnnotation::Intersection { left, right, .. } => DeclaredType::Intersection {
                left: Box::new(DeclaredType::from(left.as_ref())),
                right: Box::new(DeclaredType::from(right.as_ref())),
            },
            TypeAnnotation::SelfType { .. } => DeclaredType::SelfType,
            TypeAnnotation::SelfClass { .. } => DeclaredType::SelfClass,
            TypeAnnotation::SelfApplied { arguments, .. } => {
                DeclaredType::SelfApplied(arguments.iter().map(DeclaredType::from).collect())
            }
            TypeAnnotation::ClassOf { class_name, .. } => {
                DeclaredType::ClassOf(class_name.name.clone())
            }
            TypeAnnotation::Shape { fields, open, .. } => DeclaredType::Shape {
                fields: fields
                    .iter()
                    .map(|f| DeclaredShapeField {
                        key: f.key.clone(),
                        value: DeclaredType::from(&f.value),
                        optional: f.optional,
                    })
                    .collect(),
                open: *open,
            },
        }
    }
}

// ---- The type-text scanners: private to the one parser of type text ----

/// Split a type-string on `sep` while respecting `()` and `{}` nesting.
///
/// e.g. `split_top_level("Outer(Inner(A, B), C), D", ',')` returns
/// `["Outer(Inner(A, B), C)", "D"]`, not four pieces. Braces nest the same way,
/// so a map-shape member (ADR 0147) is never split internally:
/// `split_top_level("#{#a => Integer | String, #b => Float} | nil", '|')`
/// returns `["#{#a => Integer | String, #b => Float}", "nil"]`. Empty trailing
/// segments are dropped (so `split_top_level("", sep)` is `[]`), and each
/// segment is trimmed.
///
/// This is the single nesting-aware scanner behind every "split a stored
/// type-name string on some top-level separator" need in the type checker:
/// type-parameter lists (`,`), union members (`|`), and intersection members
/// (`&`).
///
/// **Unbalanced-delimiter behaviour:** a stray extra `)` or `}` clamps depth
/// at zero via `saturating_sub` rather than going negative. Depth is only
/// ever incremented by `(` and `{`, so once it reaches zero a further unmatched `)`
/// cannot make later separators look "more nested" than they are — the
/// scanner recovers immediately instead of requiring an equal number of
/// extra `(` to compensate. Prior copies of this scanner disagreed here
/// (plain `depth -= 1` vs `saturating_sub`); `saturating_sub` is the
/// deliberately-chosen canonical behaviour since it degrades gracefully on
/// malformed input instead of compounding the damage.
fn split_top_level(s: &str, sep: char) -> Vec<&str> {
    let mut result = Vec::new();
    let mut depth: u32 = 0;
    let mut start = 0;
    for (i, c) in s.char_indices() {
        match c {
            '(' | '{' => depth += 1,
            ')' | '}' => depth = depth.saturating_sub(1),
            c if c == sep && depth == 0 => {
                result.push(s[start..i].trim());
                start = i + 1;
            }
            _ => {}
        }
    }
    let last = s[start..].trim();
    if !last.is_empty() {
        result.push(last);
    }
    result
}

/// Splits a type string into its top-level union members (`A | B` → `[A, B]`).
///
/// The one place type strings are split on `|`; nesting-aware, so a `|` inside
/// a generic argument or map shape is not a member separator. A string with no
/// top-level `|` yields a single member.
fn union_members(s: &str) -> Vec<&str> {
    split_top_level(s, '|')
}

/// Splits a type string into its top-level intersection parts (`A & B` →
/// `[A, B]`). The one place type strings are split on `&`; see
/// [`union_members`].
fn intersection_parts(s: &str) -> Vec<&str> {
    split_top_level(s, '&')
}

/// Splits a type string into its top-level difference parts (`A \ B` →
/// `[A, B]`); see [`intersection_parts`].
fn difference_parts(s: &str) -> Vec<&str> {
    split_top_level(s, '\\')
}

/// The inside of a type string that is one parenthesised group `( … )` whose
/// opening paren closes at the very end; `None` otherwise (`(A) | (B)`,
/// `F(A)`, unbalanced). Grouping parens are transparent in the grammar.
fn strip_grouping_parens(s: &str) -> Option<&str> {
    let inner = s.strip_prefix('(')?.strip_suffix(')')?;
    let mut depth: u32 = 0;
    for c in inner.chars() {
        match c {
            '(' => depth += 1,
            ')' => depth = depth.checked_sub(1)?,
            _ => {}
        }
    }
    (depth == 0).then_some(inner)
}

/// Returns `true` if the type string names a symbol singleton (`#foo`).
///
/// `#{` opens a map-shape type (ADR 0147), not a singleton, so it answers
/// `false`. This is the one predicate behind every "is this type string a
/// singleton symbol" check in the type checker.
#[must_use]
fn is_symbol_singleton_name(name: &str) -> bool {
    name.starts_with('#') && !name.starts_with("#{")
}

/// Split a stored-string type name into `(base, args_slice)`.
///
/// Given `"Array(Integer)"` returns `("Array", Some("Integer"))`.
/// Given `"Result(Integer, Error)"` returns `("Result", Some("Integer, Error"))`.
/// Given `"Integer"` (no parentheses) returns `("Integer", None)`.
/// Given `"Array(Integer)extra"` (not terminated by `)`) falls back to
/// `("Array(Integer)extra", None)` — the caller should treat the string as an
/// opaque class name.
///
/// Private to [`DeclaredType::parse`], the one reader of type text (ADR 0161).
#[must_use]
fn split_generic_base(type_name: &str) -> (&str, Option<&str>) {
    match type_name.split_once('(') {
        Some((base, rest)) if rest.ends_with(')') => {
            let args = &rest[..rest.len() - 1];
            (base, Some(args))
        }
        _ => (type_name, None),
    }
}

#[cfg(test)]
mod tests {
    // ---- Scanner tests (moved with the scanners from `string_utils`) ----

    #[test]
    fn union_members_and_intersection_parts_split_top_level_only() {
        assert_eq!(
            union_members("Array(Integer | String) | Nil"),
            vec!["Array(Integer | String)", "Nil"]
        );
        assert_eq!(union_members("Integer"), vec!["Integer"]);
        assert_eq!(
            intersection_parts("Printable & Array(A & B)"),
            vec!["Printable", "Array(A & B)"]
        );
    }

    // ---- brace-aware splitting / singleton predicate ----

    #[test]
    fn split_top_level_union_ignores_pipe_inside_shape() {
        assert_eq!(
            split_top_level("#{#a => Integer | String, #b => Float} | nil", '|'),
            vec!["#{#a => Integer | String, #b => Float}", "nil"]
        );
    }

    #[test]
    fn split_top_level_generic_args_with_shapes() {
        assert_eq!(
            split_top_level("#{#a => Integer, #b => Float}, Result(#{#c => X}, E)", ','),
            vec!["#{#a => Integer, #b => Float}", "Result(#{#c => X}, E)"]
        );
    }

    #[test]
    fn split_top_level_nested_shapes() {
        assert_eq!(
            split_top_level("#{#a => #{#b => A | B, #c => C}} | #{#d => D}", '|'),
            vec!["#{#a => #{#b => A | B, #c => C}}", "#{#d => D}"]
        );
    }

    #[test]
    fn split_top_level_shape_in_generic_in_union() {
        assert_eq!(
            split_top_level("Array(#{#a => A | B}) | nil", '|'),
            vec!["Array(#{#a => A | B})", "nil"]
        );
    }

    #[test]
    fn split_top_level_stray_close_brace_recovers() {
        assert_eq!(split_top_level("A} | B", '|'), vec!["A}", "B"]);
    }

    #[test]
    fn symbol_singleton_name_predicate() {
        assert!(is_symbol_singleton_name("#ok"));
        assert!(!is_symbol_singleton_name("#{#a => Integer}"));
        assert!(!is_symbol_singleton_name("Symbol"));
        assert!(!is_symbol_singleton_name(""));
    }

    // ---- split_top_level ----

    #[test]
    fn split_top_level_comma_simple() {
        assert_eq!(split_top_level("T, E", ','), vec!["T", "E"]);
    }

    #[test]
    fn split_top_level_comma_single() {
        assert_eq!(split_top_level("Integer", ','), vec!["Integer"]);
    }

    #[test]
    fn split_top_level_comma_nested() {
        assert_eq!(
            split_top_level("GenResult(A, B), E", ','),
            vec!["GenResult(A, B)", "E"]
        );
    }

    #[test]
    fn split_top_level_comma_empty() {
        assert_eq!(split_top_level("", ','), Vec::<&str>::new());
    }

    #[test]
    fn split_top_level_comma_deeply_nested() {
        assert_eq!(
            split_top_level("Outer(Inner(A, B), C), D", ','),
            vec!["Outer(Inner(A, B), C)", "D"]
        );
    }

    #[test]
    fn split_top_level_pipe_simple() {
        assert_eq!(split_top_level("String | nil", '|'), vec!["String", "nil"]);
    }

    #[test]
    fn split_top_level_pipe_inside_parametric_not_split() {
        assert_eq!(
            split_top_level("Result(String | Integer, Error)", '|'),
            vec!["Result(String | Integer, Error)"]
        );
    }

    #[test]
    fn split_top_level_pipe_mixed() {
        assert_eq!(
            split_top_level("List(String) | nil", '|'),
            vec!["List(String)", "nil"]
        );
    }

    #[test]
    fn split_top_level_ampersand() {
        assert_eq!(
            split_top_level("Printable & Serializable", '&'),
            vec!["Printable", "Serializable"]
        );
    }

    /// A stray unmatched `)` clamps depth at zero (`saturating_sub`)
    /// rather than going negative — so the very next top-level separator is
    /// still recognised as top-level, instead of requiring a matching extra
    /// `(` to "recover" first.
    #[test]
    fn split_top_level_unbalanced_closing_paren_recovers_immediately() {
        assert_eq!(split_top_level("A), B", ','), vec!["A)", "B"]);
    }

    // ---- split_generic_base ----

    #[test]
    fn split_generic_base_plain_name() {
        assert_eq!(split_generic_base("Integer"), ("Integer", None));
    }

    #[test]
    fn split_generic_base_single_arg() {
        assert_eq!(
            split_generic_base("Array(Integer)"),
            ("Array", Some("Integer"))
        );
    }

    #[test]
    fn split_generic_base_multiple_args() {
        assert_eq!(
            split_generic_base("Result(Integer, Error)"),
            ("Result", Some("Integer, Error"))
        );
    }

    #[test]
    fn split_generic_base_unterminated_treats_as_opaque() {
        assert_eq!(split_generic_base("Array(Integer"), ("Array(Integer", None));
    }

    use super::*;

    use crate::source_analysis::Span;

    use crate::test_helpers::test_support::unit_span as span;

    use crate::test_helpers::test_support::unit_ident as ident;

    #[test]
    fn map_shape_string_is_not_a_singleton() {
        assert!(!matches!(
            DeclaredType::parse("#{#a => Integer}"),
            DeclaredType::Singleton(_)
        ));
        assert!(matches!(
            DeclaredType::parse("#ok"),
            DeclaredType::Singleton(_)
        ));
    }

    // ---- ADR 0147: map shapes ----

    #[test]
    fn shape_annotation_converts_to_a_structured_shape() {
        let ann = parse_return_type(
            "Object subclass: Foo\n  bar -> #{#a => Integer, ?#b => List(String), ...} => nil\n",
        );
        assert_eq!(
            DeclaredType::from(&ann),
            DeclaredType::shape(
                vec![
                    DeclaredType::shape_field("a", DeclaredType::simple("Integer"), false),
                    DeclaredType::shape_field(
                        "b",
                        DeclaredType::generic("List", vec![DeclaredType::simple("String")]),
                        true
                    ),
                ],
                true,
            )
        );
    }

    #[test]
    fn shape_display_matches_the_other_two_renderers() {
        for src in [
            "Object subclass: Foo\n  bar -> #{} => nil\n",
            "Object subclass: Foo\n  bar -> #{...} => nil\n",
            "Object subclass: Foo\n  bar -> #{#a => Integer} => nil\n",
            "Object subclass: Foo\n  bar -> #{#a => Integer, ?#b => String, ...} => nil\n",
            "Object subclass: Foo\n  bar -> #{#'first name' => String} => nil\n",
            "Object subclass: Foo\n  bar -> #{#p => #{#x => Integer, ?#y => Integer}} => nil\n",
            "Object subclass: Foo\n  bar -> Result(#{#a => Integer}, String) => nil\n",
            "Object subclass: Foo\n  bar -> #{#a => Integer | String} | Nil => nil\n",
        ] {
            assert_display_parity(src);
        }
    }

    #[test]
    fn shape_strings_round_trip_through_parse() {
        for s in [
            "#{}",
            "#{...}",
            "#{#a => Integer}",
            "#{#a => Integer, ?#b => String, ...}",
            "#{#'first name' => String}",
            "#{#p => #{#x => Integer, ?#y => Integer}}",
            "#{#a => Integer | String}",
            "#{#xs => List(#{#x => Integer}), ?#d => Dictionary(Symbol, Object)}",
            "Result(#{#a => Integer}, String)",
            "#{#a => Integer} | Nil",
            "#{#a => Integer} | #{#b => String}",
        ] {
            assert_round_trip(s);
        }
    }

    #[test]
    fn shape_string_parses_to_the_structured_form_the_annotation_gives() {
        let ann = parse_return_type(
            "Object subclass: Foo\n  bar -> #{#a => Integer, ?#b => #{#c => String}, ...} => nil\n",
        );
        let from_ann = DeclaredType::from(&ann);
        assert_eq!(DeclaredType::parse(&from_ann.to_string()), from_ann);
    }

    #[test]
    fn malformed_shape_strings_degrade_to_simple() {
        for s in [
            "#{#a => Integer",                // unterminated
            "#{#a Integer}",                  // no `=>`
            "#{a => Integer}",                // key is not a symbol
            "#{#a => Integer, #a => String}", // duplicate key
            "#{..., #a => Integer}",          // `...` not last
            "#{#a => Integer,, ...}",
        ] {
            let parsed = DeclaredType::parse(s);
            assert!(
                !matches!(parsed, DeclaredType::Shape { .. }),
                "{s:?} must not parse as a shape, got {parsed:?}"
            );
        }
    }

    #[test]
    fn erase_shapes_replaces_shapes_at_any_depth_with_dictionary() {
        let dt = DeclaredType::parse("List(#{#a => Integer}) | #{#b => #{#c => String}} | Nil");
        assert_eq!(
            dt.erase_shapes().to_string(),
            "List(Dictionary) | Dictionary | Nil"
        );
        // A shape-free type is returned unchanged.
        let plain = DeclaredType::parse("Result(Integer, String) | Nil");
        assert_eq!(plain.erase_shapes(), plain);
    }

    #[test]
    fn mentions_any_looks_inside_shape_fields() {
        let dt = DeclaredType::parse("#{#a => List(T)}");
        assert!(dt.mentions_any(&["T".into()]));
        assert!(!dt.mentions_any(&["U".into()]));
    }

    #[test]
    fn shape_to_annotation_round_trips_up_to_spans() {
        let dt = DeclaredType::parse("#{#a => Integer, ?#b => String, ...}");
        let ann = dt.to_annotation(Span::new(0, 1));
        assert_eq!(DeclaredType::from(&ann), dt);
    }

    // ---- parse ∘ to_string round-trips ----

    #[test]
    fn round_trip_simple() {
        assert_round_trip("Integer");
    }

    #[test]
    fn round_trip_generic_two_params() {
        assert_round_trip("Result(T, E)");
    }

    #[test]
    fn round_trip_nested_generic() {
        assert_round_trip("List(Result(Integer, String))");
    }

    #[test]
    fn round_trip_union() {
        assert_round_trip("String | UndefinedObject");
    }

    #[test]
    fn round_trip_union_with_singleton() {
        assert_round_trip("Integer | #infinity");
    }

    #[test]
    fn round_trip_bare_singleton() {
        assert_round_trip("#north");
    }

    #[test]
    fn round_trip_union_nested_in_generic() {
        // `Result(Integer | String, Error)` — union inside a generic
        // argument; the top-level split must not fire on the inner `|`.
        assert_round_trip("Result(Integer | String, Error)");
    }

    #[test]
    fn round_trip_union_of_generics() {
        assert_round_trip("List(Integer) | Dictionary(String, Integer)");
    }

    #[test]
    fn round_trip_difference_rendering() {
        let diff = DeclaredType::Difference {
            base: Box::new(DeclaredType::Simple("Symbol".into())),
            excluded: Box::new(DeclaredType::Singleton("foo".into())),
        };
        let text = diff.to_string();
        assert_eq!(text, "Symbol \\ #foo");
        // `parse` reads `\` (BT-6315): the structure and the text both
        // survive the trip.
        let reparsed = DeclaredType::parse(&text);
        assert_eq!(reparsed, diff);
        assert_eq!(reparsed.to_string(), text);
    }

    fn assert_round_trip(s: &str) {
        let parsed = DeclaredType::parse(s);
        assert_eq!(
            parsed.to_string(),
            s,
            "round-trip mismatch for {s:?}: parsed as {parsed:?}"
        );
    }

    // ---- parse: malformed input never panics, degrades to Simple ----

    #[test]
    fn parse_unterminated_generic_degrades_to_simple() {
        let result = DeclaredType::parse("Array(Integer");
        assert_eq!(result, DeclaredType::Simple("Array(Integer".into()));
    }

    #[test]
    fn parse_intersection_with_parenthesised_union_operand() {
        // `split_generic_base` finds the first top-level `(` with no
        // awareness of `&`/`\`; the operators are split off first, so this is
        // the intersection, not a generic whose base is `"A &"`.
        let dt = DeclaredType::Intersection {
            left: Box::new(DeclaredType::simple("A")),
            right: Box::new(DeclaredType::Union(vec![
                DeclaredType::simple("B"),
                DeclaredType::simple("C"),
            ])),
        };
        let text = dt.to_string();
        assert_eq!(text, "A & (B | C)");
        assert_eq!(DeclaredType::parse(&text), dt);
    }

    #[test]
    fn parse_difference_with_parenthesised_union_operand() {
        let dt = DeclaredType::Difference {
            base: Box::new(DeclaredType::simple("A")),
            excluded: Box::new(DeclaredType::Union(vec![
                DeclaredType::simple("B"),
                DeclaredType::simple("C"),
            ])),
        };
        let text = dt.to_string();
        assert_eq!(text, "A \\ (B | C)");
        assert_eq!(DeclaredType::parse(&text), dt);
    }

    #[test]
    fn parse_chains_are_left_associative_and_precedence_matches_the_parser() {
        let s = DeclaredType::simple;
        let and = |l, r| DeclaredType::Intersection {
            left: Box::new(l),
            right: Box::new(r),
        };
        let diff = |b, e| DeclaredType::Difference {
            base: Box::new(b),
            excluded: Box::new(e),
        };
        assert_eq!(
            DeclaredType::parse("A & B & C"),
            and(and(s("A"), s("B")), s("C"))
        );
        assert_eq!(
            DeclaredType::parse("A & (B & C)"),
            and(s("A"), and(s("B"), s("C")))
        );
        assert_eq!(
            DeclaredType::parse("Symbol \\ #a \\ #b"),
            diff(
                diff(s("Symbol"), DeclaredType::singleton("a")),
                DeclaredType::singleton("b")
            )
        );
        // `&`/`\` bind tighter than `|`.
        assert_eq!(
            DeclaredType::parse("A & B | C"),
            DeclaredType::Union(vec![and(s("A"), s("B")), s("C")])
        );
        // Generic operands are not mistaken for one generic.
        assert_eq!(
            DeclaredType::parse("F(A) & G(B)"),
            and(
                DeclaredType::generic("F", vec![s("A")]),
                DeclaredType::generic("G", vec![s("B")])
            )
        );
        // A grouped union is spliced into the enclosing union.
        assert_eq!(
            DeclaredType::parse("(A | B) | C"),
            DeclaredType::Union(vec![s("A"), s("B"), s("C")])
        );
    }

    #[test]
    fn parse_mixed_operator_chain_is_unreadable_not_guessed() {
        // A parse error in source (ADR 0102 §3), so opaque here.
        for text in ["A & B \\ C", "A \\ B & C"] {
            assert_eq!(DeclaredType::parse(text), DeclaredType::Simple(text.into()));
        }
        // Parenthesised, it is readable.
        assert!(matches!(
            DeclaredType::parse("(A & B) \\ C"),
            DeclaredType::Difference { .. }
        ));
    }

    #[test]
    fn parse_empty_operand_is_unreadable_not_an_empty_class() {
        // An operator with nothing on one side is a parse error in source, so
        // it is unreadable here: the whole text stays one opaque `Simple`,
        // whichever side is missing, never an operand named `""`.
        for text in ["& A", "A &", "A && B", "\\ A", "A \\", "A \\ \\ B"] {
            assert_eq!(
                DeclaredType::parse(text),
                DeclaredType::Simple(text.into()),
                "{text:?}"
            );
        }
        // A well-formed chain is unaffected.
        assert!(matches!(
            DeclaredType::parse("A & B & C"),
            DeclaredType::Intersection { .. }
        ));
    }

    #[test]
    fn parse_empty_string_degrades_to_simple_empty() {
        let result = DeclaredType::parse("");
        assert_eq!(result, DeclaredType::Simple("".into()));
    }

    #[test]
    fn parse_bare_hash_degrades_to_simple() {
        // `#` alone has no singleton name to strip — falls back to Simple("#").
        let result = DeclaredType::parse("#");
        assert_eq!(result, DeclaredType::Simple("#".into()));
    }

    // ---- parse: self-type shapes come back structurally ----

    #[test]
    fn parse_bare_self_returns_self_type() {
        let result = DeclaredType::parse("Self");
        assert_eq!(result, DeclaredType::SelfType);
        assert_eq!(result.to_string(), "Self");
    }

    #[test]
    fn parse_self_class_returns_self_class() {
        // Must win over the `<Name> class` suffix rule — `ClassOf("Self")`
        // would be wrong.
        let result = DeclaredType::parse("Self class");
        assert_eq!(result, DeclaredType::SelfClass);
        assert_eq!(result.to_string(), "Self class");
    }

    #[test]
    fn parse_class_of_returns_class_of() {
        let result = DeclaredType::parse("Actor class");
        assert_eq!(result, DeclaredType::ClassOf("Actor".into()));
        assert_eq!(result.to_string(), "Actor class");
    }

    #[test]
    fn parse_self_inside_union_and_generic() {
        // Leaf recognition composes with the union/generic grammar.
        assert_eq!(
            DeclaredType::parse("Self | Nil"),
            DeclaredType::union(vec![DeclaredType::SelfType, DeclaredType::simple("Nil")])
        );
        assert_eq!(
            DeclaredType::parse("Result(Self, Error)"),
            DeclaredType::generic(
                "Result",
                vec![DeclaredType::SelfType, DeclaredType::simple("Error")]
            )
        );
    }

    #[test]
    fn parse_non_identifier_class_suffix_degrades_to_simple() {
        // The base before ` class` must be a bare identifier — anything else
        // (spaces, operators) keeps the whole string as an opaque Simple.
        let result = DeclaredType::parse("A | B class");
        assert_eq!(
            result,
            DeclaredType::union(vec![
                DeclaredType::simple("A"),
                DeclaredType::ClassOf("B".into())
            ])
        );
        let opaque = DeclaredType::parse("not a name class");
        assert_eq!(opaque, DeclaredType::Simple("not a name class".into()));
    }

    #[test]
    fn to_annotation_round_trips_every_variant() {
        for src in [
            "Integer",
            "Integer | String",
            "#north",
            "Result(Integer, List(String))",
            "Symbol \\ #foo",
            "Collection(Object) & Comparable",
            "Self",
            "Self class",
            "Actor class | Nil",
        ] {
            let declared = DeclaredType::parse(src);
            if matches!(&declared, DeclaredType::Simple(n) if n.contains(['\\', '&'])) {
                continue; // `parse` cannot read `\`/`&`; covered via the AST below.
            }
            let ann = declared.to_annotation(Span::new(3, 9));
            assert_eq!(ann.span(), Span::new(3, 9));
            assert_eq!(DeclaredType::from(&ann), declared, "{src}");
        }
        let ann = parse_return_type(
            "Object subclass: Foo\n  bar -> (Symbol \\ #foo) & Comparable => 1\n",
        );
        let declared = DeclaredType::from(&ann);
        assert_eq!(
            DeclaredType::from(&declared.to_annotation(Span::new(0, 1))),
            declared
        );
    }

    // ---- Display parity with TypeAnnotation::type_name() ----

    /// Parses `src` (a full class definition with one method) and returns
    /// that method's return-type annotation.
    fn parse_return_type(src: &str) -> TypeAnnotation {
        let tokens = crate::source_analysis::lex_with_eof(src);
        let (module, diags) = crate::source_analysis::parse(tokens);
        let errors: Vec<_> = diags
            .iter()
            .filter(|d| d.severity == crate::source_analysis::Severity::Error)
            .collect();
        assert!(errors.is_empty(), "parse failed for {src:?}: {errors:?}");
        module.classes[0].methods[0]
            .return_type
            .clone()
            .unwrap_or_else(|| panic!("no return type annotation parsed from {src:?}"))
    }

    /// Enforces the "byte-identical, keep in sync by hand" claim this
    /// module's own doc comments make about `DeclaredType::Display` vs
    /// `TypeAnnotation::type_name` — and additionally against the third
    /// independent renderer, `unparse::unparse_type_annotation_display`
    /// (per this repo's "No duplicate implementations" rule, a "keep in
    /// sync" comment needs an enforcing test, not just a comment).
    ///
    /// All three are legitimately separate *implementations* — they operate
    /// on different types (`TypeAnnotation` carries spans/`Identifier`s;
    /// `DeclaredType` is a span-free structural mirror parsed back out of a
    /// stored string; `unparse_type_annotation_display` builds a `Document`
    /// through the same pretty-printer used for full source unparsing) — so
    /// collapsing them into one function isn't a safe mechanical change.
    /// What they share is a rendering *contract* (same text for the same
    /// type), which this test pins directly instead of trusting the doc
    /// comment.
    fn assert_display_parity(src: &str) {
        let ann = parse_return_type(src);
        let declared = DeclaredType::from(&ann);
        let expected = ann.type_name();
        assert_eq!(
            declared.to_string(),
            expected,
            "DeclaredType::Display parity mismatch for {src:?}"
        );
        assert_eq!(
            crate::unparse::unparse_type_annotation_display(&ann),
            expected,
            "unparse_type_annotation_display parity mismatch for {src:?}"
        );
    }

    #[test]
    fn display_parity_simple() {
        assert_display_parity("Object subclass: Foo\n  bar -> Integer => 1\n");
    }

    #[test]
    fn display_parity_generic() {
        assert_display_parity("Object subclass: Foo\n  bar -> Result(Integer, String) => 1\n");
    }

    #[test]
    fn display_parity_union() {
        assert_display_parity("Object subclass: Foo\n  bar -> Integer | String => 1\n");
    }

    #[test]
    fn display_parity_singleton_union() {
        assert_display_parity("Object subclass: Foo\n  bar -> Integer | #infinity => 1\n");
    }

    #[test]
    fn display_parity_union_with_false() {
        assert_display_parity("Object subclass: Foo\n  bar -> Integer | False => 1\n");
    }

    #[test]
    fn display_parity_difference() {
        assert_display_parity("Object subclass: Foo\n  bar -> Symbol \\ #foo => 1\n");
    }

    #[test]
    fn display_parity_intersection() {
        assert_display_parity(
            "Protocol define: Comparable\n\nObject subclass: Foo\n  bar -> Foo & Comparable => self\n",
        );
    }

    #[test]
    fn display_parity_self_type() {
        assert_display_parity("Object subclass: Foo\n  bar -> Self => self\n");
    }

    #[test]
    fn display_parity_self_class() {
        assert_display_parity("Object subclass: Foo\n  class -> Self class => self class\n");
    }

    #[test]
    fn display_parity_class_of() {
        assert_display_parity("Object subclass: Foo\n  actorClass -> Foo class => self class\n");
    }

    #[test]
    fn display_parity_nested_generic() {
        assert_display_parity(
            "Object subclass: Foo\n  bar -> List(Result(Integer, String)) => 1\n",
        );
    }

    // ---- From<&TypeAnnotation> structural conversion ----

    #[test]
    fn from_type_annotation_simple() {
        let ann = TypeAnnotation::Simple(ident("Integer"));
        assert_eq!(
            DeclaredType::from(&ann),
            DeclaredType::Simple("Integer".into())
        );
    }

    #[test]
    fn from_type_annotation_singleton_strips_hash() {
        let ann = TypeAnnotation::Singleton {
            name: "north".into(),
            span: span(),
        };
        assert_eq!(
            DeclaredType::from(&ann),
            DeclaredType::Singleton("north".into())
        );
    }

    #[test]
    fn from_type_annotation_generic_preserves_structure() {
        let ann = TypeAnnotation::Generic {
            base: ident("Result"),
            parameters: vec![
                TypeAnnotation::Simple(ident("Integer")),
                TypeAnnotation::Simple(ident("String")),
            ],
            span: span(),
        };
        assert_eq!(
            DeclaredType::from(&ann),
            DeclaredType::Generic {
                base: "Result".into(),
                parameters: vec![
                    DeclaredType::Simple("Integer".into()),
                    DeclaredType::Simple("String".into()),
                ],
            }
        );
    }

    #[test]
    fn from_type_annotation_self_variants() {
        assert_eq!(
            DeclaredType::from(&TypeAnnotation::SelfType { span: span() }),
            DeclaredType::SelfType
        );
        assert_eq!(
            DeclaredType::from(&TypeAnnotation::SelfClass { span: span() }),
            DeclaredType::SelfClass
        );
        assert_eq!(
            DeclaredType::from(&TypeAnnotation::ClassOf {
                class_name: ident("Actor"),
                span: span(),
            }),
            DeclaredType::ClassOf("Actor".into())
        );
    }

    // ---- from_inferred ----

    #[test]
    fn from_inferred_known_no_args() {
        let ty = InferredType::known("Integer");
        assert_eq!(
            DeclaredType::from_inferred(&ty),
            Some(DeclaredType::Simple("Integer".into()))
        );
    }

    #[test]
    fn from_inferred_known_with_args() {
        use crate::semantic_analysis::type_checker::TypeProvenance;
        let ty = InferredType::Known {
            class_name: "List".into(),
            type_args: vec![InferredType::known("String")],
            provenance: TypeProvenance::Inferred(span()),
        };
        assert_eq!(
            DeclaredType::from_inferred(&ty),
            Some(DeclaredType::Generic {
                base: "List".into(),
                parameters: vec![DeclaredType::Simple("String".into())],
            })
        );
    }

    #[test]
    fn from_inferred_never() {
        assert_eq!(
            DeclaredType::from_inferred(&InferredType::Never),
            Some(DeclaredType::Simple("Never".into()))
        );
    }

    #[test]
    fn from_inferred_union_of_convertible_members() {
        use crate::semantic_analysis::type_checker::TypeProvenance;
        let ty = InferredType::Union {
            members: vec![InferredType::known("Integer"), InferredType::Never],
            provenance: TypeProvenance::Inferred(span()),
        };
        let result = DeclaredType::from_inferred(&ty).expect("expected Some");
        let DeclaredType::Union(members) = result else {
            panic!("expected Union");
        };
        assert_eq!(members.len(), 2);
        assert!(members.contains(&DeclaredType::Simple("Integer".into())));
        assert!(members.contains(&DeclaredType::Simple("Never".into())));
    }

    #[test]
    fn from_inferred_dynamic_and_meta_are_none() {
        use crate::semantic_analysis::type_checker::{DynamicReason, TypeProvenance};
        assert_eq!(
            DeclaredType::from_inferred(&InferredType::Dynamic(DynamicReason::Unknown)),
            None
        );
        assert_eq!(
            DeclaredType::from_inferred(&InferredType::Meta {
                class_name: "Foo".into(),
                provenance: TypeProvenance::Inferred(span()),
            }),
            None
        );
    }

    #[test]
    fn from_inferred_nested_dynamic_arg_writes_back_as_dynamic_name() {
        // `List(Dynamic)` must still write back — matching what the
        // `display_name()` string path always produced, `"List(Dynamic)"`;
        // skipping the whole conversion would be a precision regression. The
        // nested `Dynamic` becomes `Simple("Dynamic")`, which the resolver
        // normalises back to the real `Dynamic` variant.
        use crate::semantic_analysis::type_checker::{DynamicReason, TypeProvenance};
        let ty = InferredType::Known {
            class_name: "List".into(),
            type_args: vec![InferredType::Dynamic(DynamicReason::Unknown)],
            provenance: TypeProvenance::Inferred(span()),
        };
        assert_eq!(
            DeclaredType::from_inferred(&ty),
            Some(DeclaredType::Generic {
                base: "List".into(),
                parameters: vec![DeclaredType::Simple("Dynamic".into())],
            })
        );
    }

    #[test]
    fn from_inferred_deeply_nested_dynamic_arg() {
        use crate::semantic_analysis::type_checker::{DynamicReason, TypeProvenance};
        let inner = InferredType::Known {
            class_name: "List".into(),
            type_args: vec![InferredType::Dynamic(DynamicReason::Unknown)],
            provenance: TypeProvenance::Inferred(span()),
        };
        let ty = InferredType::Known {
            class_name: "Result".into(),
            type_args: vec![inner, InferredType::known("Error")],
            provenance: TypeProvenance::Inferred(span()),
        };
        assert_eq!(
            DeclaredType::from_inferred(&ty).map(|dt| dt.to_string()),
            Some("Result(List(Dynamic), Error)".to_string())
        );
    }

    #[test]
    fn from_inferred_union_with_dynamic_member() {
        use crate::semantic_analysis::type_checker::{DynamicReason, TypeProvenance};
        let ty = InferredType::Union {
            members: vec![
                InferredType::known("Integer"),
                InferredType::Dynamic(DynamicReason::Unknown),
            ],
            provenance: TypeProvenance::Inferred(span()),
        };
        let result = DeclaredType::from_inferred(&ty).expect("expected Some");
        assert_eq!(result.to_string(), "Integer | Dynamic");
    }

    #[test]
    fn from_inferred_nested_meta_still_aborts() {
        // The nested-`Dynamic` carve-out is deliberately narrow:
        // a nested `Meta` still has no declared-type spelling the writeback
        // should commit to, so the whole conversion aborts as before.
        use crate::semantic_analysis::type_checker::TypeProvenance;
        let ty = InferredType::Known {
            class_name: "List".into(),
            type_args: vec![InferredType::Meta {
                class_name: "Foo".into(),
                provenance: TypeProvenance::Inferred(span()),
            }],
            provenance: TypeProvenance::Inferred(span()),
        };
        assert_eq!(DeclaredType::from_inferred(&ty), None);
    }
}

/// Property-based tests for type-string fidelity: does a
/// [`DeclaredType`] survive the round trip through its own textual form
/// (`Display`) and back (`parse`)?
///
/// `DeclaredType::parse`'s grammar (see its doc comment) is strictly weaker
/// than `Display`'s output range — it has no representation for `\`
/// (difference) or `&` (intersection), so `parse` can't always
/// invert `Display` on the first try. What it *can* do, and what these
/// properties pin, is reach a stable fixed point: re-displaying what
/// `parse` recovers, then re-parsing that, always lands on exactly the same
/// structured value and text it started converging toward — the round trip
/// never drifts, loses a branch, or panics, no matter how deeply
/// union/intersection/difference/generic shapes are nested
/// (grouping-paren shapes included).
///
/// An intersection/difference whose right/excluded operand needs
/// parenthesising (e.g. `A & (B | C)`) must not be misread by `parse` on the
/// first pass as a single-argument `Generic` whose "base name" is the
/// literal text `"A &"` — `split_generic_base` finds the first `(` in the
/// whole string and doesn't know `&`/`\` aren't part of a class name.
/// `parse` splits `&`/`\` off first, so this case lands on the correct value
/// on the very first pass — see
/// `parse_intersection_with_parenthesised_union_operand` /
/// `parse_difference_with_parenthesised_union_operand` above.
#[cfg(test)]
mod property_tests {
    use super::*;
    use crate::test_helpers::test_support::{
        arb_canonical_declared_type, arb_declared_type, proptest_config_default,
    };
    use proptest::prelude::*;

    proptest! {
        #![proptest_config(proptest_config_default())]

        /// BT-6315 (spec step 3e): the text a type renders to reads back to
        /// the same type, `&` and `\` included, over canonical types.
        #[test]
        fn parse_of_display_is_the_identity(dt in arb_canonical_declared_type()) {
            let text = dt.to_string();
            prop_assert_eq!(DeclaredType::parse(&text), dt, "text was {:?}", text);
        }

        /// `parse ∘ Display` never panics on any generated shape.
        #[test]
        fn parse_display_never_panics(dt in arb_declared_type()) {
            let text = dt.to_string();
            let _ = DeclaredType::parse(&text);
        }

        /// `parse ∘ Display` reaches a canonical fixed point within one
        /// extra round trip: parsing the text `dt` displays, then
        /// re-displaying and re-parsing *that*, always lands on the same
        /// structured value and text — it never keeps drifting.
        #[test]
        fn parse_display_reaches_fixed_point(dt in arb_declared_type()) {
            let text1 = dt.to_string();
            let recovered1 = DeclaredType::parse(&text1);
            let text2 = recovered1.to_string();
            let recovered2 = DeclaredType::parse(&text2);
            let text3 = recovered2.to_string();

            prop_assert_eq!(
                &recovered1, &recovered2,
                "parse(Display(x)) did not stabilise for {:?}: \
                 first pass = {:?} ({:?}), second pass = {:?} ({:?})",
                dt, recovered1, text2, recovered2, text3,
            );
            prop_assert_eq!(
                &text2, &text3,
                "Display text kept drifting for {:?}: {:?} -> {:?}",
                dt, text2, text3,
            );
        }

        /// Once at the fixed point, `parse ∘ Display` is a true identity —
        /// applying it again changes nothing further.
        #[test]
        fn parse_display_idempotent_from_fixed_point(dt in arb_declared_type()) {
            let stable = DeclaredType::parse(&DeclaredType::parse(&dt.to_string()).to_string());
            let text = stable.to_string();
            let reparsed = DeclaredType::parse(&text);
            prop_assert_eq!(&reparsed, &stable);
            prop_assert_eq!(reparsed.to_string(), text);
        }
    }
}
