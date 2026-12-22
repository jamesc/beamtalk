// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Type-annotation unparsing.
//! Split from `mod.rs`; see the module docs there.

use super::{
    Document, Literal, ShapeField, TypeAnnotation, break_, concat, docvec, group, join_docs, leaf,
    nest, nil, unparse_literal,
};

// --- Type annotation unparsing ---

pub(super) fn unparse_type_annotation(ty: &TypeAnnotation) -> Document<'static> {
    annotation(ty, false)
}

/// A type annotation that wraps at its separators when it does not fit
/// (BT-6309): the right-hand side of a type alias. Everywhere else
/// (parameters, return types, state) an annotation stays on one line.
pub(super) fn unparse_type_annotation_wrapping(ty: &TypeAnnotation) -> Document<'static> {
    annotation(ty, true)
}

/// `Head(T1, …, Tn)`: a generic type or `Self(…)`. Type arguments that do
/// not fit go one per line (BT-6309).
fn applied_type(
    head: Document<'static>,
    parameters: &[TypeAnnotation],
    wrap: bool,
) -> Document<'static> {
    let param_docs: Vec<Document<'static>> =
        parameters.iter().map(|t| annotation(t, wrap)).collect();
    if !wrap {
        let joined = join_docs(param_docs, ", ");
        return docvec![head, "(", joined, ")"];
    }
    let last = param_docs.len().saturating_sub(1);
    let mut body: Vec<Document<'static>> = vec![break_("", "")];
    for (i, param) in param_docs.into_iter().enumerate() {
        body.push(param);
        if i < last {
            body.push(Document::Str(","));
            body.push(break_("", " "));
        }
    }
    group(docvec![
        head,
        "(",
        nest(2, concat(body)),
        break_("", ""),
        ")"
    ])
}

fn annotation(ty: &TypeAnnotation, wrap: bool) -> Document<'static> {
    match ty {
        TypeAnnotation::Simple(id) => leaf::ident(&id.name),
        TypeAnnotation::Singleton { name, .. } => {
            docvec!["#", leaf::ident(name)]
        }
        TypeAnnotation::Union { types, .. } => {
            let type_docs: Vec<Document<'static>> =
                types.iter().map(|t| annotation(t, wrap)).collect();
            if !wrap {
                return join_docs(type_docs, " | ");
            }
            // BT-6309: a union that does not fit breaks before each `|`.
            let mut members = type_docs.into_iter();
            let first = members.next().unwrap_or_else(nil);
            let rest: Vec<Document<'static>> = members
                .flat_map(|member| [break_("", " "), docvec!["| ", member]])
                .collect();
            group(docvec![first, nest(2, concat(rest))])
        }
        TypeAnnotation::Generic {
            base, parameters, ..
        } => applied_type(leaf::ident(&base.name), parameters, wrap),
        TypeAnnotation::SelfApplied { arguments, .. } => {
            applied_type(Document::Str("Self"), arguments, wrap)
        }
        TypeAnnotation::Difference { base, excluded, .. } => {
            // Re-derive grouping parens where re-parsing would
            // otherwise change the AST. The predicate is shared with
            // `TypeAnnotation::type_name` — single source of truth.
            operator_type(
                unparse_grouped_type(base, base.needs_parens_in_difference(false), wrap),
                "\\",
                unparse_grouped_type(excluded, excluded.needs_parens_in_difference(true), wrap),
                wrap,
            )
        }
        TypeAnnotation::Intersection { left, right, .. } => {
            // Mirror image of `Difference` above; predicate shared with
            // `TypeAnnotation::type_name`.
            operator_type(
                unparse_grouped_type(left, left.needs_parens_in_intersection(false), wrap),
                "&",
                unparse_grouped_type(right, right.needs_parens_in_intersection(true), wrap),
                wrap,
            )
        }
        TypeAnnotation::SelfType { .. } => Document::Str("Self"),
        TypeAnnotation::SelfClass { .. } => Document::Str("Self class"),
        TypeAnnotation::ClassOf { class_name, .. } => {
            docvec![leaf::ident(&class_name.name), " class"]
        }
        TypeAnnotation::Shape { fields, open, .. } => unparse_shape_type(fields, *open, wrap),
    }
}

/// `left op right` for the binary type operators `\` and `&`. When `wrap`
/// (BT-6309) the right operand moves to the next line, indented, if the pair
/// does not fit.
fn operator_type(
    left: Document<'static>,
    operator: &'static str,
    right: Document<'static>,
    wrap: bool,
) -> Document<'static> {
    if wrap {
        group(docvec![
            left,
            nest(2, docvec![break_("", " "), operator, " ", right])
        ])
    } else {
        docvec![left, " ", operator, " ", right]
    }
}

/// Unparses a map-shape type `#{#a => T, ?#b => U, ...}` (ADR 0147).
///
/// Mirrors the map-literal layout: inline when it fits, otherwise one entry
/// per line.
fn unparse_shape_type(fields: &[ShapeField], open: bool, wrap: bool) -> Document<'static> {
    let mut entries: Vec<Document<'static>> = fields
        .iter()
        .map(|f| {
            docvec![
                if f.optional { "?" } else { "" },
                unparse_literal(&Literal::Symbol(f.key.clone())),
                " => ",
                annotation(&f.value, wrap)
            ]
        })
        .collect();
    if open {
        entries.push(Document::Str("..."));
    }
    if entries.is_empty() {
        return Document::Str("#{}");
    }
    let mut body = Vec::new();
    for (i, entry) in entries.into_iter().enumerate() {
        if i > 0 {
            body.push(Document::Str(","));
            body.push(break_("", " "));
        } else {
            body.push(break_("", ""));
        }
        body.push(entry);
    }
    group(docvec!["#{", nest(2, concat(body)), break_("", ""), "}"])
}

/// Unparses a `\`/`&` operand, wrapping it in grouping parentheses
/// when `parens` is set — i.e. when re-parsing the bare operand
/// would bind differently (see the `Difference`/`Intersection` arms of
/// [`unparse_type_annotation`]).
fn unparse_grouped_type(ty: &TypeAnnotation, parens: bool, wrap: bool) -> Document<'static> {
    if parens {
        docvec!["(", annotation(ty, wrap), ")"]
    } else {
        annotation(ty, wrap)
    }
}

pub(super) fn unparse_type_annotation_opt(ty: Option<&TypeAnnotation>) -> Document<'static> {
    if let Some(t) = ty {
        docvec![" :: ", unparse_type_annotation(t)]
    } else {
        nil()
    }
}
