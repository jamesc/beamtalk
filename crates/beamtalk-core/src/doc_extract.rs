// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The one extraction of a class's documented surface from `.bt` source.
//!
//! `beamtalk doc` (the docs site) and `build-corpus` (the MCP class corpus)
//! both read a class's name, superclass, doc comment and each method's
//! selector, signature and doc comment through [`extract_doc_class`], so the
//! two can never disagree about what a class defines (BT-6177).
//!
//! **DDD Context:** Compilation

use crate::ast::{MessageSelector, MethodDefinition, ParameterDefinition};
use crate::source_analysis::{Severity, lex_with_eof, parse};
use crate::unparse::{
    SignatureParam, SignatureRenderOptions, SignatureSelector, render_signature_text,
};

/// A class's documented surface, as read from one source file.
#[derive(Debug, Clone)]
pub struct DocClass {
    pub name: String,
    pub superclass: Option<String>,
    pub is_sealed: bool,
    pub is_abstract: bool,
    /// `internal` classes are not part of the public API (ADR 0071).
    pub is_internal: bool,
    pub doc_comment: Option<String>,
    /// Instance-side methods.
    pub methods: Vec<DocMethod>,
    /// Class-side methods.
    pub class_methods: Vec<DocMethod>,
}

/// A method's documented surface.
#[derive(Debug, Clone)]
pub struct DocMethod {
    /// The selector (e.g. `at:put:`).
    pub selector: String,
    /// Names-only signature (e.g. `at: index put: value`).
    pub signature: String,
    pub doc_comment: Option<String>,
    /// 1-based line of the method's start, when known.
    pub line_number: Option<usize>,
    pub is_sealed: bool,
    /// `internal` methods are not part of the public API (ADR 0071).
    pub is_internal: bool,
}

/// Why a source file yielded no [`DocClass`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DocExtractError {
    /// The file has parse errors.
    ParseErrors,
    /// The file defines no class.
    NoClass,
}

/// The tag that introduces a not-run reason inside a doc-example marker comment
/// (`<!-- btskip: reason -->`). The doc-example runners read it from source; display
/// surfaces strip it with [`strip_skip_markers`].
pub const SKIP_TAG: &str = "btskip";

/// The reason of a not-run marker line (`<!-- btskip: reason -->`, any `///` prefix
/// already removed); `None` if `text` is not a marker. The reason is empty for a
/// malformed marker with none.
#[must_use]
pub fn skip_marker_reason(text: &str) -> Option<&str> {
    let inner = text
        .trim()
        .strip_prefix("<!--")?
        .strip_suffix("-->")?
        .trim();
    let rest = inner.strip_prefix(SKIP_TAG)?;
    if !rest.is_empty() && !rest.starts_with(':') {
        return None; // `btskipper`, not our tag
    }
    Some(rest.strip_prefix(':').unwrap_or("").trim())
}

/// A doc string as displayed (`beamtalk doc`, `:help`, MCP, the builtins table):
/// every `<!-- btskip: reason -->` line removed. The marker only tells the
/// doc-example runner to skip the next fence, so it stays in the source.
#[must_use]
pub fn strip_skip_markers(doc: &str) -> std::borrow::Cow<'_, str> {
    if !doc.lines().any(|l| skip_marker_reason(l).is_some()) {
        return std::borrow::Cow::Borrowed(doc);
    }
    let kept: Vec<&str> = doc
        .lines()
        .filter(|l| skip_marker_reason(l).is_none())
        .collect();
    std::borrow::Cow::Owned(kept.join("\n"))
}

/// Extract the first class of `source` (one compilation unit per class; a
/// same-file extension is folded into its class, BT-4721).
///
/// # Errors
///
/// [`DocExtractError::ParseErrors`] if the source does not parse cleanly,
/// [`DocExtractError::NoClass`] if it defines no class.
pub fn extract_doc_class(source: &str) -> Result<DocClass, DocExtractError> {
    let (mut module, diagnostics) = parse(lex_with_eof(source));
    let _ = crate::compilation::fold_same_file_extensions(&mut module);

    if diagnostics.iter().any(|d| d.severity == Severity::Error) {
        return Err(DocExtractError::ParseErrors);
    }
    let class = module.classes.first().ok_or(DocExtractError::NoClass)?;

    let make = |m: &MethodDefinition| DocMethod {
        selector: m.selector.name().to_string(),
        signature: format_signature(&m.selector, &m.parameters),
        doc_comment: m
            .doc_comment
            .as_deref()
            .map(|d| strip_skip_markers(d).into_owned()),
        line_number: Some(source[..m.span.start() as usize].lines().count()),
        is_sealed: class.is_method_sealed(m),
        is_internal: m.is_internal,
    };

    Ok(DocClass {
        name: class.name.name.to_string(),
        superclass: class.superclass.as_ref().map(|s| s.name.to_string()),
        is_sealed: class.is_sealed,
        is_abstract: class.is_abstract,
        is_internal: class.is_internal,
        doc_comment: class
            .doc_comment
            .as_deref()
            .map(|d| strip_skip_markers(d).into_owned()),
        methods: class.methods.iter().map(make).collect(),
        class_methods: class.class_methods.iter().map(make).collect(),
    })
}

/// Format a method signature for display: names only, no types, no return
/// arrow, composed through the shared [`render_signature_text`].
#[must_use]
pub fn format_signature(selector: &MessageSelector, parameters: &[ParameterDefinition]) -> String {
    let names_only = &SignatureRenderOptions::NAMES_ONLY;
    match selector {
        MessageSelector::Unary(name) => {
            render_signature_text(SignatureSelector::Unary(name), None, names_only)
        }
        MessageSelector::Binary(op) => {
            let params = [SignatureParam {
                keyword: op,
                name: parameters.first().map(|p| p.name.name.as_str()),
                type_text: None,
            }];
            render_signature_text(SignatureSelector::Params(&params), None, names_only)
        }
        MessageSelector::Keyword(parts) => {
            let params: Vec<SignatureParam<'_>> = parts
                .iter()
                .enumerate()
                .map(|(i, part)| SignatureParam {
                    keyword: &part.keyword,
                    name: parameters.get(i).map(|p| p.name.name.as_str()),
                    type_text: None,
                })
                .collect();
            render_signature_text(SignatureSelector::Params(&params), None, names_only)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn skip_marker_lines_are_stripped_from_displayed_docs() {
        let doc = "Intro.\n<!-- btskip: illustrative -->\n```beamtalk\n1 // => 1\n```";
        let shown = strip_skip_markers(doc);
        assert!(!shown.contains("btskip"), "{shown}");
        assert_eq!(shown, "Intro.\n```beamtalk\n1 // => 1\n```");
        assert!(matches!(
            strip_skip_markers("no marker <!-- btskipper: x -->"),
            std::borrow::Cow::Borrowed(_)
        ));
        assert_eq!(skip_marker_reason("<!-- btskipper: x -->"), None);
    }

    #[test]
    fn extracted_class_and_method_docs_carry_no_skip_marker() {
        let src = "/// Doc.\n/// <!-- btskip: why -->\n/// ```beamtalk\n/// 1 // => 1\n/// ```\nObject subclass: Foo\n  /// M.\n  /// <!-- btskip: BUG: x -->\n  bar => 1\n";
        let c = extract_doc_class(src).unwrap();
        assert!(!c.doc_comment.unwrap().contains("btskip"));
        assert!(
            !c.methods[0]
                .doc_comment
                .as_ref()
                .unwrap()
                .contains("btskip")
        );
    }

    #[test]
    fn extracts_class_and_methods() {
        let src = "/// A thing.\nObject subclass: Thing\n  /// Size.\n  size -> Integer => 1\n  at: i put: v => v\n  + other => other\n  class make => 1\n";
        let c = extract_doc_class(src).expect("parses");
        assert_eq!(c.name, "Thing");
        assert_eq!(c.superclass.as_deref(), Some("Object"));
        assert_eq!(c.doc_comment.as_deref(), Some("A thing."));
        let sigs: Vec<_> = c
            .methods
            .iter()
            .map(|m| (m.selector.as_str(), m.signature.as_str()))
            .collect();
        assert_eq!(
            sigs,
            [
                ("size", "size"),
                ("at:put:", "at: i put: v"),
                ("+", "+ other")
            ]
        );
        assert_eq!(c.methods[0].doc_comment.as_deref(), Some("Size."));
        assert_eq!(c.class_methods[0].selector, "make");
    }

    #[test]
    fn no_class_and_parse_errors_are_distinguished() {
        assert_eq!(extract_doc_class("").unwrap_err(), DocExtractError::NoClass);
        assert_eq!(
            extract_doc_class("Object subclass: (((").unwrap_err(),
            DocExtractError::ParseErrors
        );
    }
}
