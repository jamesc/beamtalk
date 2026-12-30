// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! AST unparser: converts Beamtalk AST nodes back to source text (ADR 0044).
//!
//! **DDD Context:** Language Service — Formatting / Unparse
//!
//! The unparser produces a [`Document`] tree from AST nodes, then renders it
//! to a string via [`Document::to_pretty_string`]. It is the inverse of the
//! parser and is used by:
//!
//! - `extract_method_source` in codegen (to include leading comments in
//!   `CompiledMethod.source` and support synthesized methods with no source text)
//! - `beamtalk fmt` CLI command
//!
//! # Comment Handling
//!
//! Every AST node type that carries a [`CommentAttachment`] emits its comments
//! at the correct position:
//!
//! - **Leading comments** appear one per line immediately before the node.
//! - **Trailing comment** appears after the node on the same line.
//!
//! # Design Rules
//!
//! - All output goes through the [`Document`] API — **never** `format!()` or
//!   string concatenation (AGENTS.md / ADR 0018).
//! - Text leaves derived from AST data (identifiers, literal values, comments,
//!   etc.) are constructed through the intent-carrying [`leaf`] helpers. After
//!   ADR 0089 Phase 3 removed the open `Document::String` escape hatch, [`leaf`]
//!   is the single place in the unparser that constructs an owned-string leaf.

mod comments;
mod declarations;
mod doc_reflow;
mod expressions;
mod layout;
mod leaf;
mod round_trip;
mod signature_text;
mod types;

#[cfg(any(test, feature = "test"))]
pub(crate) use round_trip::debug_without_layout;
pub use round_trip::{FormatError, unwritten_comments};
pub use signature_text::{
    SignatureParam, SignatureRenderOptions, SignatureSelector, render_signature_text,
};

use crate::ast::{
    BinaryEndianness, BinarySegment, BinarySegmentType, BinarySignedness, Block, BlockParameter,
    CascadeMessage, ClassDefinition, Comment, CommentAttachment, CommentKind, ExpectCategory,
    Expression, ExpressionStatement, GapComments, GapSlot, Identifier, KeywordPart, Literal,
    LiteralCommentSlots, LiteralComments, MapPair, MapPatternDefault, MapPatternKey, MatchArm,
    MessageSelector, MethodDefinition, Module, NativeDeclaration, ParameterDefinition, Pattern,
    PipelineSends, ProtocolDefinition, ProtocolMethodSignature, ProtocolUse, ShapeField, SlotKind,
    StandaloneMethodDefinition, StateDeclaration, StringSegment, TypeAliasDefinition,
    TypeAnnotation, TypeParamDecl,
};
use crate::source_analysis::method_span::{
    find_matching_definitions, resolve_in_module, resolve_method_span,
};
use crate::source_analysis::{
    BYTE_ORDER_MARK, MethodSide, Severity, SpanResolveError, TokenKind, binary_binding_power,
    lex_with_eof, line_ending, parse, parse_method,
};
use crate::span::Span;
use beamtalk_cerl_doc::docvec;
use beamtalk_cerl_doc::{
    Document, break_, concat, fill, fits, fits_after_break, fits_first_line,
    fits_first_line_after_break, fits_within, group, if_broken, line, nest, nest_if_broken, nil,
    shared,
};

pub use layout::{
    DEFAULT_LINE_LENGTH, LineLength, LineLengthError, MAX_LINE_LENGTH, MIN_LINE_LENGTH,
    current_line_length, with_line_length,
};
use layout::{render, render_indented, with_base_indent};

use comments::{
    leading_ends_with_orphaned_doc_comment, unparse_comment, unparse_comment_attachment_leading,
    unparse_doc_comment,
};
pub(crate) use declarations::*;
pub use expressions::prints_as_pipeline;
pub(crate) use expressions::*;
use types::{unparse_type_annotation, unparse_type_annotation_wrapping};

// --- Public entry points ---

/// Unparses a [`Module`] to source text.
///
/// Emits file-level leading comments (if any) followed by all classes,
/// standalone method definitions, and top-level expressions.
#[must_use]
pub fn unparse_module(module: &Module) -> String {
    render(&unparse_module_doc(module))
}

/// Unparses a [`MethodDefinition`] to source text.
///
/// Emits leading comments (`//`), doc comment (`///`), the method
/// signature, and the method body. This is used by `extract_method_source` to
/// produce `CompiledMethod.source` that includes comments and works for
/// synthesized methods.
#[must_use]
pub fn unparse_method(method: &MethodDefinition) -> String {
    // The per-method source is the method's *edit unit*, and must match the
    // byte span the resolver assigns it (ADR 0082: `source_ref ==
    // disk[span]`). That span deliberately starts at the method's `///` doc
    // block or its own line, excluding any leading non-doc `//` comments —
    // notably `// === section ===` dividers, which are inter-method file
    // structure, not part of the method. Emitting them here would
    // make the stored/compiled source diverge from disk, so a no-op cockpit
    // save/flush would duplicate the divider. Whole-file unparse
    // (`unparse_module`) still preserves them in place.
    // A future change will surface section dividers as first-class method
    // categories instead of free comments.
    //
    // The `class ` prefix is emitted from `method.is_class_method` so a class-side
    // method's stored source matches its on-disk span (which includes `class `);
    // whole-file unparse supplies the prefix from its own context instead.
    render(&unparse_method_definition_inner(
        method,
        class_prefix(method),
        EmitLeadingComments::No,
    ))
}

/// [`unparse_method`] of a method that `source` holds alone, but with the body as `source`
/// has it when the layout has no place for one of its comments: a save never loses text
/// (BT-7486).
#[must_use]
pub fn unparse_method_of(method: &MethodDefinition, source: &str) -> String {
    let laid_out = unparse_method(method);
    if body_as_typed(method, &laid_out, source).is_none() {
        return laid_out;
    }
    lay_out_method(
        "",
        method,
        class_prefix(method),
        EmitLeadingComments::No,
        source.trim_end(),
    )
}

/// The method that `at` names in `file`, as [`unparse_method_of`] gives it, when its body has
/// a comment that the layout has no place for. `None` for any other method (BT-7486).
///
/// `method` is the method as it was parsed in `file`, and `laid_out` its text.
#[must_use]
pub fn method_source_as_typed(
    file: &str,
    (class, side): (&str, MethodSide),
    method: &MethodDefinition,
    laid_out: &str,
) -> Option<String> {
    // Asked for each method of a class, so look for a lost comment before parsing.
    let own = file.get(method.span.start() as usize..method.span.end() as usize)?;
    if !own.contains("//") || unwritten_comments(own, laid_out).is_empty() {
        return None;
    }
    let (span, _) = resolve_method_span(file, class, &method.selector.name(), side);
    let span = span.ok()?;
    let text = &file[span.start() as usize..span.end() as usize];
    let mut own =
        parse_clean_method(text).or_else(|| parse_standalone_method(text).map(|own| own.method))?;
    own.is_class_method = method.is_class_method;
    let kept = unparse_method_of(&own, text);
    (kept != unparse_method(&own)).then_some(kept)
}

/// [`unparse_method`] with the `//` comments above the header, which are not
/// part of the method: the input of an install, which can tell the ones that
/// already stand in the class from new ones (BT-7059).
#[must_use]
pub fn unparse_method_with_leading_comments(method: &MethodDefinition) -> String {
    render(&unparse_method_definition_inner(
        method,
        class_prefix(method),
        EmitLeadingComments::Yes,
    ))
}

/// The signature prefix for a stand-alone per-method render: `class ` for a
/// class-side method, nothing otherwise. Whole-file unparse passes its own
/// prefix and does not use this.
fn class_prefix(method: &MethodDefinition) -> Document<'static> {
    if method.is_class_method {
        Document::Str("class ")
    } else {
        nil()
    }
}

/// Re-lays-out a canonical (column-0) method source at `base_indent`, so the
/// result is byte-identical to what `bt fmt` (`unparse_module`) produces for the
/// same method on disk at that indentation (ADR 0082).
///
/// [`unparse_method`] renders a method at **column 0**, where the pretty-printer
/// makes line-break decisions against the full line-length budget. On disk the same
/// method is indented under its class body, so it has `base_indent` fewer columns
/// available and a line that fit inline at column 0 must break. A pure
/// whitespace shift cannot *re-break* such a
/// line, so the stored `source_ref` would diverge from the on-disk span for any
/// width-sensitive method — flushing it would reformat the file.
///
/// To make `source_ref == disk[span]` hold by construction, this re-parses the
/// canonical body and re-renders it with the line-width budget reduced by the
/// indent, then prepends `base_indent` to every non-blank line. Reducing the
/// budget by the indent makes every break decision identically to rendering the
/// method *at* `base_indent` — the uniform shift the disk slice has. The `class `
/// prefix is preserved via [`MethodDefinition::is_class_method`], so class-side
/// methods round-trip too.
///
/// Blank lines are emitted empty (no indent, no trailing whitespace) and the
/// source's trailing-newline state is preserved, matching the disk slice
/// [`crate::source_analysis::method_span`] produces.
///
/// Falls back to a pure whitespace shift ([`shift_method_indent`]) when the
/// source does not re-parse cleanly — a malformed or partial body must still get
/// *some* re-indent rather than be dropped.
#[must_use]
pub fn reindent_method_source(base_indent: &str, source: &str) -> String {
    let Some(method) = parse_clean_method(source) else {
        return shift_method_indent(base_indent, source);
    };
    lay_out_method(
        base_indent,
        &method,
        class_prefix(&method),
        EmitLeadingComments::No,
        source,
    )
}

/// Re-lays-out the method in `source` as a drop-in for `replaced`, the text of
/// the definition it replaces in a file (ADR 0082).
///
/// The result has the indentation of `replaced`, and its form: a definition
/// written outside the class body as `Counter >> increment => ...` keeps that
/// header (BT-6940). Written as a bare method, it would end up outside the class.
///
/// `source` can be either form too, so with an empty `replaced` this gives the
/// bare method of any definition.
///
/// `None` when a header is needed but `source` does not parse, so there is no
/// selector to put it in front of. Otherwise such a source is only shifted, as in
/// [`reindent_method_source`].
#[must_use]
pub fn reshape_method_source(replaced: &str, source: &str) -> Option<String> {
    let base_indent = &replaced[..leading_ws_len(replaced)];
    let own_form = parse_standalone_method(source);
    let method = match own_form {
        Some(standalone) => {
            // The side is in the header this drops, so it goes on the method.
            let mut method = standalone.method;
            method.is_class_method = standalone.is_class_method;
            Some(method)
        }
        None => parse_clean_method(source),
    };
    let standalone = parse_standalone_method(replaced);
    let Some(mut method) = method else {
        return standalone
            .is_none()
            .then(|| shift_method_indent(base_indent, source));
    };
    // A `//` comment below the `@expect` of `replaced` is inside the text that is
    // replaced, and not part of the method: it stays, above it.
    let inside = match &standalone {
        Some(standalone) => Some(standalone.method.comments.leading.clone()),
        None => parse_clean_method(replaced).map(|m| m.comments.leading),
    }
    .unwrap_or_default();
    let emit_leading = match (inside.is_empty(), &standalone) {
        (true, Some(_)) => EmitLeadingComments::NoStandalone,
        (true, None) => EmitLeadingComments::No,
        (false, Some(_)) => EmitLeadingComments::YesKeepingTrailingGap,
        (false, None) => EmitLeadingComments::Yes,
    };
    method.comments.leading = inside;
    let prefix = standalone
        .as_ref()
        .map_or_else(|| class_prefix(&method), standalone_method_prefix);
    Some(lay_out_method(
        base_indent,
        &method,
        prefix,
        emit_leading,
        source,
    ))
}

/// Whether `method_source` is the method `(class, selector, side)` that `source`
/// defines (BT-6972).
///
/// Both are laid out by [`unparse_method`] first, so indentation, line breaks and
/// a `Class >>` header make no difference; a changed doc comment does. A
/// `method_source` that is not one method is compared as text.
///
/// # Errors
///
/// When `source` does not define exactly one such method.
pub fn is_method_of_source(
    source: &str,
    class: &str,
    selector: &str,
    side: MethodSide,
    method_source: &str,
) -> Result<bool, SpanResolveError> {
    let (module, _diagnostics) = parse(lex_with_eof(source));
    // Reports an absent class or selector and an ambiguous match.
    let span = resolve_in_module(&module, source, class, selector, side)?;
    let lay_out = |method: &MethodDefinition| {
        let mut method = method.clone();
        // A `Class class >>` header or a reflected text may leave the side out.
        method.is_class_method = side == MethodSide::Class;
        unparse_method(&method)
    };
    let (_, defined) = find_matching_definitions(&module, class, selector, side);
    // Inside a class body, so that a leading `@expect` parses.
    let (own, _diagnostics) = parse(lex_with_eof(&format!(
        "Object subclass: {class}\n{method_source}"
    )));
    let own_methods: Vec<&MethodDefinition> = own
        .classes
        .iter()
        .flat_map(|c| c.methods.iter().chain(&c.class_methods))
        .chain(own.method_definitions.iter().map(|m| &m.method))
        .collect();
    Ok(match (defined.as_slice(), own_methods.as_slice()) {
        ([defined], [own]) => lay_out(defined.method) == lay_out(own),
        _ => source[span.start() as usize..span.end() as usize].trim() == method_source.trim(),
    })
}

/// `source` as one method definition without parse errors.
fn parse_clean_method(source: &str) -> Option<MethodDefinition> {
    let (method, diags) = parse_method(lex_with_eof(source));
    method.filter(|_| !diags.iter().any(|d| d.severity == Severity::Error))
}

/// `source` as one `Class >> selector => ...` definition without parse errors.
fn parse_standalone_method(source: &str) -> Option<StandaloneMethodDefinition> {
    let (mut module, diags) = parse(lex_with_eof(source));
    if module.method_definitions.len() != 1 || diags.iter().any(|d| d.severity == Severity::Error) {
        return None;
    }
    module.method_definitions.pop()
}

/// Renders `method` at `base_indent`, with the trailing-newline state of `source`.
fn lay_out_method(
    base_indent: &str,
    method: &MethodDefinition,
    prefix: Document<'static>,
    emit_leading: EmitLeadingComments,
    source: &str,
) -> String {
    // The indent costs one column per char (spaces/tabs are single-column
    // here); reducing the budget by it makes break decisions as if rendered at
    // the indent, and the limit measured from column 0 (BT-6375) allows for it.
    let indent = base_indent.chars().count();
    let rendered = with_base_indent(indent, || {
        render_indented(
            &unparse_method_definition_inner(method, prefix.clone(), emit_leading),
            indent,
        )
    });

    let reindented = shift_method_indent(base_indent, &rendered);
    // A body that the layout would take a comment from stays as it is (BT-7486).
    let reindented = body_as_typed(method, &rendered, source)
        .and_then(|body| {
            let header = with_base_indent(indent, || {
                let mut header = method.clone();
                header.body.clear();
                header.end_comments.clear();
                header.comments.trailing = None;
                render_indented(
                    &unparse_method_definition_inner(&header, prefix, emit_leading),
                    indent,
                )
            });
            let typed = format!(
                "{}{}",
                shift_method_indent(base_indent, &header),
                shift_body(base_indent, body)
            );
            // The same method, or it is not used.
            let own = parse_clean_method(&typed)
                .or_else(|| parse_standalone_method(&typed).map(|own| own.method));
            let same = own.is_some_and(|mut own| {
                own.is_class_method = method.is_class_method;
                let mut method = method.clone();
                method.comments.leading.clear();
                own.comments.leading.clear();
                unparse_method(&own) == unparse_method(&method)
            });
            same.then_some(typed)
        })
        .unwrap_or(reindented);
    // `to_pretty_string_width` never emits a trailing newline; restore the
    // source's so callers (the install hook's trailing-newline match) see the
    // same shape the old reshape produced.
    if source.ends_with('\n') && !reindented.ends_with('\n') {
        let mut out = reindented;
        out.push('\n');
        out
    } else {
        reindented
    }
}

/// The body of `method`, the text after the `=>` of `source`, when it has a comment that
/// `rendered`, the method as it was laid out, does not hold: one inside an interpolation,
/// for instance, has no place there (BT-7486).
///
/// A `///` line below the last statement is no part of a method and ends the body. In a
/// file it would document the next one.
fn body_as_typed<'a>(
    method: &MethodDefinition,
    rendered: &str,
    source: &'a str,
) -> Option<&'a str> {
    // The usual case, without lexing.
    if !source.contains("//") {
        return None;
    }
    let arrow = lex_with_eof(source)
        .iter()
        .find(|t| matches!(t.kind(), TokenKind::FatArrow))?
        .span()
        .end() as usize;
    let last = method.body.last()?.expression.span().end() as usize;
    if unwritten_comments(source.get(arrow..last)?, rendered).is_empty() {
        return None;
    }
    let below = source.get(last..)?;
    let end = below
        .split_inclusive('\n')
        .scan(0, |at, line| {
            let start = *at;
            *at += line.len();
            Some((start, line.trim_start()))
        })
        .find(|(_, line)| line.starts_with("///") && !line.starts_with("////"))
        .map_or(source.len(), |(start, _)| last + start);
    Some(source[arrow..end].trim_end())
}

/// `body`, the text after a `=>`, with the lines below the first one indented in a method
/// that stands at `base_indent`.
fn shift_body(base_indent: &str, body: &str) -> String {
    let indent = format!("{base_indent}  ");
    match body.split_once('\n') {
        // Shifted with the first line, because a literal can begin there and end below. It
        // stands after the header, so its own place is not to count.
        Some((first, rest)) => {
            let first = first.trim();
            let deepest = rest.lines().map(leading_ws_len).max().unwrap_or(0);
            let shifted = shift_method_indent(&indent, &format!("{:deepest$}{first}\n{rest}", ""));
            let lines_below = shifted.split_once('\n').map_or("", |(_, below)| below);
            let gap = if first.is_empty() { "" } else { " " };
            format!("{gap}{first}\n{lines_below}")
        }
        None => format!(" {}", body.trim()),
    }
}

/// Strips the shared leading indentation from `source` and re-prepends
/// `base_indent` to every non-blank line, preserving relative indentation. Blank
/// lines stay empty (no indent, no trailing whitespace; a CRLF blank line keeps
/// its `\r`). This is the pure whitespace shift — used to apply an
/// already-correct layout's indentation, and as the fallback in
/// [`reindent_method_source`] when re-layout is not possible.
///
/// A line that starts inside a token — the continuation lines of a raw
/// multi-line string literal (or quoted symbol) — is part of that token's
/// value, so it is copied verbatim and plays no part in the shared indent
/// (BT-5183). The source need not parse; the lexer alone finds such lines.
#[must_use]
fn shift_method_indent(base_indent: &str, source: &str) -> String {
    let inside_token = lines_starting_inside_a_token(source);
    let min_indent = source
        .split('\n')
        .enumerate()
        .filter(|(i, line)| !inside_token.contains(i) && !is_blank_line(line))
        .map(|(_, line)| leading_ws_len(line))
        .min()
        .unwrap_or(0);

    let mut out = String::with_capacity(source.len() + source.len() / 8);
    for (i, line) in source.split('\n').enumerate() {
        if i > 0 {
            out.push('\n');
        }
        if inside_token.contains(&i) {
            out.push_str(line);
            continue;
        }
        if is_blank_line(line) {
            // Blank lines stay empty — no base indent, no trailing whitespace —
            // but keep a CRLF line ending's `\r`.
            if line.ends_with('\r') {
                out.push('\r');
            }
            continue;
        }
        out.push_str(base_indent);
        // `min_indent` counts ASCII whitespace bytes, which are single-byte, so
        // the byte slice is always on a char boundary.
        out.push_str(&line[min_indent..]);
    }
    out
}

/// The indices of the `\n`-separated lines of `source` whose first byte lies
/// strictly inside a string or symbol literal (a raw multi-line string's
/// continuation lines).
fn lines_starting_inside_a_token(source: &str) -> std::collections::HashSet<usize> {
    // Tokens come out of the lexer in source order and do not overlap, so
    // one forward walk over them serves every line start.
    // Only literal tokens hold source text as their value. An unterminated
    // string lexes as an error token running to the end of the input; the
    // lines after it are still code to re-indent.
    let spans: Vec<Span> = lex_with_eof(source)
        .iter()
        .filter(|t| {
            matches!(
                t.kind(),
                TokenKind::String(_)
                    | TokenKind::StringStart(_)
                    | TokenKind::StringSegment(_)
                    | TokenKind::StringEnd(_)
                    | TokenKind::Symbol(_)
            )
        })
        .map(crate::source_analysis::Token::span)
        .collect();
    let mut next = 0usize;
    let mut out = std::collections::HashSet::new();
    let mut line_start = 0usize;
    for (i, line) in source.split('\n').enumerate() {
        let offset = u32::try_from(line_start).unwrap_or(u32::MAX);
        while next < spans.len() && spans[next].end() <= offset {
            next += 1;
        }
        if spans
            .get(next)
            .is_some_and(|span| span.start() < offset && offset < span.end())
        {
            out.insert(i);
        }
        line_start += line.len() + 1;
    }
    out
}

/// The number of leading space/tab bytes in `line`.
fn leading_ws_len(line: &str) -> usize {
    line.bytes()
        .take_while(|&b| b == b' ' || b == b'\t')
        .count()
}

/// Whether `line` is blank: empty or only spaces/tabs, allowing the `\r` of
/// a CRLF line ending.
fn is_blank_line(line: &str) -> bool {
    let line = line.strip_suffix('\r').unwrap_or(line);
    leading_ws_len(line) == line.len()
}

/// Unparses a method signature for help display.
///
/// Renders `selector params -> ReturnType` without `sealed` prefix or ` =>` suffix.
/// Used by codegen to embed display signatures in `methodSignatures` maps.
#[must_use]
pub fn unparse_method_display_signature(method: &MethodDefinition) -> String {
    unparse_method_display_signature_doc(method).to_pretty_string()
}

/// Formats a Beamtalk source string using the unparser.
///
/// Runs the full pipeline: lex → parse → error-check → unparse → ensure
/// trailing newline → verify. Returns [`FormatError::ParseErrors`] if the
/// source has any `Severity::Error` diagnostic (formatting a broken file
/// could corrupt it). Otherwise the formatted text is checked against the
/// input before it is returned (BT-5183): it must re-parse cleanly, keep
/// every comment and parse to the same program. If any check fails the
/// formatter has a bug, and the error says what would have been lost, so
/// callers never write a lossy result to disk.
///
/// A leading UTF-8 byte order mark is kept, like CRLF line endings. After
/// that mark, the output is either empty or ends with a trailing newline.
/// This function is idempotent: formatting an already-formatted string produces the same
/// output.
///
/// # Errors
///
/// See [`FormatError`].
pub fn format_source(source: &str) -> Result<String, FormatError> {
    let tokens = lex_with_eof(source);
    let (module, diags) = parse(tokens);

    let has_errors = diags.iter().any(|d| d.severity == Severity::Error);
    if has_errors {
        return Err(FormatError::ParseErrors);
    }

    let formatted = unparse_module(&module);
    let formatted = if formatted.is_empty() || formatted.ends_with('\n') {
        formatted
    } else {
        format!("{formatted}\n")
    };
    let formatted = apply_line_endings(&formatted, layout_line_ending(source));
    // BT-5788: a UTF-8 byte order mark is kept, as CRLF is: the lexer skips
    // it, so the printer never sees it, and dropping it would change the
    // file's bytes without saying so.
    let formatted = if source.starts_with(BYTE_ORDER_MARK) {
        format!("{BYTE_ORDER_MARK}{formatted}")
    } else {
        formatted
    };

    round_trip::verify_round_trip(source, &module, &formatted)?;
    Ok(formatted)
}

/// [`format_source`] laid out to `length` columns (`[format] line-length`,
/// BT-6344). `format_source` is this at the line length in force on the
/// thread, the default outside a [`with_line_length`] scope.
///
/// # Errors
///
/// See [`FormatError`].
pub fn format_source_at(source: &str, length: LineLength) -> Result<String, FormatError> {
    with_line_length(length, || format_source(source))
}

/// The line ending of `source`'s layout (BT-5183): the shared
/// [`line_ending`] rule applied to the text outside multi-line literal
/// tokens, so a CRLF written inside a string or quoted symbol of an LF file
/// does not make the file count as CRLF.
fn layout_line_ending(source: &str) -> &'static str {
    let mut layout = String::with_capacity(source.len());
    for piece in split_at_multiline_tokens(source) {
        if let SourcePiece::Layout(text) = piece {
            layout.push_str(text);
        }
    }
    line_ending(&layout)
}

/// Rewrites every line break of the printer's output to `eol` (`"\n"` or
/// `"\r\n"`, from [`layout_line_ending`]; BT-5183).
///
/// The printer emits `\n` for its own layout but copies comment text
/// verbatim, so a CRLF file's comments arrive with a `\r` still attached.
/// String literals print CR and LF as `\r` and `\n` escapes, but a quoted
/// symbol (`#'a<newline>b'`) keeps its raw line break, which is part of its
/// value: a break inside such a token is copied unchanged.
fn apply_line_endings(printed: &str, eol: &str) -> String {
    let mut out = String::with_capacity(printed.len() + printed.len() / 16);
    for piece in split_at_multiline_tokens(printed) {
        match piece {
            SourcePiece::Layout(text) => {
                let lf = text.replace("\r\n", "\n");
                if eol == "\n" {
                    out.push_str(&lf);
                } else {
                    out.push_str(&lf.replace('\n', eol));
                }
            }
            SourcePiece::Token(text) => out.push_str(text),
        }
    }
    out
}

/// A piece of source text: layout (code, whitespace and comments) or the
/// whole of a token whose value holds a raw line break.
enum SourcePiece<'a> {
    Layout(&'a str),
    Token(&'a str),
}

/// `text` cut into alternating [`SourcePiece`]s, in order.
fn split_at_multiline_tokens(text: &str) -> Vec<SourcePiece<'_>> {
    let mut pieces = Vec::new();
    let mut copied = 0usize;
    for span in lex_with_eof(text)
        .iter()
        .map(crate::source_analysis::Token::span)
        .filter(|span| text[span.as_range()].contains('\n'))
    {
        pieces.push(SourcePiece::Layout(&text[copied..span.start() as usize]));
        pieces.push(SourcePiece::Token(&text[span.as_range()]));
        copied = span.end() as usize;
    }
    pieces.push(SourcePiece::Layout(&text[copied..]));
    pieces
}

/// Escapes an arbitrary string for embedding inside a Beamtalk double-quoted
/// string literal.
///
/// This is the one convention for tool-generated code (tool expressions, MCP
/// editing/evaluate surfaces, LSP commands): embedded quotes double (`""`),
/// matching the unparser's `string_content` leaf helper and `String
/// printString` (ADR 0138 "One mapping, every direction"), so generated
/// expressions are `fmt`-stable — `fmt` canonicalizes every embedded quote to
/// `""` doubling, and `\"` would not survive a format pass. Beamtalk strings
/// also treat `{` as the start of an interpolation sequence (ADR 0023), so a
/// literal `{` must be written as `\{`; a bare `}` needs no escape.
///
/// The escape order is significant: `\\` must be processed first so a caller-
/// supplied `\{` is rendered as `\\\{` (escaped backslash `\\` then escaped
/// brace `\{`) rather than `\\{` (escaped backslash followed by an unescaped
/// `{` that would start interpolation).
///
/// Control characters (CR/LF/TAB/NUL) deliberately pass through verbatim —
/// Beamtalk strings are multi-line, and generated expressions embed multi-line
/// sources readably. They still round-trip: raw controls re-lex to themselves.
/// This is the one intentional divergence from `string_content` and
/// `printString`, which use the `\r` `\n` `\t` `\0` spellings.
#[must_use]
pub fn escape_string_literal(s: &str) -> String {
    s.replace('\\', "\\\\")
        .replace('"', "\"\"")
        .replace('{', "\\{")
}

/// Renders a type annotation to its Beamtalk display form (e.g. `Integer`,
/// `String | Nil`, `List(Integer)`).
///
/// Used by codegen to build the `__signature__` string for value-type
/// auto-accessors, whose slot types come straight from the `StateDeclaration`
/// annotation rather than a full `MethodDefinition`.
#[must_use]
pub fn unparse_type_annotation_display(ty: &TypeAnnotation) -> String {
    unparse_type_annotation(ty).to_pretty_string()
}

/// The head of a `type` declaration as written, its parameter list
/// included: `Table(K, V)` for `type Table(K, V) = ...`, plain `Table` for
/// an alias without parameters (ADR 0164). The one rendering every display
/// of an alias declaration shares (hover, completion), so none can drop the
/// parameters.
#[must_use]
pub fn type_alias_head_display<'a>(
    name: &str,
    params: impl IntoIterator<Item = &'a str>,
) -> String {
    let params: Vec<&str> = params.into_iter().collect();
    if params.is_empty() {
        name.to_string()
    } else {
        format!("{name}({})", params.join(", "))
    }
}

/// Renders a literal AST node as Beamtalk source syntax (e.g. `"a ""quoted"" string"`,
/// `#'with space'`, `$\n`, `1.0`).
///
/// This is the single source of truth for literal-to-source rendering — used by
/// codegen doc comments, hover info, and generated stdlib metadata alike, so all
/// three agree on escaping/quoting rules instead of drifting.
#[must_use]
pub fn unparse_literal_display(lit: &Literal) -> String {
    unparse_literal(lit).to_pretty_string()
}

/// Builds a [`Document`] for a method display signature (no `sealed`, no ` =>`),
/// always on one line.
fn unparse_method_display_signature_doc(method: &MethodDefinition) -> Document<'static> {
    let parts = signature_parts(
        &method.selector,
        &method.parameters,
        unparse_type_annotation,
    );
    let return_type = method
        .return_type
        .as_ref()
        .map_or_else(nil, |ret| docvec![" -> ", unparse_type_annotation(ret)]);
    docvec![join_docs(parts, " "), return_type]
}

/// The signature of a declaration (method header, protocol or native
/// signature), laid out to fit: the keyword parts after the first go on lines
/// of their own, `continuation_indent` in; then a return type that still does
/// not fit beside the last part moves to such a line too, `->` leading it
/// (BT-6668, BT-6748); and a type that is too long by itself breaks inside its
/// type arguments. The caller supplies the enclosing [`group`].
fn unparse_declaration_signature(
    selector: &MessageSelector,
    parameters: &[ParameterDefinition],
    return_type: Option<&TypeAnnotation>,
    continuation_indent: isize,
) -> Document<'static> {
    let mut parts =
        signature_parts(selector, parameters, unparse_type_annotation_wrapping).into_iter();
    let mut first = parts.next().unwrap_or_else(nil);
    // A union (or `\`, `&`) that breaks in the first part has no `)` to mark
    // where it ends, so its members go in past the body's indent.
    if parameters.first().is_some_and(|p| {
        matches!(
            p.type_annotation,
            Some(
                TypeAnnotation::Union { .. }
                    | TypeAnnotation::Difference { .. }
                    | TypeAnnotation::Intersection { .. }
            )
        )
    }) {
        first = nest(continuation_indent, first);
    }
    let mut rest: Vec<Document<'static>> = parts.flat_map(|part| [break_("", " "), part]).collect();
    if let Some(ret) = return_type {
        // Its own group: a return type breaks away only when it has to, not
        // whenever the keyword parts do.
        rest.push(group(docvec![
            break_("", " "),
            "-> ",
            unparse_type_annotation_wrapping(ret)
        ]));
    }
    docvec![first, nest(continuation_indent, concat(rest))]
}

/// The selector-and-parameters portion of a signature — no return type, no
/// `sealed`/`internal`/`class` prefix, no trailing ` =>` — one [`Document`]
/// per keyword part (`at: index :: Integer`, `put: value`), or a single one
/// for a unary (`foo`) or binary (`+ other :: Number`) selector.
///
/// This is the one place that interleaves keyword parts with parameter
/// names/types — shared by [`unparse_method_display_signature_doc`] and
/// [`unparse_declaration_signature`], rather than each keeping its own
/// independently-drifting copy of the same loop. A missing binary
/// parameter (`parameters.first()` returns `None` — not producible by the
/// parser for a real method definition, but reachable for a
/// hand-constructed/synthesized one) degrades to the bare operator rather
/// than panicking, matching protocol signatures' existing behaviour and
/// AGENTS.md's "never panic on user input" rule.
fn signature_parts(
    selector: &MessageSelector,
    parameters: &[ParameterDefinition],
    annotation: fn(&TypeAnnotation) -> Document<'static>,
) -> Vec<Document<'static>> {
    let parameter = |keyword: Document<'static>, param: Option<&ParameterDefinition>| {
        let Some(param) = param else {
            return keyword;
        };
        let type_annotation = param
            .type_annotation
            .as_ref()
            .map_or_else(nil, |ty| docvec![" :: ", annotation(ty)]);
        docvec![keyword, " ", leaf::ident(&param.name.name), type_annotation]
    };
    match selector {
        MessageSelector::Unary(name) => vec![leaf::ident(name)],
        MessageSelector::Binary(op) => vec![parameter(leaf::ident(op), parameters.first())],
        MessageSelector::Keyword(parts) => parts
            .iter()
            .enumerate()
            .map(|(i, part)| parameter(unparse_keyword_part(part), parameters.get(i)))
            .collect(),
    }
}

// --- Document builders (pub(crate) for testing) ---

// --- Helper utilities ---

/// Joins a list of documents with a literal separator string.
fn join_docs(docs: Vec<Document<'static>>, sep: &'static str) -> Document<'static> {
    if docs.is_empty() {
        return nil();
    }
    let mut result: Vec<Document<'static>> = Vec::with_capacity(docs.len() * 2 - 1);
    let mut first = true;
    for doc in docs {
        if !first {
            result.push(Document::Str(sep));
        }
        result.push(doc);
        first = false;
    }
    concat(result)
}

// --- Tests ---
//
// All test code lives in `tests/`, split by feature: the per-feature files
// above, plus the property-based (`property_tests`) and corpus-wide
// conformance (`corpus_conformance_tests`) suites.
#[cfg(test)]
mod tests;
