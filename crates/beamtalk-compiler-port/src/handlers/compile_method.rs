// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `compile_method` request handler — the structured single-method
//! compile that backs the live-image write-surface (IDE save /
//! `compile:source:` / REPL `>>`).

use beamtalk_etf::{atom, binary_from_str as binary, map_get, term_to_bool, term_to_string};
use eetf::{Map, Term};

use super::analysis_prelude::{
    AmbientContext, SourceExtent, analyse_module, class_name_pairs, codegen_options,
    constructor_check_requested, extract_class_indexes, request_package,
};
use crate::decode::merge_method;
use crate::diagnostics::{
    DiagInfo, Warning, filter_error_diagnostics, near_miss_divider_warnings, partition_diagnostics,
};
use crate::respond::{
    compile_method_diagnostic_response, compile_method_ok_response, diagnostic_error_response,
    error_response, format_codegen_error, method_signature_terms, missing_header_response,
    with_verifier_warnings,
};

use beamtalk_core::ast::{Comment, CommentAttachment, CommentKind, MethodDefinition, Module};
use beamtalk_core::semantic_analysis::ProtocolSourceMap;
use beamtalk_core::source_analysis::{
    Diagnostic, MethodSide, Span, Token, TokenKind, class_definition_source, is_binary_selector,
    lex_with_eof, parse_method, replace_class_definition, resolve_method_span,
};
use beamtalk_core::unparse::{
    reshape_method_source, unparse_method_of, unparse_method_with_leading_comments,
    unwritten_comments,
};

use super::inline_definitions::derive_class_module_name;

/// A method source resolved against the selector the caller is patching
/// (BT-4911): the text that was actually parsed, plus that parse's outcome.
struct ResolvedMethodSource {
    /// The source that was parsed — `method_source` itself, or (for a bare
    /// body) with the `selector => ` header synthesised. Diagnostic spans and
    /// every later stage index into this text.
    source: String,
    /// `source` was a bare body, and its header is synthesised.
    bare_body: bool,
    method: Option<beamtalk_core::ast::MethodDefinition>,
    diagnostics: Vec<beamtalk_core::source_analysis::Diagnostic>,
}

/// The `whole_method` field of `request`: whether the sender edited the whole text of the
/// method (see [`keep_unmentioned`]).
fn whole_method(request: &Map) -> bool {
    map_get(request, "whole_method")
        .and_then(term_to_bool)
        .unwrap_or(false)
}

/// Give `method`, a new text for `standing`, what it says nothing about (BT-7103):
/// without a `///` comment or an `@expect` of its own it keeps the one that stands above
/// the method. A bare body names no header either, so it keeps the return type and the
/// modifiers. `whole` says that the sender edited the whole text of the method: what a
/// full definition leaves out is then deleted.
///
/// Returns whether anything was kept.
fn keep_unmentioned(
    method: &mut MethodDefinition,
    standing: &MethodDefinition,
    bare_body: bool,
    whole: bool,
) -> bool {
    let mut kept = false;
    if bare_body {
        kept |= standing.return_type.is_some() || standing.is_sealed || standing.is_internal;
        method.return_type.clone_from(&standing.return_type);
        method.is_sealed = standing.is_sealed;
        method.is_internal = standing.is_internal;
    } else if whole {
        return false;
    }
    if method.doc_comment.is_none() && standing.doc_comment.is_some() {
        method.doc_comment.clone_from(&standing.doc_comment);
        kept = true;
    }
    if method.expect.is_none() && standing.expect.is_some() {
        method.expect.clone_from(&standing.expect);
        kept = true;
    }
    kept
}

/// Resolve `method_source` to exactly one method definition, synthesising the
/// `selector => ` header for a bare body.
///
/// `compile:source:` / MCP `save_method` pass the method BODY only (the
/// selector travels separately); the IDE save passes a full definition. The
/// source is tried as given first, so a full definition — comment-led,
/// class-side, byte-for-byte — never goes through synthesis. Only when it does
/// not parse AND a `selector` is supplied is the header inserted, after any
/// leading whitespace and `///` block, and the result re-parsed. The opening
/// `//` comments go after the `=>`, where they are saved.
///
/// Only a unary header can be synthesised: the header of a keyword or binary
/// method names its parameters, which the selector alone does not. A source
/// without that header is `Err` with the message that says to send the whole
/// method (BT-6902).
///
/// When neither form parses, the original's diagnostics are kept if the parser
/// recovered a method with the requested selector (the header was there, the
/// body is broken); otherwise the synthesised form's (a broken bare body).
fn resolve_method_source(
    method_source: String,
    selector: Option<&str>,
) -> Result<ResolvedMethodSource, String> {
    let (method, diagnostics) = parse_method(lex_with_eof(&method_source));
    let selector = selector.filter(|s| !s.is_empty());
    let needs_header = match selector {
        Some(selector) if !filter_error_diagnostics(&diagnostics).is_empty() => {
            // The header was written iff the parser recovered a method for the
            // requested selector from the original text.
            method
                .as_ref()
                .is_none_or(|m| m.selector.name() != selector)
        }
        _ => false,
    };
    let Some(selector) = selector.filter(|_| needs_header) else {
        return Ok(ResolvedMethodSource {
            source: method_source,
            bare_body: false,
            method,
            diagnostics,
        });
    };
    if selector.ends_with(':') || is_binary_selector(selector) {
        // A header that is there but broken keeps the parser's own report.
        return if starts_with_header(&method_source, selector) {
            Ok(ResolvedMethodSource {
                source: method_source,
                bare_body: false,
                method,
                diagnostics,
            })
        } else {
            Err(missing_header_message(selector))
        };
    }
    let source = with_synthesised_header(&method_source, selector);
    let (method, diagnostics) = parse_method(lex_with_eof(&source));
    Ok(ResolvedMethodSource {
        source,
        bare_body: true,
        method,
        diagnostics,
    })
}

/// Whether `source` opens with the header of the keyword or binary `selector`,
/// after any `class` / `sealed` / `internal` modifiers.
fn starts_with_header(source: &str, selector: &str) -> bool {
    let first_part = selector.split_inclusive(':').next().unwrap_or(selector);
    beamtalk_core::source_analysis::lex_with_eof(source)
        .iter()
        .map(Token::kind)
        .find(|kind| {
            !matches!(kind, TokenKind::Identifier(word)
                if matches!(word.as_str(), "class" | "sealed" | "internal"))
        })
        .is_some_and(|kind| match kind {
            TokenKind::Keyword(part) | TokenKind::BinarySelector(part) => part == first_part,
            // Binary selectors with token kinds of their own.
            TokenKind::Arrow => first_part == "->",
            TokenKind::GtGt => first_part == ">>",
            _ => false,
        })
}

/// The warnings of a save. The whole class is analysed, so those about other
/// parts of it than the saved method (`saved`, its span in the merged source)
/// say so (BT-7059).
fn save_warnings(warnings: &[DiagInfo], class_name: &str, saved: Option<Span>) -> Vec<Warning> {
    warnings
        .iter()
        .map(|diag| {
            let mut warning = Warning::from(diag);
            if saved.is_some_and(|m| diag.start < m.start() || diag.end > m.end()) {
                warning.message = format!(
                    "Elsewhere in `{class_name}`, not in the saved method: {}",
                    warning.message
                );
            }
            warning
        })
        .collect()
}

/// A warning for each comment of `source`, the text of a saved method, that
/// `written`, what the save writes, does not hold: without it the comment is
/// lost silently (BT-7059). A comment above the header is the usual one, as a
/// method's text starts at its `///` block or header (ADR 0082); what already
/// stands there in the file (`standing`) stays, so it is not named.
pub(super) fn unsaved_comment_warnings(
    selector: &str,
    source: &str,
    written: &str,
    standing: &[Comment],
) -> Vec<Warning> {
    let kept = standing
        .iter()
        .fold(written.to_string(), |mut kept, comment| {
            let marker = match comment.kind {
                CommentKind::Doc => "///",
                CommentKind::Line if comment.glued => "//",
                CommentKind::Line => "// ",
            };
            kept.extend(["\n", marker, &comment.content]);
            kept
        });
    unwritten_comments(source, &kept)
        .into_iter()
        .map(|(line, comment)| Warning {
            message: format!(
                "The comment `{comment}` on line {line} of `{selector}` is not part of the \
                 method, so it is not saved"
            ),
            hint: Some(
                "Move it into the method body or its `///` doc comment, or add it to the file \
                 by editing the file"
                    .to_string(),
            ),
            ..Warning::default()
        })
        .collect()
}

/// The warning about a method that is saved with its body as typed (BT-7486).
fn kept_as_typed_warning(selector: &str, comment: &str) -> Warning {
    Warning {
        message: format!(
            "The body of `{selector}` is saved as you typed it, not laid out as `beamtalk fmt` \
             does: the comment `{comment}` is inside an expression, where it has no place"
        ),
        hint: Some("Move the comment to a line above the statement".to_string()),
        ..Warning::default()
    }
}

/// `merged`, the laid out text of `module`, with those definitions as typed that have a
/// comment the layout has no place for (BT-7486). `saved` names the method that was saved
/// with the text `recorded`; everything else has its text in `class_source`.
///
/// Each definition is compared with its own place in `merged` only: an equal comment
/// elsewhere in the class must not count for it.
fn with_definitions_as_typed(
    mut merged: String,
    class_source: &str,
    module: &Module,
    saved: (&str, &str, bool),
    recorded: &str,
) -> String {
    let lost = |text: &str, written: &str| {
        text.contains("//") && !unwritten_comments(text, written).is_empty()
    };
    if class_source.contains("//") {
        for class in &module.classes {
            let name = class.name.name.as_str();
            let (Ok(typed), Ok(written)) = (
                class_definition_source(class_source, name),
                class_definition_source(&merged, name),
            ) else {
                continue;
            };
            if lost(&typed.definition, &written.definition)
                && let Ok(replaced) = replace_class_definition(&merged, name, &typed.definition)
            {
                merged = replaced.merged;
            }
        }
    }
    let in_classes = module.classes.iter().flat_map(|class| {
        let name = class.name.name.as_str();
        let instance = class.methods.iter().map(move |m| (name, m, false));
        instance.chain(class.class_methods.iter().map(move |m| (name, m, true)))
    });
    let outside = module
        .method_definitions
        .iter()
        .map(|m| (m.class_name.name.as_str(), &m.method, m.is_class_method));
    for (name, method, is_class_method) in in_classes.chain(outside) {
        let selector = method.selector.name();
        let side = if is_class_method {
            MethodSide::Class
        } else {
            MethodSide::Instance
        };
        let text = if (name, selector.as_str(), is_class_method) == saved {
            recorded
        } else {
            let own = method.span.start() as usize..method.span.end() as usize;
            if !class_source.get(own).is_some_and(|own| own.contains("//")) {
                continue;
            }
            let (span, _) = resolve_method_span(class_source, name, &selector, side);
            let Ok(span) = span else { continue };
            &class_source[span.start() as usize..span.end() as usize]
        };
        let (span, _) = resolve_method_span(&merged, name, &selector, side);
        let Ok(span) = span else { continue };
        let place = span.start() as usize..span.end() as usize;
        let written = &merged[place.clone()];
        if lost(text, written)
            && let Some(mut text) = reshape_method_source(written, text.trim_end())
        {
            if written.ends_with('\n') {
                text.push('\n');
            }
            merged.replace_range(place, &text);
        }
    }
    merged
}

/// The error for a keyword or binary method sent without its header.
fn missing_header_message(selector: &str) -> String {
    let header = if selector.ends_with(':') {
        selector
            .split_inclusive(':')
            .enumerate()
            .map(|(i, part)| format!("{part} arg{}", i + 1))
            .collect::<Vec<_>>()
            .join(" ")
    } else {
        format!("{selector} other")
    };
    format!(
        "The method header of `{selector}` is missing, and only the header names its \
         parameters. Send the whole method, header included: `{header} => ...`"
    )
}

/// Parse `method_source` as exactly one method definition (see
/// [`resolve_method_source`]), or return a ready error response.
fn parse_method_source(
    method_source: String,
    selector: Option<&str>,
) -> Result<(MethodDefinition, String, bool), Term> {
    let resolved = resolve_method_source(method_source, selector).map_err(|message| {
        // About the text as a whole: the empty span reports line 1.
        let diagnostic = Diagnostic::error(message, Span::default());
        diagnostic_error_response(&[&diagnostic], "", &ProtocolSourceMap::new())
    })?;
    let errors = filter_error_diagnostics(&resolved.diagnostics);
    if !errors.is_empty() {
        return Err(diagnostic_error_response(
            &errors,
            &resolved.source,
            &ProtocolSourceMap::new(),
        ));
    }
    let (source, bare_body) = (resolved.source, resolved.bare_body);
    resolved
        .method
        .map(|method| (method, source, bare_body))
        .ok_or_else(|| {
            error_response(&["method_source is not a single method definition".to_string()])
        })
}

/// Handle a `complete_method_source` request (BT-4911): the method definition
/// text for `source` patching `selector` — `source` unchanged when it already
/// carries its header (or no `selector` is given), else with `selector => `
/// synthesised in front of the body. A pure text transform that shares
/// [`resolve_method_source`] with `compile_method`, for callers that splice the
/// text themselves (a protocol provision patch) and so need the complete
/// definition rather than a compile.
///
/// With `standing`, the text of the method that `source` replaces, the result also has
/// what `source` leaves out of it (see [`keep_unmentioned`]).
///
/// Request fields: `source` (binary), `selector` (binary), `standing` (optional binary),
/// `whole_method` (as for `compile_method`).
/// Response: `#{status => ok, source => <<...>>}`; parse problems are NOT
/// reported here — the caller's own compile/splice step surfaces them. The one
/// exception is a keyword or binary method without its header, which there is
/// no complete definition for.
pub(crate) fn handle_complete_method_source(request: &Map) -> Term {
    let Some(source) = map_get(request, "source").and_then(term_to_string) else {
        return error_response(&["Missing or invalid 'source' field".to_string()]);
    };
    let selector = map_get(request, "selector").and_then(term_to_string);
    let mut resolved = match resolve_method_source(source, selector.as_deref()) {
        Ok(resolved) => resolved,
        Err(message) => return missing_header_response(message),
    };
    let standing = map_get(request, "standing")
        .and_then(term_to_string)
        .and_then(|text| parse_method(lex_with_eof(&text)).0);
    if let (Some(method), Some(standing)) = (&mut resolved.method, &standing)
        && filter_error_diagnostics(&resolved.diagnostics).is_empty()
        && keep_unmentioned(method, standing, resolved.bare_body, whole_method(request))
    {
        resolved.source = unparse_method_with_leading_comments(method);
    }
    Term::from(Map::from([
        (atom("status"), atom("ok")),
        (atom("source"), binary(&resolved.source)),
    ]))
}

/// Where the `//` comments that open a bare body start in `prefix`, the trivia
/// ahead of its first token: the first such line after any `///` line, or the
/// end of `prefix` when there is none.
fn opening_comments_start(prefix: &str) -> usize {
    let mut start = prefix.len();
    let mut offset = 0;
    for line in prefix.split_inclusive('\n') {
        let text = line.trim_start();
        if text.starts_with("///") && !text.starts_with("////") {
            start = prefix.len();
        } else if text.starts_with("//") {
            start = start.min(offset);
        }
        offset += line.len();
    }
    start
}

/// Insert `selector => ` before the first real token of `source`, keeping any
/// leading whitespace and `///` doc block in front of it. The `//` comments that
/// open the body go after the `=>`, where they are part of the method and so are
/// saved (BT-7059).
fn with_synthesised_header(source: &str, selector: &str) -> String {
    let tokens = beamtalk_core::source_analysis::lex_with_eof(source);
    let body_start = tokens
        .iter()
        .map(|t| t.span().start() as usize)
        .next()
        .map_or(source.len(), |start| start.min(source.len()));
    let (prefix, body) = source.split_at(body_start);
    let (prefix, comments) = prefix.split_at(opening_comments_start(prefix));
    if !comments.is_empty() {
        let comments = comments.trim_start();
        return format!("{prefix}{selector} =>\n  {comments}{body}");
    }
    // A doc-only source ending mid-comment (no trailing newline) would swallow
    // the header onto the comment line: start it on a fresh line.
    let separator = match prefix.chars().last() {
        Some(c) if !c.is_whitespace() => "\n",
        _ => "",
    };
    // A body that opens with `@expect` needs its own line: on the `=>` line the
    // directive reads as a declaration-level one (BT-6839).
    let after_arrow = match tokens
        .first()
        .map(beamtalk_core::source_analysis::Token::kind)
    {
        Some(beamtalk_core::source_analysis::TokenKind::AtExpect) => "\n  ",
        _ => " ",
    };
    format!("{prefix}{separator}{selector} =>{after_arrow}{body}")
}

/// Handle a `compile_method` request — the structured single-method compile that
/// backs the live-image write-surface (IDE save / `compile:source:` / REPL `>>`).
///
/// Inputs:
///   - `class_source`: the current full class definition,
///   - `method_source`: a full method definition, or (with `selector`) the BARE
///     method body (comments and all) — NO `Class >>` prefix,
///   - `selector` (optional): the selector the caller is patching; when
///     `method_source` does not parse as a method definition, the
///     `selector => ` header is synthesised in front of it (BT-4911),
///   - `is_class_method`: instance-side vs class-side,
///   - `whole_method` (optional): `method_source` is all there is to the method, so a
///     `///` comment or `@expect` it does not have is deleted, not kept,
///   - plus the usual `module_name` override, `source_path`, and class indexes.
///
/// The method is parsed standalone (so its source round-trips byte-for-byte),
/// merged into the parsed class via the SAME `merge_method` path the file/`>>`
/// compile uses, and codegen'd. The response carries the compiled module AND the
/// method source (`unparse_method`) for the `ChangeLog`. This is the
/// rock-solid replacement for the textual `Class >> <source>` wrap.
#[allow(clippy::too_many_lines)]
pub(crate) fn handle_compile_method(request: &Map) -> Term {
    let Some(class_source) = map_get(request, "class_source").and_then(term_to_string) else {
        return error_response(&["Missing or invalid 'class_source' field".to_string()]);
    };
    let Some(method_source) = map_get(request, "method_source").and_then(term_to_string) else {
        return error_response(&["Missing or invalid 'method_source' field".to_string()]);
    };
    let is_class_method = map_get(request, "is_class_method")
        .and_then(term_to_bool)
        .unwrap_or(false);
    let stdlib_mode = map_get(request, "stdlib_mode")
        .and_then(term_to_bool)
        .unwrap_or(false);
    // BT-4322: same project-scope treatment as `handle_compile` — a method
    // patch typechecks in its class's file context, so the project's
    // aliases, FFI registry, and `[diagnostics]` table apply here too (same
    // session-wins merge and stdlib/manifest-less fallbacks).
    let source_path = map_get(request, "source_path").and_then(term_to_string);
    // A method patch is never part of a `load_project` batch: always verify
    // the project scope afresh.
    let scope = crate::project_context::RequestScope::for_source(
        source_path.as_deref().filter(|_| !stdlib_mode),
        None,
    )
    .in_workspace(request);
    // A patch carries only its class, not the file's `type` declarations,
    // so the file's own on-disk aliases stay in scope.
    let package = match request_package(request, &scope, SourceExtent::Part) {
        Ok(package) => package,
        Err(resp) => return resp,
    };

    // 1. Parse the method source standalone. When the caller names the
    //    `selector` and the source is a bare body (no `selector =>` header),
    //    the header is synthesised first (BT-4911) — see `parse_method_source`.
    let selector_hint = map_get(request, "selector").and_then(term_to_string);
    let (mut method, parsed_source, bare_body) =
        match parse_method_source(method_source, selector_hint.as_deref()) {
            Ok(parsed) => parsed,
            Err(resp) => return resp,
        };
    // A header that says `class` is a class-side method. Compiling it onto the
    // instance side would install it on the wrong side and leave the
    // class-side method untouched (BT-5421), so refuse it loudly; the caller
    // passes the side (`is_class_method`) it means.
    if method.is_class_method && !is_class_method {
        return error_response(&[format!(
            "`class {}` is a class-side method; save it on the class side",
            method.selector.name()
        )]);
    }
    // The other way round, a bare body or a header without `class` saved on the
    // class side IS a class-side method. The AST says so from here on, so the
    // recorded source carries the `class ` prefix that its place in the file
    // needs: a flush writes that text as it is (BT-6900).
    method.is_class_method = is_class_method;

    let selector = method.selector.name().to_string();

    // 2. Parse the existing class. Initial parse diagnostics are intentionally
    //    discarded: in the workspace flow `class_source` is always the
    //    `merged_class_source` produced by a previous successful `compile_method`,
    //    so it is syntactically clean. Diagnostics are computed post-merge on the
    //    re-parsed merged source (below), where spans share one coordinate system.
    let class_tokens = beamtalk_core::source_analysis::lex_with_eof(&class_source);
    let (mut module, _class_parse_diags) = beamtalk_core::source_analysis::parse(class_tokens);
    // A same-file extension in the stored class source is part of the class
    // (BT-4721), so the patch and the re-unparsed source carry it in the body.
    let _ = beamtalk_core::compilation::fold_same_file_extensions(&mut module);

    if module.classes.is_empty() {
        return error_response(&["class_source contains no class definition".to_string()]);
    }
    // Pick the class to patch: the caller's `class_name` when given (a
    // class_source may legitimately define more than one class — REPL inline
    // multi-class, dependency files), else the sole/first class.
    let target_name = map_get(request, "class_name").and_then(term_to_string);
    let target_idx = target_name
        .as_deref()
        .and_then(|n| module.classes.iter().position(|c| c.name.name == n))
        .unwrap_or(0);
    let class_name = module.classes[target_idx].name.name.to_string();

    // 3. Merge the method into the target class (replace-or-add) via the shared path.
    // What stands above the method in the file is not part of an edit of it, so
    // it stays in the class source as it was; a new method has nothing there.
    let recorded_method_source;
    let unsaved_comments;
    let kept_as_typed;
    {
        let class = &mut module.classes[target_idx];
        let methods = if is_class_method {
            &mut class.class_methods
        } else {
            &mut class.methods
        };
        let standing_method = methods.iter().find(|m| m.selector.name() == selector);
        if let Some(standing) = standing_method {
            keep_unmentioned(&mut method, standing, bare_body, whole_method(request));
        }
        let standing = standing_method
            .map(|m| m.comments.clone())
            .unwrap_or_default();
        // The recorded form comes straight from the AST, so the source the
        // workspace records is exactly what `unparse_method` re-emits.
        // This text goes to the `ChangeLog` and is written back on flush, so it keeps
        // the operand parentheses the user wrote — as does reflection
        // (`methodSource`) from the compiled module, where codegen restores the
        // parentheses its peel removed (BT-4059).
        recorded_method_source = unparse_method_of(&method, &parsed_source);
        kept_as_typed = unwritten_comments(
            &recorded_method_source,
            &beamtalk_core::unparse::unparse_method(&method),
        )
        .into_iter()
        .next()
        .map(|(_, comment)| kept_as_typed_warning(&selector, &comment));
        unsaved_comments = unsaved_comment_warnings(
            &selector,
            &parsed_source,
            &recorded_method_source,
            &standing.leading,
        );
        method.comments = CommentAttachment {
            trailing: method.comments.trailing.take(),
            ..standing
        };
        merge_method(methods, method);
    }

    // The merged MODULE, unparsed, is the new canonical class source the
    // workspace stores for the next patch. Unparsing the whole module (not just
    // the target class) preserves any sibling classes in a multi-class source —
    // matching the textual accumulation path it replaces — so the stored source
    // stays a clean inline definition with no `Class >>` extension accumulation.
    //
    // A definition with a comment that has no place in the layout stands there as it was
    // typed (BT-7486): the saved method, and what had one before.
    let merged_class_source = with_definitions_as_typed(
        beamtalk_core::unparse::unparse_module(&module),
        &class_source,
        &module,
        (&class_name, &selector, is_class_method),
        &recorded_method_source,
    );

    // Re-parse the merged source so EVERY span — for diagnostics AND codegen —
    // shares one coordinate system rooted at `merged_class_source`. The patched
    // method was parsed standalone (its span indexes into the bare `method_source`)
    // while the surviving methods index into `class_source`; the AST merge left
    // those two span bases mixed in `module`. Re-parsing the unparsed merge rebases
    // them all, so `span_to_line` annotates the freshly-patched method with the
    // right BEAM line and semantic diagnostics resolve against a
    // single coherent source — no fragile per-diagnostic source
    // routing. `unparse_module` round-trips a valid module, so the re-parse is
    // clean; a non-empty diag list here means an unparser regression.
    let merged_tokens = beamtalk_core::source_analysis::lex_with_eof(&merged_class_source);
    let (merged_module, merged_parse_diags) = beamtalk_core::source_analysis::parse(merged_tokens);
    // `unparse_module` round-trips a valid module, so a non-empty diag list here is
    // an unparser regression, not user error. Fail loudly in debug (CI/tests); in
    // release, surface an internal error rather than leaking parse diagnostics —
    // rendered against an internal canonical string — to a user who wrote valid
    // code (`debug_assert!` is elided in release).
    debug_assert!(
        merged_parse_diags.is_empty(),
        "unparse_module produced source that failed to re-parse: {merged_parse_diags:?}"
    );
    if !merged_parse_diags.is_empty() {
        return error_response(&[format!(
            "internal error: re-parsing the merged class source produced {} diagnostic(s); \
             this indicates an unparser regression, not a problem with your code",
            merged_parse_diags.len()
        )]);
    }

    // Locate the freshly-patched method in the re-parsed module so method-body
    // diagnostics can be reported relative to the method snippet the user edits
    // Its span indexes into `merged_class_source`, the same
    // coordinate system as every diagnostic span.
    let patched_method = merged_module
        .classes
        .iter()
        .find(|c| c.name.name == class_name)
        .and_then(|c| {
            let methods = if is_class_method {
                &c.class_methods
            } else {
                &c.methods
            };
            methods.iter().find(|m| m.selector.name() == selector)
        });
    let patched_method_span = patched_method.map(|m| m.span);
    // ADR 0105 Phase 1: declared signature of the patched method, read
    // from the re-parsed merged module so it reflects exactly what was installed
    // (not the standalone pre-merge parse). Falls back to "Dynamic"/no params in
    // the never-should-happen case the method isn't found post-merge.
    let (patched_return_type, patched_param_types) = patched_method.map_or_else(
        || ("Dynamic".to_string(), Vec::new()),
        method_signature_terms,
    );

    let (class_module_index, class_superclass_index) = match extract_class_indexes(request) {
        Ok(indexes) => indexes,
        Err(resp) => return resp,
    };

    // 4. Full semantic analysis on the MERGED module — catches method errors in
    //    class context (undefined fields, type errors). Every diagnostic span
    //    indexes into `merged_class_source`; method-body errors are then reported
    //    relative to the patched method (so the method editor shows a snippet-local
    //    line) while rarer class-context errors keep their merged-source line — all
    //    accurate and in-range.
    // `compute_diagnostics_and_analysis` additionally returns the
    // full `AnalysedModule` for the already-merged `merged_module`: its prepared
    // tree is what codegen compiles below.
    let (all_diagnostics, analysis) = analyse_module(
        &merged_module,
        merged_parse_diags,
        AmbientContext {
            known_vars: &[],
            package: &package,
            scope: &scope,
            stdlib_mode,
            stdlib_shadowing: false,
            extra: Vec::new(),
            loaded_superclasses: &class_superclass_index,
            // Lines of warnings, like those of the other class-context ones,
            // are the merged source's.
            source: Some(&merged_class_source),
        },
    );
    let referenced_aliases = analysis.referenced_aliases.clone();
    let error_diags = filter_error_diagnostics(&all_diagnostics);
    let (_, warnings) = partition_diagnostics(&all_diagnostics);
    if !error_diags.is_empty() {
        return compile_method_diagnostic_response(
            &error_diags,
            &merged_class_source,
            patched_method_span,
            package.protocol_sources(),
        );
    }

    // 5. Package-qualified module name (via override) + codegen — identical to
    //    the file/extension compile path, so the installed module matches.
    let module_name_override = map_get(request, "module_name").and_then(term_to_string);
    let module_name =
        derive_class_module_name(&class_name, module_name_override.as_deref(), stdlib_mode);
    let classes = class_name_pairs(&merged_module);
    let mut warning_msgs = save_warnings(&warnings, &class_name, patched_method_span);
    warning_msgs.extend(near_miss_divider_warnings(&recorded_method_source));
    warning_msgs.extend(unsaved_comments);
    let is_kept_as_typed = kept_as_typed.is_some();
    warning_msgs.extend(kept_as_typed);

    // Lower the analysed (prepared) tree at the driver boundary; codegen
    // compiles it as is.
    let mut analysis = analysis;
    beamtalk_core::semantic_analysis::lower_analysed_module_for_codegen(&mut analysis);
    let options = codegen_options(
        &module_name,
        &merged_class_source,
        &scope,
        package,
        (class_module_index, class_superclass_index),
        source_path.as_deref(),
    )
    .with_constructor_check(constructor_check_requested(request));
    match beamtalk_codegen::core_erlang::generate_analysed_module_surfacing_verifier(
        analysis, options,
    ) {
        Ok((code, verifier_diagnostics)) => compile_method_ok_response(
            &code,
            &module_name,
            &classes,
            &selector,
            is_class_method,
            &recorded_method_source,
            is_kept_as_typed,
            &merged_class_source,
            &patched_return_type,
            &patched_param_types,
            &with_verifier_warnings(&warning_msgs, &verifier_diagnostics),
            &referenced_aliases,
        ),
        // Codegen spans are now relative to the re-parsed merged module, so the
        // error location resolves against the merged source.
        Err(e) => error_response(&[format_codegen_error(&e, &merged_class_source)]),
    }
}
