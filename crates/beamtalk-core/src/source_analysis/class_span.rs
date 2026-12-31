// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Byte-span resolver for a class's header + state declarations (ADR 0082
//! extension).
//!
//! **DDD Context:** Source Analysis (Compilation context per ADR 0082).
//!
//! Given the source text of a `.bt` file and a target class name,
//! [`resolve_class_span`] returns the byte span of that class's declaration
//! line through its last `state:`/`field:` declaration — **never** its
//! methods.
//!
//! # Why this exists, and why it stops before the methods
//!
//! The cockpit `:def` tab's "Compile" action recompiles a small,
//! *synthesized* skeleton of an already-loaded class:
//! `beamtalk_repl_ops_browse:class_definition_text/7` builds it purely from
//! runtime reflection — `{modifier keywords }{Superclass} subclass: {Name}`
//! plus one `field:`/`state:` line (with its own `:: Type` annotation where
//! declared) per instance variable — and explicitly carries **no method
//! bodies** ("Pharo convention", per that function's own doc). This resolver
//! exists to compute the byte range in the on-disk file that a `Workspace
//! flush` of that skeleton is allowed to touch: this module's own
//! [`resolve_class_in_module`] doc and test suite are the record of *why*
//! the span must never reach past the last state declaration.
//!
//! Naively using the whole `ClassDefinition::span` (header through the last
//! *method*) would make a flush splice the header+state skeleton over the
//! header+state+**all methods** region — permanently erasing every method's
//! source from the file on disk. This module's span deliberately ends at
//! the last `state:`/`field:` declaration (or the header line itself, when
//! there is none) specifically so a flush can never reach a method.
//!
//! `state:`/`field:` declarations are legal Beamtalk anywhere in a class body
//! (interleaved with, or after, methods), so "the last state declaration"
//! must be read positionally, not by parse-list order, and is additionally
//! clamped to never extend past the start of the *first* method (instance or
//! class-side) in the class — even if that means excluding a state
//! declaration that textually follows an earlier method. See this module's
//! test `excludes_a_method_that_precedes_a_later_state_declaration`.
//!
//! This span backs the CHANGES-dock diff
//! (`beamtalk_workspace_changelog_views:disk_class_body/3`, read-only) and,
//! with [`replace_class_definition`], what a definition typed for a class that
//! has a file replaces, in the image and in the file (BT-6973). A declaration
//! *after* a method is outside the span: the merged source for the image takes
//! it out, and `beamtalk_repl_loader_changelog_entries:class_def_entry/4`
//! refuses to flush, because writing over the span would declare it twice.
//!
//! # Span boundaries — also EXCLUDES the doc comment
//!
//! Unlike [`crate::source_analysis::method_span::resolve_method_span`], which
//! pulls a method's leading `///` doc comment into its span (the
//! method editor round-trips the whole definition, doc comment included),
//! this resolver's span starts at the class's own declaration line and never
//! backs up across `///` lines. The `:def` tab's skeleton never carries the
//! doc comment either (it is a separate, independently-fetched surface —
//! `browse_class_definition/1`'s `comment` field, the class's
//! comment on its page in the IDE).
//!
//! - **start**: the beginning of the class's own declaration line (including
//!   indentation and any leading modifier keywords, which are part of
//!   `ClassDefinition::span`). A file-level license header, a plain `//`
//!   comment, or the class's own `///` doc comment above it are never pulled
//!   in.
//! - **end**: the byte immediately after the trailing newline of the last
//!   line that belongs to the header (including a `handleScope:`,
//!   `shapeVersion:` or `uses:` clause on a line of its own) or to a
//!   `state:`/`field:` declaration above the first method.
//!
//! Splicing `source[span]` back into `source` at `span` is an exact no-op,
//! same guarantee as the method-span resolver — and, unlike a first version
//! of this module, is also guaranteed to never include a method's bytes.

use ecow::EcoString;

use crate::ast::{ClassDefinition, SlotKind};
use crate::source_analysis::method_span::{
    definition_span, doc_block_start, extend_to_line_end, line_start, span_from_expect,
};
use crate::source_analysis::{Diagnostic, Severity, Span, Token, lex_with_eof, parse};

/// Why a class span could not be resolved. Never panics on well-formed or
/// malformed input.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ClassSpanResolveError {
    /// No class with the requested name was found in the source.
    ClassNotFound {
        /// The class name that was searched for.
        class: String,
    },
    /// More than one class definition matched the requested name — the
    /// source is malformed (duplicate class declarations) or the resolver
    /// cannot disambiguate.
    Ambiguous {
        /// The class name that matched more than once.
        class: String,
        /// How many definitions matched.
        count: usize,
    },
}

impl std::fmt::Display for ClassSpanResolveError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            ClassSpanResolveError::ClassNotFound { class } => {
                write!(f, "class `{class}` not found in source")
            }
            ClassSpanResolveError::Ambiguous { class, count } => {
                write!(f, "class `{class}` is ambiguous ({count} definitions)")
            }
        }
    }
}

impl std::error::Error for ClassSpanResolveError {}

/// Resolve the byte span of `class`'s declaration line through its last
/// `state:`/`field:` declaration in `source` (ADR 0082 extension).
///
/// See the module doc for why this stops before any method — it is the
/// load-bearing property of this resolver. Parser [`Diagnostic`]s produced
/// while parsing `source` are returned alongside the result, same convention
/// as `resolve_method_span`.
pub fn resolve_class_span(
    source: &str,
    class: &str,
) -> (Result<Span, ClassSpanResolveError>, Vec<Diagnostic>) {
    let tokens = lex_with_eof(source);
    let (module, diagnostics) = parse(tokens);
    let result = find_class_definition(&module, class)
        .map(|class_def| class_header_and_state_span(source, class_def));
    (result, diagnostics)
}

/// Where a new method of `class` (a class or a protocol) goes in `source`: the
/// byte offset of the line after the last line of its body.
///
/// Whatever follows the body, such as a type alias or a `Class >> selector`
/// definition, ends it for the parser, so a method written further down is not
/// part of the class and the file no longer parses (BT-6940). Indented comment
/// lines directly below the last member belong to the body.
///
/// The offset is the end of the source when the body's last line has no newline.
pub fn resolve_method_insertion(
    source: &str,
    class: &str,
) -> (Result<u32, ClassSpanResolveError>, Vec<Diagnostic>) {
    let (module, diagnostics) = parse(lex_with_eof(source));
    let protocol = module
        .protocols
        .iter()
        .find(|protocol| protocol.name.name.as_str() == class);
    let body = match protocol {
        Some(protocol) => Ok(protocol.span),
        None => find_class_definition(&module, class).map(|class_def| class_def.span),
    };
    let insertion = body.map(|span| {
        let mut end = extend_to_line_end(source, span.end());
        loop {
            let line = source[end as usize..].split_inclusive('\n').next();
            match line {
                Some(line) if is_indented_comment(line) => end = extend_to_line_end(source, end),
                _ => break end,
            }
        }
    });
    (insertion, diagnostics)
}

/// A `///` line documents the definition after it, so it is not part of the body.
fn is_indented_comment(line: &str) -> bool {
    let text = line.trim_start();
    line.starts_with([' ', '\t']) && text.starts_with("//") && !text.starts_with("///")
}

/// The one definition of `class` in `module`.
///
/// # Errors
///
/// [`ClassSpanResolveError`] when there is none, or more than one.
pub fn find_class_definition<'a>(
    module: &'a crate::ast::Module,
    class: &str,
) -> Result<&'a ClassDefinition, ClassSpanResolveError> {
    let matches: Vec<&ClassDefinition> = module
        .classes
        .iter()
        .filter(|class_def| class_def.name.name.as_str() == class)
        .collect();

    match matches.len() {
        0 => Err(ClassSpanResolveError::ClassNotFound {
            class: class.to_string(),
        }),
        1 => Ok(matches[0]),
        count => Err(ClassSpanResolveError::Ambiguous {
            class: class.to_string(),
            count,
        }),
    }
}

/// Where the declaration of a class starts, without its `///` comment: the start of the
/// span that [`resolve_class_span`] answers.
#[must_use]
pub fn class_declaration_start(source: &str, class_def: &ClassDefinition) -> u32 {
    line_start(source, class_def.span.start())
}

/// The class's definition as written in `source`: its header (modifiers,
/// superclass, type parameters, `native:`, `handleScope:`, `shapeVersion:`,
/// `uses:`) and its `state:`/`field:` declarations, with their comments, and
/// no method (BT-6973).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ClassDefinitionSource {
    /// The definition's text, without a trailing newline. A declaration written
    /// below a method follows the others.
    pub definition: String,
    /// Each declared field and the text of its default value, in source order.
    pub fields: Vec<(String, Option<String>)>,
    /// The `///` comment above the class without its marks, the lines that
    /// [`replace_class_definition`] replaces. `None` without one.
    pub comment: Option<String>,
}

/// Where the `///` lines directly above `class_def` start; its own line without any.
fn class_doc_start(source: &str, class_def: &ClassDefinition) -> u32 {
    doc_block_start(source, line_start(source, class_def.span.start()))
}

/// The header and the fields as they are written, those below a method at the end.
fn written_definition(source: &str, class_def: &ClassDefinition) -> String {
    let mut definition = slice(source, class_header_and_state_span(source, class_def))
        .trim_end()
        .to_string();
    for span in state_spans_below_a_method(source, class_def) {
        definition.push('\n');
        definition.push_str(slice(source, span).trim_end());
    }
    definition
}

/// The definition of `class` as `source` writes it. See
/// [`ClassDefinitionSource`].
///
/// # Errors
///
/// When `source` does not define `class`, or defines it more than once.
pub fn class_definition_source(
    source: &str,
    class: &str,
) -> Result<ClassDefinitionSource, ClassSpanResolveError> {
    let (module, _diagnostics) = parse(lex_with_eof(source));
    let class_def = find_class_definition(&module, class)?;
    let definition = written_definition(source, class_def);
    let fields = class_def
        .state
        .iter()
        .map(|field| {
            let default = field
                .default_value
                .as_ref()
                .map(|value| slice(source, value.span()).to_string());
            (field.name.name.to_string(), default)
        })
        .collect();
    let header = line_start(source, class_def.span.start());
    let doc: Vec<&str> = source[class_doc_start(source, class_def) as usize..header as usize]
        .lines()
        .map(|line| {
            let text = line.trim();
            let text = text.strip_prefix("///").unwrap_or(text);
            text.strip_prefix(' ').unwrap_or(text)
        })
        .collect();
    Ok(ClassDefinitionSource {
        definition,
        fields,
        comment: (!doc.is_empty()).then(|| doc.join("\n")),
    })
}

/// The class whose definition `source` begins with, and the byte offset where that
/// definition ends, when it is one class with a header and fields but no method
/// (BT-6973). Only expressions may follow it (BT-6981). `None` for any other text,
/// also one with a syntax error.
pub fn leading_class_definition(source: &str) -> Option<(String, u32)> {
    let (module, diagnostics) = parse(lex_with_eof(source));
    let [class_def] = module.classes.as_slice() else {
        return None;
    };
    let no_other_definition = module.method_definitions.is_empty()
        && module.protocols.is_empty()
        && module.type_aliases.is_empty()
        && module.native_declarations.is_empty()
        && first_method_start(class_def).is_none()
        && !diagnostics.iter().any(|d| d.severity == Severity::Error);
    if !no_other_definition {
        return None;
    }
    let end = match module
        .expressions
        .iter()
        .map(|statement| statement.expression.span().start())
        .min()
    {
        None => u32::try_from(source.len()).ok()?,
        Some(start) if start < class_def.span.start() => return None,
        Some(start) => class_header_and_state_span(source, class_def)
            .end()
            .min(start),
    };
    Some((class_def.name.name.to_string(), end))
}

/// A class's definition replaced in a source, see [`replace_class_definition`].
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ClassDefinitionReplacement {
    /// The source with the new definition and the class's own methods.
    pub merged: String,
    /// Where the definition stood in the source.
    pub span: Span,
    /// What stands at `span` now.
    pub replacement: String,
    /// The whole old definition: the class's `///` comment, its header and its
    /// fields, also those below a method.
    pub previous: String,
    /// The whole new definition, with the old `///` comment when the new text
    /// has none.
    pub current: String,
    /// Whether the source also declares a field below a method. `merged` no
    /// longer has that declaration, but writing `replacement` over `span` leaves
    /// it there.
    pub state_below_a_method: bool,
    /// How many methods the class keeps, both sides.
    pub methods: usize,
    /// The parts the old definition has and the new one has not, for a reader:
    /// `internal`, `uses: Comparable`, `default value of x`, `// a comment`.
    pub missing: Vec<String>,
}

/// Replace the header and fields of `class` in `source` with `definition`, a
/// text [`leading_class_definition`] accepts for that class. Its methods stay
/// (BT-6973). A `///` comment above the class is replaced only when `definition`
/// has one.
///
/// With another comment and nothing else that is new, header and fields stay as they are
/// written, and a field below a method stays there. `previous` and `current` are then
/// without it.
///
/// # Errors
///
/// When `source` or `definition` does not define `class`, or defines it more than
/// once.
pub fn replace_class_definition(
    source: &str,
    class: &str,
    definition: &str,
) -> Result<ClassDefinitionReplacement, ClassSpanResolveError> {
    let (module, _diagnostics) = parse(lex_with_eof(source));
    let old = find_class_definition(&module, class)?;
    let standalone = module
        .method_definitions
        .iter()
        .filter(|m| m.class_name.name.as_str() == class)
        .count();
    let methods = old.methods.len() + old.class_methods.len() + standalone;
    if let Some(comment) = only_the_comment(source, old, definition, class)? {
        let header = class_header_and_state_span(source, old);
        let span = Span::new(class_doc_start(source, old), header.end());
        let replacement = format!("{comment}{}", slice(source, header));
        let mut merged = source.to_string();
        merged.replace_range(span.start() as usize..span.end() as usize, &replacement);
        return Ok(ClassDefinitionReplacement {
            merged,
            span,
            previous: slice(source, span).trim_end().to_string(),
            current: replacement.trim_end().to_string(),
            replacement,
            state_below_a_method: false,
            methods,
            missing: Vec::new(),
        });
    }
    let definition = &indent_definition_body(definition, class)?;
    let (new_module, _diagnostics) = parse(lex_with_eof(definition));
    let new = find_class_definition(&new_module, class)?;

    let new_start = class_doc_start(definition, new);
    let header = class_header_and_state_span(source, old);
    let documented = Span::new(class_doc_start(source, old), header.end());
    let brings_doc = new_start < line_start(definition, new.span.start());
    let span = if brings_doc { documented } else { header };
    let mut replacement = definition[new_start as usize..].trim_end().to_string();
    if slice(source, span).ends_with('\n') {
        replacement.push('\n');
    }

    let below = state_spans_below_a_method(source, old);
    let mut previous = slice(source, documented).trim_end().to_string();
    for state in &below {
        previous.push('\n');
        previous.push_str(slice(source, *state).trim_end());
    }
    let current = format!(
        "{}{}",
        &source[documented.start() as usize..span.start() as usize],
        replacement.trim_end()
    );
    let mut merged = source.to_string();
    for state in below.iter().rev() {
        merged.replace_range(state.start() as usize..state.end() as usize, "");
    }
    merged.replace_range(span.start() as usize..span.end() as usize, &replacement);

    let new_parts = definition_parts(new);
    let missing = definition_parts(old)
        .into_iter()
        .filter(|part| !new_parts.contains(part))
        .filter(|part| {
            // A field that is gone takes its type and default with it.
            part.field.as_ref().is_none_or(|field| {
                part.what == field_part(field) || new.state.iter().any(|s| s.name.name == *field)
            })
        })
        .map(|part| part.what)
        .chain(comments_left_out(&previous, &current))
        .collect();
    Ok(ClassDefinitionReplacement {
        merged,
        span,
        replacement,
        previous,
        current,
        state_below_a_method: !below.is_empty(),
        methods,
        missing,
    })
}

/// The `///` lines of `definition`, if it has some and is, apart from them, the text that
/// `source` has for the class: with the fields below a method ([`class_definition_source`]),
/// or without them, as `current` is after a change of the comment.
fn only_the_comment(
    source: &str,
    old: &ClassDefinition,
    definition: &str,
    class: &str,
) -> Result<Option<String>, ClassSpanResolveError> {
    let (module, _diagnostics) = parse(lex_with_eof(definition));
    let new = find_class_definition(&module, class)?;
    let start = line_start(definition, new.span.start()) as usize;
    let comment = &definition[class_doc_start(definition, new) as usize..start];
    let rest = definition[start..].trim_end();
    let same = !comment.is_empty() && rest == written_definition(source, old);
    Ok(same.then(|| comment.to_string()))
}

/// `definition` with its body indented when no line of it is: the REPL passes on
/// typed lines without their leading blanks. Lines inside a string are left alone.
fn indent_definition_body(definition: &str, class: &str) -> Result<String, ClassSpanResolveError> {
    let (module, _diagnostics) = parse(lex_with_eof(definition));
    let class_start = find_class_definition(&module, class)?.span.start() as usize;
    let Some(body_start) = definition[class_start..].find('\n') else {
        return Ok(definition.to_string());
    };
    let body_start = class_start + body_start + 1;
    let strings: Vec<Span> = lex_with_eof(definition)
        .iter()
        .map(Token::span)
        .filter(|span| definition[span.start() as usize..span.end() as usize].contains('\n'))
        .collect();
    let mut starts = Vec::new();
    let mut offset = body_start;
    for line in definition[body_start..].split_inclusive('\n') {
        let in_string = strings
            .iter()
            .any(|s| (s.start() as usize) < offset && offset < s.end() as usize);
        if !in_string && !line.trim().is_empty() {
            if line.starts_with([' ', '\t']) {
                return Ok(definition.to_string());
            }
            starts.push(offset);
        }
        offset += line.len();
    }
    let mut indented = definition.to_string();
    for start in starts.into_iter().rev() {
        indented.insert_str(start, "  ");
    }
    Ok(indented)
}

/// The `//` comments of `previous` that `current` has not. A `///` comment is a
/// [`DefinitionPart`].
fn comments_left_out(previous: &str, current: &str) -> Vec<String> {
    let comments = |text: &str| -> Vec<String> {
        lex_with_eof(text)
            .iter()
            .flat_map(|token| token.leading_trivia().iter().chain(token.trailing_trivia()))
            .filter(|trivia| trivia.is_comment() && !trivia.is_doc_comment())
            .map(|trivia| trivia.as_str().trim().to_string())
            .collect()
    };
    let mut kept = comments(current);
    let mut left_out = comments(previous);
    // Each comment of `current` accounts for one of `previous`.
    left_out.retain(|comment| match kept.iter().position(|k| k == comment) {
        Some(i) => {
            kept.swap_remove(i);
            false
        }
        None => true,
    });
    left_out
}

/// One part of a class's definition that a new text of it can leave out.
#[derive(PartialEq, Eq)]
struct DefinitionPart {
    what: String,
    field: Option<EcoString>,
}

fn field_part(field: &str) -> String {
    format!("field {field}")
}

/// Every optional part of the definition of `class_def`. A part whose value
/// changed is still there, so only its kind is named, except that each protocol
/// of `uses:` counts by itself.
fn definition_parts(class_def: &ClassDefinition) -> Vec<DefinitionPart> {
    let ClassDefinition {
        is_abstract,
        is_sealed,
        is_typed,
        is_internal,
        backing_module,
        handle_scope,
        shape_version,
        type_params,
        superclass_type_args,
        uses,
        state,
        ..
    } = class_def;
    let header = [
        (*is_abstract, "abstract"),
        (*is_sealed, "sealed"),
        (*is_typed, "typed"),
        (*is_internal, "internal"),
        (
            !superclass_type_args.is_empty(),
            "type arguments of the superclass",
        ),
        (!type_params.is_empty(), "type parameters"),
        (backing_module.is_some(), "native:"),
        (handle_scope.is_some(), "handleScope:"),
        (shape_version.is_some(), "shapeVersion:"),
    ];
    let mut parts: Vec<DefinitionPart> = header
        .into_iter()
        .filter(|(present, _)| *present)
        .map(|(_, what)| DefinitionPart {
            what: what.to_string(),
            field: None,
        })
        .collect();
    for used in uses {
        let mut part = |what: String| parts.push(DefinitionPart { what, field: None });
        let protocol = &used.protocol.name;
        part(format!("uses: {protocol}"));
        if !used.type_args.is_empty() {
            part(format!("type arguments of {protocol}"));
        }
        if !used.excluding.is_empty() {
            part(format!("excluding: of {protocol}"));
        }
        if !used.overriding.is_empty() {
            part(format!("overriding: of {protocol}"));
        }
    }
    for declaration in state {
        let name = &declaration.name.name;
        let of_field = [
            (true, field_part(name)),
            (
                declaration.slot_kind == SlotKind::Late,
                format!("late of {name}"),
            ),
            (declaration.is_internal, format!("internal of {name}")),
            (
                declaration.type_annotation.is_some(),
                format!("type of {name}"),
            ),
            (
                declaration.default_value.is_some(),
                format!("default value of {name}"),
            ),
            (declaration.expect.is_some(), format!("@expect of {name}")),
            (
                declaration.doc_comment.is_some(),
                format!("comment of {name}"),
            ),
        ];
        parts.extend(
            of_field
                .into_iter()
                .filter(|(present, _)| *present)
                .map(|(_, what)| DefinitionPart {
                    what,
                    field: Some(name.clone()),
                }),
        );
    }
    parts
}

fn slice(source: &str, span: Span) -> &str {
    &source[span.start() as usize..span.end() as usize]
}

/// Where the first method of `class_def` starts, on either side.
fn first_method_start(class_def: &ClassDefinition) -> Option<u32> {
    class_def
        .methods
        .iter()
        .chain(class_def.class_methods.iter())
        .map(|m| m.span.start())
        .min()
}

/// The declarations [`class_header_and_state_span`] leaves out because a method
/// comes before them, each with its doc comment and `@expect`, in source order.
fn state_spans_below_a_method(source: &str, class_def: &ClassDefinition) -> Vec<Span> {
    let Some(method_start) = first_method_start(class_def) else {
        return Vec::new();
    };
    let mut spans: Vec<Span> = class_def
        .state
        .iter()
        .filter(|s| s.span.start() > method_start)
        .map(|s| definition_span(source, span_from_expect(s.expect.as_ref(), s.span)))
        .collect();
    spans.sort_by_key(|span| span.start());
    spans
}

/// Computes the header+state span for `class_def`. See the module doc's
/// "Span boundaries" section — this is the one function responsible for the
/// "never reaches a method" guarantee the whole module exists for.
///
/// `class_def.state` is a parse-order list, not necessarily a *positional*
/// ordering relative to methods: Beamtalk legally allows `state:`/`field:`
/// declarations interleaved with or placed after methods (see
/// `crates/beamtalk-core/src/source_analysis/parser/tests/expression_tests.rs::class_state_after_methods`
/// / `class_members_fully_interleaved`). So only the declarations above the
/// first method (instance or class-side) count, and the end never passes that
/// method's start, which matters only when both share a line.
fn class_header_and_state_span(source: &str, class_def: &ClassDefinition) -> Span {
    let header_line_start = class_declaration_start(source, class_def);
    let method_start = first_method_start(class_def).unwrap_or(u32::MAX);

    // The header's clauses may stand on lines of their own.
    let last_part_end = std::iter::once(class_def.name.span)
        .chain(class_def.type_params.iter().map(|p| p.span))
        .chain(class_def.backing_module.iter().map(|m| m.span))
        .chain(class_def.handle_scope.iter().map(|h| h.span))
        .chain(class_def.shape_version.iter().map(|v| v.span))
        .chain(class_def.uses.iter().map(|u| u.span))
        .chain(class_def.state.iter().map(|s| s.span))
        .filter(|span| span.start() < method_start)
        .map(Span::end)
        .max()
        .unwrap_or(header_line_start);

    let end = extend_to_line_end(source, last_part_end).min(method_start);
    Span::new(header_line_start, end)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn splice(source: &str, span: Span, replacement: &str) -> String {
        let mut out = String::new();
        out.push_str(&source[..span.start() as usize]);
        out.push_str(replacement);
        out.push_str(&source[span.end() as usize..]);
        out
    }

    #[test]
    fn resolves_class_with_no_state_or_methods() {
        let source = "Object subclass: Counter\n";
        let (result, _diags) = resolve_class_span(source, "Counter");
        let span = result.expect("class should resolve");
        assert_eq!(&source[span.start() as usize..span.end() as usize], source);
    }

    #[test]
    fn resolves_header_and_state_only() {
        let source = "Object subclass: Counter\n  state: count = 0\n  state: step = 1\n";
        let (result, _diags) = resolve_class_span(source, "Counter");
        let span = result.expect("class should resolve");
        assert_eq!(&source[span.start() as usize..span.end() as usize], source);
    }

    /// The load-bearing guarantee this whole module exists for: a class with
    /// methods must have a span that stops at the last state declaration, so
    /// splicing a header+state-only replacement into it can never touch —
    /// let alone delete — a method's source.
    #[test]
    fn excludes_methods_even_though_they_share_the_class_ast_span() {
        let source = "Object subclass: Counter\n  state: count = 0\n\n  increment => self.count := self.count + 1\n\n  class new => self basicNew\n";
        let (result, _diags) = resolve_class_span(source, "Counter");
        let span = result.expect("class should resolve");
        let slice = &source[span.start() as usize..span.end() as usize];
        assert_eq!(slice, "Object subclass: Counter\n  state: count = 0\n");
        assert!(!slice.contains("increment"));
        assert!(!slice.contains("class new"));
    }

    /// Regression: a `state:`/`field:` declaration that textually follows
    /// a method must
    /// not pull that method into the span. `class_def.state.last()` alone
    /// (parse-order, not position-order relative to methods) would extend
    /// the span through `increment` here — see this codebase's parser tests
    /// `class_state_after_methods` / `class_members_fully_interleaved` for
    /// why this input is legal Beamtalk that must be handled correctly, not
    /// rejected.
    #[test]
    fn excludes_a_method_that_precedes_a_later_state_declaration() {
        let source = "Actor subclass: Counter\n  increment => self.value := self.value + 1\n  state: value = 0\n  getValue => ^self.value\n";
        let (result, _diags) = resolve_class_span(source, "Counter");
        let span = result.expect("class should resolve");
        let slice = &source[span.start() as usize..span.end() as usize];
        assert_eq!(slice, "Actor subclass: Counter\n");
        assert!(!slice.contains("increment"));
        assert!(!slice.contains("state: value"));
        assert!(!slice.contains("getValue"));
    }

    #[test]
    fn excludes_methods_when_class_has_no_state_at_all() {
        let source = "Object subclass: Greeter\n  greet => 'hello'\n";
        let (result, _diags) = resolve_class_span(source, "Greeter");
        let span = result.expect("class should resolve");
        let slice = &source[span.start() as usize..span.end() as usize];
        assert_eq!(slice, "Object subclass: Greeter\n");
        assert!(!slice.contains("greet"));
    }

    #[test]
    fn excludes_license_header_and_doc_comment() {
        // Unlike a method's span, the class span must NOT pull in the leading
        // `///` doc comment — see the module doc: the cockpit `:def` tab
        // never resubmits the doc comment either.
        let source = "// Copyright 2026\n// SPDX-License-Identifier: Apache-2.0\n\n/// A counter.\nObject subclass: Counter\n  state: count = 0\n";
        let (result, _diags) = resolve_class_span(source, "Counter");
        let span = result.expect("class should resolve");
        let slice = &source[span.start() as usize..span.end() as usize];
        assert!(
            slice.starts_with("Object subclass: Counter"),
            "got: {slice:?}"
        );
        assert!(!slice.contains("Copyright"));
        assert!(!slice.contains("A counter."));
    }

    #[test]
    fn splicing_a_new_definition_preserves_doc_comment_and_methods_on_disk() {
        // The end-to-end guarantee the exclusions above exist for: splicing a
        // `:def`-tab-style replacement (no doc comment, no methods) into the
        // resolved span must leave both untouched.
        let source = "/// Original doc.\nObject subclass: Counter\n  state: count = 0\n\n  increment => self.count := self.count + 1\n";
        let (result, _diags) = resolve_class_span(source, "Counter");
        let span = result.expect("class should resolve");
        let spliced = splice(
            source,
            span,
            "Object subclass: Counter\n  state: count = 1\n",
        );
        assert_eq!(
            spliced,
            "/// Original doc.\nObject subclass: Counter\n  state: count = 1\n\n  increment => self.count := self.count + 1\n"
        );
    }

    #[test]
    fn class_not_found_is_structured_error() {
        let source = "Object subclass: Counter\n  state: count = 0\n";
        let (result, _diags) = resolve_class_span(source, "Missing");
        assert_eq!(
            result,
            Err(ClassSpanResolveError::ClassNotFound {
                class: "Missing".to_string()
            })
        );
    }

    // --- the definition as written (BT-6973) ---

    fn definition_of(source: &str) -> ClassDefinitionSource {
        class_definition_source(source, "A").expect("class should resolve")
    }

    #[test]
    fn header_clauses_on_their_own_lines_are_in_the_span() {
        for clause in ["handleScope: #node", "shapeVersion: 3", "uses: Comparable"] {
            let header = format!("Object subclass: A\n  {clause}\n");
            let (result, _diags) = resolve_class_span(&format!("{header}\n  m => 1\n"), "A");
            let span = result.expect("class should resolve");
            assert_eq!(span.end() as usize, header.len(), "{clause}");
        }
    }

    #[test]
    fn the_comment_is_the_lines_that_a_replacement_replaces() {
        for (above, comment) in [
            ("", None),
            ("// plain\n", None),
            ("/// Far.\n\n", None),
            (
                "/// Far.\n\n/// One.\n///\n///   two\n",
                Some("One.\n\n  two"),
            ),
            ("/// Dos.\r\n/// Two.\r\n", Some("Dos.\nTwo.")),
            ("///\n", Some("")),
        ] {
            let source = format!("{above}Value subclass: A\n  m => 1\n");
            assert_eq!(
                definition_of(&source).comment.as_deref(),
                comment,
                "{above:?}"
            );
            let kept = replaced(&source, "/// New.\nValue subclass: A").merged;
            assert_eq!(kept.contains("Far."), above.contains("Far."), "{above:?}");
            for gone in ["One.", "two", "Dos.", "Two."] {
                assert!(!kept.contains(gone), "{above:?}");
            }
        }
    }

    #[test]
    fn definition_is_the_text_as_written_without_methods() {
        let head = "internal sealed typed Base(T) subclass: A(T) native: a_mod // why\n  \
                    shapeVersion: 2\n  uses: Comparable\n\n  /// The x.\n  field: x :: Integer = 1 + 1 // two\n  \
                    // plain\n  late field: y :: T\n  field: z = #(1,\n    2)";
        let found = definition_of(&format!(
            "// top\n\n/// Doc.\n{head}\n\n  /// Method doc.\n  m => 1\n"
        ));
        assert_eq!(found.definition, head);
        assert_eq!(found.comment.as_deref(), Some("Doc."));
        assert_eq!(
            found.fields,
            [
                ("x".to_string(), Some("1 + 1".to_string())),
                ("y".to_string(), None),
                ("z".to_string(), Some("#(1,\n    2)".to_string())),
            ]
        );
    }

    #[test]
    fn definition_includes_state_below_a_method() {
        let found = definition_of(
            "Actor subclass: A\n  state: a = 1\n\n  /// m doc\n  m => 1\n\n  /// b doc\n  state: b = 2\n\n  n => 2\n",
        );
        assert_eq!(
            found.definition,
            "Actor subclass: A\n  state: a = 1\n  /// b doc\n  state: b = 2"
        );
    }

    #[test]
    fn a_method_doc_comment_is_not_in_the_span() {
        let source = "Actor subclass: A\n\n  /// m doc\n  m => 1\n\n  state: b\n";
        let (result, _diags) = resolve_class_span(source, "A");
        let span = result.expect("class should resolve");
        assert_eq!(slice(source, span), "Actor subclass: A\n");
    }

    // --- resolve_method_insertion tests (BT-6940) ---

    /// `|` marks the expected offset.
    #[track_caller]
    fn assert_insertion(name: &str, marked: &str) {
        let expected = marked.find('|').expect("a marked offset");
        let source = marked.replacen('|', "", 1);
        let (offset, _diagnostics) = resolve_method_insertion(&source, name);
        assert_eq!(offset.map(|o| o as usize), Ok(expected), "in {source:?}");
    }

    #[test]
    fn method_insertion_is_the_end_of_the_class_body() {
        for marked in [
            "Value subclass: A\n\n  one => 1\n|",
            "Value subclass: A\n\n  one => 1|",
            "Value subclass: A\n\n  one => 1\n|\n\n",
            "Value subclass: A\n|",
            "Value subclass: A\n|type S = #plus\n",
            "Value subclass: A\n  field: size = 0\n|\ntype S = #plus\n",
            "Value subclass: A\n\n  one => 1\n|\n/// Doc.\ntype S = #plus\n",
            "Value subclass: A\n\n  one => 1\n|\nA >> two => 2\n",
            "Value subclass: A\n\n  one => 1\n|\nA class >> two => 2\n",
            "Value subclass: A\n\n  class one => 1\n|A >> two => 2\n",
            "Value subclass: A\n\n  one => 1 // One\n  // Still in the body\n|\n// Not\n",
            "Value subclass: A\n\n  one => 1\n|  /// About two.\nA >> two => 2\n",
            "Value subclass: A\n\n  one =>\n    x := 1\n    x + 1\n|\ntype S = #plus\n",
            "type S = #plus\n\nValue subclass: A\n\n  one => \"\n  // text\n\"\n|",
        ] {
            assert_insertion("A", marked);
        }
    }

    #[test]
    fn method_insertion_in_a_protocol() {
        assert_insertion(
            "P",
            "Protocol define: P\n\n  one -> Integer\n\n  two => 2\n|\ntype S = #plus\n",
        );
    }

    #[test]
    fn method_insertion_needs_the_class() {
        let (offset, _diagnostics) = resolve_method_insertion("type S = #plus\n", "A");
        assert_eq!(
            offset,
            Err(ClassSpanResolveError::ClassNotFound {
                class: "A".to_string()
            })
        );
    }

    // --- replacing a definition (BT-6973) ---

    fn rest_after_definition(source: &str) -> Option<&str> {
        let (class, end) = leading_class_definition(source)?;
        assert_eq!(class, "A");
        Some(&source[end as usize..])
    }

    #[test]
    fn leading_class_definition_has_no_method_and_ends_before_the_expressions() {
        let yes = "/// Doc.\ninternal Value subclass: A\n  uses: P\n  field: x = 1 // one\n";
        assert_eq!(rest_after_definition(yes), Some(""));
        assert_eq!(
            rest_after_definition("Value subclass: A\n  field: x\n\n// é\nA new.\nA new x\n"),
            Some("\n// é\nA new.\nA new x\n")
        );
        assert_eq!(
            rest_after_definition("Value subclass: A\n\nA new"),
            Some("\nA new")
        );
        for no in [
            "Value subclass: A\n  field: x = 1\n\n  x => 1\n",
            "Value subclass: A\n\n  class make => 1\n",
            "Value subclass: A\n  field: x\n\nA >> x => 1\n",
            "1 + 1.\nValue subclass: A\n  field: x\n",
            "Value subclass: A\nValue subclass: B\n",
            "Value subclass: A\n  field: x = )\n",
            "type Id = Integer\nValue subclass: A\n",
            "1 + 1",
            "",
        ] {
            assert_eq!(rest_after_definition(no), None, "{no}");
        }
    }

    fn replaced(source: &str, definition: &str) -> ClassDefinitionReplacement {
        let found = replace_class_definition(source, "A", definition).expect("class resolves");
        let mut spliced = source.to_string();
        spliced.replace_range(
            found.span.start() as usize..found.span.end() as usize,
            &found.replacement,
        );
        if !found.state_below_a_method {
            assert_eq!(found.merged, spliced);
        }
        found
    }

    #[test]
    fn a_body_without_any_indentation_is_indented() {
        let source = "Value subclass: A\n  field: x\n\n  x => self.x\n";
        let found = replaced(
            source,
            "/// Doc.\nValue subclass: A\nshapeVersion: 2\n// why\nfield: x = \"a\nb\"\n\nfield: y",
        );
        assert_eq!(
            found.merged,
            "/// Doc.\nValue subclass: A\n  shapeVersion: 2\n  // why\n  field: x = \"a\nb\"\n\n  field: y\n\n  x => self.x\n"
        );
        let own_layout = "Value subclass: A\n    field: x\nfield: y";
        assert_eq!(replaced(source, own_layout).current, own_layout);
    }

    #[test]
    fn replacing_a_definition_keeps_everything_else() {
        let rest =
            "\n  /// Method doc.\n  m => 1\n\n  class make => self new\n\nObject subclass: B\n";
        let found = replaced(
            &format!("// top\n\n/// Doc.\nValue subclass: A\n  field: x = 1\n{rest}"),
            "Value subclass: A\n  field: x = 2\n  field: y",
        );
        assert_eq!(
            found.merged,
            format!("// top\n\n/// Doc.\nValue subclass: A\n  field: x = 2\n  field: y\n{rest}")
        );
        assert_eq!(
            found.previous,
            "/// Doc.\nValue subclass: A\n  field: x = 1"
        );
        assert_eq!(
            found.current,
            "/// Doc.\nValue subclass: A\n  field: x = 2\n  field: y"
        );
        assert_eq!(found.methods, 2);
        assert!(found.missing.is_empty());
    }

    #[test]
    fn replacing_a_definition_with_its_own_text_changes_nothing() {
        let source = "/// Doc.\nsealed Value subclass: A // why\n  shapeVersion: 2\n\n  /// The x.\n  \
                      field: x :: Integer = 1 // two\n\n  m => 1\n";
        let definition = definition_of(source).definition;
        assert_eq!(replaced(source, &definition).merged, source);
    }

    #[test]
    fn a_doc_comment_is_replaced_only_by_another() {
        let source = "// top\n/// Old.\n/// Doc.\nValue subclass: A\n\n  m => 1\n";
        assert_eq!(
            replaced(source, "/// New.\nValue subclass: A").merged,
            "// top\n/// New.\nValue subclass: A\n\n  m => 1\n"
        );
    }

    #[test]
    fn another_comment_leaves_the_rest_as_it_is_written() {
        for (head, rest) in [
            // The fields aren't indented.
            (
                "// top\n",
                "Value subclass:  A\nfield: x=1 // why\n\nfield: y\n\n  m => 1\n",
            ),
            // A field is below a method.
            (
                "",
                "Actor subclass: A\n  state: a\n\n  m => 1\n\n  /// b doc\n  state: b = 2\n\n  n => 2\n",
            ),
            ("", "Actor subclass: A\n  m => 1\n\n  state: b = 2"),
        ] {
            let definition = |source: &str| definition_of(source).definition;
            let plain = format!("{head}{rest}");
            let old = format!("{head}/// Old.\n/// Doc.\n{rest}");
            let new = format!("{head}/// New.\n{rest}");
            for source in [&plain, &old] {
                let found = replaced(source, &format!("/// New.\n{}", definition(source)));
                assert_eq!(found.merged, new);
                assert!(!found.state_below_a_method);
                assert!(found.missing.is_empty());
                // An undo finds the place by the new text and puts the old one there.
                let place = replaced(&new, &format!("/// New.\n{}", definition(&new))).span;
                let mut undone = new.clone();
                let end = if slice(&new, place).ends_with('\n') {
                    "\n"
                } else {
                    ""
                };
                undone.replace_range(
                    place.start() as usize..place.end() as usize,
                    &format!("{}{end}", found.previous),
                );
                assert_eq!(&undone, source);
            }
        }
    }

    #[test]
    fn a_field_below_a_method_moves_up_in_the_merged_source() {
        let source = "Actor subclass: A\n  m => 1\n\n  /// b doc\n  state: b = 2\n  n => 2\n";
        let definition = "Actor subclass: A\n  /// b doc\n  state: b = 2";
        let found = replaced(source, definition);
        assert!(found.state_below_a_method);
        assert_eq!(found.previous, definition);
        assert_eq!(
            found.merged,
            "Actor subclass: A\n  /// b doc\n  state: b = 2\n  m => 1\n\n  n => 2\n"
        );
    }

    #[test]
    fn a_field_below_a_method_takes_its_expect_line_along() {
        let source = "Actor subclass: A\n  m => 1\n\n  /// b doc\n  @expect type\n  state: b = 2\n\n  n => 2\n";
        let old = "Actor subclass: A\n  /// b doc\n  @expect type\n  state: b = 2";
        let found = replaced(source, "Actor subclass: A\n  state: b = 3");
        assert_eq!(found.previous, old);
        assert_eq!(found.missing, ["@expect of b", "comment of b"]);
        assert_eq!(
            found.merged,
            "Actor subclass: A\n  state: b = 3\n  m => 1\n\n\n  n => 2\n"
        );
        let read = class_definition_source(source, "A").expect("class resolves");
        assert_eq!(read.definition, old);
    }

    #[test]
    fn every_part_left_out_is_named() {
        let source = "abstract sealed typed internal Base(T) subclass: A(T) native: a_mod\n  \
                      shapeVersion: 2\n  uses: P(T) excluding: #(#a) overriding: #(#b)\n  uses: Q\n\n  \
                      /// The x.\n  field: x :: Integer = 1\n  internal late field: y :: T\n  \
                      field: gone :: T = 3\n\n  m => 1\n";
        let found = replaced(
            source,
            "Base subclass: A\n  uses: P\n  field: x = 2\n  field: y",
        );
        assert_eq!(
            found.missing,
            [
                "abstract",
                "sealed",
                "typed",
                "internal",
                "type arguments of the superclass",
                "type parameters",
                "native:",
                "shapeVersion:",
                "type arguments of P",
                "excluding: of P",
                "overriding: of P",
                "uses: Q",
                "type of x",
                "comment of x",
                "late of y",
                "internal of y",
                "type of y",
                "field gone",
            ]
        );
    }

    #[test]
    fn a_plain_comment_left_out_is_named() {
        let source = "Value subclass: A // the header\n  // see the RFC\n  field: x = 1 // one\n  \
                      field: y = \"// no comment\"\n\n  // of the method\n  m => 1\n";
        let found = replaced(
            source,
            "Value subclass: A\n  field: x = 2 // one\n  field: y = 3",
        );
        assert_eq!(found.missing, ["// the header", "// see the RFC"]);
        let twice = "Value subclass: A\n  field: x = 1 // TODO\n  field: y = 2 // TODO\n";
        let found_once = replaced(
            twice,
            "Value subclass: A\n  field: x = 1 // TODO\n  field: y = 2",
        );
        assert_eq!(found_once.missing, ["// TODO"]);
        assert!(found.merged.contains("  // of the method\n  m => 1\n"));
    }
}
