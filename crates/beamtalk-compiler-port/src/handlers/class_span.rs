// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0082 extension class-source-span commands: `resolve_class_span`,
//! `class_definition_source`, `replace_class_definition`, and
//! `build_class_module_index_in_source`.

use beamtalk_etf::{atom, binary_from_str as binary, int_term, map_get, term_to_string};
use eetf::{List, Map, Term, Tuple};

use crate::respond::error_response;

/// Handle a `resolve_class_span` request (ADR 0082 extension).
///
/// Backs the CHANGES dock's disk-vs-memory diff for a `'class-def'`
/// `ChangeEntry` (redefining an *existing* class via the cockpit `:def` tab):
/// given the current on-disk source of a `.bt` file and a target class name,
/// resolve the byte span of that class's declaration line through its last
/// `state:`/`field:` declaration — **never** its methods (the
/// [`resolve_class_span`](beamtalk_core::source_analysis::resolve_class_span)
/// resolver's own module doc has the full "why" and the data-loss bug this
/// boundary avoids) — and return both the span and the bytes currently
/// occupying it (`prev_source`).
///
/// Request fields:
/// - `source` (binary): the current on-disk source text of the `.bt` file
/// - `class_name` (binary): the target class name (e.g. `Counter`)
///
/// Response on success: `#{status => ok, span => #{start => S, end => E},
/// prev_source => <<...>>}`. Failures (class not found, ambiguous) come back
/// as `#{status => error, reason => <atom>, ...}`.
pub(crate) fn handle_resolve_class_span(request: &Map) -> Term {
    use beamtalk_core::source_analysis::resolve_class_span;

    let Some(source) = map_get(request, "source").and_then(term_to_string) else {
        return error_response(&["Missing or invalid 'source' field".to_string()]);
    };
    let Some(class_name) = map_get(request, "class_name").and_then(term_to_string) else {
        return error_response(&["Missing or invalid 'class_name' field".to_string()]);
    };

    // Parse diagnostics are intentionally not surfaced as a failure here, same
    // rationale as `handle_resolve_method_span`: the hook only needs the span.
    let (result, _diagnostics) = resolve_class_span(&source, &class_name);
    match result {
        Ok(span) => span_with_prev_source_response(&source, span, "class"),
        Err(err) => class_span_error_response(&err),
    }
}

/// Handle a `class_definition_source` request (BT-6973): the definition of
/// `class_name` as `source` writes it, without its methods.
///
/// Response on success: `#{status => ok, definition => <<...>>, fields =>
/// [{Name, Default}, ...], comment => Comment}`, where `Default` is the text of the
/// default value and `Comment` the `///` text above the class, or the atom `none`. Failures have the shape `resolve_class_span` gives them.
pub(crate) fn handle_class_definition_source(request: &Map) -> Term {
    use beamtalk_core::source_analysis::class_definition_source;

    let Some(source) = map_get(request, "source").and_then(term_to_string) else {
        return error_response(&["Missing or invalid 'source' field".to_string()]);
    };
    let Some(class_name) = map_get(request, "class_name").and_then(term_to_string) else {
        return error_response(&["Missing or invalid 'class_name' field".to_string()]);
    };
    match class_definition_source(&source, &class_name) {
        Ok(found) => {
            let fields: Vec<Term> = found
                .fields
                .iter()
                .map(|(name, default)| {
                    let default = default.as_deref().map_or_else(|| atom("none"), binary);
                    Term::from(Tuple::from(vec![binary(name), default]))
                })
                .collect();
            Term::from(Map::from([
                (atom("status"), atom("ok")),
                (atom("definition"), binary(&found.definition)),
                (atom("fields"), Term::from(List::from(fields))),
                (
                    atom("comment"),
                    found
                        .comment
                        .as_deref()
                        .map_or_else(|| atom("none"), binary),
                ),
            ]))
        }
        Err(err) => class_span_error_response(&err),
    }
}

/// Handle a `resolve_method_insertion` request (BT-6940): the byte offset at which
/// a new method of the class or protocol `class_name` goes into `source`.
///
/// Response on success: `#{status => ok, offset => N}`. Failures (class not
/// found, ambiguous) have the shape `resolve_class_span` gives them.
pub(crate) fn handle_resolve_method_insertion(request: &Map) -> Term {
    use beamtalk_core::source_analysis::resolve_method_insertion;

    let Some(source) = map_get(request, "source").and_then(term_to_string) else {
        return error_response(&["Missing or invalid 'source' field".to_string()]);
    };
    let Some(class_name) = map_get(request, "class_name").and_then(term_to_string) else {
        return error_response(&["Missing or invalid 'class_name' field".to_string()]);
    };
    let (result, _diagnostics) = resolve_method_insertion(&source, &class_name);
    match result {
        Ok(offset) => Term::from(Map::from([
            (atom("status"), atom("ok")),
            (
                atom("offset"),
                int_term(i32::try_from(offset).unwrap_or(i32::MAX)),
            ),
        ])),
        Err(err) => class_span_error_response(&err),
    }
}

/// Handle a `parse_errors` request (BT-6940): the syntax errors in `source`, for a
/// caller that is about to write it to a file.
///
/// Response: `#{status => ok, errors => [<<"Line N: ...">>, ...]}`. Only the
/// parser runs, so an unknown class or a type error is not reported.
pub(crate) fn handle_parse_errors(request: &Map) -> Term {
    let Some(source) = map_get(request, "source").and_then(term_to_string) else {
        return error_response(&["Missing or invalid 'source' field".to_string()]);
    };
    let tokens = beamtalk_core::source_analysis::lex_with_eof(&source);
    let (_module, diagnostics) = beamtalk_core::source_analysis::parse(tokens);
    let errors: Vec<Term> = crate::diagnostics::filter_error_diagnostics(&diagnostics)
        .iter()
        .map(|d| {
            binary(&format!(
                "Line {}: {}",
                d.span.line_number(&source),
                d.message
            ))
        })
        .collect();
    Term::from(Map::from([
        (atom("status"), atom("ok")),
        (atom("errors"), Term::from(List::from(errors))),
    ]))
}

/// Handle a `leading_class_definition` request (BT-6973): the class whose header
/// and fields `source` begins with, and where they end. Only expressions may follow.
///
/// Response: `#{status => ok, class_name => <<"A">>, end => N}`, or
/// `#{status => ok, class_name => none}`.
pub(crate) fn handle_leading_class_definition(request: &Map) -> Term {
    let Some(source) = map_get(request, "source").and_then(term_to_string) else {
        return error_response(&["Missing or invalid 'source' field".to_string()]);
    };
    let found = beamtalk_core::source_analysis::leading_class_definition(&source);
    Term::from(match found {
        None => Map::from([
            (atom("status"), atom("ok")),
            (atom("class_name"), atom("none")),
        ]),
        Some((name, end)) => Map::from([
            (atom("status"), atom("ok")),
            (atom("class_name"), binary(&name)),
            (
                atom("end"),
                int_term(i32::try_from(end).unwrap_or(i32::MAX)),
            ),
        ]),
    })
}

/// Handle a `replace_class_definition` request (BT-6973): `source` with the
/// header and fields of `class_name` replaced by `definition`, its methods kept.
///
/// Response on success: `#{status => ok, merged, span => #{start, end},
/// prev_source, replacement, previous, current, state_below_a_method => true |
/// false, methods => N, missing => [<<"internal">>, ...]}`, see
/// [`ClassDefinitionReplacement`](beamtalk_core::source_analysis::ClassDefinitionReplacement).
/// Failures have the shape `resolve_class_span` gives them.
pub(crate) fn handle_replace_class_definition(request: &Map) -> Term {
    let field = |name: &str| map_get(request, name).and_then(term_to_string);
    let (Some(source), Some(class_name), Some(definition)) =
        (field("source"), field("class_name"), field("definition"))
    else {
        return error_response(&[
            "Missing or invalid 'source', 'class_name' or 'definition' field".to_string(),
        ]);
    };
    match beamtalk_core::source_analysis::replace_class_definition(
        &source,
        &class_name,
        &definition,
    ) {
        Ok(found) => {
            let prev_source = &source[found.span.start() as usize..found.span.end() as usize];
            let below = found.state_below_a_method;
            let missing: Vec<Term> = found.missing.iter().map(|part| binary(part)).collect();
            Term::from(Map::from([
                (atom("status"), atom("ok")),
                (atom("merged"), binary(&found.merged)),
                (atom("span"), span_term(found.span)),
                (atom("prev_source"), binary(prev_source)),
                (atom("replacement"), binary(&found.replacement)),
                (atom("previous"), binary(&found.previous)),
                (atom("current"), binary(&found.current)),
                (
                    atom("state_below_a_method"),
                    atom(if below { "true" } else { "false" }),
                ),
                (
                    atom("methods"),
                    int_term(i32::try_from(found.methods).unwrap_or(i32::MAX)),
                ),
                (atom("missing"), Term::from(List::from(missing))),
            ]))
        }
        Err(err) => class_span_error_response(&err),
    }
}

/// Handle a `build_class_module_index_in_source` request.
///
/// Backs the REPL/workspace cold-load fallback for `class_module_index`
/// (ADR 0050, `beamtalk_workspace_native_build:build_source_class_module_index/2`):
/// given the source text of a single `src/**/*.bt` file, its path relative
/// to `src/` (extension included, `/`-joined), and the project's package
/// name, returns every class the file declares plus the package-qualified
/// module atom the CLI's own index build (`build_class_module_index` /
/// `compute_relative_module`, `crates/beamtalk-cli/src/commands/build.rs`)
/// would compute for it. Class extraction uses the real parser (never a
/// regex, so a `subclass:` declaration in any shape the grammar allows is
/// found), and the module name is computed via the shared
/// `relative_module_segments` leaf — the same one `compute_relative_module`
/// and `ClassModuleRegistry`'s Pass-1 construction already use — so the
/// Erlang cold-load index can never diverge from the CLI's by re-deriving
/// its own casing rule.
///
/// Request fields:
/// - `source` (binary): the `.bt` file's source text
/// - `relative_path` (binary): the file's path relative to `src/`,
///   `/`-joined, extension included (e.g. `util/http_response.bt`)
/// - `package_name` (binary): the project's package name (e.g. `web`)
///
/// Response on success: `#{status => ok, module_name =>
/// <<"bt@web@util@http_response">>, classes => [<<"ClassName">>, ...]}`.
/// Parse errors in `source` are not surfaced as a failure — a partially
/// recovered class list still beats the previous regex scanner's silent
/// drop, and the caller only needs whatever classes the file declares.
/// `relative_path` is expected to always be a real project file under
/// `src/` (never client-supplied), but a segment outside
/// `[A-Za-z0-9_]` comes back as `#{status => error, reason =>
/// invalid_path_segment, message => <<...>>}` (`reserved_test_directory` for a
/// `src/test/` path) rather than a crash.
pub(crate) fn handle_build_class_module_index_in_source(request: &Map) -> Term {
    use beamtalk_core::semantic_analysis::{ModuleRootKind, module_name_for_path};

    let Some(source) = map_get(request, "source").and_then(term_to_string) else {
        return error_response(&["Missing or invalid 'source' field".to_string()]);
    };
    let Some(relative_path) = map_get(request, "relative_path").and_then(term_to_string) else {
        return error_response(&["Missing or invalid 'relative_path' field".to_string()]);
    };
    let Some(package_name) = map_get(request, "package_name").and_then(term_to_string) else {
        return error_response(&["Missing or invalid 'package_name' field".to_string()]);
    };

    let module_name = match module_name_for_path(
        camino::Utf8Path::new(&relative_path),
        &package_name,
        ModuleRootKind::Src,
    ) {
        Ok(module_name) => module_name,
        Err(err) => return super::module_name::path_naming_error_response(&err),
    };

    let tokens = beamtalk_core::source_analysis::lex_with_eof(&source);
    let (module, _diagnostics) = beamtalk_core::source_analysis::parse(tokens);
    let classes: Vec<Term> = module
        .classes
        .iter()
        .map(|class| binary(&class.name.name))
        .collect();

    Term::from(Map::from([
        (atom("status"), atom("ok")),
        (atom("module_name"), binary(&module_name)),
        (atom("classes"), Term::from(List::from(classes))),
    ]))
}

/// Handle a `scan_source_dependencies` request (BT-4861).
///
/// Backs `beamtalk_workspace_project_sync`'s load-project ordering
/// (`sort_bt_files_by_deps`) and native-module dependency scan
/// (`extract_native_refs`), which previously ran whole-file regexes that
/// matched inside `///` doc comments and string literals and saw only one
/// class per file. This parses `source` with the real grammar instead.
///
/// Request fields:
/// - `source` (binary): the `.bt` file's source text
///
/// Response: `#{status => ok, classes => [#{name => <<"C">>, superclass =>
/// <<"S">>}, ...], protocols => [<<"P">>, ...], native_refs => [<<"mod">>, ...],
/// class_refs => [<<"C">>, ...]}`. Every declared class is
/// listed in source order. `superclass` is absent for a root class and for a
/// package-qualified superclass (`json@Parser subclass: X` names another
/// package's class, which never orders against this project's files).
/// `uses` has the protocols a class uses, with the same rule for a qualified one; it is
/// absent when there are none (BT-6964).
/// `protocols` has the name of every declared protocol (BT-6949).
/// `native_refs` is the sorted, deduplicated union of `native: module`
/// class-header backing modules and `Erlang module` FFI receivers.
/// `class_refs` has the classes that the code refers to when it runs, sorted: not those that
/// only a type annotation names, and with the same rule for a qualified one (BT-7303).
/// Parse errors are tolerated: whatever parsed still contributes.
pub(crate) fn handle_scan_source_dependencies(request: &Map) -> Term {
    use beamtalk_core::ast::{Expression, Pattern};
    use beamtalk_core::ast_walker::{WalkNode, for_each_root_expr, walk_expression_and_patterns};
    use beamtalk_core::ffi_receiver::erlang_module_of_receiver;

    let Some(source) = map_get(request, "source").and_then(term_to_string) else {
        return error_response(&["Missing or invalid 'source' field".to_string()]);
    };

    let tokens = beamtalk_core::source_analysis::lex_with_eof(&source);
    let (module, _diagnostics) = beamtalk_core::source_analysis::parse(tokens);

    let classes: Vec<Term> = module
        .classes
        .iter()
        .map(|class| {
            let mut entry = vec![(atom("name"), binary(&class.name.name))];
            if let (Some(superclass), None) = (&class.superclass, &class.superclass_package) {
                entry.push((atom("superclass"), binary(&superclass.name)));
            }
            let uses: Vec<Term> = class
                .uses
                .iter()
                .filter(|used| used.package.is_none())
                .map(|used| binary(&used.protocol.name))
                .collect();
            if !uses.is_empty() {
                entry.push((atom("uses"), Term::from(List::from(uses))));
            }
            Term::from(Map::from(
                entry
                    .into_iter()
                    .collect::<std::collections::HashMap<Term, Term>>(),
            ))
        })
        .collect();

    let mut native_refs: std::collections::BTreeSet<String> = std::collections::BTreeSet::new();
    for class in &module.classes {
        if let Some(backing) = &class.backing_module {
            native_refs.insert(backing.name.to_string());
        }
    }
    let mut class_refs: std::collections::BTreeSet<String> = std::collections::BTreeSet::new();
    for_each_root_expr(&module, |root| {
        walk_expression_and_patterns(root, &mut |node| match node {
            WalkNode::Expr(expr) => {
                if let Some(name) = erlang_module_of_receiver(expr) {
                    native_refs.insert(name.to_string());
                }
                if let Expression::ClassReference {
                    name,
                    package: None,
                    ..
                } = expr
                {
                    class_refs.insert(name.name.to_string());
                }
            }
            WalkNode::Pattern(Pattern::Constructor { class, .. } | Pattern::Type { class, .. }) => {
                class_refs.insert(class.name.to_string());
            }
            WalkNode::Pattern(_) => {}
        });
    });
    let class_refs: Vec<Term> = class_refs.iter().map(|c| binary(c)).collect();
    let protocols: Vec<Term> = module
        .protocols
        .iter()
        .map(|protocol| binary(&protocol.name.name))
        .collect();
    let native_refs: Vec<Term> = native_refs.iter().map(|m| binary(m)).collect();

    Term::from(Map::from([
        (atom("status"), atom("ok")),
        (atom("classes"), Term::from(List::from(classes))),
        (atom("protocols"), Term::from(List::from(protocols))),
        (atom("native_refs"), Term::from(List::from(native_refs))),
        (atom("class_refs"), Term::from(List::from(class_refs))),
    ]))
}

/// Handle a `find_uses_outside_classes` request (BT-6990): the protocols and type aliases
/// in `source` that refer to the class `name`. A class rename refuses for these.
///
/// Response on success: `#{status => ok, uses => [<<"protocol P">>, <<"type T">>, ...]}`. A
/// source that does not parse and mentions the class is `declaration_parse_error`.
pub(crate) fn handle_find_uses_outside_classes(request: &Map) -> Term {
    use beamtalk_language_service::queries::declaration_uses::find_uses_outside_classes;

    let field = |key: &str| map_get(request, key).and_then(term_to_string);
    let (Some(source), Some(name)) = (field("source"), field("name")) else {
        return error_response(&["Missing or invalid 'source' or 'name' field".to_string()]);
    };
    match find_uses_outside_classes(&source, &name) {
        Ok(uses) => Term::from(Map::from([
            (atom("status"), atom("ok")),
            (
                atom("uses"),
                Term::from(List::from(
                    uses.iter().map(|u| binary(u)).collect::<Vec<Term>>(),
                )),
            ),
        ])),
        Err(message) => declaration_parse_error(&message),
    }
}

fn declaration_parse_error(message: &str) -> Term {
    Term::from(Map::from([
        (atom("status"), atom("error")),
        (atom("reason"), atom("declaration_parse_error")),
        (atom("message"), binary(message)),
    ]))
}

/// Handle a `find_declaration_uses` request (BT-6990): the uses of a class or a
/// selector in the declaration of `class_name`, outside its methods. The renames ask
/// it for the uses the xref index does not hold.
///
/// Request fields: `source`, `class_name`, `name` (what is used) and `kind`, `class`
/// or `selector`.
///
/// Response on success: `#{status => ok, start => S, spans => [#{start, end}, ...]}`,
/// `S` the start of the declaration. For a class each span is the bare name, for a
/// selector the whole field declaration. Failures have the shape `resolve_class_span`
/// gives them; a source that does not parse is `declaration_parse_error`.
pub(crate) fn handle_find_declaration_uses(request: &Map) -> Term {
    use beamtalk_language_service::queries::declaration_uses::{
        DeclarationUsesError, find_declaration_references, find_declaration_sends,
    };

    let field = |key: &str| map_get(request, key).and_then(term_to_string);
    let (Some(source), Some(class_name), Some(name), Some(kind)) = (
        field("source"),
        field("class_name"),
        field("name"),
        field("kind"),
    ) else {
        return error_response(&[
            "Missing or invalid 'source', 'class_name', 'name' or 'kind' field".to_string(),
        ]);
    };
    let uses = match kind.as_str() {
        "class" => find_declaration_references(&source, &class_name, &name),
        "selector" => find_declaration_sends(&source, &class_name, &name),
        _ => return error_response(&["'kind' must be class or selector".to_string()]),
    };
    match uses {
        Ok(uses) => Term::from(Map::from([
            (atom("status"), atom("ok")),
            (
                atom("start"),
                int_term(i32::try_from(uses.start).unwrap_or(i32::MAX)),
            ),
            (
                atom("spans"),
                Term::from(List::from(
                    uses.spans
                        .iter()
                        .map(|span| span_term(*span))
                        .collect::<Vec<Term>>(),
                )),
            ),
        ])),
        Err(DeclarationUsesError::Class(err)) => class_span_error_response(&err),
        Err(DeclarationUsesError::Unparsed(message)) => declaration_parse_error(&message),
    }
}

pub(crate) fn class_span_error_response(
    err: &beamtalk_core::source_analysis::ClassSpanResolveError,
) -> Term {
    use beamtalk_core::source_analysis::ClassSpanResolveError;
    let reason = match err {
        ClassSpanResolveError::ClassNotFound { .. } => "class_not_found",
        ClassSpanResolveError::Ambiguous { .. } => "ambiguous",
    };
    Term::from(Map::from([
        (atom("status"), atom("error")),
        (atom("reason"), atom(reason)),
        (atom("message"), binary(&err.to_string())),
    ]))
}

/// Builds a `#{start => S, end => E}` map term for `span`, the shared shape
/// used by every span-carrying response in this file (`resolve_method_span`,
/// `resolve_class_span`, and this command).
pub(crate) fn span_term(span: beamtalk_core::source_analysis::Span) -> Term {
    Term::from(Map::from([
        (
            atom("start"),
            int_term(i32::try_from(span.start()).unwrap_or(i32::MAX)),
        ),
        (
            atom("end"),
            int_term(i32::try_from(span.end()).unwrap_or(i32::MAX)),
        ),
    ]))
}

/// The `#{status => ok, span => #{start, end}, prev_source => <<...>>}` reply
/// shared by `resolve_class_span` and `resolve_method_span`. The resolved
/// span must address real bytes of `source`: if slicing fails (out-of-bounds
/// or non-char-boundary) a structured `invalid_span` error is returned rather
/// than an empty `prev_source` under `status => ok`, which would corrupt later
/// flush and drift checks. `what` ("class" / "method") words the message.
pub(crate) fn span_with_prev_source_response(
    source: &str,
    span: beamtalk_core::source_analysis::Span,
    what: &str,
) -> Term {
    let (start, end) = (span.start(), span.end());
    let Some(prev_source) = source.get(start as usize..end as usize) else {
        return Term::from(Map::from([
            (atom("status"), atom("error")),
            (atom("reason"), atom("invalid_span")),
            (
                atom("message"),
                binary(&format!(
                    "Resolved {what} span {start}..{end} is out of bounds \
                     for source of length {}",
                    source.len()
                )),
            ),
        ]));
    };
    Term::from(Map::from([
        (atom("status"), atom("ok")),
        (atom("span"), span_term(span)),
        (atom("prev_source"), binary(prev_source)),
    ]))
}

#[cfg(test)]
mod span_response_tests {
    use super::*;
    use beamtalk_core::source_analysis::Span;

    fn get(map: &Term, key: &str) -> Option<Term> {
        match map {
            Term::Map(m) => map_get(m, key).cloned(),
            _ => None,
        }
    }

    #[test]
    fn in_range_span_returns_ok_with_prev_source() {
        let reply = span_with_prev_source_response("abcdef", Span::new(1, 4), "class");
        assert_eq!(get(&reply, "status"), Some(atom("ok")));
        assert_eq!(get(&reply, "prev_source"), Some(binary("bcd")));
        assert_eq!(get(&reply, "span"), Some(span_term(Span::new(1, 4))));
    }

    #[test]
    fn out_of_bounds_span_returns_invalid_span_error() {
        let reply = span_with_prev_source_response("abc", Span::new(2, 9), "method");
        assert_eq!(get(&reply, "status"), Some(atom("error")));
        assert_eq!(get(&reply, "reason"), Some(atom("invalid_span")));
        assert_eq!(
            get(&reply, "message"),
            Some(binary(
                "Resolved method span 2..9 is out of bounds for source of length 3"
            ))
        );
    }
}
