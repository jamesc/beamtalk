// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Text-based lint checks for native Erlang (`.erl`) files.
//!
//! These are heuristic checks that scan Erlang source text without a full
//! AST parse. They catch common issues in native Erlang files that are part
//! of a Beamtalk package:
//!
//! 1. Missing `-moduledoc` attribute (EEP-59)
//! 2. Missing `-doc` attribute on exported functions (EEP-59)
//! 3. Hardcoded `'bt@...'` module references
//! 4. The three-element class tuple of Beamtalk 0.9 and earlier

use camino::{Utf8Path, Utf8PathBuf};

/// A lint diagnostic for a native Erlang file.
#[derive(Debug, Clone)]
pub struct ErlangLintDiagnostic {
    pub file: Utf8PathBuf,
    pub line: usize,
    pub column: usize,
    pub message: String,
    pub hint: Option<String>,
}

/// OTP behaviour callbacks that don't need `-doc` attributes.
const OTP_CALLBACKS: &[(&str, usize)] = &[
    ("init", 1),
    ("handle_call", 3),
    ("handle_cast", 2),
    ("handle_info", 2),
    ("handle_continue", 2),
    ("terminate", 2),
    ("code_change", 3),
    ("format_status", 1),
    ("format_status", 2),
    ("handle_event", 4),  // gen_statem
    ("callback_mode", 0), // gen_statem
];

/// Run all Erlang lint checks on a single file.
pub fn lint_erl_file(file: &Utf8Path, source: &str) -> Vec<ErlangLintDiagnostic> {
    let mut diags = Vec::new();

    check_moduledoc(file, source, &mut diags);
    check_doc_on_exports(file, source, &mut diags);
    check_hardcoded_bt_refs(file, source, &mut diags);
    diags.extend(old_class_tuples(file, source));

    diags
}

/// Check 1: Missing `-moduledoc` attribute.
fn check_moduledoc(file: &Utf8Path, source: &str, diags: &mut Vec<ErlangLintDiagnostic>) {
    let mut has_moduledoc = false;
    let mut module_line = None;

    for (line_no, line) in source.lines().enumerate() {
        let trimmed = line.trim();
        if trimmed.starts_with("-moduledoc") {
            has_moduledoc = true;
            break;
        }
        if trimmed.starts_with("-module(") && module_line.is_none() {
            module_line = Some(line_no);
        }
    }

    if !has_moduledoc {
        let line = module_line.unwrap_or(0);
        diags.push(ErlangLintDiagnostic {
            file: file.to_path_buf(),
            line: line + 1,
            column: 1,
            message: "missing `-moduledoc` attribute".to_string(),
            hint: Some(
                "add `-moduledoc \"Module description.\".` after the `-module()` attribute"
                    .to_string(),
            ),
        });
    }
}

/// Check 2: Missing `-doc` on exported functions.
fn check_doc_on_exports(file: &Utf8Path, source: &str, diags: &mut Vec<ErlangLintDiagnostic>) {
    let exports = parse_exports(source);
    if exports.is_empty() {
        return;
    }

    // Build set of exported function names for quick lookup.
    let export_set: std::collections::HashSet<(&str, usize)> =
        exports.iter().map(|(n, a)| (n.as_str(), *a)).collect();

    let lines: Vec<&str> = source.lines().collect();

    // Track which exported functions we've already seen the first clause of,
    // so multi-clause functions (foo(1) -> ...; foo(2) -> ...) only check once.
    let mut seen_functions: std::collections::HashSet<(&str, usize)> =
        std::collections::HashSet::new();

    // Track whether we're at the top level of the module. A function head can
    // only appear at the top level — i.e., after the previous form ended with
    // `.` (period). Inside a function body, a line like `'get:'(foo).` is a
    // call, not a definition. We start `true` because the beginning of the
    // file is top-level.
    let mut at_top_level = true;

    for (line_no, line) in lines.iter().enumerate() {
        let trimmed = line.trim();

        // Look for function head definitions, but only at the top level.
        // A function head only appears when the previous form has ended
        // (indicated by `at_top_level`). Inside a function body, even
        // keyword-form calls like `'get:headers:'(Url, []).` must not be
        // mistaken for definitions.
        if at_top_level {
            // Skip blank lines and comments — they don't change top-level state.
            if trimmed.is_empty() || trimmed.starts_with('%') {
                continue;
            }
            // Skip attributes (lines starting with `-`).
            if trimmed.starts_with('-') {
                // Attributes are forms too; check if this one ends on this line.
                let stripped = strip_trailing_comment(trimmed);
                at_top_level = stripped.ends_with('.');
                continue;
            }
        } else {
            // We're inside a form (function body or multi-line attribute).
            // Check if this line ends the form.
            let stripped = strip_trailing_comment(trimmed);
            if stripped.ends_with('.') {
                at_top_level = true;
            }
            continue;
        }

        // At this point we're at the top level and the line is not blank,
        // a comment, or an attribute — it could be a function head.
        if let Some(func_name) = parse_function_head(trimmed) {
            let arity = count_function_arity(trimmed);

            let is_exported = export_set.contains(&(func_name, arity));
            let is_first_clause = seen_functions.insert((func_name, arity));
            let is_otp_callback = OTP_CALLBACKS
                .iter()
                .any(|(n, a)| *n == func_name && *a == arity);

            if is_exported && is_first_clause && !is_otp_callback {
                // Check preceding lines for a `-doc` attribute.
                if !has_preceding_doc(line_no, &lines) {
                    diags.push(ErlangLintDiagnostic {
                        file: file.to_path_buf(),
                        line: line_no + 1,
                        column: 1,
                        message: format!(
                            "exported function `{func_name}/{arity}` missing `-doc` attribute"
                        ),
                        hint: Some(
                            "add `-doc \"Description.\".` before the function definition"
                                .to_string(),
                        ),
                    });
                }
            }
        }

        // Determine whether the form ends on this line (single-line function
        // like `foo() -> ok.`) or continues on the next line (multi-line body).
        // This must run unconditionally — even for non-exported or OTP callback
        // functions — so that `at_top_level` is correctly tracked.
        let stripped = strip_trailing_comment(trimmed);
        at_top_level = stripped.ends_with('.');
    }
}

/// Check 3: Hardcoded `'bt@...'` module references.
///
/// Reuses the detection pattern from `build.rs:validate_native_class_references()`.
fn check_hardcoded_bt_refs(file: &Utf8Path, source: &str, diags: &mut Vec<ErlangLintDiagnostic>) {
    for (line_no, line) in source.lines().enumerate() {
        let trimmed = line.trim();
        // Skip comments and empty lines.
        if trimmed.starts_with('%') || trimmed.is_empty() {
            continue;
        }

        let mut search_from = 0;
        while let Some(offset) = line[search_from..].find("'bt@") {
            let pos = search_from + offset;
            let after_quote = &line[pos + 1..]; // skip leading quote
            if let Some(end) = after_quote.find('\'') {
                let module_atom = &after_quote[..end];

                diags.push(ErlangLintDiagnostic {
                    file: file.to_path_buf(),
                    line: line_no + 1,
                    column: pos + 1,
                    message: format!(
                        "hardcoded Beamtalk module reference `'{module_atom}'`"
                    ),
                    hint: Some(
                        "use `?BT_CLASS_MODULE_*` macro from beamtalk_classes.hrl instead (BT-1730)"
                            .to_string(),
                    ),
                });

                // Advance past this atom.
                search_from = pos + 1 + end + 1;
            } else {
                break;
            }
        }
    }
}

/// Check 4: class tuples with a third element, `{'$beamtalk_class', Name, Pid}`
/// or the same with `'$beamtalk_metaclass'` (BT-7096).
///
/// Since 0.10.0 a class object is `{'$beamtalk_class', Name}`. A clause for the
/// old tuple is valid Erlang that never matches, so nothing else reports it.
/// `beamtalk build` and `check` warn about it too.
#[must_use]
pub fn old_class_tuples(file: &Utf8Path, source: &str) -> Vec<ErlangLintDiagnostic> {
    /// A bracket that is still open.
    struct Open<'a> {
        at: usize,
        /// Whether it is a `{` with nothing before that makes it a map.
        tuple: bool,
        /// Its first token, if that is a class tag of a tuple.
        tag: Option<&'a str>,
        commas: usize,
    }
    let mut diags = Vec::new();
    let mut open: Vec<Open> = Vec::new();
    let mut before = "";
    for (at, token) in erlang_tokens(source) {
        match token {
            "{" | "(" | "[" | "<<" => open.push(Open {
                at,
                tuple: token == "{" && before != "#",
                tag: None,
                commas: 0,
            }),
            "}" | ")" | "]" | ">>" => {
                if let Some(Open {
                    at,
                    tag: Some(tag),
                    commas: 2,
                    ..
                }) = open.pop()
                {
                    let line_start = source[..at].rfind('\n').map_or(0, |i| i + 1);
                    diags.push(ErlangLintDiagnostic {
                        file: file.to_path_buf(),
                        line: source[..at].matches('\n').count() + 1,
                        column: source[line_start..at].chars().count() + 1,
                        message: format!(
                            "this tuple matches no class: since 0.10.0 it is `{{{tag}, Name}}`, \
                             without a pid"
                        ),
                        hint: Some("remove the third element".to_string()),
                    });
                }
            }
            "," => {
                if let Some(tuple) = open.last_mut() {
                    tuple.commas += 1;
                }
            }
            "'$beamtalk_class'" | "'$beamtalk_metaclass'" if before == "{" => {
                if let Some(tuple) = open.last_mut().filter(|open| open.tuple) {
                    tuple.tag = Some(token);
                }
            }
            _ => {}
        }
        before = token;
    }
    diags
}

/// The tokens of Erlang `source` with their byte offsets, without white space and
/// comments. A string, a quoted atom and a `$c` character are one token each, so
/// what is in them is not taken for code; a word is one token too, and
/// everything else a single character, except `<<` and `>>`.
fn erlang_tokens(source: &str) -> impl Iterator<Item = (usize, &str)> {
    let mut at = 0;
    std::iter::from_fn(move || {
        loop {
            let rest = &source[at..];
            let first = rest.chars().next()?;
            let len = match first {
                '%' => {
                    at += rest.find('\n').unwrap_or(rest.len());
                    continue;
                }
                c if c.is_whitespace() => {
                    at += c.len_utf8();
                    continue;
                }
                '"' if rest.starts_with("\"\"\"") => {
                    // OTP 27's triple-quoted string ends with as many quotes, first
                    // on their line.
                    let quotes = &rest[..rest.len() - rest.trim_start_matches('"').len()];
                    rest.match_indices('\n')
                        .map(|(i, _)| i + 1)
                        .find_map(|line| {
                            let text = rest[line..].trim_start_matches([' ', '\t']);
                            text.starts_with(quotes)
                                .then(|| rest.len() - text.len() + quotes.len())
                        })
                        .unwrap_or(rest.len())
                }
                '"' | '\'' => {
                    let mut escaped = false;
                    rest.char_indices()
                        .skip(1)
                        .find(|&(_, c)| {
                            let end = c == first && !escaped;
                            escaped = c == '\\' && !escaped;
                            end
                        })
                        .map_or(rest.len(), |(i, _)| i + 1)
                }
                '$' => {
                    let mut chars = rest.chars().skip(1);
                    match chars.next() {
                        Some('\\') => 2 + chars.next().map_or(0, char::len_utf8),
                        c => 1 + c.map_or(0, char::len_utf8),
                    }
                }
                '<' if rest.starts_with("<<") => 2,
                '>' if rest.starts_with(">>") => 2,
                c if c.is_alphanumeric() || c == '_' => rest
                    .find(|c: char| !(c.is_alphanumeric() || c == '_' || c == '@'))
                    .unwrap_or(rest.len()),
                c => c.len_utf8(),
            };
            let token = (at, &rest[..len]);
            at += len;
            return Some(token);
        }
    })
}

// ── Helpers ─────────────────────────────────────────────────────────────

/// Strip a trailing `%`-style line comment from an Erlang source line.
///
/// Returns the portion of the line before the comment (trimmed of trailing
/// whitespace). This is a simple heuristic — it doesn't handle `%` inside
/// string literals, but for the purpose of detecting form-ending `.` that's
/// sufficient since a `.` inside a string wouldn't be at the end of the line
/// anyway.
fn strip_trailing_comment(line: &str) -> &str {
    match line.find('%') {
        Some(pos) => line[..pos].trim_end(),
        None => line,
    }
}

/// Parse all `-export([...]).` attributes and collect `(name, arity)` pairs.
///
/// Handles multi-line export lists and multiple export attributes.
fn parse_exports(source: &str) -> Vec<(String, usize)> {
    let mut exports = Vec::new();
    let mut in_export = false;
    let mut buffer = String::new();

    for line in source.lines() {
        let trimmed = line.trim();

        if in_export {
            buffer.push(' ');
            buffer.push_str(trimmed);
            if buffer.contains("]).") {
                extract_exports_from_buffer(&buffer, &mut exports);
                buffer.clear();
                in_export = false;
            }
        } else if trimmed.starts_with("-export(") || trimmed.starts_with("-export (") {
            buffer = trimmed.to_string();
            if buffer.contains("]).") {
                extract_exports_from_buffer(&buffer, &mut exports);
                buffer.clear();
            } else {
                in_export = true;
            }
        }
    }

    exports
}

/// Extract `name/arity` pairs from a complete `-export([...]).` buffer.
fn extract_exports_from_buffer(buffer: &str, exports: &mut Vec<(String, usize)>) {
    // Find content between [ and ]
    let Some(start) = buffer.find('[') else {
        return;
    };
    let Some(end) = buffer.find(']') else { return };
    let content = &buffer[start + 1..end];

    for item in content.split(',') {
        let item = item.trim();
        if let Some((name, arity_str)) = item.split_once('/') {
            let name = name.trim();
            // Strip surrounding quotes from quoted atom names (e.g. 'foo' -> foo).
            let name = name
                .strip_prefix('\'')
                .and_then(|n| n.strip_suffix('\''))
                .unwrap_or(name);
            if let Ok(arity) = arity_str.trim().parse::<usize>() {
                exports.push((name.to_string(), arity));
            }
        }
    }
}

/// Try to parse a function name from a line that looks like a function head.
///
/// Returns `Some(name)` if the line starts with a lowercase letter and contains `(`.
fn parse_function_head(line: &str) -> Option<&str> {
    if line.is_empty() {
        return None;
    }
    let first_char = line.chars().next()?;
    if !first_char.is_ascii_lowercase() && first_char != '\'' {
        return None;
    }

    // Handle quoted atom function names: 'name'(...)
    if first_char == '\'' {
        let end_quote = line[1..].find('\'')?;
        let after_name = &line[end_quote + 2..];
        if after_name.starts_with('(') {
            return Some(&line[1..=end_quote]);
        }
        return None;
    }

    // Regular function name: name(...)
    let paren_pos = line.find('(')?;
    let name = &line[..paren_pos];

    // Validate: function name must be alphanumeric + underscores
    if name.chars().all(|c| c.is_ascii_alphanumeric() || c == '_') && !name.is_empty() {
        Some(name)
    } else {
        None
    }
}

/// Count the arity of a function from its first clause head.
///
/// Simple heuristic: count top-level commas in the parameter list.
fn count_function_arity(line: &str) -> usize {
    let Some(open) = line.find('(') else {
        return 0;
    };

    // Find matching close paren.
    let after_open = &line[open + 1..];

    // Check for empty args: foo() ->
    let trimmed = after_open.trim_start();
    if trimmed.starts_with(')') {
        return 0;
    }

    // Count top-level commas (not inside nested parens/brackets/braces).
    let mut depth = 0;
    let mut commas = 0;
    for ch in after_open.chars() {
        match ch {
            '(' | '[' | '{' => depth += 1,
            ')' | ']' | '}' => {
                if depth == 0 {
                    break;
                }
                depth -= 1;
            }
            ',' if depth == 0 => commas += 1,
            _ => {}
        }
    }

    commas + 1
}

/// Check if a `-doc` attribute appears in the lines immediately preceding `line_no`.
///
/// Scans backwards over blank lines, comments, and `-spec` attributes (including
/// multi-line specs) to find a `-doc` attribute. Stops at function boundaries
/// to avoid borrowing a previous function's `-doc`.
fn has_preceding_doc(line_no: usize, lines: &[&str]) -> bool {
    let mut i = line_no;
    let mut in_spec = false;
    while i > 0 {
        i -= 1;
        let trimmed = lines[i].trim();
        if trimmed.is_empty() || trimmed.starts_with('%') {
            continue;
        }
        if trimmed.starts_with("-doc") {
            return true;
        }
        if trimmed.starts_with("-spec") {
            // Found start of a (possibly multi-line) spec — keep scanning.
            in_spec = false;
            continue;
        }
        if in_spec {
            // Inside a multi-line spec (scanning backwards) — skip.
            continue;
        }
        // If this line looks like a function clause (starts with a function
        // name at column 0 — not indented), it's a boundary — stop to avoid
        // borrowing the previous function's `-doc`. Erlang function definitions
        // always start at column 0; spec continuations are indented.
        if trimmed.len() == lines[i].len() && parse_function_head(trimmed).is_some() {
            break;
        }
        // Otherwise it's likely a continuation of a multi-line attribute
        // (e.g. the tail of a multi-line spec). Enter spec-scanning mode.
        if !trimmed.starts_with('-') {
            in_spec = true;
            continue;
        }
        // Hit a different attribute — stop.
        break;
    }
    false
}

#[cfg(test)]
mod tests {
    use super::*;
    use camino::Utf8Path;

    fn lint(source: &str) -> Vec<ErlangLintDiagnostic> {
        lint_erl_file(Utf8Path::new("test.erl"), source)
    }

    // ── moduledoc checks ────────────────────────────────────────────────

    #[test]
    fn missing_moduledoc_detected() {
        let source = "-module(foo).\n-export([bar/0]).\n-doc \"Bar.\"\nbar() -> ok.\n";
        let diags: Vec<_> = lint(source)
            .into_iter()
            .filter(|d| d.message.contains("moduledoc"))
            .collect();
        assert_eq!(diags.len(), 1);
        assert_eq!(diags[0].line, 1);
    }

    #[test]
    fn moduledoc_present_no_diagnostic() {
        let source = "-module(foo).\n-moduledoc \"Foo module.\".\n-export([bar/0]).\n-doc \"Bar.\"\nbar() -> ok.\n";
        let diags: Vec<_> = lint(source)
            .into_iter()
            .filter(|d| d.message.contains("moduledoc"))
            .collect();
        assert!(diags.is_empty());
    }

    #[test]
    fn moduledoc_false_no_diagnostic() {
        let source =
            "-module(foo).\n-moduledoc false.\n-export([bar/0]).\n-doc \"Bar.\"\nbar() -> ok.\n";
        let diags: Vec<_> = lint(source)
            .into_iter()
            .filter(|d| d.message.contains("moduledoc"))
            .collect();
        assert!(diags.is_empty());
    }

    // ── doc on exports checks ───────────────────────────────────────────

    #[test]
    fn missing_doc_on_export_detected() {
        let source = "-module(foo).\n-moduledoc \"Foo.\".\n-export([bar/0]).\nbar() -> ok.\n";
        let diags: Vec<_> = lint(source)
            .into_iter()
            .filter(|d| d.message.contains("-doc"))
            .collect();
        assert_eq!(diags.len(), 1);
        assert!(diags[0].message.contains("bar/0"));
    }

    #[test]
    fn doc_present_no_diagnostic() {
        let source =
            "-module(foo).\n-moduledoc \"Foo.\".\n-export([bar/0]).\n-doc \"Bar.\"\nbar() -> ok.\n";
        let diags: Vec<_> = lint(source)
            .into_iter()
            .filter(|d| d.message.contains("-doc"))
            .collect();
        assert!(diags.is_empty());
    }

    #[test]
    fn doc_with_spec_between() {
        let source = "-module(foo).\n-moduledoc \"Foo.\".\n-export([bar/1]).\n-doc \"Bar.\"\n-spec bar(integer()) -> integer().\nbar(X) -> X.\n";
        let diags: Vec<_> = lint(source)
            .into_iter()
            .filter(|d| d.message.contains("-doc"))
            .collect();
        assert!(diags.is_empty());
    }

    #[test]
    fn otp_callback_skipped() {
        let source = "-module(foo).\n-moduledoc \"Foo.\".\n-export([init/1, handle_call/3]).\ninit(Args) -> {ok, Args}.\nhandle_call(_Request, _From, State) -> {reply, ok, State}.\n";
        let diags: Vec<_> = lint(source)
            .into_iter()
            .filter(|d| d.message.contains("-doc"))
            .collect();
        assert!(diags.is_empty());
    }

    #[test]
    fn non_exported_function_not_checked() {
        let source = "-module(foo).\n-moduledoc \"Foo.\".\n-export([bar/0]).\n-doc \"Bar.\"\nbar() -> baz().\nbaz() -> ok.\n";
        let diags: Vec<_> = lint(source)
            .into_iter()
            .filter(|d| d.message.contains("-doc"))
            .collect();
        assert!(diags.is_empty());
    }

    #[test]
    fn multi_line_export() {
        let source = "-module(foo).\n-moduledoc \"Foo.\".\n-export([\n    bar/0,\n    baz/1\n]).\n-doc \"Bar.\"\nbar() -> ok.\n-doc \"Baz.\"\nbaz(X) -> X.\n";
        let diags: Vec<_> = lint(source)
            .into_iter()
            .filter(|d| d.message.contains("-doc"))
            .collect();
        assert!(diags.is_empty());
    }

    #[test]
    fn multi_line_export_missing_doc() {
        let source = "-module(foo).\n-moduledoc \"Foo.\".\n-export([\n    bar/0,\n    baz/1\n]).\nbar() -> ok.\nbaz(X) -> X.\n";
        let diags: Vec<_> = lint(source)
            .into_iter()
            .filter(|d| d.message.contains("-doc"))
            .collect();
        assert_eq!(diags.len(), 2);
    }

    #[test]
    fn multi_clause_function_only_checked_once() {
        let source = "-module(foo).\n-moduledoc \"Foo.\".\n-export([bar/1]).\n-doc \"Bar.\"\nbar(1) -> one;\nbar(2) -> two.\n";
        let diags: Vec<_> = lint(source)
            .into_iter()
            .filter(|d| d.message.contains("-doc"))
            .collect();
        assert!(
            diags.is_empty(),
            "multi-clause function with -doc on first clause should not trigger; got: {diags:?}"
        );
    }

    #[test]
    fn multi_line_spec_with_doc() {
        let source = "-module(foo).\n-moduledoc \"Foo.\".\n-export([bar/2]).\n-doc \"Bar.\"\n-spec bar(integer(),\n          binary()) -> ok.\nbar(X, Y) -> ok.\n";
        let diags: Vec<_> = lint(source)
            .into_iter()
            .filter(|d| d.message.contains("-doc"))
            .collect();
        assert!(
            diags.is_empty(),
            "multi-line spec between -doc and function should not trigger; got: {diags:?}"
        );
    }

    #[test]
    fn keyword_call_in_body_not_mistaken_for_definition() {
        // A keyword-form function call inside a body must not be flagged
        // as an undocumented definition.
        let source = "\
-module(t).
-moduledoc \"\".
-export([dispatch/1, 'get:'/1]).
-doc \"\".
dispatch('get:') ->
    'get:'(foo).
-doc \"\".
'get:'(_) -> ok.
";
        let diags: Vec<_> = lint(source)
            .into_iter()
            .filter(|d| d.message.contains("-doc"))
            .collect();
        assert!(
            diags.is_empty(),
            "keyword call inside body should not produce diagnostics; got: {diags:?}"
        );
    }

    #[test]
    fn delegate_keyword_call_not_flagged() {
        // A one-line delegate function calling another keyword-form export.
        let source = "\
-module(t).
-moduledoc \"\".
-export(['get:'/1, 'get:headers:'/2]).
-doc \"Perform a GET request with no extra headers.\".
-spec 'get:'(binary()) -> ok.
'get:'(Url) ->
    'get:headers:'(Url, []).
-doc \"Perform a GET request with headers.\".
-spec 'get:headers:'(binary(), list()) -> ok.
'get:headers:'(Url, Headers) -> ok.
";
        let diags: Vec<_> = lint(source)
            .into_iter()
            .filter(|d| d.message.contains("-doc"))
            .collect();
        assert!(
            diags.is_empty(),
            "delegate call to keyword export should not produce diagnostics; got: {diags:?}"
        );
    }

    #[test]
    fn multi_clause_dispatch_calling_keyword_exports() {
        // A dispatch/3-style multi-clause router that calls keyword-form exports.
        let source = "\
-module(t).
-moduledoc \"\".
-export([dispatch/1, 'get:'/1, 'post:'/1]).
-doc \"Dispatch.\".
dispatch('get:') ->
    'get:'(url);
dispatch('post:') ->
    'post:'(url).
-doc \"Get.\".
'get:'(_) -> ok.
-doc \"Post.\".
'post:'(_) -> ok.
";
        let diags: Vec<_> = lint(source)
            .into_iter()
            .filter(|d| d.message.contains("-doc"))
            .collect();
        assert!(
            diags.is_empty(),
            "dispatch calling keyword exports should not produce diagnostics; got: {diags:?}"
        );
    }

    #[test]
    fn function_call_with_trailing_comment_not_flagged() {
        // A function call inside a body with a trailing comment that includes
        // a period should not confuse form-end detection.
        let source = "\
-module(t).
-moduledoc \"\".
-export([foo/0, bar/0]).
-doc \"Foo.\".
foo() ->
    bar().  % call bar
-doc \"Bar.\".
bar() -> ok.
";
        let diags: Vec<_> = lint(source)
            .into_iter()
            .filter(|d| d.message.contains("-doc"))
            .collect();
        assert!(
            diags.is_empty(),
            "trailing comment after call should not produce diagnostics; got: {diags:?}"
        );
    }

    #[test]
    fn attribute_with_trailing_comment() {
        // A `-spec` attribute with a trailing comment must still be
        // recognized as ending the form on that line.
        let source = "\
-module(t).
-moduledoc \"\".
-export([foo/0]).
-doc \"Foo.\".
-spec foo() -> ok. % returns ok
foo() -> ok.
";
        let diags: Vec<_> = lint(source)
            .into_iter()
            .filter(|d| d.message.contains("-doc"))
            .collect();
        assert!(
            diags.is_empty(),
            "attribute with trailing comment should not confuse form tracking; got: {diags:?}"
        );
    }

    #[test]
    fn undocumented_function_does_not_borrow_previous_doc() {
        // bar() should not borrow foo()'s -doc attribute.
        let source = "-module(foo).\n-moduledoc \"Foo.\".\n-export([foo/0, bar/0]).\n-doc \"Foo.\"\nfoo() -> ok.\n\nbar() -> ok.\n";
        let diags: Vec<_> = lint(source)
            .into_iter()
            .filter(|d| d.message.contains("bar/0"))
            .collect();
        assert_eq!(
            diags.len(),
            1,
            "bar/0 should be flagged as missing -doc; got: {diags:?}"
        );
    }

    // ── hardcoded bt@ references ────────────────────────────────────────

    #[test]
    fn hardcoded_bt_ref_detected() {
        let source = "-module(foo).\n-moduledoc \"Foo.\".\nbar() -> 'bt@pkg@myclass':new().\n";
        let diags: Vec<_> = lint(source)
            .into_iter()
            .filter(|d| d.message.contains("hardcoded"))
            .collect();
        assert_eq!(diags.len(), 1);
        assert!(diags[0].message.contains("bt@pkg@myclass"));
    }

    #[test]
    fn bt_ref_in_comment_not_detected() {
        let source = "-module(foo).\n-moduledoc \"Foo.\".\n% 'bt@pkg@myclass' is the module atom\nbar() -> ok.\n";
        let diags: Vec<_> = lint(source)
            .into_iter()
            .filter(|d| d.message.contains("hardcoded"))
            .collect();
        assert!(diags.is_empty());
    }

    #[test]
    fn multiple_bt_refs_on_one_line() {
        let source = "-module(foo).\n-moduledoc \"Foo.\".\nbar() -> {'bt@a@b', 'bt@c@d'}.\n";
        let diags: Vec<_> = lint(source)
            .into_iter()
            .filter(|d| d.message.contains("hardcoded"))
            .collect();
        assert_eq!(diags.len(), 2);
    }

    // ── parse_exports ───────────────────────────────────────────────────

    #[test]
    fn parse_single_export() {
        let exports = parse_exports("-export([foo/2]).");
        assert_eq!(exports, vec![("foo".to_string(), 2)]);
    }

    #[test]
    fn parse_multiple_exports() {
        let exports = parse_exports("-export([foo/0, bar/1, baz/2]).");
        assert_eq!(exports.len(), 3);
    }

    #[test]
    fn parse_multi_line_exports() {
        let exports = parse_exports("-export([\n    foo/0,\n    bar/1\n]).\n");
        assert_eq!(exports.len(), 2);
    }

    #[test]
    fn parse_multiple_export_attributes() {
        let exports = parse_exports("-export([foo/0]).\n-export([bar/1]).\n");
        assert_eq!(exports.len(), 2);
    }

    // ── count_function_arity ────────────────────────────────────────────

    #[test]
    fn arity_zero() {
        assert_eq!(count_function_arity("foo() ->"), 0);
    }

    #[test]
    fn arity_one() {
        assert_eq!(count_function_arity("foo(X) ->"), 1);
    }

    #[test]
    fn arity_three() {
        assert_eq!(count_function_arity("foo(A, B, C) ->"), 3);
    }

    #[test]
    fn arity_with_nested_tuple() {
        assert_eq!(count_function_arity("foo({A, B}, C) ->"), 2);
    }

    #[test]
    fn arity_with_nested_list() {
        assert_eq!(count_function_arity("foo([H|T], Acc) ->"), 2);
    }
    /// BT-7096: `(line, column)` of each old class tuple in `source`.
    fn old_tuples(source: &str) -> Vec<(usize, usize)> {
        old_class_tuples(Utf8Path::new("a.erl"), source)
            .iter()
            .map(|d| (d.line, d.column))
            .collect()
    }

    #[test]
    fn an_old_class_tuple_is_found_wherever_it_is_code() {
        assert_eq!(old_tuples("f({'$beamtalk_class', N, _}) -> N."), [(1, 3)]);
        assert_eq!(
            old_tuples(
                "f([{ % the class\n  '$beamtalk_metaclass',\n g({a, b}, 1), <<1, 2>>} | _]) -> 1."
            ),
            [(1, 4)]
        );
        // After text that a careless scan loses its place in.
        for before in [
            "a(\"\\\"{\")",
            "a($\", $\\', $%)",
            "a('it\\'s {')",
            "a(\"\"\"\n {\" '\n  \"\"\")",
        ] {
            let source = format!("{before} -> 1.\n\u{fc}({{'$beamtalk_class', N, P}})");
            let found = old_tuples(&source);
            assert_eq!(found.len(), 1, "{source}");
            assert_eq!(found[0].1, 3, "{source}");
        }
        let diags = lint_erl_file(Utf8Path::new("a.erl"), "g({'$beamtalk_class', N, P}) -> 1.");
        assert!(
            diags.iter().any(|d| d
                .message
                .contains("since 0.10.0 it is `{'$beamtalk_class', Name}`")),
            "{diags:?}"
        );
    }

    #[test]
    fn other_tuples_are_no_old_class_tuple() {
        for source in [
            "f({'$beamtalk_class', N}) -> N.",
            "f({'$beamtalk_class', {N, a, b}}) -> N.",
            "f({'$beamtalk_class', N, a, b}) -> N.",
            "f(#{'$beamtalk_class' := N, a := 1, b := 2}) -> N.",
            "f({x, '$beamtalk_class', N}) -> N.",
            "f('$beamtalk_class', N, P) -> N.",
            "%% {'$beamtalk_class', N, P}",
            "f() -> \"{'$beamtalk_class', N, P}\".",
            "-doc \"\"\"\n{'$beamtalk_class', N, P}\n\"\"\".",
            // Not finished: no panic either.
            "f({'$beamtalk_class', N, P",
            "f(\"",
            "$\\",
            "}}",
        ] {
            assert_eq!(old_tuples(source), [], "{source}");
        }
    }
}
