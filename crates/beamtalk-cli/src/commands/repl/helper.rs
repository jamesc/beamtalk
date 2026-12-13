// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! REPL helper: tab completion, syntax highlighting, and input validation.
//!
//! **DDD Context:** REPL — Interactive Assistance
//!
//! Implements rustyline's `Helper` trait, which bundles:
//! - `Completer` — Tab completion for commands, class names, keywords
//! - `Highlighter` — Syntax highlighting using beamtalk's lexer
//! - `Hinter` — Inline hints (currently unused)
//! - `Validator` — Input validation (currently unused)

use std::borrow::Cow;
use std::cell::RefCell;
use std::path::{Path, PathBuf};
use std::time::Duration;

use rustyline::completion::{Completer, Pair};
use rustyline::highlight::{CmdKind, Highlighter};
use rustyline::hint::Hinter;
use rustyline::validate::Validator;
use rustyline::{Context, Helper};

use beamtalk_core::source_analysis::{TokenKind, Trivia, completion_word_start, lex_with_eof};

use beamtalk_repl_protocol::RequestBuilder;

use crate::commands::protocol::ProtocolClient;

use super::ReplResponse;
use super::color;
use super::commands;

/// Timeout for completion requests to avoid blocking the REPL.
const COMPLETION_TIMEOUT: Duration = Duration::from_millis(500);

/// REPL helper providing tab completion and syntax highlighting.
///
/// Uses a separate WebSocket connection for completion requests so the main
/// REPL connection isn't affected by timeouts or errors.
pub(crate) struct ReplHelper {
    /// Separate protocol client for completion requests (with short timeout).
    completion_client: RefCell<Option<ProtocolClient>>,
    /// The `workspaces/` directory the node-identity check reads port files
    /// from, for reconnection.
    workspaces_root: PathBuf,
    /// Host address for reconnection.
    host: String,
    /// Port for reconnection if the completion client disconnects.
    port: u16,
    /// Cookie for reconnection (ADR 0020).
    cookie: String,
    /// Session ID of the main REPL session, for binding-aware completions.
    ///
    /// The completion client runs on a separate WebSocket connection with its
    /// own (empty) session. Passing the main session ID lets the backend look
    /// up the user's variable bindings from that session so instance-method
    /// completions work for bound actor variables (e.g. `c := Counter spawn`).
    main_session_id: RefCell<Option<String>>,
}

impl ReplHelper {
    /// Create a new helper that connects to the backend on the given port.
    ///
    /// `session_id` is the ID of the main REPL session whose variable bindings
    /// should be used for context-aware completions.
    pub(crate) fn new(
        workspaces_root: &Path,
        host: &str,
        port: u16,
        cookie: &str,
        session_id: Option<&str>,
    ) -> Self {
        let client = ProtocolClient::connect(
            workspaces_root,
            host,
            port,
            cookie,
            Some(COMPLETION_TIMEOUT),
        )
        .ok()
        .map(|mut c| {
            // Suppress transcript printing: the completion client receives the same
            // transcript push messages as the main REPL connection (both subscribe on
            // connect), but must not re-print them when reading completion responses.
            c.set_print_transcript(false);
            c
        });
        Self {
            completion_client: RefCell::new(client),
            workspaces_root: workspaces_root.to_path_buf(),
            host: host.to_string(),
            port,
            cookie: cookie.to_string(),
            main_session_id: RefCell::new(session_id.map(String::from)),
        }
    }

    /// Update the main session ID after a reconnect.
    pub(crate) fn update_session_id(&self, session_id: Option<&str>) {
        *self.main_session_id.borrow_mut() = session_id.map(String::from);
    }

    /// Send a completion request to the backend client, handling reconnection.
    ///
    /// Returns the completions from the response, or an empty vec on failure.
    /// Drops the client on connection failure so it reconnects on next attempt.
    fn send_completion_request(&self, request: &serde_json::Value) -> Vec<String> {
        let mut client_ref = self.completion_client.borrow_mut();

        // Try to reconnect if we don't have a client
        if client_ref.is_none() {
            *client_ref = ProtocolClient::connect(
                &self.workspaces_root,
                &self.host,
                self.port,
                &self.cookie,
                Some(COMPLETION_TIMEOUT),
            )
            .ok()
            .map(|mut c| {
                c.set_print_transcript(false);
                c
            });
        }

        let Some(client) = client_ref.as_mut() else {
            return Vec::new();
        };

        if let Ok(response) = client.send_request::<ReplResponse>(request) {
            response.completions.unwrap_or_default()
        } else {
            // Connection failed — drop client so we reconnect next time
            *client_ref = None;
            Vec::new()
        }
    }

    /// Query the backend for Erlang module or function name completions.
    ///
    /// Used when completing `:h Erlang <TAB>` or `:h Erlang mod <TAB>`.
    fn backend_erlang_complete(&self, prefix: &str, module: Option<&str>) -> Vec<String> {
        let request = RequestBuilder::erlang_complete(prefix, module);
        self.send_completion_request(&request)
    }

    /// Query the backend for completions given the full line up to the cursor.
    ///
    /// Sends the line context and cursor position so the backend can perform
    /// receiver-aware method completion.
    fn backend_complete(&self, line_to_pos: &str, cursor: usize) -> Vec<String> {
        if line_to_pos.is_empty() {
            return Vec::new();
        }

        let session_id = self.main_session_id.borrow();
        let request =
            RequestBuilder::complete_with_session(line_to_pos, cursor, session_id.as_deref());
        self.send_completion_request(&request)
    }
}

/// REPL commands whose argument is a class name or Beamtalk expression.
///
/// When the user types one of these followed by a partial argument, we strip the
/// command prefix and pass only the argument to the backend completer so it can
/// perform the same receiver-aware completion it does for bare expressions.
///
/// Derived from `commands::REPL_COMMAND_TABLE` (each entry with
/// `takes_class_expr_arg: true`) rather than a separately hand-maintained
/// list, so this can't drift from what `classify_command` in `mod.rs`
/// actually routes to the class/expr argument path.
fn parse_class_expr_command_prefix(line: &str) -> Option<usize> {
    commands::class_expr_arg_prefixes()
        .find_map(|prefix| line.strip_prefix(prefix.as_str()).map(|_| prefix.len()))
}

impl Completer for ReplHelper {
    type Candidate = Pair;

    fn complete(
        &self,
        line: &str,
        pos: usize,
        _ctx: &Context<'_>,
    ) -> rustyline::Result<(usize, Vec<Pair>)> {
        let line_to_pos = &line[..pos];

        // REPL command completion (starts with `:`, no arguments yet)
        if line_to_pos.starts_with(':') && !line_to_pos.contains(' ') {
            let candidates: Vec<Pair> = commands::all_forms()
                .filter(|cmd| cmd.starts_with(line_to_pos))
                .map(|cmd| Pair {
                    display: cmd.to_string(),
                    replacement: cmd.to_string(),
                })
                .collect();
            return Ok((0, candidates));
        }

        // Class/expression completion for commands that take a class name or Beamtalk
        // expression argument: :h, :help, :?, :test, :t, :sc, :show-codegen.
        // Strip the command prefix and query the backend with only the argument so
        // it can perform the same receiver-aware completion as for bare expressions.
        let class_expr_arg_start = parse_class_expr_command_prefix(line_to_pos);

        if let Some(arg_start) = class_expr_arg_start {
            let arg = &line_to_pos[arg_start..];

            // Erlang module/function completion: `:h Erlang <prefix>` or `:h Erlang mod <prefix>`
            if let Some(erlang_rest) = arg.strip_prefix("Erlang ") {
                // Split on whitespace to handle double spaces and trailing spaces cleanly
                let tokens: Vec<&str> = erlang_rest.split_whitespace().collect();
                match tokens.as_slice() {
                    // `:h Erlang li<TAB>` — complete module names
                    [prefix] => {
                        let completions = self.backend_erlang_complete(prefix, None);
                        let candidates: Vec<Pair> = completions
                            .into_iter()
                            .map(|c| Pair {
                                display: c.clone(),
                                replacement: c,
                            })
                            .collect();
                        // Replace from the start of the module name prefix
                        return Ok((arg_start + "Erlang ".len(), candidates));
                    }
                    // `:h Erlang lists re<TAB>` — complete function names in module
                    [module, fn_prefix] => {
                        let completions = self.backend_erlang_complete(fn_prefix, Some(module));
                        let candidates: Vec<Pair> = completions
                            .into_iter()
                            .map(|c| Pair {
                                display: c.clone(),
                                replacement: c,
                            })
                            .collect();
                        // Replace from the start of the function name prefix
                        return Ok((arg_start + "Erlang ".len() + module.len() + 1, candidates));
                    }
                    // Extra tokens after module+function (e.g. `:h Erlang mod fn extra`)
                    // — fall through to regular completion. Also handles empty erlang_rest
                    // (just "Erlang " at cursor) via empty tokens slice.
                    _ => {}
                }
            }

            let completions = self.backend_complete(arg, arg.len());
            // Find the word boundary within the argument portion.
            let arg_word_start = completion_word_start(arg);
            let candidates: Vec<Pair> = completions
                .into_iter()
                .map(|c| Pair {
                    display: c.clone(),
                    replacement: c,
                })
                .collect();
            return Ok((arg_start + arg_word_start, candidates));
        }

        // Find the start of the current word (identifier boundary). Colons
        // and `@` are treated as word chars so keyword selectors like
        // `ifTrue:`/`ifTrue:ifFalse:` and qualified names like `json@Parser`
        // complete as a unit. `completion_word_start` is
        // the canonical Rust definition, conformance-tested
        // against `is_identifier_char/1` in `beamtalk_repl_ops_dev.erl` via
        // the shared corpus fixture — see `beamtalk_core::source_analysis`.
        let word_start = completion_word_start(line_to_pos);

        // Query backend with full line context so it can perform receiver-aware
        // method completion. The backend parses the receiver from the line.
        let completions = self.backend_complete(line_to_pos, pos);
        let candidates: Vec<Pair> = completions
            .into_iter()
            .map(|c| Pair {
                display: c.clone(),
                replacement: c,
            })
            .collect();

        Ok((word_start, candidates))
    }
}

impl Hinter for ReplHelper {
    type Hint = String;

    fn hint(&self, _line: &str, _pos: usize, _ctx: &Context<'_>) -> Option<Self::Hint> {
        None
    }
}

impl Highlighter for ReplHelper {
    fn highlight<'l>(&self, line: &'l str, _pos: usize) -> Cow<'l, str> {
        if !color::is_enabled() || line.is_empty() {
            return Cow::Borrowed(line);
        }

        // REPL commands get special highlighting
        if line.starts_with(':') {
            return Cow::Owned(format!("{}{}{}", color::BOLD_CYAN, line, color::RESET));
        }

        Cow::Owned(highlight_line(line))
    }

    fn highlight_prompt<'b, 's: 'b, 'p: 'b>(
        &'s self,
        prompt: &'p str,
        _default: bool,
    ) -> Cow<'b, str> {
        if !color::is_enabled() {
            return Cow::Borrowed(prompt);
        }
        if prompt == super::CONTINUATION_PROMPT || prompt == super::STRING_CONTINUATION_PROMPT {
            Cow::Owned(format!("{}{}{}", color::YELLOW, prompt, color::RESET))
        } else {
            Cow::Owned(format!("{}{}{}", color::GREEN, prompt, color::RESET))
        }
    }

    fn highlight_char(&self, line: &str, pos: usize, kind: CmdKind) -> bool {
        match kind {
            // Always re-highlight when input changes or on forced refresh
            CmdKind::Other | CmdKind::ForcedRefresh => true,
            // On cursor move, only re-highlight near brackets
            CmdKind::MoveCursor => {
                let bytes = line.as_bytes();
                if pos < bytes.len() {
                    matches!(bytes[pos], b'(' | b')' | b'[' | b']' | b'{' | b'}')
                } else if pos > 0 && pos <= bytes.len() {
                    matches!(bytes[pos - 1], b'(' | b')' | b'[' | b']' | b'{' | b'}')
                } else {
                    false
                }
            }
        }
    }

    fn highlight_hint<'h>(&self, hint: &'h str) -> Cow<'h, str> {
        if !color::is_enabled() {
            return Cow::Borrowed(hint);
        }
        Cow::Owned(format!("{}{}{}", color::DIM, hint, color::RESET))
    }
}

impl Validator for ReplHelper {}
impl Helper for ReplHelper {}

/// Beamtalk keywords that get special highlighting.
const KEYWORDS: &[&str] = &["self", "super", "true", "false", "nil"];

/// Highlight a line of Beamtalk code using the lexer.
fn highlight_line(line: &str) -> String {
    let mut result = String::with_capacity(line.len() * 2);
    let mut last_pos = 0usize;

    // Use lex_with_eof to include the Eof token, which carries trailing
    // comments/whitespace as leading trivia (e.g., comment-only lines).
    for token in lex_with_eof(line) {
        // Process leading trivia (comments, whitespace)
        for trivia in token.leading_trivia() {
            let trivia_text = trivia.as_str();
            match trivia {
                Trivia::LineComment(_) | Trivia::DocComment(_) => {
                    result.push_str(color::GRAY);
                    result.push_str(trivia_text);
                    result.push_str(color::RESET);
                    last_pos += trivia_text.len();
                }
                Trivia::Whitespace(_) => {
                    result.push_str(trivia_text);
                    last_pos += trivia_text.len();
                }
            }
        }

        let span = token.span();
        let start = span.start() as usize;
        let end = span.end() as usize;

        // Fill any gap between last position and token start
        if start > last_pos && start <= line.len() {
            result.push_str(&line[last_pos..start]);
        }

        let text = if end <= line.len() {
            &line[start..end]
        } else {
            &line[start..]
        };

        let col = match token.kind() {
            TokenKind::String(_)
            | TokenKind::StringStart(_)
            | TokenKind::StringSegment(_)
            | TokenKind::StringEnd(_)
            | TokenKind::Character(_) => Some(color::GREEN),
            TokenKind::Integer(_) | TokenKind::Float(_) => Some(color::YELLOW),
            TokenKind::Symbol(_) | TokenKind::Hash => Some(color::CYAN),
            TokenKind::Identifier(name) => {
                let name_str: &str = name;
                if KEYWORDS.contains(&name_str) {
                    Some(color::BOLD_BLUE)
                } else if name_str.starts_with(|c: char| c.is_ascii_uppercase()) {
                    Some(color::MAGENTA)
                } else {
                    None
                }
            }
            TokenKind::Caret => Some(color::BOLD_BLUE), // ^return
            TokenKind::AtPrimitive | TokenKind::AtIntrinsic => Some(color::MAGENTA),
            TokenKind::Error(_) => Some(color::BOLD_RED),
            _ => None,
        };

        if let Some(c) = col {
            result.push_str(c);
            result.push_str(text);
            result.push_str(color::RESET);
        } else {
            result.push_str(text);
        }

        last_pos = end;

        // Process trailing trivia
        for trivia in token.trailing_trivia() {
            let trivia_text = trivia.as_str();
            match trivia {
                Trivia::LineComment(_) | Trivia::DocComment(_) => {
                    result.push_str(color::GRAY);
                    result.push_str(trivia_text);
                    result.push_str(color::RESET);
                    last_pos += trivia_text.len();
                }
                Trivia::Whitespace(_) => {
                    result.push_str(trivia_text);
                    last_pos += trivia_text.len();
                }
            }
        }
    }

    // Append any remaining text after the last token
    if last_pos < line.len() {
        result.push_str(&line[last_pos..]);
    }

    result
}

#[cfg(test)]
mod tests {
    use super::super::color::ColorGuard;
    use super::*;
    use serial_test::serial;

    /// Helper: get REPL command completions for a prefix.
    fn command_completions(prefix: &str) -> Vec<String> {
        commands::all_forms()
            .filter(|cmd| cmd.starts_with(prefix))
            .map(ToString::to_string)
            .collect()
    }

    #[test]
    fn test_repl_command_completion_matches_prefix() {
        let candidates = command_completions(":hel");
        assert!(candidates.contains(&":help".to_string()));
        assert!(candidates.iter().all(|c| c.starts_with(":hel")));
    }

    #[test]
    fn test_repl_command_completion_multiple_matches() {
        let candidates = command_completions(":s");
        assert!(candidates.contains(&":sync".to_string()));
        assert!(candidates.contains(&":s".to_string()));
        assert!(candidates.contains(&":show-codegen".to_string()));
        assert!(candidates.contains(&":sc".to_string()));
    }

    /// `:actors`/`:kill`/`:inspect`/`:sessions` must not tab-complete: they
    /// have no dispatch arm behind them (would guarantee a parse error on
    /// Enter). See `commands.rs`'s module doc for why they were removed rather than
    /// wired up — the capability lives on `Workspace`/actor message-sends.
    #[test]
    fn test_repl_command_completion_no_longer_offers_dead_actor_commands() {
        let candidates = command_completions(":");
        for dead in [":actors", ":a", ":kill", ":inspect", ":sessions"] {
            assert!(
                !candidates.contains(&dead.to_string()),
                "{dead} should not be offered by tab-completion"
            );
        }
    }

    /// `:interrupt`/`:int`/`:recheck` dispatch correctly and must also
    /// appear in tab-completion.
    #[test]
    fn test_repl_command_completion_offers_interrupt_and_recheck() {
        let candidates = command_completions(":");
        assert!(candidates.contains(&":interrupt".to_string()));
        assert!(candidates.contains(&":int".to_string()));
        assert!(candidates.contains(&":recheck".to_string()));
    }

    #[test]
    fn test_repl_command_completion_unknown_prefix_is_empty() {
        let candidates = command_completions(":unknown");
        assert!(candidates.is_empty());
    }

    /// ADR 0082 Phase 3: the `ChangeLog` meta-commands must be
    /// discoverable via tab completion.
    #[test]
    fn test_repl_command_completion_changelog_commands_present() {
        let candidates = command_completions(":");
        assert!(candidates.contains(&":flush".to_string()));
        assert!(candidates.contains(&":changes".to_string()));
        assert!(candidates.contains(&":dirty".to_string()));
    }

    /// `:flush ` (with argument) must route the argument through the
    /// receiver-aware backend completer so `:flush Cou<TAB>` can complete a
    /// class name. Mirrors `:test ` / `:unload ` behaviour.
    #[test]
    fn test_flush_with_arg_uses_class_expr_completion_path() {
        assert!(parse_class_expr_command_prefix(":flush Counter").is_some());
        assert!(parse_class_expr_command_prefix(":flush ").is_some());
    }

    #[test]
    fn test_repl_command_completion_colon_only() {
        let candidates = command_completions(":");
        assert_eq!(candidates.len(), commands::all_forms().count());
    }

    // Word-boundary behaviour is exercised directly against the canonical
    // `completion_word_start` (the same production function backs
    // both the Completer and these tests, and is shared with the LSP's
    // completion provider and conformance-tested against the Erlang REPL
    // engine; see `beamtalk_core::source_analysis`).

    #[test]
    fn test_word_boundary_detects_last_identifier() {
        let start = completion_word_start("obj message");
        assert_eq!(&"obj message"[start..], "message");
    }

    #[test]
    fn test_word_boundary_single_word() {
        let start = completion_word_start("Counter");
        assert_eq!(&"Counter"[start..], "Counter");
    }

    #[test]
    fn test_word_boundary_after_space() {
        let start = completion_word_start("obj ");
        assert_eq!(&"obj "[start..], "");
    }

    #[test]
    fn test_word_boundary_after_dot() {
        let start = completion_word_start("self.val");
        assert_eq!(&"self.val"[start..], "val");
    }

    #[test]
    fn test_word_boundary_after_colon() {
        // Colons are identifier chars so keyword selectors complete as a unit.
        let start = completion_word_start("ifTrue:");
        assert_eq!(&"ifTrue:"[start..], "ifTrue:");
    }

    #[test]
    fn test_word_boundary_keyword_selector_with_receiver() {
        // "Integer ifT:" — word start is "ifT:"
        let start = completion_word_start("Integer ifT:");
        assert_eq!(&"Integer ifT:"[start..], "ifT:");
    }

    #[test]
    fn test_word_boundary_unicode_non_ascii_is_boundary() {
        // Unicode alpha chars are treated as boundaries (lexer only allows ASCII)
        let start = completion_word_start("über foo");
        assert_eq!(&"über foo"[start..], "foo");
    }

    #[test]
    fn test_word_boundary_empty_input() {
        let start = completion_word_start("");
        assert_eq!(start, 0);
    }

    #[test]
    fn test_word_boundary_underscore_in_identifier() {
        let start = completion_word_start("my_var");
        assert_eq!(&"my_var"[start..], "my_var");
    }

    #[test]
    fn test_word_boundary_qualified_name() {
        // @ is an identifier char so json@Parser stays as one token
        let start = completion_word_start("json@Parser");
        assert_eq!(&"json@Parser"[start..], "json@Parser");
    }

    #[test]
    fn test_word_boundary_qualified_name_with_prefix() {
        // After "json@Parser ", word start is at the space
        let start = completion_word_start("json@Parser pa");
        assert_eq!(&"json@Parser pa"[start..], "pa");
    }

    // === Highlighting tests ===

    #[test]
    fn test_highlight_empty_line() {
        assert_eq!(highlight_line(""), "");
    }

    #[test]
    fn test_highlight_integer_literal() {
        let result = highlight_line("42");
        assert!(result.contains(color::YELLOW));
        assert!(result.contains("42"));
        assert!(result.contains(color::RESET));
    }

    #[test]
    fn test_highlight_string_literal() {
        let result = highlight_line("\"hello\"");
        assert!(result.contains(color::GREEN));
        assert!(result.contains("\"hello\""));
    }

    #[test]
    fn test_highlight_keyword_self() {
        let result = highlight_line("self");
        assert!(result.contains(color::BOLD_BLUE));
        assert!(result.contains("self"));
    }

    #[test]
    fn test_highlight_keyword_true() {
        let result = highlight_line("true");
        assert!(result.contains(color::BOLD_BLUE));
    }

    #[test]
    fn test_highlight_class_name() {
        let result = highlight_line("Counter");
        assert!(result.contains(color::MAGENTA));
        assert!(result.contains("Counter"));
    }

    #[test]
    fn test_highlight_symbol() {
        let result = highlight_line("#foo");
        assert!(result.contains(color::CYAN));
    }

    #[test]
    fn test_highlight_comment() {
        let result = highlight_line("x + 1 // note");
        assert!(result.contains(color::GRAY));
        assert!(result.contains("// note"));
    }

    #[test]
    fn test_highlight_comment_only_line() {
        let result = highlight_line("// just a comment");
        assert!(result.contains(color::GRAY));
        assert!(result.contains("// just a comment"));
    }

    #[test]
    fn test_highlight_regular_identifier_no_color() {
        let result = highlight_line("x");
        // Regular identifiers should not have color codes
        assert!(!result.contains(color::BOLD_BLUE));
        assert!(!result.contains(color::MAGENTA));
    }

    #[test]
    fn test_highlight_mixed_expression() {
        let result = highlight_line("Counter spawn");
        assert!(result.contains(color::MAGENTA)); // Counter
        // "spawn" is a regular identifier - no special color
    }

    #[test]
    fn test_highlight_preserves_whitespace() {
        let result = highlight_line("x + 1");
        // Should contain spaces between tokens
        assert!(result.contains(" + ") || result.contains(' '));
    }

    // === parse_class_expr_command_prefix tests ===

    #[test]
    fn test_class_expr_prefix_help_short() {
        assert_eq!(parse_class_expr_command_prefix(":h Counter"), Some(3));
    }

    #[test]
    fn test_class_expr_prefix_help_long() {
        assert_eq!(parse_class_expr_command_prefix(":help Counter"), Some(6));
    }

    #[test]
    fn test_class_expr_prefix_question_mark() {
        assert_eq!(parse_class_expr_command_prefix(":? Counter"), Some(3));
    }

    #[test]
    fn test_class_expr_prefix_test() {
        assert_eq!(parse_class_expr_command_prefix(":test Coun"), Some(6));
        assert_eq!(parse_class_expr_command_prefix(":t Coun"), Some(3));
    }

    #[test]
    fn test_class_expr_prefix_show_codegen_short() {
        assert_eq!(parse_class_expr_command_prefix(":sc Counter"), Some(4));
    }

    #[test]
    fn test_class_expr_prefix_show_codegen_long() {
        assert_eq!(
            parse_class_expr_command_prefix(":show-codegen Counter"),
            Some(14)
        );
    }

    #[test]
    fn test_class_expr_prefix_no_match_for_non_commands() {
        assert_eq!(parse_class_expr_command_prefix(":sync"), None);
        assert_eq!(parse_class_expr_command_prefix("Counter spawn"), None);
    }

    // --- REPL command vocabulary: verify :modules and :m were removed ---

    #[test]
    fn test_repl_commands_does_not_contain_modules() {
        let forms: Vec<&str> = commands::all_forms().collect();
        assert!(
            !forms.contains(&":modules"),
            ":modules should not be a REPL command form (removed in this PR)"
        );
    }

    #[test]
    fn test_repl_commands_does_not_contain_m_alias() {
        let forms: Vec<&str> = commands::all_forms().collect();
        // :m was the short alias for :modules — also removed
        assert!(
            !forms.contains(&":m"),
            ":m should not be a REPL command form (removed along with :modules)"
        );
    }

    #[test]
    fn test_repl_commands_no_modules_prefix_completions() {
        // Completing ":m" should NOT suggest :modules
        let candidates = command_completions(":m");
        assert!(
            !candidates.contains(&":modules".to_string()),
            ":modules should not appear as a completion"
        );
        assert!(
            !candidates.iter().any(|c| c == ":m"),
            ":m alias should not appear as a completion"
        );
    }

    // === Highlighter trait methods (highlight/highlight_prompt/highlight_char/highlight_hint) ===
    //
    // `ReplHelper::new` connects its completion client eagerly, but a
    // connection failure just leaves it `None` (`.ok()`), so port 0 (never
    // a valid connect target) is a safe, network-free way to build a helper
    // for exercising the pure `Highlighter` methods below.

    fn test_helper() -> ReplHelper {
        ReplHelper::new(
            &crate::commands::test_support::empty_workspaces_root(),
            "127.0.0.1",
            0,
            "cookie",
            None,
        )
    }

    #[test]
    #[serial(color)]
    fn highlight_empty_line_returns_borrowed() {
        let _guard = ColorGuard::enabled();
        let helper = test_helper();
        let ctx_line = "";
        assert!(matches!(helper.highlight(ctx_line, 0), Cow::Borrowed("")));
    }

    #[test]
    #[serial(color)]
    fn highlight_returns_borrowed_when_color_disabled() {
        let _guard = ColorGuard::disabled();
        let helper = test_helper();
        assert!(matches!(
            helper.highlight("Counter spawn", 0),
            Cow::Borrowed("Counter spawn")
        ));
    }

    #[test]
    #[serial(color)]
    fn highlight_repl_command_gets_bold_cyan() {
        let _guard = ColorGuard::enabled();
        let helper = test_helper();
        let result = helper.highlight(":help", 0);
        assert!(result.contains(color::BOLD_CYAN));
        assert!(result.contains(":help"));
    }

    #[test]
    #[serial(color)]
    fn highlight_regular_expression_delegates_to_highlight_line() {
        let _guard = ColorGuard::enabled();
        let helper = test_helper();
        let result = helper.highlight("42", 0);
        assert!(result.contains(color::YELLOW));
    }

    #[test]
    #[serial(color)]
    fn highlight_prompt_returns_borrowed_when_color_disabled() {
        let _guard = ColorGuard::disabled();
        let helper = test_helper();
        assert!(matches!(
            helper.highlight_prompt("bt> ", true),
            Cow::Borrowed("bt> ")
        ));
    }

    #[test]
    #[serial(color)]
    fn highlight_prompt_continuation_is_yellow() {
        let _guard = ColorGuard::enabled();
        let helper = test_helper();
        let result = helper.highlight_prompt("..> ", true);
        assert!(result.contains(color::YELLOW));
        assert!(result.contains("..> "));
        let result = helper.highlight_prompt(super::super::STRING_CONTINUATION_PROMPT, true);
        assert!(result.contains(color::YELLOW));
    }

    #[test]
    #[serial(color)]
    fn highlight_prompt_default_is_green() {
        let _guard = ColorGuard::enabled();
        let helper = test_helper();
        let result = helper.highlight_prompt("bt> ", true);
        assert!(result.contains(color::GREEN));
        assert!(result.contains("bt> "));
    }

    #[test]
    #[serial(color)]
    fn highlight_hint_returns_borrowed_when_color_disabled() {
        let _guard = ColorGuard::disabled();
        let helper = test_helper();
        assert!(matches!(
            helper.highlight_hint("hint text"),
            Cow::Borrowed("hint text")
        ));
    }

    #[test]
    #[serial(color)]
    fn highlight_hint_is_dim_when_color_enabled() {
        let _guard = ColorGuard::enabled();
        let helper = test_helper();
        let result = helper.highlight_hint("hint text");
        assert!(result.contains(color::DIM));
        assert!(result.contains("hint text"));
    }

    #[test]
    fn highlight_char_always_true_for_other_and_forced_refresh() {
        let helper = test_helper();
        assert!(helper.highlight_char("x", 0, CmdKind::Other));
        assert!(helper.highlight_char("x", 0, CmdKind::ForcedRefresh));
    }

    #[test]
    fn highlight_char_move_cursor_true_near_bracket_at_pos() {
        let helper = test_helper();
        // Cursor sitting exactly on a bracket character.
        assert!(helper.highlight_char("f(x)", 1, CmdKind::MoveCursor));
    }

    #[test]
    fn highlight_char_move_cursor_true_near_bracket_before_pos() {
        let helper = test_helper();
        // pos == len: falls back to checking bytes[pos - 1].
        let line = "f(x)";
        assert!(helper.highlight_char(line, line.len(), CmdKind::MoveCursor));
    }

    #[test]
    fn highlight_char_move_cursor_false_away_from_brackets() {
        let helper = test_helper();
        assert!(!helper.highlight_char("abc", 1, CmdKind::MoveCursor));
    }

    #[test]
    fn highlight_char_move_cursor_false_at_pos_zero_empty_line() {
        let helper = test_helper();
        // pos == 0 on an empty line: neither branch of the MoveCursor match applies.
        assert!(!helper.highlight_char("", 0, CmdKind::MoveCursor));
    }
}
