// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! REPL slash-command (`:`-command) classification and handlers.
//!
//! **DDD Context:** REPL
//!
//! `classify_command` resolves a typed line to a [`CommandAction`] using
//! `commands::REPL_COMMAND_TABLE`; `handle_repl_command` dispatches it to the
//! per-command handlers that talk to the [`ReplClient`]. Moved out of
//! `repl/mod.rs` (BT-4700); behaviour is unchanged.

use super::display::{format_value, output_mode, print_help};
use super::{
    ReplResponse, client::ReplClient, color, commands, display, display_eval_response,
    eval_and_display, flush_and_display, refactor_and_display,
};
use beamtalk_process::{errln, outln};
use beamtalk_repl_protocol::{CommandAnswer, CommandRequest};

/// Result of handling a single REPL command line.
///
/// Returned by [`handle_repl_command`] to tell the main loop what to do next.
#[derive(Debug, PartialEq, Eq)]
pub(super) enum CommandResult {
    /// The line was a command and has been handled; continue the loop.
    Handled,
    /// The user typed `:exit` / `:quit`; break out of the loop.
    Exit,
    /// The line is not a REPL command; fall through to expression evaluation.
    NotACommand,
}

/// Which branch of REPL-command handling a line resolves to, without
/// executing any client I/O.
///
/// [`classify_command`] is the single recognition step both the real
/// dispatcher (`handle_repl_command`) and a table-completeness test
/// (`every_completable_form_dispatches_when_submitted_bare`, below) consult,
/// built from `commands::REPL_COMMAND_TABLE` rather than scattering alias spellings
/// across match-arm literals — the drift that let `:actors`/`:kill`/
/// `:inspect`/`:sessions` complete with no dispatch, and `:interrupt`/
/// `:recheck` dispatch with no completion.
#[derive(Debug, PartialEq, Eq)]
enum CommandAction<'a> {
    Exit,
    Help,
    /// `:help <topic>`, `:test`, `:sync`, `:bindings` and `:clear`: the
    /// workspace says what they mean (BT-7358).
    Workspace,
    JoinUsage,
    Join(&'a str),
    RawMfa(&'a str),
    UnloadUsage,
    Unload(&'a str),
    ShowCodegenUsage,
    ShowCodegen(&'a str),
    Interrupt,
    Flush,
    FlushArg(&'a str),
    Changes,
    Dirty,
    RecheckImage,
    RecheckUsage,
    RemoveMethodUsage,
    RemoveMethodArg(&'a str),
    RemoveClassUsage,
    RemoveClassArg(&'a str),
    FlushDestructive,
    FlushDestructiveArg(&'a str),
    RenameClassUsage,
    RenameClassArg(&'a str),
    RenameMethodUsage,
    RenameMethodArg(&'a str),
}

/// Classify a line as a known REPL meta-command (or `None` if it isn't one),
/// using `commands::REPL_COMMAND_TABLE` to resolve the command word (and its
/// aliases) — see [`CommandAction`].
#[allow(clippy::too_many_lines)] // one if-block per REPL_COMMAND_TABLE entry; irreducible
fn classify_command(line: &str) -> Option<CommandAction<'_>> {
    let word = line.split(' ').next().unwrap_or(line);
    let bare = word == line;

    if commands::EXIT.is_form(word) {
        return bare.then_some(CommandAction::Exit);
    }
    if commands::HELP.is_form(word) {
        return Some(if commands::HELP.arg(line).unwrap_or("").is_empty() {
            CommandAction::Help
        } else {
            CommandAction::Workspace
        });
    }
    if commands::CLEAR.is_form(word) || commands::BINDINGS.is_form(word) {
        return bare.then_some(CommandAction::Workspace);
    }
    if commands::JOIN.is_form(word) {
        return Some(if bare {
            CommandAction::JoinUsage
        } else {
            CommandAction::Join(commands::JOIN.arg(line)?)
        });
    }
    if commands::RAW_MFA.is_form(word) {
        return Some(if bare {
            CommandAction::RawMfa("")
        } else {
            CommandAction::RawMfa(commands::RAW_MFA.arg(line)?)
        });
    }
    if commands::SYNC.is_form(word) || commands::TEST.is_form(word) {
        return Some(CommandAction::Workspace);
    }
    if commands::UNLOAD.is_form(word) {
        return Some(if bare {
            CommandAction::UnloadUsage
        } else {
            CommandAction::Unload(commands::UNLOAD.arg(line)?)
        });
    }
    if commands::SHOW_CODEGEN.is_form(word) {
        return Some(if bare {
            CommandAction::ShowCodegenUsage
        } else {
            CommandAction::ShowCodegen(commands::SHOW_CODEGEN.arg(line)?)
        });
    }
    if commands::INTERRUPT.is_form(word) {
        return bare.then_some(CommandAction::Interrupt);
    }
    if commands::FLUSH.is_form(word) {
        return Some(if bare {
            CommandAction::Flush
        } else {
            CommandAction::FlushArg(commands::FLUSH.arg(line)?)
        });
    }
    if commands::CHANGES.is_form(word) {
        return bare.then_some(CommandAction::Changes);
    }
    if commands::DIRTY.is_form(word) {
        return bare.then_some(CommandAction::Dirty);
    }
    if commands::RECHECK.is_form(word) {
        return match (bare, line) {
            (true, _) => Some(CommandAction::RecheckUsage),
            (false, ":recheck image") => Some(CommandAction::RecheckImage),
            (false, _) => None,
        };
    }
    if commands::REMOVE_METHOD.is_form(word) {
        return Some(if bare {
            CommandAction::RemoveMethodUsage
        } else {
            CommandAction::RemoveMethodArg(commands::REMOVE_METHOD.arg(line)?)
        });
    }
    if commands::REMOVE_CLASS.is_form(word) {
        return Some(if bare {
            CommandAction::RemoveClassUsage
        } else {
            CommandAction::RemoveClassArg(commands::REMOVE_CLASS.arg(line)?)
        });
    }
    if commands::FLUSH_DESTRUCTIVE.is_form(word) {
        return Some(if bare {
            CommandAction::FlushDestructive
        } else {
            CommandAction::FlushDestructiveArg(commands::FLUSH_DESTRUCTIVE.arg(line)?)
        });
    }
    if commands::RENAME_CLASS.is_form(word) {
        return Some(if bare {
            CommandAction::RenameClassUsage
        } else {
            CommandAction::RenameClassArg(commands::RENAME_CLASS.arg(line)?)
        });
    }
    if commands::RENAME_METHOD.is_form(word) {
        return Some(if bare {
            CommandAction::RenameMethodUsage
        } else {
            CommandAction::RenameMethodArg(commands::RENAME_METHOD.arg(line)?)
        });
    }
    None
}

/// Dispatch a single REPL command (lines starting with `:`).
///
/// Extracted from the main loop to reduce nesting depth. Returns
/// [`CommandResult::NotACommand`] when the line is not a recognised command
/// so the caller can fall through to expression accumulation/evaluation.
pub(super) fn handle_repl_command(line: &str, client: &mut ReplClient) -> CommandResult {
    let Some(action) = classify_command(line) else {
        // A line starting with `:` can never begin a Beamtalk expression
        // (symbols are `#foo`; block params only appear mid-expression, and
        // this runs only when no multi-line input is accumulating). So an
        // unrecognised `:word` is a mistyped command, not source to parse.
        if line.starts_with(':') {
            let word = line.split_whitespace().next().unwrap_or(line);
            errln!("Unknown command: {word} (type :help for a list of commands)");
            return CommandResult::Handled;
        }
        return CommandResult::NotACommand;
    };

    match action {
        CommandAction::Exit => return CommandResult::Exit,
        CommandAction::Help => print_help(),
        CommandAction::Workspace => handle_workspace_command(line, client),
        CommandAction::JoinUsage => errln!("{JOIN_USAGE}"),
        CommandAction::Join(id) => handle_join(id, client),
        CommandAction::RawMfa(arg) => handle_raw_mfa(arg, client),
        CommandAction::UnloadUsage => errln!("Usage: :unload <ClassName>"),
        CommandAction::Unload(class_name) => {
            if class_name.is_empty() {
                errln!("Usage: :unload <ClassName>");
            } else {
                match client.unload(class_name) {
                    Ok(response) => display_eval_response(&response, client.raw_mfa()),
                    Err(e) => errln!("Error: {e}"),
                }
            }
        }
        CommandAction::ShowCodegenUsage => errln!("Usage: :show-codegen <expression>"),
        CommandAction::ShowCodegen(code) => handle_show_codegen(code, client),
        CommandAction::Interrupt => handle_interrupt(client),
        // `:flush [<scope>]` sends the `flush` operation (BT-5206), the one
        // implementation the MCP `flush` tool and the LiveView "Save All to Disk"
        // button share, instead of evaluating `Workspace flush`. The scope is a
        // class, an entry kind or `#{ #file => "path" }`.
        CommandAction::Flush => {
            flush_and_display(client, beamtalk_repl_protocol::FlushScope::All, false);
        }
        CommandAction::FlushArg(selector) => {
            match beamtalk_cli::repl_meta_commands::flush_scope_for(selector) {
                Some(scope) => flush_and_display(client, scope.as_scope(), false),
                None => errln!("{FLUSH_USAGE}"),
            }
        }
        // ADR 0082 Phase 3: REPL alias for `Workspace changes`.
        CommandAction::Changes => eval_and_display(client, "Workspace changes"),
        // ADR 0082 Phase 3: REPL alias for `Workspace changes
        // dirtyMethods` — the per-class set of dirty selectors. Pairs with
        // `:changes` (full summary) and answers "what specifically changed?".
        CommandAction::Dirty => eval_and_display(client, "Workspace changes dirtyMethods"),
        // `:recheck image` (REPL alias for `Workspace recheckImage`, ADR 0105
        // Phase 3); bare `:recheck` shows the usage hint.
        CommandAction::RecheckImage => eval_and_display(client, "Workspace recheckImage"),
        CommandAction::RecheckUsage => errln!("Usage: :recheck image"),
        // ADR 0112 Phase 4: `:remove-method <Class> <selector>` sends the
        // `remove-method` op (BT-5802), the names as params.
        CommandAction::RemoveMethodUsage => {
            errln!("Usage: :remove-method <Class> <selector>");
        }
        CommandAction::RemoveMethodArg(arg) => {
            match beamtalk_cli::repl_meta_commands::remove_method_for(arg) {
                Some(refactor) => refactor_and_display(client, &refactor),
                None => errln!("Usage: :remove-method <Class> <selector>"),
            }
        }
        // ADR 0113 Phase 4: `:remove-class <Class>` sends the `remove-class`
        // op (BT-5802; `removeFromSystem`), gated behind a `y/N` terminal
        // confirmation. Memory-only: reaching disk still requires a later,
        // separately-confirmed `:flush-destructive` — two prompts for two genuinely separate
        // decisions, matching the ADR's Surface table. See
        // `handle_remove_class` for the confirmation prompt.
        CommandAction::RemoveClassUsage => {
            errln!("Usage: :remove-class <Class>");
        }
        CommandAction::RemoveClassArg(arg) => handle_remove_class(arg, client),
        // ADR 0113 Phase 4: REPL alias for the Tier-2 (destructive)
        // flush gate — `:flush-destructive` / `:flush-destructive <selector>`
        // desugar to `Workspace flushIncludingDestructive` /
        // `Workspace flush: <selector> confirmDestructive: true`, mirroring
        // the `:flush`/`:flush <selector>` pair rather than a flag on
        // `:flush` (the REPL meta-command layer has no `--flag` precedent).
        // Each gated behind its own `y/N` terminal confirmation, independent
        // of any `:remove-class` prompt that ran earlier. See
        // `handle_flush_destructive`/`handle_flush_destructive_arg`.
        CommandAction::FlushDestructive => handle_flush_destructive(client),
        CommandAction::FlushDestructiveArg(selector) => {
            handle_flush_destructive_arg(selector, client);
        }
        // ADR 0114 Phase 5: `:rename-class <Class> <NewName>` sends the
        // `rename-class` op (BT-5802; `renameTo:`), gated behind a `y/N`
        // terminal confirmation, matching
        // `:remove-class`'s two-prompt shape: this prompt confirms the
        // in-memory rename; a later, separately-confirmed
        // `:flush-destructive` reaches disk (`rename-class` joins
        // `remove-class` in the same Tier 2 gate, ADR 0114 "Flush"). See
        // `handle_rename_class`.
        CommandAction::RenameClassUsage => {
            errln!("Usage: :rename-class <Class> <NewName>");
        }
        CommandAction::RenameClassArg(arg) => handle_rename_class(arg, client),
        // ADR 0114 Phase 5: `:rename-method <Class> <selector> <newSelector>`
        // sends the `rename-method` op (BT-5802; `renameSelector:to:`), gated
        // behind a `y/N` terminal confirmation, matching `:rename-class`'s
        // shape. Instance-side only — see
        // `beamtalk_cli::repl_meta_commands::rename_method_for`.
        CommandAction::RenameMethodUsage => {
            errln!("Usage: :rename-method <Class> <selector> <newSelector>");
        }
        CommandAction::RenameMethodArg(arg) => handle_rename_method(arg, client),
    }

    CommandResult::Handled
}

/// `:remove-class <Class>` (ADR 0113 Phase 4): prompts `y/N` at the
/// terminal (ADR 0113 Surface — the REPL's confirmation gesture for the
/// memory-mutating half of a destructive removal) before sending the
/// `remove-class` op. The file on disk is untouched until a later,
/// separately-confirmed `:flush-destructive`.
fn handle_remove_class(arg: &str, client: &mut ReplClient) {
    let Some(refactor) = beamtalk_cli::repl_meta_commands::remove_class_for(arg) else {
        errln!("Usage: :remove-class <Class>");
        return;
    };
    let class = arg.trim();
    if confirm(&format!(
        "Remove class {class} from the running workspace? This takes effect in memory immediately; the file on disk is untouched until a later `:flush-destructive` (or `Workspace flushIncludingDestructive`)."
    )) {
        refactor_and_display(client, &refactor);
    } else {
        outln!("Aborted: {class} was not removed.");
    }
}

const FLUSH_USAGE: &str =
    "Usage: :flush [<Class>|#kind|#selector|<Class>>>#selector|#{ #file => \"path\" }]";
const FLUSH_DESTRUCTIVE_USAGE: &str =
    "Usage: :flush-destructive [<Class>|#kind|#selector|<Class>>>#selector|#{ #file => \"path\" }]";

/// Bare `:flush-destructive` (ADR 0113 Phase 4): prompts `y/N` before sending
/// the unscoped `flush` with `confirm_destructive`, which deletes every pending
/// `.bt` file the workspace's `ChangeLog` has a `remove-class` entry for.
fn handle_flush_destructive(client: &mut ReplClient) {
    if confirm(
        "This permanently deletes the source file for every pending class removal in the workspace. Continue?",
    ) {
        flush_and_display(client, beamtalk_repl_protocol::FlushScope::All, true);
    } else {
        outln!("Aborted: no files were deleted.");
    }
}

/// `:flush-destructive <scope>` (ADR 0113 Phase 4): prompts `y/N` before
/// sending the scoped `flush` with `confirm_destructive`. After
/// `:remove-class Gone` scope it by `#Gone`: the name no longer resolves, and
/// the `ChangeLog` matches the class by name.
fn handle_flush_destructive_arg(selector: &str, client: &mut ReplClient) {
    match beamtalk_cli::repl_meta_commands::flush_scope_for(selector) {
        Some(scope) => {
            if confirm(&format!(
                "This applies the pending destructive changes matching `{selector}` (deleting or moving source files). Continue?"
            )) {
                flush_and_display(client, scope.as_scope(), true);
            } else {
                outln!("Aborted: no files were deleted.");
            }
        }
        None => errln!("{FLUSH_DESTRUCTIVE_USAGE}"),
    }
}

/// `:rename-class <Class> <NewName>` (ADR 0114 Phase 5): prompts
/// `y/N` at the terminal (mirroring `:remove-class`'s confirmation gesture
/// for the memory-mutating half of a destructive operation) before sending
/// the `rename-class` op. Auto-rewrites every in-project cross-file reference
/// the xref index can find and re-registers the class under the new name
/// immediately; the file on disk (the rename/move plus rewritten references)
/// is untouched until a later, separately-confirmed `:flush-destructive`.
fn handle_rename_class(arg: &str, client: &mut ReplClient) {
    let Some(refactor) = beamtalk_cli::repl_meta_commands::rename_class_for(arg) else {
        errln!("Usage: :rename-class <Class> <NewName>");
        return;
    };
    let beamtalk_cli::repl_meta_commands::ReplRefactor::RenameClass { class, new_name } = &refactor
    else {
        unreachable!("rename_class_for builds a RenameClass");
    };
    if confirm(&format!(
        "Rename class {class} to {new_name}? This rewrites in-project cross-file references and takes effect in memory immediately; the file on disk is untouched until a later `:flush-destructive` (or `Workspace flushIncludingDestructive`)."
    )) {
        refactor_and_display(client, &refactor);
    } else {
        outln!("Aborted: {class} was not renamed.");
    }
}

/// `:rename-method <Class> <selector> <newSelector>` (ADR 0114 Phase 5):
/// prompts `y/N` at the terminal before sending the `rename-method` op.
/// Auto-rewrites only the self/super sends the cross-reference index can
/// prove are structurally safe; everything else is reported as a candidate for
/// manual review, never rewritten automatically. Instance-side only. The file
/// on disk is untouched until a later, separately-confirmed
/// `:flush-destructive`.
fn handle_rename_method(arg: &str, client: &mut ReplClient) {
    let Some(refactor) = beamtalk_cli::repl_meta_commands::rename_method_for(arg) else {
        errln!("Usage: :rename-method <Class> <selector> <newSelector>");
        return;
    };
    let beamtalk_cli::repl_meta_commands::ReplRefactor::RenameMethod {
        class,
        selector,
        new_selector,
    } = &refactor
    else {
        unreachable!("rename_method_for builds a RenameMethod");
    };
    if confirm(&format!(
        "Rename {class}>>#{selector} to #{new_selector}? This auto-rewrites only structurally-safe self/super sends and takes effect in memory immediately; the file on disk is untouched until a later `:flush-destructive` (or `Workspace flushIncludingDestructive`)."
    )) {
        refactor_and_display(client, &refactor);
    } else {
        outln!("Aborted: {class}>>#{selector} was not renamed.");
    }
}

/// Print `message` on its own line, ask `Continue? [y/N] ` and read the
/// answer from stdin (see [`confirmation_prompt`]),
/// returning `true` only for an explicit `y`/`yes` (case-insensitive). Any
/// other answer — including a blank line, end of input, or a read error —
/// declines, so a destructive REPL command (`:remove-class`,
/// `:flush-destructive`) never proceeds without an explicit affirmative (ADR
/// 0113 "Surface": the REPL's confirmation gesture for a Tier-2/destructive
/// operation). `workspace stop` asks with it too.
///
/// The answer is read by `input::read_answer`, so piped stdin is split into
/// lines the same way the REPL's own prompt splits it (BT-5764).
pub(crate) fn confirm(message: &str) -> bool {
    let (explanation, question) = confirmation_prompt(message);
    outln!("{explanation}");
    is_affirmative(super::input::read_answer(question))
}

/// The question line of every destructive confirmation. Short on purpose.
const CONFIRM_QUESTION: &str = "Continue? [y/N] ";

/// Split a confirmation `message` into the explanation, printed on its own
/// line, and the question, the prompt the answer is read after (BT-6025).
///
/// The explanation can be several hundred characters and its length depends
/// on a class or selector name. As one line with `[y/N]` at its end, a
/// terminal narrower than the line wraps it, and the wrap can fall inside
/// `[y/N]` (a 200-column `ConPTY` splits the `:remove-class Tally` prompt
/// there), so a driver looking for `[y/N]` never sees it. A short question
/// line cannot wrap, so `[y/N]` is always whole. A trailing `Continue?` in
/// `message` is the question itself and is not repeated.
fn confirmation_prompt(message: &str) -> (&str, &'static str) {
    let explanation = message
        .trim_end()
        .strip_suffix("Continue?")
        .unwrap_or(message)
        .trim_end();
    (explanation, CONFIRM_QUESTION)
}

/// Whether the answer to a `[y/N]` prompt is an explicit `y`/`yes`
/// (case-insensitive, surrounding whitespace ignored). End of input
/// (`Ok(None)`) and a read error decline.
fn is_affirmative(answer: std::io::Result<Option<String>>) -> bool {
    matches!(
        answer,
        Ok(Some(line)) if matches!(line.trim().to_ascii_lowercase().as_str(), "y" | "yes")
    )
}

/// A command whose meaning the workspace knows (`command` op, BT-7358): send
/// the requests it answers with, and show each as the command always has.
fn handle_workspace_command(line: &str, client: &mut ReplClient) {
    let response = match client.command(line) {
        Ok(response) => response,
        Err(e) => return errln!("Error: {e}"),
    };
    if response.is_error() {
        if response.error_kind() == Some("unknown_op") {
            let word = line.split_whitespace().next().unwrap_or(line);
            let version = client.workspace_version().unwrap_or("an older version");
            errln!(
                "This workspace runs Beamtalk {version}, which doesn't have {word}. To use it, \
                 stop this workspace (`beamtalk workspace list` shows its id) and start it again."
            );
        } else if let Some(msg) = response.error_message() {
            errln!("{}", display::format_error(msg));
        }
        return;
    }
    let answer = response
        .value
        .and_then(|value| serde_json::from_value::<CommandAnswer>(value).ok());
    let (command, requests) = match answer {
        Some(CommandAnswer::Run { command, requests }) => (command, requests),
        Some(CommandAnswer::Usage { message }) => return errln!("{message}"),
        // The terminal asks only about commands that it knows, so this is a
        // `kind` of a later workspace.
        Some(CommandAnswer::Other) | None => return errln!("{}", newer_workspace(line)),
    };
    // Before the first is sent, so that nothing is done by half.
    if requests.contains(&CommandRequest::Unknown) {
        return errln!("{}", newer_workspace(line));
    }
    for request in requests {
        match request {
            CommandRequest::LoadProject { include_tests } => sync(client, include_tests),
            CommandRequest::ErlangHelp { module, function } => {
                handle_erlang_help(&module, function.as_deref(), client);
            }
            CommandRequest::Eval { code } => match command.as_str() {
                ":help" => show_help(&code, client),
                ":bindings" => show_bindings(&code, client),
                ":clear" => clear_bindings(&code, client),
                _ => eval_and_display(client, &code),
            },
            CommandRequest::Unknown => {}
        }
    }
}

fn newer_workspace(line: &str) -> String {
    let word = line.split_whitespace().next().unwrap_or(line);
    format!("{word} needs a newer `beamtalk`: this workspace runs a later version.")
}

/// Show the documentation that `help_expr` answers (`:help <topic>`).
///
/// Prints via Transcript (BT-4167) so multi-line docs stay readable
/// instead of showing as a quoted, escaped eval value.
fn show_help(help_expr: &str, client: &mut ReplClient) {
    let expr = beamtalk_cli::repl_meta_commands::print_via_transcript(help_expr);
    match client.eval(&expr) {
        Ok(response) => {
            if response.is_error() {
                if let Some(msg) = response.error_message() {
                    errln!("{msg}");
                }
            } else {
                // The text is the Transcript output (an unstreamed reply carries
                // it in `output`; a streamed one already printed it and cleared
                // the field). The value is the trailing `nil`: never print it.
                if let Some(text) = response.output.as_deref().filter(|t| !t.is_empty()) {
                    outln!("{text}");
                }
            }
        }
        Err(e) => errln!("Error: {e}"),
    }
    // The help text is pushed through the Transcript and ends where the doc
    // ends, usually without a line break. Finish the line, or the prompt is
    // drawn after the last doc line and a terminal driver that looks for the
    // prompt at a line start never sees it (BT-6220).
    client.end_transcript_line();
}

/// Handle `:help Erlang <module>` and `:help Erlang <module> <function>`.
///
/// Queries the backend for type signatures (from `-spec` attributes) combined
/// with EEP-48 documentation for the given Erlang module or function.
fn handle_erlang_help(module: &str, function: Option<&str>, client: &mut ReplClient) {
    match client.get_erlang_help(module, function) {
        Ok(response) => {
            if response.is_error() {
                if let Some(msg) = response.error_message() {
                    errln!("{msg}");
                }
            } else if let Some(docs) = &response.docs {
                outln!("{docs}");
            }
        }
        Err(e) => errln!("Error: {e}"),
    }
}

/// Handle `:raw-mfa [on|off]` -- BT-4821, ADR 0139 decision 4.
///
/// Sets how *this* session renders the stack of an error reply: with it on,
/// every frame (hidden ones included) is listed with its raw
/// `module:function/arity` beside the display name. The option lives on this
/// client only; nothing is sent to the node, so a second session attached to
/// the same workspace is unchanged. A bare `:raw-mfa` toggles.
fn handle_raw_mfa(arg: &str, client: &mut ReplClient) {
    let on = match arg {
        "" => !client.raw_mfa(),
        "on" => true,
        "off" => false,
        _ => {
            errln!("Usage: :raw-mfa [on|off]");
            return;
        }
    };
    client.set_raw_mfa(on);
    outln!(
        "Raw frames {} for this session.",
        if on { "on" } else { "off" }
    );
}

/// Usage line for `:join`.
const JOIN_USAGE: &str = "Usage: :join <session-id>  (ids: `beamtalk workspace status`)";

/// Handle `:join <id>` (BT-5768): attach this shell to an existing session so it
/// shares that session's bindings and eval queue. An unknown, ended or malformed
/// id is reported and this shell keeps its own session.
fn handle_join(id: &str, client: &mut ReplClient) {
    if id.is_empty() || id.contains(char::is_whitespace) {
        errln!("{JOIN_USAGE}");
        return;
    }
    match client.join_session(id) {
        Ok(()) => outln!(
            "Joined session {id}. Its bindings and eval queue are shared with its other shells."
        ),
        Err(e) => errln!("Error: {e}"),
    }
}

/// Handle `:clear` -- clear the current session's local bindings.
fn clear_bindings(code: &str, client: &mut ReplClient) {
    match client.eval_quietly(code) {
        Ok(response) if response.is_error() => {
            if let Some(msg) = response.error_message() {
                errln!("{}", display::format_error(msg));
            }
        }
        Ok(_) => outln!("Bindings cleared."),
        Err(e) => errln!("Error: {e}"),
    }
}

/// Handle `:bindings` -- display the current session's local binding names.
///
/// The `value` of `code` is a list of binding-name symbols. Workspace bindings
/// are a separate layer (`Workspace bindings keys`).
fn show_bindings(code: &str, client: &mut ReplClient) {
    match client.eval_quietly(code) {
        Ok(response) => {
            if response.is_error() {
                if let Some(msg) = response.error_message() {
                    errln!("{}", display::format_error(msg));
                }
                return;
            }
            match response.value {
                Some(serde_json::Value::Array(names)) if names.is_empty() => {
                    outln!("No bindings.");
                }
                Some(serde_json::Value::Array(names)) => {
                    for name in names {
                        outln!("  {}", format_value(&name));
                    }
                }
                Some(other) => outln!("{}", format_value(&other)),
                None => outln!("No bindings."),
            }
        }
        Err(e) => errln!("Error: {e}"),
    }
}

/// Sync the workspace with the project on disk (`:sync`, and first in `:test`).
///
/// Sends a `load-project` op to the backend, which finds `beamtalk.toml` in
/// the current directory, scans `src/` and `native/`, and incrementally
/// compiles changed files. With `tests` those of `test/` too, and only what went
/// wrong is shown: the tests run regardless, since some may still pass.
fn sync(client: &mut ReplClient, tests: bool) {
    match client.load_project(".", tests) {
        Ok(response) => {
            display_sync_diagnostics(&response);

            if response.is_error() {
                // Show generic error message only when no structured diagnostics were printed
                if response.errors.is_empty()
                    && let Some(msg) = response.error_message()
                {
                    errln!("{}", display::format_error(msg));
                }
            } else if !tests {
                // Display summary and classes only on success
                if let Some(ref summary) = response.summary {
                    outln!("{summary}");
                }
                if let Some(ref classes) = response.classes
                    && !classes.is_empty()
                {
                    outln!("Classes: {}", classes.join(", "));
                }
            }
        }
        Err(e) if tests => errln!(
            "{}",
            color::paint(color::YELLOW, &format!("Sync warning: {e}"))
        ),
        Err(e) => errln!("Error: {e}"),
    }
}

/// Display per-file errors and compiler warnings from a sync response.
///
/// Reports each failed file with its error message, line number, and
/// hint (when available), followed by a summary line listing all failed file
/// paths so the user can identify problems without manual bisection.
fn display_sync_diagnostics(response: &ReplResponse) {
    use beamtalk_repl_protocol::format::{
        WarningStyle, format_file_diagnostic, format_warning_entry,
    };

    let mode = output_mode();

    // Collect distinct failed file paths for the summary line.
    let mut failed_paths: Vec<&str> = Vec::new();

    for err in &response.errors {
        if let Some(rendered) = format_file_diagnostic(err, mode) {
            errln!("{rendered}");

            let path = err
                .get("path")
                .and_then(|p| p.as_str())
                .unwrap_or("unknown");
            if !failed_paths.contains(&path) {
                failed_paths.push(path);
            }
        }
    }

    // Print a summary line listing all failed files.
    if !failed_paths.is_empty() {
        let summary = format!(
            "{} file(s) failed to load: {}",
            failed_paths.len(),
            failed_paths.join(", ")
        );
        errln!("{}", color::paint(color::RED, &summary));
    }

    for w in response.warning_entries() {
        errln!("{}", format_warning_entry(&w, mode, WarningStyle::Prefixed));
    }
}

/// Handle `:show-codegen <expr>` -- display generated Core Erlang.
///
/// `code` is the trimmed argument, which `classify_command` extracts.
fn handle_show_codegen(code: &str, client: &mut ReplClient) {
    if code.is_empty() {
        errln!("Usage: :show-codegen <expression>");
        return;
    }
    match client.show_codegen(code) {
        Ok(response) => {
            if response.is_error() {
                if let Some(msg) = response.error_message() {
                    errln!("{}", display::format_error(msg));
                }
            } else if let Some(ref core) = response.core_erlang {
                display::display_codegen(core);
            }
            if !response.is_error() && response.core_erlang.is_none() && response.warnings.is_none()
            {
                outln!("No code generated.");
            }
            for w in response.warning_entries() {
                errln!(
                    "{}",
                    beamtalk_repl_protocol::format::format_warning_entry(
                        &w,
                        output_mode(),
                        beamtalk_repl_protocol::format::WarningStyle::Prefixed,
                    )
                );
            }
        }
        Err(e) => errln!("Error: {e}"),
    }
}

/// Handle `:interrupt` -- send an interrupt op to cancel a running evaluation.
///
/// The interrupt is sent on a **separate** connection (out-of-band) so it
/// works even when the main session connection is blocked waiting for an
/// eval response. This is the manual counterpart to the automatic Ctrl-C
/// interrupt that fires during `eval_interruptible`.
fn handle_interrupt(client: &mut ReplClient) {
    match client.interrupt() {
        Ok(true) => outln!("Interrupt sent for your last evaluation."),
        Ok(false) => outln!(
            "Nothing of yours to interrupt. `:interrupt` never cancels another shell's \
             evaluation; Ctrl-C in the shell that is running it does."
        ),
        Err(e) => errln!("Error: {e}"),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::Arc;
    use std::sync::atomic::{AtomicBool, Ordering};

    // --- confirmation_prompt (BT-6025) ---

    #[test]
    fn confirmation_question_line_is_short_whatever_the_names() {
        for name in ["A", "Tally", &"VeryLongClassName".repeat(20)] {
            let message = format!(
                "Rename class {name} to {name}2? This rewrites in-project cross-file references and takes effect in memory immediately; the file on disk is untouched until a later `:flush-destructive`."
            );
            let (explanation, question) = confirmation_prompt(&message);
            assert!(question.len() < 40, "{question:?}");
            assert!(question.contains("[y/N]"));
            assert_eq!(explanation, message);
        }
    }

    #[test]
    fn confirmation_does_not_repeat_a_trailing_continue() {
        let (explanation, question) = confirmation_prompt("This deletes files. Continue?");
        assert_eq!(explanation, "This deletes files.");
        assert_eq!(question, "Continue? [y/N] ");
    }

    // --- is_affirmative ---

    fn answers_yes(line: &str) -> bool {
        is_affirmative(Ok(Some(line.to_string())))
    }

    #[test]
    fn confirm_accepts_y() {
        assert!(answers_yes("y"));
    }

    #[test]
    fn confirm_accepts_yes_case_insensitive() {
        assert!(answers_yes("YES"));
    }

    #[test]
    fn confirm_accepts_y_with_surrounding_whitespace() {
        assert!(answers_yes("  y  "));
    }

    #[test]
    fn confirm_declines_n() {
        assert!(!answers_yes("n"));
    }

    #[test]
    fn confirm_declines_blank_line() {
        assert!(!answers_yes(""));
    }

    #[test]
    fn confirm_declines_garbage() {
        assert!(!answers_yes("maybe"));
    }

    #[test]
    fn confirm_declines_eof() {
        assert!(!is_affirmative(Ok(None)));
    }

    #[test]
    fn confirm_declines_read_error() {
        assert!(!is_affirmative(Err(std::io::Error::other("broken pipe"))));
    }

    // --- handle_repl_command dispatch ---
    //
    // These drive `handle_repl_command` (and the non-stdin-gated handlers it
    // dispatches to) against `spawn_auth_ok_server`'s fake WS backend, the same
    // pattern `client.rs`'s own tests established for `ReplClient`.
    //
    // Handlers gated behind a terminal y/N confirmation — `:remove-class`,
    // `:rename-class`, `:rename-method`, `:flush-destructive[-arg]` — are
    // still out of scope here by design: the y/N parsing is tested through
    // `is_affirmative` above, and piped answers end to end in
    // `tests/cli/cli_repl_piped.rs`, but each handler also sends its op
    // (`refactor_and_display`, `flush_and_display`) on its own path, so exercising a full
    // handler end-to-end would need threading a fake reader through every
    // `handle_*` call site (and the `CommandAction` dispatch that reaches
    // them) for logic that's otherwise a thin wrapper over the already
    // fully-tested `repl_meta_commands` parsers (`ReplRefactor`, flush scopes)
    // plus the confirm/decline
    // branch. Not worth the seam for what's left uncovered; these stay
    // e2e-only, consistent with the rest of this dispatch suite.
    mod handle_repl_command_dispatch {
        use super::*;
        use crate::commands::test_support::spawn_auth_ok_server;
        use std::sync::Mutex;
        use tungstenite::Message;

        fn connect_to(port: u16) -> ReplClient {
            ReplClient::connect(
                &crate::commands::test_support::empty_workspaces_root(),
                "127.0.0.1",
                port,
                "cookie",
            )
            .expect("connect")
        }

        /// A workspace that answers `command` from the fixture that the real one
        /// is tested with, and hands every other request to `handler`.
        fn spawn_command_server(
            handler: impl Fn(serde_json::Value, &mut tungstenite::WebSocket<std::net::TcpStream>)
            + Send
            + Sync
            + 'static,
        ) -> u16 {
            let fixture: serde_json::Value = serde_json::from_str(include_str!(
                "../../../../../runtime/apps/beamtalk_workspace/test/fixtures/repl_commands.json"
            ))
            .unwrap();
            spawn_auth_ok_server(move |req, ws| {
                if req["op"] == "command" {
                    let case = fixture["cases"]
                        .as_array()
                        .unwrap()
                        .iter()
                        .find(|case| case["line"] == req["line"]);
                    let reply = match case {
                        Some(case) => {
                            serde_json::json!({"status": ["done"], "value": case["answer"]})
                        }
                        None => {
                            serde_json::json!({"status": ["done", "error"], "error": "no such case"})
                        }
                    };
                    let _ = ws.send(Message::Text(reply.to_string().into()));
                } else {
                    handler(req, ws);
                }
            })
        }

        /// What the terminal sends for `line`, without the message ids.
        fn requests_for(line: &str) -> Vec<serde_json::Value> {
            let seen = Arc::new(Mutex::new(Vec::new()));
            let writer = Arc::clone(&seen);
            let port = spawn_command_server(move |mut req, ws| {
                req.as_object_mut().unwrap().remove("id");
                writer.lock().unwrap().push(req);
                let _ = ws.send(Message::Text(
                    serde_json::json!({"status": ["done"]}).to_string().into(),
                ));
            });
            assert_eq!(
                handle_repl_command(line, &mut connect_to(port)),
                CommandResult::Handled
            );
            seen.lock().unwrap().split_off(0)
        }

        /// BT-7358: the ops these commands sent before the workspace was asked
        /// what they mean.
        #[test]
        fn commands_of_the_workspace_send_the_same_ops() {
            let eval = |code: &str| serde_json::json!({"op": "eval", "code": code});
            let sync = |tests: bool| serde_json::json!({"op": "load-project", "path": ".", "include_tests": tests});
            let erlang =
                serde_json::json!({"op": "erlang-help", "module": "lists", "function": "reverse"});
            for (line, expected) in [
                (":clear", vec![eval("Session current clear")]),
                (":bindings", vec![eval("Session current bindings keys")]),
                (":sync", vec![sync(false)]),
                (":sync now", vec![]),
                (":test", vec![sync(true), eval("Workspace test")]),
                (
                    ":help Counter class spawn",
                    vec![eval(
                        "Transcript show: (Beamtalk help: Counter class selector: #spawn). nil",
                    )],
                ),
                (":help Erlang lists reverse", vec![erlang]),
            ] {
                assert_eq!(requests_for(line), expected, "{line}");
            }
        }

        /// Nothing of a command is done when a part of it is not known here.
        #[test]
        fn a_command_of_a_newer_workspace_is_not_done_by_half() {
            for answer in [
                serde_json::json!({"kind": "run", "command": ":test", "requests": [
                    {"op": "load-project", "include_tests": true}, {"op": "later"}
                ]}),
                serde_json::json!({"kind": "ask", "command": ":test", "question": "Sure?"}),
            ] {
                let seen = Arc::new(Mutex::new(Vec::new()));
                let writer = Arc::clone(&seen);
                let port = spawn_auth_ok_server(move |req, ws| {
                    writer.lock().unwrap().push(req["op"].clone());
                    let _ = ws.send(Message::Text(
                        serde_json::json!({"status": ["done"], "value": answer})
                            .to_string()
                            .into(),
                    ));
                });
                assert_eq!(
                    handle_repl_command(":test", &mut connect_to(port)),
                    CommandResult::Handled
                );
                assert_eq!(*seen.lock().unwrap(), ["command"]);
            }
        }

        /// A workspace from before the `command` op is asked nothing more, and
        /// the commands that do not need it go on.
        #[test]
        fn an_older_workspace_is_sent_nothing_after_command() {
            let seen = Arc::new(Mutex::new(Vec::new()));
            let writer = Arc::clone(&seen);
            let mut client = connect_to(spawn_auth_ok_server(move |req, ws| {
                let op = req["op"].as_str().unwrap().to_string();
                let reply = if op == "command" {
                    serde_json::json!({
                        "status": ["done", "error"],
                        "error": "Unknown operation: command",
                        "error_kind": "unknown_op"
                    })
                } else {
                    serde_json::json!({"status": ["done"]})
                };
                writer.lock().unwrap().push(op);
                let _ = ws.send(Message::Text(reply.to_string().into()));
            }));
            for line in [":test", ":help Counter", ":changes"] {
                assert_eq!(
                    handle_repl_command(line, &mut client),
                    CommandResult::Handled
                );
            }
            assert_eq!(
                *seen.lock().unwrap(),
                ["command", "command", "eval"],
                "only `:changes` sends more"
            );
        }

        #[test]
        fn clear_command_sends_session_clear_eval() {
            let port = spawn_command_server(|req, ws| {
                if req.get("op").and_then(|v| v.as_str()) == Some("eval")
                    && req.get("code").and_then(|v| v.as_str()) == Some("Session current clear")
                {
                    let _ = ws.send(Message::Text(
                        serde_json::json!({"status": ["done"]}).to_string().into(),
                    ));
                }
            });
            let mut client = connect_to(port);
            assert_eq!(
                handle_repl_command(":clear", &mut client),
                CommandResult::Handled
            );
        }

        #[test]
        fn bindings_command_handles_empty_list() {
            let port = spawn_command_server(|req, ws| {
                if req.get("op").and_then(|v| v.as_str()) == Some("eval") {
                    let _ = ws.send(Message::Text(
                        serde_json::json!({"status": ["done"], "value": []})
                            .to_string()
                            .into(),
                    ));
                }
            });
            let mut client = connect_to(port);
            assert_eq!(
                handle_repl_command(":bindings", &mut client),
                CommandResult::Handled
            );
        }

        #[test]
        fn bindings_command_handles_populated_list() {
            let port = spawn_command_server(|req, ws| {
                if req.get("op").and_then(|v| v.as_str()) == Some("eval") {
                    let _ = ws.send(Message::Text(
                        serde_json::json!({"status": ["done"], "value": ["x", "y"]})
                            .to_string()
                            .into(),
                    ));
                }
            });
            let mut client = connect_to(port);
            assert_eq!(
                handle_repl_command(":bindings", &mut client),
                CommandResult::Handled
            );
        }

        #[test]
        fn bindings_command_surfaces_server_error() {
            let port = spawn_command_server(|req, ws| {
                if req.get("op").and_then(|v| v.as_str()) == Some("eval") {
                    let _ = ws.send(Message::Text(
                        serde_json::json!({"status": ["done", "error"], "error": "boom"})
                            .to_string()
                            .into(),
                    ));
                }
            });
            let mut client = connect_to(port);
            assert_eq!(
                handle_repl_command(":bindings", &mut client),
                CommandResult::Handled
            );
        }

        #[test]
        fn sync_command_displays_summary_and_classes_on_success() {
            let port = spawn_command_server(|req, ws| {
                if req.get("op").and_then(|v| v.as_str()) == Some("load-project") {
                    let _ = ws.send(Message::Text(
                        serde_json::json!({
                            "status": ["done"],
                            "summary": "Loaded 2 classes",
                            "classes": ["Foo", "Bar"],
                        })
                        .to_string()
                        .into(),
                    ));
                }
            });
            let mut client = connect_to(port);
            assert_eq!(
                handle_repl_command(":sync", &mut client),
                CommandResult::Handled
            );
        }

        #[test]
        fn interrupt_command_sends_interrupt_op() {
            let port = spawn_auth_ok_server(|req, ws| {
                if req.get("op").and_then(|v| v.as_str()) == Some("interrupt") {
                    let _ = ws.send(Message::Text(
                        serde_json::json!({"status": ["done"]}).to_string().into(),
                    ));
                }
            });
            let mut client = connect_to(port);
            assert_eq!(
                handle_repl_command(":interrupt", &mut client),
                CommandResult::Handled
            );
        }

        #[test]
        fn unload_command_sends_unload_op_for_named_class() {
            let port = spawn_auth_ok_server(|req, ws| {
                if req.get("op").and_then(|v| v.as_str()) == Some("unload") {
                    let _ = ws.send(Message::Text(
                        serde_json::json!({"status": ["done"], "classes": ["Foo"]})
                            .to_string()
                            .into(),
                    ));
                }
            });
            let mut client = connect_to(port);
            assert_eq!(
                handle_repl_command(":unload Foo", &mut client),
                CommandResult::Handled
            );
        }

        #[test]
        fn unload_command_with_no_class_name_does_not_reach_server() {
            // `spawn_auth_ok_server`'s handler runs on a background thread
            // (`std::thread::spawn`, never joined) — a `panic!` there is
            // caught at that thread's boundary and never fails the test, so
            // "no contact" must be observed via shared state on the main
            // thread instead of asserted inside the handler.
            let contacted = Arc::new(AtomicBool::new(false));
            let contacted_writer = Arc::clone(&contacted);
            let mut client = connect_to(spawn_auth_ok_server(move |_req, _ws| {
                contacted_writer.store(true, Ordering::SeqCst);
            }));
            assert_eq!(
                handle_repl_command(":unload", &mut client),
                CommandResult::Handled
            );
            assert!(
                !contacted.load(Ordering::SeqCst),
                "unload with no class name must not contact the server"
            );
        }

        #[test]
        fn show_codegen_command_displays_generated_code() {
            let port = spawn_auth_ok_server(|req, ws| {
                if req.get("op").and_then(|v| v.as_str()) == Some("show-codegen") {
                    let _ = ws.send(Message::Text(
                        serde_json::json!({"status": ["done"], "core_erlang": "'foo'/0 = ..."})
                            .to_string()
                            .into(),
                    ));
                }
            });
            let mut client = connect_to(port);
            assert_eq!(
                handle_repl_command(":show-codegen 1 + 1", &mut client),
                CommandResult::Handled
            );
        }

        #[test]
        fn help_topic_command_evaluates_beamtalk_help() {
            let port = spawn_command_server(|req, ws| {
                if req.get("op").and_then(|v| v.as_str()) == Some("eval")
                    && req.get("code").and_then(|v| v.as_str())
                        == Some("Transcript show: (Beamtalk help: Counter). nil")
                {
                    let _ = ws.send(Message::Text(
                        serde_json::json!({"status": ["done"], "value": "nil", "output": "Counter docs"})
                            .to_string()
                            .into(),
                    ));
                }
            });
            let mut client = connect_to(port);
            assert_eq!(
                handle_repl_command(":help Counter", &mut client),
                CommandResult::Handled
            );
        }

        /// BT-6184: the class-side forms send the metaclass receiver, not a
        /// selector named `class`.
        #[test]
        fn help_class_side_forms_evaluate_metaclass_help() {
            let seen = Arc::new(Mutex::new(Vec::<String>::new()));
            let seen_writer = Arc::clone(&seen);
            let port = spawn_command_server(move |req, ws| {
                if req.get("op").and_then(|v| v.as_str()) == Some("eval")
                    && let Some(code) = req.get("code").and_then(|v| v.as_str())
                {
                    seen_writer.lock().unwrap().push(code.to_string());
                }
                let _ = ws.send(Message::Text(
                    serde_json::json!({"status": ["done"], "value": "nil", "output": "docs"})
                        .to_string()
                        .into(),
                ));
            });
            let mut client = connect_to(port);
            for line in [":help Counter class", ":help Counter class spawn"] {
                assert_eq!(
                    handle_repl_command(line, &mut client),
                    CommandResult::Handled
                );
            }
            assert_eq!(
                *seen.lock().unwrap(),
                vec![
                    "Transcript show: (Beamtalk help: Counter class). nil".to_string(),
                    "Transcript show: (Beamtalk help: Counter class selector: #spawn). nil"
                        .to_string(),
                ]
            );
        }

        /// BT-5802: `:remove-method` sends the `remove-method` op with the
        /// names as params, not an `eval` of spliced source. The fake answers
        /// every request (an error for anything else) so a wrong op fails
        /// the assertion instead of leaving the client waiting.
        #[test]
        fn remove_method_command_sends_the_remove_method_op() {
            // Content checks must happen on the main test thread: the handler
            // below runs on a background thread that `spawn_auth_ok_server`
            // never joins, so an `assert!` inside it would be silently
            // swallowed on failure instead of failing the test.
            let received = Arc::new(Mutex::new(Vec::new()));
            let received_writer = Arc::clone(&received);
            let port = spawn_auth_ok_server(move |req, ws| {
                let reply = if req.get("op").and_then(|v| v.as_str()) == Some("remove-method") {
                    serde_json::json!({
                        "status": ["done"],
                        "value": {"class": "Counter", "selector": "increment", "side": "instance"}
                    })
                } else {
                    serde_json::json!({"status": ["done", "error"], "error": "unexpected op"})
                };
                received_writer.lock().unwrap().push(req);
                let _ = ws.send(Message::Text(reply.to_string().into()));
            });
            let mut client = connect_to(port);
            assert_eq!(
                handle_repl_command(":remove-method Counter #increment", &mut client),
                CommandResult::Handled
            );
            let received = received.lock().unwrap().clone();
            assert_eq!(received.len(), 1, "one request: {received:?}");
            let req = &received[0];
            assert_eq!(req["op"], "remove-method");
            assert_eq!(req["class"], "Counter");
            assert_eq!(req["selector"], "increment");
            assert!(req.get("code").is_none(), "no eval source: {req}");
            assert!(req.get("author").is_none(), "the REPL's own author: {req}");
        }

        #[test]
        fn flush_changes_dirty_recheck_commands_all_dispatch() {
            // ADR 0082 Phase 3 aliases: each desugars to a fixed
            // `Workspace ...` eval expression via `eval_and_display` — assert
            // all three reach the server and are handled, one fake server per
            // command since each expects a different `code`. The comparison
            // happens on the main thread (via shared state), not inside the
            // handler's background thread, which `spawn_auth_ok_server` never
            // joins — an `assert_eq!` there would be silently swallowed on
            // failure instead of failing the test.
            for (line, expected_code) in [
                (":changes", "Workspace changes"),
                (":dirty", "Workspace changes dirtyMethods"),
                (":recheck image", "Workspace recheckImage"),
            ] {
                let received_code = Arc::new(Mutex::new(None));
                let received_code_writer = Arc::clone(&received_code);
                let port = spawn_auth_ok_server(move |req, ws| {
                    if req.get("op").and_then(|v| v.as_str()) == Some("eval") {
                        let code = req
                            .get("code")
                            .and_then(|v| v.as_str())
                            .unwrap_or_default()
                            .to_string();
                        *received_code_writer.lock().unwrap() = Some(code);
                        let _ = ws.send(Message::Text(
                            serde_json::json!({"status": ["done"]}).to_string().into(),
                        ));
                    }
                });
                let mut client = connect_to(port);
                assert_eq!(
                    handle_repl_command(line, &mut client),
                    CommandResult::Handled,
                    "line {line:?} should be handled"
                );
                assert_eq!(
                    received_code.lock().unwrap().as_deref(),
                    Some(expected_code),
                    "line {line:?} sent unexpected eval code"
                );
            }
        }

        /// BT-5206: `:flush` and `:flush-destructive`'s scope go to the node as
        /// the `flush` operation (the MCP tool's and LiveView's implementation),
        /// never as an evaluated `Workspace flush` expression.
        #[test]
        fn flush_lines_send_the_flush_operation() {
            for (line, expected) in [
                (":flush", serde_json::json!({"op": "flush"})),
                (
                    ":flush Counter",
                    serde_json::json!({"op": "flush", "class": "Counter"}),
                ),
                (
                    ":flush #'new-class'",
                    serde_json::json!({"op": "flush", "kind": "new-class"}),
                ),
                (
                    ":flush #{ #file => \"src/a.bt\" }",
                    serde_json::json!({"op": "flush", "file": "src/a.bt"}),
                ),
            ] {
                let received = Arc::new(Mutex::new(Vec::<serde_json::Value>::new()));
                let writer = Arc::clone(&received);
                let port = spawn_auth_ok_server(move |req, ws| {
                    let op = req.get("op").and_then(|v| v.as_str()).unwrap_or_default();
                    if op == "flush" || op == "eval" {
                        writer.lock().unwrap().push(req.clone());
                        let _ = ws.send(Message::Text(
                            serde_json::json!({
                                "status": ["done"],
                                "value": {"flushed": 0, "files": [], "skipped": [], "conflicts": []}
                            })
                            .to_string()
                            .into(),
                        ));
                    }
                });
                let mut client = connect_to(port);
                assert_eq!(
                    handle_repl_command(line, &mut client),
                    CommandResult::Handled,
                    "line {line:?} should be handled"
                );
                let sent = received.lock().unwrap().clone();
                assert_eq!(
                    sent.len(),
                    1,
                    "line {line:?}: expected one request: {sent:?}"
                );
                let mut got = sent[0].clone();
                got.as_object_mut().unwrap().remove("id");
                assert_eq!(got, expected, "line {line:?}");
            }
        }

        /// An unreadable scope is a usage error, never an unscoped flush.
        #[test]
        fn flush_with_an_unreadable_scope_sends_nothing() {
            let contacted = Arc::new(AtomicBool::new(false));
            let contacted_writer = Arc::clone(&contacted);
            let port = spawn_auth_ok_server(move |req, _ws| {
                if matches!(
                    req.get("op").and_then(|v| v.as_str()),
                    Some("flush" | "eval")
                ) {
                    contacted_writer.store(true, Ordering::SeqCst);
                }
            });
            let mut client = connect_to(port);
            for line in [":flush two words", ":flush #{ #file => \"\" }"] {
                assert_eq!(
                    handle_repl_command(line, &mut client),
                    CommandResult::Handled
                );
            }
            assert!(!contacted.load(Ordering::SeqCst));
        }

        #[test]
        fn raw_mfa_toggle_is_per_session_and_never_reaches_the_node() {
            // BT-4821 / ADR 0139 decision 4: two sessions attached to one node
            // (one fake server). `:raw-mfa` on one is a render option of that
            // client only: the other is unchanged, and the node sees no request
            // at all, so no node-wide state can have been written.
            let contacted = Arc::new(AtomicBool::new(false));
            let contacted_writer = Arc::clone(&contacted);
            let port = spawn_auth_ok_server(move |_req, _ws| {
                contacted_writer.store(true, Ordering::SeqCst);
            });
            let mut first = connect_to(port);
            let mut second = connect_to(port);
            assert!(!first.raw_mfa() && !second.raw_mfa());

            assert_eq!(
                handle_repl_command(":raw-mfa on", &mut first),
                CommandResult::Handled
            );
            assert!(first.raw_mfa(), "the session that set it is raw");
            assert!(!second.raw_mfa(), "the other session is unchanged");

            // A bare `:raw-mfa` toggles; `off` clears; junk is rejected.
            assert_eq!(
                handle_repl_command(":raw-mfa", &mut first),
                CommandResult::Handled
            );
            assert!(!first.raw_mfa());
            handle_repl_command(":raw-mfa on", &mut second);
            handle_repl_command(":raw-mfa off", &mut second);
            handle_repl_command(":raw-mfa maybe", &mut second);
            assert!(!second.raw_mfa());

            assert!(
                !contacted.load(Ordering::SeqCst),
                ":raw-mfa must not send anything to the node"
            );
        }

        #[test]
        fn exit_command_returns_exit_without_contacting_server() {
            // See unload_command_with_no_class_name_does_not_reach_server: a
            // `panic!` inside spawn_auth_ok_server's unjoined background
            // thread never fails the test, so "no contact" is observed via
            // shared state instead.
            let contacted = Arc::new(AtomicBool::new(false));
            let contacted_writer = Arc::clone(&contacted);
            let mut client = connect_to(spawn_auth_ok_server(move |_req, _ws| {
                contacted_writer.store(true, Ordering::SeqCst);
            }));
            assert_eq!(
                handle_repl_command(":exit", &mut client),
                CommandResult::Exit
            );
            assert!(
                !contacted.load(Ordering::SeqCst),
                ":exit must not contact the server"
            );
        }

        #[test]
        fn unrecognized_line_is_not_a_command() {
            // See unload_command_with_no_class_name_does_not_reach_server: a
            // `panic!` inside spawn_auth_ok_server's unjoined background
            // thread never fails the test, so "no contact" is observed via
            // shared state instead.
            let contacted = Arc::new(AtomicBool::new(false));
            let contacted_writer = Arc::clone(&contacted);
            let mut client = connect_to(spawn_auth_ok_server(move |_req, _ws| {
                contacted_writer.store(true, Ordering::SeqCst);
            }));
            assert_eq!(
                handle_repl_command("1 + 1", &mut client),
                CommandResult::NotACommand
            );
            assert!(
                !contacted.load(Ordering::SeqCst),
                "a non-command line must not be dispatched by handle_repl_command"
            );
        }

        /// BT-5883: an unrecognised `:word` is reported as an unknown command
        /// and is never evaluated as Beamtalk source (no server contact).
        #[test]
        fn unknown_colon_command_is_handled_without_evaluating() {
            let contacted = Arc::new(AtomicBool::new(false));
            let contacted_writer = Arc::clone(&contacted);
            let mut client = connect_to(spawn_auth_ok_server(move |_req, _ws| {
                contacted_writer.store(true, Ordering::SeqCst);
            }));
            assert_eq!(
                handle_repl_command(":bogus", &mut client),
                CommandResult::Handled
            );
            assert_eq!(
                handle_repl_command(":bogus with args", &mut client),
                CommandResult::Handled
            );
            assert!(
                !contacted.load(Ordering::SeqCst),
                "an unknown :command must not be sent to the server for evaluation"
            );
        }
    }

    // Argument extraction lives in `commands::ReplCommandSpec::arg`, not a
    // standalone `extract_command_arg` helper (table-driven, covers name +
    // every alias in one place). `commands.rs` has its own unit tests for that
    // method directly; the tests below exercise it through `classify_command`,
    // the actual dispatch entry point.

    #[test]
    fn classify_command_extracts_arg_for_long_prefix() {
        assert_eq!(
            classify_command(":unload foo.bt"),
            Some(CommandAction::Unload("foo.bt"))
        );
    }

    #[test]
    fn classify_command_extracts_arg_for_short_alias() {
        assert_eq!(
            classify_command(":sc 1 + 1"),
            Some(CommandAction::ShowCodegen("1 + 1"))
        );
    }

    #[test]
    fn classify_command_trims_whitespace_in_arg() {
        assert_eq!(
            classify_command(":unload   Counter  "),
            Some(CommandAction::Unload("Counter"))
        );
    }

    #[test]
    fn classify_command_raw_mfa_takes_an_optional_argument() {
        assert_eq!(
            classify_command(":raw-mfa"),
            Some(CommandAction::RawMfa(""))
        );
        assert_eq!(
            classify_command(":raw-mfa on"),
            Some(CommandAction::RawMfa("on"))
        );
        assert_eq!(
            classify_command(":raw-mfa off"),
            Some(CommandAction::RawMfa("off"))
        );
    }

    #[test]
    fn classify_command_join_takes_a_session_id() {
        assert_eq!(classify_command(":join"), Some(CommandAction::JoinUsage));
        assert_eq!(
            classify_command(":join session_1_ab"),
            Some(CommandAction::Join("session_1_ab"))
        );
    }

    #[test]
    fn classify_command_unrecognized_word_is_not_a_command() {
        assert_eq!(classify_command(":other cmd"), None);
    }

    #[test]
    fn classify_command_bare_unload_is_usage() {
        assert_eq!(
            classify_command(":unload"),
            Some(CommandAction::UnloadUsage)
        );
    }

    #[test]
    fn classify_command_trailing_space_only_is_empty_arg() {
        // `:unload ` (trailing space, nothing after) is a distinct case from
        // bare `:unload` — both end up showing usage, but via different
        // `CommandAction` variants (`Unload("")` vs `UnloadUsage`).
        assert_eq!(
            classify_command(":unload "),
            Some(CommandAction::Unload(""))
        );
    }

    /// Regression guard: every form (name or alias) offered by
    /// tab-completion (`commands::all_forms`, consumed by `helper.rs`) must
    /// dispatch to *something* when submitted bare — the exact bug that let
    /// `:actors`/`:kill`/`:inspect`/`:sessions` complete with no dispatch arm
    /// (parse-erroring as Beamtalk source) while `:interrupt`/`:recheck`
    /// dispatched but didn't complete.
    #[test]
    fn every_completable_form_dispatches_when_submitted_bare() {
        for form in commands::all_forms() {
            assert!(
                classify_command(form).is_some(),
                "{form:?} tab-completes but classify_command finds no dispatch"
            );
        }
    }

    // -----------------------------------------------------------------------
    // ADR 0082 Phase 3 — `:flush`, `:flush <scope>`, `:changes`, `:dirty`
    // meta-command dispatch. `:changes`/`:dirty` compile to Beamtalk
    // expressions; `:flush` sends the `flush` operation (BT-5206), so its scope
    // parser (`repl_meta_commands::flush_scope_for`) is tested there and the
    // dispatch in `flush_lines_send_the_flush_operation` above.
    // -----------------------------------------------------------------------

    /// `commands::FLUSH.arg` extracts the scope exactly as `classify_command`
    /// does, and `flush_scope_for` — the function the real dispatch calls —
    /// parses it.
    fn flush_scope_for(line: &str) -> Option<beamtalk_cli::repl_meta_commands::ReplFlushScope> {
        beamtalk_cli::repl_meta_commands::flush_scope_for(commands::FLUSH.arg(line).unwrap_or(""))
    }

    #[test]
    fn flush_lines_parse_to_their_scope() {
        use beamtalk_cli::repl_meta_commands::ReplFlushScope as S;
        assert_eq!(
            flush_scope_for(":flush Counter"),
            Some(S::Class("Counter".into()))
        );
        assert_eq!(
            flush_scope_for(":flush   Counter   "),
            Some(S::Class("Counter".into()))
        );
        assert_eq!(
            flush_scope_for(":flush #'new-class'"),
            Some(S::Kind("new-class".into()))
        );
        assert_eq!(
            flush_scope_for(":flush #{ #file => \"src/foo.bt\" }"),
            Some(S::File("src/foo.bt".into()))
        );
    }

    /// Maps a line to the Beamtalk expression `handle_repl_command` evaluates
    /// for it, by going through the real `classify_command` rather
    /// than a hand-maintained mirror — so this test can only drift from
    /// production behaviour if `handle_repl_command`'s own match arm changes
    /// without a matching `CommandAction` (which the compiler's exhaustive
    /// match already forbids).
    fn bare_alias_expr(line: &str) -> Option<&'static str> {
        match classify_command(line)? {
            CommandAction::Changes => Some("Workspace changes"),
            CommandAction::Dirty => Some("Workspace changes dirtyMethods"),
            CommandAction::RecheckImage => Some("Workspace recheckImage"),
            _ => None,
        }
    }

    /// `:flush` is not an evaluated expression (BT-5206): it sends the `flush`
    /// operation (`flush_lines_send_the_flush_operation`).
    #[test]
    fn bare_flush_is_not_an_alias_expression() {
        assert_eq!(classify_command(":flush"), Some(CommandAction::Flush));
        assert_eq!(bare_alias_expr(":flush"), None);
    }

    #[test]
    fn changes_translates_to_workspace_changes() {
        assert_eq!(bare_alias_expr(":changes"), Some("Workspace changes"));
    }

    #[test]
    fn dirty_translates_to_workspace_changes_dirty_methods() {
        assert_eq!(
            bare_alias_expr(":dirty"),
            Some("Workspace changes dirtyMethods")
        );
    }

    #[test]
    fn recheck_image_translates_to_workspace_recheck_image() {
        assert_eq!(
            bare_alias_expr(":recheck image"),
            Some("Workspace recheckImage")
        );
    }

    #[test]
    fn flush_with_empty_selector_reports_no_expression() {
        // `:flush ` (trailing space only) is a usage error, not a flush.
        assert_eq!(flush_scope_for(":flush "), None);
        assert_eq!(flush_scope_for(":flush     "), None);
    }

    // -----------------------------------------------------------------------
    // ADR 0112 Phase 4 — `:remove-method <Class> <selector>`
    // meta-command dispatch. The argument parsing and the `remove-method`
    // request (`remove_method_for`) live in
    // `beamtalk_cli::repl_meta_commands` — shared with, and tested by,
    // `tests/repl_protocol.rs` — so only dispatch classification is tested
    // here.
    // -----------------------------------------------------------------------

    #[test]
    fn bare_remove_method_is_usage_error() {
        assert_eq!(
            classify_command(":remove-method"),
            Some(CommandAction::RemoveMethodUsage)
        );
    }

    #[test]
    fn remove_method_with_args_classifies_as_remove_method_arg() {
        assert_eq!(
            classify_command(":remove-method Counter increment"),
            Some(CommandAction::RemoveMethodArg("Counter increment"))
        );
    }

    // -----------------------------------------------------------------------
    // ADR 0113 Phase 4 — `:remove-class <Class>` and
    // `:flush-destructive [<selector>]` meta-command dispatch, matching the
    // `:remove-method`/`:flush` pattern. The argument parsing
    // (`remove_class_for`; `flush_scope_for` for the flush scope) lives in
    // `beamtalk_cli::repl_meta_commands` — shared with, and tested by,
    // `tests/repl_protocol.rs` — so only dispatch classification is tested
    // here; the terminal `y/N` confirmation gate is interactive and not unit
    // tested (matches how no other REPL command's terminal I/O is unit
    // tested either).
    // -----------------------------------------------------------------------

    #[test]
    fn bare_remove_class_is_usage_error() {
        assert_eq!(
            classify_command(":remove-class"),
            Some(CommandAction::RemoveClassUsage)
        );
    }

    #[test]
    fn remove_class_with_arg_classifies_as_remove_class_arg() {
        assert_eq!(
            classify_command(":remove-class Counter"),
            Some(CommandAction::RemoveClassArg("Counter"))
        );
    }

    #[test]
    fn bare_flush_destructive_classifies_as_flush_destructive() {
        assert_eq!(
            classify_command(":flush-destructive"),
            Some(CommandAction::FlushDestructive)
        );
    }

    #[test]
    fn flush_destructive_with_arg_classifies_as_flush_destructive_arg() {
        assert_eq!(
            classify_command(":flush-destructive Counter"),
            Some(CommandAction::FlushDestructiveArg("Counter"))
        );
    }

    // -----------------------------------------------------------------------
    // ADR 0114 Phase 5 — `:rename-class <Class> <NewName>` and
    // `:rename-method <Class> <selector> <newSelector>` meta-command
    // dispatch, matching `:remove-class`'s pattern. The argument parsing
    // (`rename_class_for`, `rename_method_for`) lives in `beamtalk_cli::repl_meta_commands` —
    // shared with, and tested by, `tests/repl_protocol.rs` — so only
    // dispatch classification is tested here; the terminal `y/N`
    // confirmation gate is interactive and not unit tested (matches
    // `:remove-class`/`:flush-destructive`).
    // -----------------------------------------------------------------------

    #[test]
    fn bare_rename_class_is_usage_error() {
        assert_eq!(
            classify_command(":rename-class"),
            Some(CommandAction::RenameClassUsage)
        );
    }

    #[test]
    fn rename_class_with_args_classifies_as_rename_class_arg() {
        assert_eq!(
            classify_command(":rename-class Counter Accumulator"),
            Some(CommandAction::RenameClassArg("Counter Accumulator"))
        );
    }

    #[test]
    fn bare_rename_method_is_usage_error() {
        assert_eq!(
            classify_command(":rename-method"),
            Some(CommandAction::RenameMethodUsage)
        );
    }

    #[test]
    fn rename_method_with_args_classifies_as_rename_method_arg() {
        assert_eq!(
            classify_command(":rename-method Counter increment incrementBy"),
            Some(CommandAction::RenameMethodArg(
                "Counter increment incrementBy"
            ))
        );
    }
}
