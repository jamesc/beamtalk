// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Argument parsing for REPL meta-commands, shared between the `beamtalk`
//! binary's dispatch (`commands/repl/handlers.rs`) and the
//! `tests/repl_protocol.rs` integration-test harness.
//!
//! These live in the library target (rather than `commands/repl/mod.rs`,
//! which is private to the binary target) specifically so the integration
//! test — which links only the library target — can call the real parsing
//! logic instead of re-implementing it.
//!
//! Each command parses its line into structured parameters and sends a
//! dedicated operation: `:flush` the `flush` op ([`flush_scope_for`]), and
//! `:remove-method`, `:remove-class`, `:rename-class` and `:rename-method` the
//! `remove-method`, `remove-class`, `rename-class` and `rename-method` ops
//! ([`ReplRefactor`], BT-5802). No meta-command splices a name into Beamtalk
//! source: the names travel as params and the workspace looks them up.

use beamtalk_repl_protocol::RequestBuilder;

/// A structural refactor a REPL meta-command sends (BT-5802): the names, as
/// the op's params. Built by [`remove_method_for`], [`remove_class_for`],
/// [`rename_class_for`] and [`rename_method_for`]; every selector is bare (no
/// leading `#`). Instance-side only, like the MCP tools: a class-side change
/// needs a direct `Counter class removeSelector: ...` eval.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ReplRefactor {
    /// `:remove-method <Class> <selector>` → `remove-method`.
    RemoveMethod { class: String, selector: String },
    /// `:remove-class <Class>` → `remove-class`.
    RemoveClass { class: String },
    /// `:rename-class <Class> <NewName>` → `rename-class`.
    RenameClass { class: String, new_name: String },
    /// `:rename-method <Class> <selector> <newSelector>` → `rename-method`.
    RenameMethod {
        class: String,
        selector: String,
        new_selector: String,
    },
}

impl ReplRefactor {
    /// The request this command sends. No author is attached, so the
    /// `ChangeLog` records the connection's own (`repl`, human), as the
    /// evaluated form these commands used to send did.
    #[must_use]
    pub fn request(&self) -> serde_json::Value {
        match self {
            Self::RemoveMethod { class, selector } => {
                RequestBuilder::remove_method(class, selector)
            }
            Self::RemoveClass { class } => RequestBuilder::remove_class(class),
            Self::RenameClass { class, new_name } => RequestBuilder::rename_class(class, new_name),
            Self::RenameMethod {
                class,
                selector,
                new_selector,
            } => RequestBuilder::rename_method(class, selector, new_selector),
        }
    }

    /// The line the REPL prints for a successful reply. `value` is the reply's
    /// value; `rename-class` and `rename-method` echo the names they applied,
    /// which this prefers over the typed ones. Any `ChangeLog` warning the
    /// reply carries is reported separately
    /// ([`beamtalk_repl_protocol::changelog_warnings`]).
    #[must_use]
    pub fn summary(&self, value: Option<&serde_json::Value>) -> String {
        let field = |key: &str| {
            value
                .and_then(|v| v.get(key))
                .and_then(serde_json::Value::as_str)
        };
        match self {
            Self::RemoveMethod { class, selector } => {
                format!("Removed {class}>>#{selector}")
            }
            // The reply carries `flushable` only when the entry was recorded,
            // so a flush is offered only for an entry that one can delete.
            Self::RemoveClass { class } => match value
                .and_then(|v| v.get("flushable"))
                .and_then(serde_json::Value::as_bool)
            {
                Some(true) => format!(
                    "Removed {class} from memory; `:flush-destructive #{class}` deletes its file"
                ),
                Some(false) => {
                    format!("Removed {class} from memory (not flushable: no source file to delete)")
                }
                None => format!("Removed {class} from memory"),
            },
            Self::RenameClass { class, new_name } => {
                let old = field("old_class").unwrap_or(class);
                let new = field("class").unwrap_or(new_name);
                format!("Renamed {old} to {new} in memory")
            }
            Self::RenameMethod {
                class,
                selector,
                new_selector,
            } => {
                let old = field("old_selector").unwrap_or(selector);
                let new = field("selector").unwrap_or(new_selector);
                format!("Renamed {class}>>#{old} to #{new} in memory")
            }
        }
    }
}

/// Parse `:remove-method <Class> <selector>` (ADR 0112 Phase 4) into the
/// `remove-method` op.
///
/// Splits on the first run of whitespace: the first token is the class, the
/// remainder (trimmed) is the selector. A leading `#` on the selector is
/// stripped and the result re-trimmed, mirroring the MCP `remove_method`
/// tool's `selector` parameter and the LSP `beamtalk.removeMethod` command,
/// so `:remove-method Counter #increment` and `:remove-method Counter
/// increment` both work. Returns `None` when either half is missing or
/// empty (including a selector that strips down to nothing, e.g. bare `#`
/// or `#` followed only by whitespace), so the caller prints a usage hint.
#[must_use]
pub fn remove_method_for(arg: &str) -> Option<ReplRefactor> {
    let arg = arg.trim();
    let mut parts = arg.splitn(2, char::is_whitespace);
    let class = parts.next().unwrap_or("").trim();
    let selector = parts.next().unwrap_or("").trim();
    let selector = selector.strip_prefix('#').unwrap_or(selector).trim();
    if class.is_empty() || selector.is_empty() {
        return None;
    }
    Some(ReplRefactor::RemoveMethod {
        class: class.to_string(),
        selector: selector.to_string(),
    })
}

/// What a `:flush [<scope>]` / `:flush-destructive [<scope>]` REPL line is
/// scoped to, parsed from its argument. The `flush` operation takes the scope
/// as one of three params, so the line is parsed once here, for both
/// commands, and sent through [`ReplFlushScope::as_scope`].
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ReplFlushScope {
    /// A class name (`Counter`, or `#Counter` for a class `:remove-class`
    /// already unbound: the `ChangeLog` matches it by name).
    Class(String),
    /// An entry kind from [`beamtalk_repl_protocol::FLUSH_KINDS`]
    /// (`#'new-class'`, `#remove-class`).
    Kind(String),
    /// A source file (`#{ #file => "path" }`).
    File(String),
    /// A method selector in every class (`#increment`, `#at:put:`) (BT-5297).
    Selector(String),
    /// One method of one class (`Counter>>#increment`): `(class, selector)`.
    ClassSelector(String, String),
}

impl ReplFlushScope {
    /// The scope as the `flush` request builder takes it.
    #[must_use]
    pub fn as_scope(&self) -> beamtalk_repl_protocol::FlushScope<'_> {
        match self {
            Self::Class(c) => beamtalk_repl_protocol::FlushScope::Class(c),
            Self::Kind(k) => beamtalk_repl_protocol::FlushScope::Kind(k),
            Self::File(f) => beamtalk_repl_protocol::FlushScope::File(f),
            Self::Selector(s) => beamtalk_repl_protocol::FlushScope::Selector(s),
            Self::ClassSelector(c, s) => beamtalk_repl_protocol::FlushScope::ClassSelector(c, s),
        }
    }
}

/// Parse the argument of `:flush <scope>` / `:flush-destructive <scope>`.
///
/// Accepts a class (`Counter`), a Symbol (`#'new-class'`, `#remove-class`,
/// `#Counter`) and a one-key dictionary (`#{ #file => "src/foo.bt" }`), the
/// forms these commands took when they evaluated `Workspace flush:`. A Symbol
/// naming one of the five entry kinds is a kind scope; any other Symbol names a
/// class, which `:flush-destructive #Class` needs after `:remove-class` has
/// unbound the name.
///
/// A method selector (`#increment`, `#at:put:`) scopes the flush to that
/// method in every class, and `Class>>#selector` to one method of one class
/// (BT-5297).
///
/// Returns `None` for an empty (or whitespace-only) argument and for one in
/// none of those forms, so the caller prints a usage hint instead of sending an
/// unscoped flush: an unreadable scope must never widen into "everything".
#[must_use]
pub fn flush_scope_for(arg: &str) -> Option<ReplFlushScope> {
    let arg = arg.trim();
    if let Some(dict) = arg.strip_prefix("#{") {
        let (key, path) = dict.trim_end().strip_suffix('}')?.split_once("=>")?;
        if key.trim() != "#file" {
            return None;
        }
        let path = path.trim().strip_prefix('"')?.strip_suffix('"')?;
        return (!path.is_empty() && !path.contains('"'))
            .then(|| ReplFlushScope::File(path.to_string()));
    }
    if let Some((class, selector)) = arg
        .split_once(">>")
        .filter(|(class, _)| !class.trim_start().starts_with('#'))
    {
        let class = class.trim();
        let selector = selector.trim().strip_prefix('#')?.trim().trim_matches('\'');
        return (is_class_name(class) && is_selector(selector))
            .then(|| ReplFlushScope::ClassSelector(class.to_string(), selector.to_string()));
    }
    if let Some(symbol) = arg.strip_prefix('#') {
        let name = symbol.trim().trim_matches('\'');
        if name.is_empty() {
            return None;
        }
        if beamtalk_repl_protocol::FLUSH_KINDS.contains(&name) {
            return Some(ReplFlushScope::Kind(name.to_string()));
        }
        if is_class_name(name) {
            return Some(ReplFlushScope::Class(name.to_string()));
        }
        return is_selector(name).then(|| ReplFlushScope::Selector(name.to_string()));
    }
    is_class_name(arg).then(|| ReplFlushScope::Class(arg.to_string()))
}

/// A unary, keyword (`at:put:`) or binary (`+`) method selector.
fn is_selector(name: &str) -> bool {
    let first = name.chars().next();
    match first {
        Some(c) if c.is_ascii_lowercase() || c == '_' => name
            .chars()
            .all(|c| c.is_ascii_alphanumeric() || c == '_' || c == ':'),
        Some(_) => name.chars().all(|c| "+-*/\\<>=~@%|&?,".contains(c)),
        None => false,
    }
}

fn is_class_name(name: &str) -> bool {
    name.starts_with(|c: char| c.is_ascii_uppercase())
        && name.chars().all(|c| c.is_ascii_alphanumeric() || c == '_')
}

/// Parse `:remove-class <Class>` (ADR 0113 Phase 4) into the `remove-class`
/// op.
///
/// `arg` is a single class name, trimmed. Returns `None` when it is empty
/// (including whitespace-only) or more than one token, so the caller prints a
/// usage hint. Unlike [`remove_method_for`] there is no leading-`#` stripping:
/// a class name is never symbol-decorated.
///
/// The real REPL dispatch (`commands/repl/handlers.rs`) prompts for `y/N`
/// confirmation before sending it — a destructive, memory-mutating operation
/// per ADR 0113's Surface section — but that terminal-only step is orthogonal
/// to parsing, so it isn't modeled here.
#[must_use]
pub fn remove_class_for(arg: &str) -> Option<ReplRefactor> {
    let mut parts = arg.split_whitespace();
    let class = parts.next()?;
    if parts.next().is_some() {
        return None;
    }
    Some(ReplRefactor::RemoveClass {
        class: class.to_string(),
    })
}

/// Parse `:rename-class <Class> <NewName>` (ADR 0114 Phase 5) into the
/// `rename-class` op.
///
/// Splits on whitespace into exactly two tokens — the current class name and
/// the new one. The first token is never symbol-decorated (a class name is a
/// bare identifier); the second may carry a leading `#`, which is stripped.
/// Returns `None` when the argument doesn't split into exactly two non-empty
/// tokens (after `#`-stripping the second), so the caller prints a usage hint.
///
/// The real REPL dispatch prompts for `y/N` confirmation first, as for
/// [`remove_class_for`].
#[must_use]
pub fn rename_class_for(arg: &str) -> Option<ReplRefactor> {
    let mut parts = arg.split_whitespace();
    let old_name = parts.next()?;
    let new_name = parts.next()?;
    if parts.next().is_some() {
        return None;
    }
    let new_name = new_name.strip_prefix('#').unwrap_or(new_name);
    if new_name.is_empty() {
        return None;
    }
    Some(ReplRefactor::RenameClass {
        class: old_name.to_string(),
        new_name: new_name.to_string(),
    })
}

/// Parse `:rename-method <Class> <OldSelector> <NewSelector>` (ADR 0114 Phase
/// 5) into the `rename-method` op. Instance-side only; a class-side rename
/// needs a direct `Counter class renameSelector: ... to: ...` eval
/// (`docs/development/surface-parity.md`'s `remove-method` row).
///
/// Splits on whitespace into exactly three tokens — the class, the current
/// selector, and the new selector — stripping an optional leading `#` off
/// each selector token (mirroring [`remove_method_for`]), so
/// `:rename-method Counter increment incrementBy` and `:rename-method
/// Counter #increment #incrementBy` both work. Returns `None` when the
/// argument doesn't split into exactly three tokens, or either selector
/// strips down to empty (e.g. a bare `#`), so the caller prints a usage hint.
#[must_use]
pub fn rename_method_for(arg: &str) -> Option<ReplRefactor> {
    let mut parts = arg.split_whitespace();
    let class = parts.next()?;
    let old_selector = parts.next()?;
    let new_selector = parts.next()?;
    if parts.next().is_some() {
        return None;
    }
    let old_selector = old_selector.strip_prefix('#').unwrap_or(old_selector);
    let new_selector = new_selector.strip_prefix('#').unwrap_or(new_selector);
    if old_selector.is_empty() || new_selector.is_empty() {
        return None;
    }
    Some(ReplRefactor::RenameMethod {
        class: class.to_string(),
        selector: old_selector.to_string(),
        new_selector: new_selector.to_string(),
    })
}

/// What `:help <args>` asks the workspace for (BT-6184).
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum HelpRequest {
    /// `:help Erlang <module> [<function>]` → the `erlang-help` op.
    Erlang {
        module: String,
        function: Option<String>,
    },
    /// Every other topic → evaluate this `Beamtalk help: ...` expression.
    /// The REPL prints it through [`print_via_transcript`].
    Eval(String),
}

/// Parse the argument of `:help` (already trimmed, non-empty).
///
/// Forms: `<Class>`, `<Class> <selector>`, `<Class> class`,
/// `<Class> class <selector>`, `<Alias>`, `Erlang <module> [<function>]`.
/// The class side is the metaclass receiver `Counter class` (a unary send binds
/// tighter than the keyword `help:`, so the keyword takes it whole). This is
/// the one parser: the `beamtalk` binary and the `tests/repl_protocol.rs`
/// harness both call it.
#[must_use]
pub fn help_request_for(args: &str) -> HelpRequest {
    let tokens: Vec<&str> = args.split_whitespace().collect();
    if tokens.first() == Some(&"Erlang") && tokens.len() > 1 {
        return HelpRequest::Erlang {
            module: tokens[1].to_string(),
            function: tokens.get(2).map(|f| (*f).to_string()),
        };
    }
    let (receiver, selector) = match tokens.as_slice() {
        [cls] => ((*cls).to_string(), None),
        [cls, "class"] => (format!("{cls} class"), None),
        [cls, "class", sel, ..] => (format!("{cls} class"), Some(*sel)),
        [cls, sel, ..] => ((*cls).to_string(), Some(*sel)),
        [] => (args.to_string(), None),
    };
    let sel = selector.map(|s| s.trim_start_matches('#'));
    let help_expr = match sel {
        Some(sel) => format!("Beamtalk help: {receiver} selector: #{sel}"),
        None => format!("Beamtalk help: {receiver}"),
    };
    HelpRequest::Eval(help_expr)
}

/// The expression the REPL evaluates for a `help_expr` (BT-4167): help is
/// documentation for people, so it goes through the Transcript instead of
/// showing as a quoted, escaped value. The workspace recognises this exact
/// shape for `:help <Alias>` (`beamtalk_repl_eval:maybe_help_for_alias/2`).
#[must_use]
pub fn print_via_transcript(help_expr: &str) -> String {
    format!("Transcript show: ({help_expr}). nil")
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The request a parsed command sends, as `op` followed by its name params
    /// in order (`id` dropped), so a table row reads like the command.
    fn sent(refactor: &ReplRefactor) -> String {
        let request = refactor.request();
        let mut words = vec![request["op"].as_str().unwrap().to_string()];
        for key in ["class", "selector", "new_name", "new_selector"] {
            if let Some(v) = request.get(key) {
                words.push(v.as_str().unwrap().to_string());
            }
        }
        let keys: Vec<&String> = request.as_object().unwrap().keys().collect();
        assert!(
            keys.iter().all(
                |k| ["op", "id", "class", "selector", "new_name", "new_selector"]
                    .contains(&k.as_str())
            ),
            "unexpected params (no author: the ChangeLog records the REPL's own): {keys:?}"
        );
        words.join(" ")
    }

    /// Asserts each `(case, argument, expected)` row of `table` through `f`:
    /// `expected` is what [`sent`] reads back from the request. The case name
    /// and the argument are in the failure message.
    fn check(f: fn(&str) -> Option<ReplRefactor>, table: &[(&str, &str, Option<&str>)]) {
        for &(case, argument, expected) in table {
            assert_eq!(
                f(argument).as_ref().map(sent).as_deref(),
                expected,
                "case `{case}`: argument {argument:?}"
            );
        }
    }

    #[test]
    fn remove_method_for_cases() {
        check(
            remove_method_for,
            &[
                (
                    "sends_the_remove_method_op",
                    "Counter increment",
                    Some("remove-method Counter increment"),
                ),
                (
                    "preserves_keyword_selectors",
                    "Dict at:put:",
                    Some("remove-method Dict at:put:"),
                ),
                (
                    "strips_leading_hash_on_selector",
                    "Counter #increment",
                    Some("remove-method Counter increment"),
                ),
                (
                    "trims_surrounding_whitespace",
                    "  Counter   increment  ",
                    Some("remove-method Counter increment"),
                ),
                ("with_missing_selector_reports_usage", "Counter", None),
                ("with_missing_selector_reports_usage", "Counter ", None),
                ("with_empty_argument_reports_usage", "", None),
                ("with_empty_argument_reports_usage", "   ", None),
                // A selector of just "#" strips down to empty and must hit the
                // usage-error path, not an empty `selector` param.
                ("with_bare_hash_selector_reports_usage", "Counter #", None),
                // "#" followed by only whitespace must re-trim to empty and hit the
                // usage-error path, not just the bare-hash case above.
                (
                    "with_only_whitespace_after_hash_reports_usage",
                    "Counter #  ",
                    None,
                ),
                // Whitespace right after "#" (before real selector content) must be
                // trimmed away, not sent as part of the selector.
                (
                    "strips_whitespace_between_hash_and_selector",
                    "Counter #  increment",
                    Some("remove-method Counter increment"),
                ),
            ],
        );
    }

    #[test]
    fn flush_scope_for_cases() {
        use ReplFlushScope::{Class, ClassSelector, File, Kind, Selector};
        let class = |c: &str| Some(Class(c.to_string()));
        let kind = |k: &str| Some(Kind(k.to_string()));
        for (arg, want) in [
            ("Counter", class("Counter")),
            ("  Counter  ", class("Counter")),
            // The five entry kinds are kind scopes, in either Symbol spelling.
            ("#'new-class'", kind("new-class")),
            ("#new-class", kind("new-class")),
            ("#'remove-class'", kind("remove-class")),
            ("#rename-method", kind("rename-method")),
            // Any other Symbol names a class: `:flush-destructive #Gone` after
            // `:remove-class Gone` has unbound the bare name.
            ("#Counter", class("Counter")),
            (
                "#{ #file => \"src/foo.bt\" }",
                Some(File("src/foo.bt".to_string())),
            ),
            (
                "#{#file=>\"src/foo.bt\"}",
                Some(File("src/foo.bt".to_string())),
            ),
            // Nothing readable is never an unscoped flush.
            ("", None),
            ("   ", None),
            ("#", None),
            ("#''", None),
            ("#{ #file => \"\" }", None),
            ("#{ #class => \"Counter\" }", None),
            ("#{ #file => src/foo.bt }", None),
            ("#{ #file => \"a\" , #x => 1 }", None),
            ("two words", None),
            ("new-class", None),
            ("9Lives", None),
            // BT-5297: a Symbol that is not a class or kind is a selector scope,
            // alone or after `Class>>`.
            ("#increment", Some(Selector("increment".to_string()))),
            ("#'at:put:'", Some(Selector("at:put:".to_string()))),
            ("#+", Some(Selector("+".to_string()))),
            ("#>>", Some(Selector(">>".to_string()))),
            ("#'>>'", Some(Selector(">>".to_string()))),
            (
                "Counter>>#>>",
                Some(ClassSelector("Counter".to_string(), ">>".to_string())),
            ),
            (
                "Counter>>#increment",
                Some(ClassSelector(
                    "Counter".to_string(),
                    "increment".to_string(),
                )),
            ),
            (
                " Counter >> #at:put: ",
                Some(ClassSelector("Counter".to_string(), "at:put:".to_string())),
            ),
            ("Counter>>increment", None),
            ("counter>>#increment", None),
            ("Counter>>#", None),
            ("Counter>>#9", None),
            // A bare lowercase word is neither: still a usage error.
            ("counter", None),
        ] {
            assert_eq!(flush_scope_for(arg), want, "{arg:?}");
        }
    }

    /// `FlushScope` is what the request builder takes: a class, a kind and a
    /// file each map to exactly one param.
    #[test]
    fn repl_flush_scope_maps_onto_the_request_scope() {
        use beamtalk_repl_protocol::FlushScope;
        assert_eq!(
            ReplFlushScope::Class("C".into()).as_scope(),
            FlushScope::Class("C")
        );
        assert_eq!(
            ReplFlushScope::Kind("new-class".into()).as_scope(),
            FlushScope::Kind("new-class")
        );
        assert_eq!(
            ReplFlushScope::File("a.bt".into()).as_scope(),
            FlushScope::File("a.bt")
        );
        assert_eq!(
            ReplFlushScope::Selector("inc".into()).as_scope(),
            FlushScope::Selector("inc")
        );
        assert_eq!(
            ReplFlushScope::ClassSelector("C".into(), "inc".into()).as_scope(),
            FlushScope::ClassSelector("C", "inc")
        );
    }

    #[test]
    fn remove_class_for_cases() {
        check(
            remove_class_for,
            &[
                (
                    "remove_class_sends_the_remove_class_op",
                    "Counter",
                    Some("remove-class Counter"),
                ),
                (
                    "remove_class_trims_surrounding_whitespace",
                    "  Counter  ",
                    Some("remove-class Counter"),
                ),
                ("remove_class_with_empty_argument_reports_usage", "", None),
                (
                    "remove_class_with_empty_argument_reports_usage",
                    "   ",
                    None,
                ),
                (
                    "remove_class_with_extra_token_reports_usage",
                    "Counter Extra",
                    None,
                ),
            ],
        );
    }

    #[test]
    fn rename_class_for_cases() {
        check(
            rename_class_for,
            &[
                (
                    "rename_class_sends_the_rename_class_op",
                    "Counter Accumulator",
                    Some("rename-class Counter Accumulator"),
                ),
                (
                    "rename_class_strips_leading_hash_on_new_name",
                    "Counter #Accumulator",
                    Some("rename-class Counter Accumulator"),
                ),
                (
                    "rename_class_trims_surrounding_whitespace",
                    "  Counter   Accumulator  ",
                    Some("rename-class Counter Accumulator"),
                ),
                (
                    "rename_class_with_missing_new_name_reports_usage",
                    "Counter",
                    None,
                ),
                (
                    "rename_class_with_missing_new_name_reports_usage",
                    "Counter ",
                    None,
                ),
                ("rename_class_with_empty_argument_reports_usage", "", None),
                (
                    "rename_class_with_empty_argument_reports_usage",
                    "   ",
                    None,
                ),
                (
                    "rename_class_with_extra_token_reports_usage",
                    "Counter Accumulator Extra",
                    None,
                ),
                (
                    "rename_class_with_bare_hash_new_name_reports_usage",
                    "Counter #",
                    None,
                ),
            ],
        );
    }

    #[test]
    fn rename_method_for_cases() {
        check(
            rename_method_for,
            &[
                (
                    "rename_method_sends_the_rename_method_op",
                    "Counter increment incrementBy",
                    Some("rename-method Counter increment incrementBy"),
                ),
                (
                    "rename_method_preserves_keyword_selectors",
                    "Dict at:put: atKey:put:",
                    Some("rename-method Dict at:put: atKey:put:"),
                ),
                (
                    "rename_method_strips_leading_hash_on_both_selectors",
                    "Counter #increment #incrementBy",
                    Some("rename-method Counter increment incrementBy"),
                ),
                (
                    "rename_method_trims_surrounding_whitespace",
                    "  Counter   increment   incrementBy  ",
                    Some("rename-method Counter increment incrementBy"),
                ),
                (
                    "rename_method_with_missing_tokens_reports_usage",
                    "Counter",
                    None,
                ),
                (
                    "rename_method_with_missing_tokens_reports_usage",
                    "Counter increment",
                    None,
                ),
                ("rename_method_with_missing_tokens_reports_usage", "", None),
                (
                    "rename_method_with_missing_tokens_reports_usage",
                    "   ",
                    None,
                ),
                (
                    "rename_method_with_extra_token_reports_usage",
                    "Counter increment incrementBy Extra",
                    None,
                ),
                (
                    "rename_method_with_bare_hash_selector_reports_usage",
                    "Counter # incrementBy",
                    None,
                ),
                (
                    "rename_method_with_bare_hash_selector_reports_usage",
                    "Counter increment #",
                    None,
                ),
            ],
        );
    }

    /// The REPL's success line names what changed, preferring the names the
    /// reply echoes, and offers `:flush-destructive` only for a recorded,
    /// flushable `remove-class` entry (the rename replies carry no flag).
    #[test]
    fn summary_reads_the_reply() {
        let rm = remove_method_for("Counter #increment").unwrap();
        assert_eq!(rm.summary(None), "Removed Counter>>#increment");

        let rc = remove_class_for("Gone").unwrap();
        assert_eq!(
            rc.summary(Some(
                &serde_json::json!({"class": "Gone", "flushable": true})
            )),
            "Removed Gone from memory; `:flush-destructive #Gone` deletes its file"
        );
        assert_eq!(
            rc.summary(Some(&serde_json::json!({"flushable": false}))),
            "Removed Gone from memory (not flushable: no source file to delete)"
        );
        // No `flushable` means no entry was recorded: no flush is offered.
        assert_eq!(
            rc.summary(Some(&serde_json::json!({"warnings": ["not recorded"]}))),
            "Removed Gone from memory"
        );

        let rn = rename_class_for("Old New").unwrap();
        assert_eq!(
            rn.summary(Some(
                &serde_json::json!({"class": "New", "old_class": "Old"})
            )),
            "Renamed Old to New in memory"
        );

        let rs = rename_method_for("Counter #a #b").unwrap();
        assert_eq!(rs.summary(None), "Renamed Counter>>#a to #b in memory");
    }

    #[test]
    fn help_request_covers_every_listed_form() {
        let ev = |a: &str| match help_request_for(a) {
            HelpRequest::Eval(e) => e,
            other @ HelpRequest::Erlang { .. } => panic!("expected Eval, got {other:?}"),
        };
        assert_eq!(ev("Counter"), "Beamtalk help: Counter");
        assert_eq!(
            print_via_transcript(&ev("Counter")),
            "Transcript show: (Beamtalk help: Counter). nil"
        );
        assert_eq!(
            ev("Counter increment"),
            "Beamtalk help: Counter selector: #increment"
        );
        assert_eq!(ev("Counter class"), "Beamtalk help: Counter class");
        assert_eq!(
            ev("Counter class spawn"),
            "Beamtalk help: Counter class selector: #spawn"
        );
        assert_eq!(
            ev("Counter class at:put:"),
            "Beamtalk help: Counter class selector: #at:put:"
        );
        assert_eq!(
            help_request_for("Erlang lists"),
            HelpRequest::Erlang {
                module: "lists".into(),
                function: None
            }
        );
        assert_eq!(
            help_request_for("Erlang lists reverse"),
            HelpRequest::Erlang {
                module: "lists".into(),
                function: Some("reverse".into())
            }
        );
    }
}
