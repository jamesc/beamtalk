// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Completion, senders, definition and rename on the message in
//! `(self after: ms) look: x` (ADR 0172 §2), and on the method named in
//! `self watch: job then: #ended:reason:` (§3) and
//! `(self ask: agent then: #answered:) run: x` (§4).
//!
//! The first form is two ordinary sends in the tree, and `Actor >> after:` answers
//! `Self`. So these features see the message as a send to the actor and need no
//! code of their own, except rename: it confirms only sends to `self`, so it asks
//! the shared recognizer (`beamtalk_core::actor_send_forms`). In the second one
//! the symbol stands for a send to `self`, which the same recognizer finds.

use super::common::*;

const WATCH: &str = "Actor subclass: Watch\n  \
    /// Look at it.\n  \
    look: x :: Integer -> Integer => x\n  \
    glance -> Nil => nil\n  \
    start => (self after: 500) look: 1\n  \
    piped => self after: 500 |> look: 2\n  \
    blocks => [(self after: 500) glance] value\n";

fn service() -> (SimpleLanguageService, Utf8PathBuf) {
    let mut service = SimpleLanguageService::new();
    let file = Utf8PathBuf::from("watch.bt");
    service.update_file(file.clone(), WATCH.to_string());
    (service, file)
}

/// The position of the `nth` occurrence of `needle` in `source`, plus one.
fn inside(source: &str, needle: &str, nth: usize) -> Position {
    let at = source.match_indices(needle).nth(nth).expect(needle).0 + 1;
    let line = source[..at].matches('\n').count();
    let column = at - source[..at].rfind('\n').map_or(0, |newline| newline + 1);
    Position::new(u32::try_from(line).unwrap(), u32::try_from(column).unwrap())
}

#[test]
fn completion_offers_what_the_actor_understands() {
    for written in [
        "(self after: 500) ",
        "(self after: 500) lo",
        "self after: 500 |> ",
    ] {
        let source = format!(
            "Actor subclass: Watch\n  look: x :: Integer -> Integer => x\n  start => {written}"
        );
        let mut service = SimpleLanguageService::new();
        let file = Utf8PathBuf::from("watch.bt");
        service.update_file(file.clone(), source.clone());
        let column = source.lines().last().unwrap().len();
        let labels: Vec<_> = service
            .completions(&file, Position::new(2, u32::try_from(column).unwrap()))
            .into_iter()
            .map(|completion| completion.label)
            .collect();
        assert!(
            labels.iter().any(|label| label == "look:"),
            "after `{written}`: {labels:?}"
        );
    }
}

#[test]
fn senders_and_references_find_the_message() {
    let (service, file) = service();
    assert_eq!(
        service.find_selector_send_sites_across_files("look:").len(),
        2
    );
    assert_eq!(
        service
            .find_selector_send_sites_across_files("glance")
            .len(),
        1
    );
    // From the message in the form: both sends and the definition.
    let refs = service.find_references(&file, inside(WATCH, "look:", 1));
    assert_eq!(refs.len(), 3, "{refs:?}");
}

#[test]
fn definition_and_signature_help_work_on_the_message() {
    let (service, file) = service();
    let definition = service
        .goto_definition(&file, inside(WATCH, "look:", 1))
        .expect("definition of the message");
    assert!(WATCH[definition.span.start() as usize..].contains("look: x"));
    let argument = Position::new(
        4,
        u32::try_from("  start => (self after: 500) look: ".len()).unwrap(),
    );
    let help = service
        .signature_help(&file, argument)
        .expect("signature help");
    assert!(help.signatures[0].label.starts_with("look:"));
}

/// Every send in the form is renamed with the method, from either end.
#[test]
fn rename_takes_the_message_along() {
    let (service, file) = service();
    for from in 0..3 {
        let plan = service
            .plan_rename(&file, inside(WATCH, "look:", from), "peek:")
            .expect("plan");
        assert!(plan.candidates.is_empty(), "{:?}", plan.candidates);
        assert_eq!(plan.confirmed.len(), 3, "from {from}");
    }
}

/// Several classes define `look`, one of them no actor but with an `after:` of
/// its own.
const SEVERAL: &str = "Actor subclass: Watch\n  \
    look => 1\n  \
    start: other :: Clock => (self after: 5) look. (other after: 5) look. other look\n\n\
    Watch subclass: NightWatch\n  \
    begin => (self after: 5) look\n\n\
    Object subclass: Clock\n  \
    after: ms => Watch spawn\n  \
    look => 2\n  \
    start => (self after: 5) look\n";

#[test]
fn rename_among_several_classes_that_define_it() {
    let mut service = SimpleLanguageService::new();
    let file = Utf8PathBuf::from("several.bt");
    service.update_file(file.clone(), SEVERAL.to_string());
    // `look` in the text: 0 Watch's own, 1 the form, 2 and 3 sends to a Clock,
    // 4 the form in a subclass, 5 Clock's own, 6 a send to a Watch.
    let nth = |span: beamtalk_core::source_analysis::Span| {
        SEVERAL
            .match_indices("look")
            .position(|(at, _)| at == span.start() as usize)
            .expect("an edit of `look`")
    };
    let renamed = |from: usize| {
        let plan = service
            .plan_rename(&file, inside(SEVERAL, "look", from), "peek")
            .unwrap_or_else(|refusal| panic!("from {from}: {}", refusal.message));
        let confirmed: Vec<_> = plan.confirmed.iter().map(|edit| nth(edit.span)).collect();
        let candidates: Vec<_> = plan.candidates.iter().map(|c| nth(c[0].span)).collect();
        (plan.target, confirmed, candidates)
    };
    let watch = ("#look on Watch".to_string(), vec![0, 1, 4], vec![2, 3, 6]);
    for from in [0, 1, 4] {
        assert_eq!(renamed(from), watch, "from {from}");
    }
    // The other way: Clock's method leaves every send of the form alone.
    assert_eq!(
        renamed(5),
        ("#look on Clock".to_string(), vec![5], vec![1, 2, 3, 4, 6])
    );
    // A send to another receiver can't tell which class is meant.
    for from in [2, 6] {
        let refusal = service
            .plan_rename(&file, inside(SEVERAL, "look", from), "peek")
            .expect_err("several classes define it");
        assert!(
            refusal.message.contains("several classes"),
            "{}",
            refusal.message
        );
    }
}

#[test]
fn a_cast_of_the_form_offers_to_remove_the_bang() {
    let body = "start => [(self after: 5) look!. (self after: 5) look. self look!]\n";
    let class = "Actor subclass: Watch\n  look => 1\n";
    check_bang_removed(&format!("{class}  {body}"));
    check_bang_removed(&format!("{class}\nWatch >> {body}"));
}

fn check_bang_removed(source: &str) {
    let mut service = SimpleLanguageService::new();
    let file = Utf8PathBuf::from("bang.bt");
    service.update_file(file.clone(), source.to_string());
    let errors: Vec<_> = service
        .diagnostics(&file)
        .into_iter()
        .filter(|d| d.message.contains("takes no `!`"))
        .collect();
    assert_eq!(errors.len(), 1, "{errors:?}");
    let actions: Vec<_> = service
        .code_actions(&file, errors[0].span.start(), errors[0].span.start())
        .into_iter()
        .filter(|action| action.title.contains("Remove the `!`"))
        .collect();
    assert_eq!(actions.len(), 1, "{actions:?}");
    let edit = &actions[0].edits[0];
    let mut fixed = source.to_string();
    fixed.replace_range(edit.span.as_range(), &edit.new_text);
    assert_eq!(fixed, source.replacen("look!", "look", 1));
}

const WATCHER: &str = "Actor subclass: Watch\n  \
    /// Note the end.\n  \
    ended: job reason: reason => reason\n  \
    look: x => x\n  \
    start: job => self watch: job then: #ended:reason:\n  \
    again: job => self look: 1; watch: job then: #ended:reason:\n  \
    direct => self ended: self reason: nil\n\n\
    Object subclass: Zoo\n  \
    watch: x then: y => {x, y}\n  \
    start: job => self watch: job then: #ended:reason:\n";

fn watcher() -> (SimpleLanguageService, Utf8PathBuf) {
    let mut service = SimpleLanguageService::new();
    let file = Utf8PathBuf::from("watcher.bt");
    service.update_file(file.clone(), WATCHER.to_string());
    (service, file)
}

#[test]
fn the_method_named_in_a_watch_is_found() {
    let (service, file) = watcher();
    for nth in 0..2 {
        let at = inside(WATCHER, "#ended:reason:", nth);
        let definition = service.goto_definition(&file, at).expect("definition");
        assert!(WATCHER[definition.span.start() as usize..].starts_with("ended: job"));
        let hover = service.hover(&file, at).expect("hover");
        assert!(hover.contents.contains("ended:"), "{hover:?}");
        assert_eq!(hover.class_name.as_deref(), Some("Watch"), "{hover:?}");
    }
    // Two symbols and the plain send, and the symbol in the other class.
    let senders = service.find_selector_send_sites_across_files("ended:reason:");
    assert_eq!(senders.len(), 4, "{senders:?}");
}

/// From the method, the symbol of either watch, or the plain send: each site is
/// edited once, and the symbol in a class that is no actor is only a candidate.
#[test]
fn rename_takes_the_method_named_in_a_watch_along() {
    let (service, file) = watcher();
    for from in [
        inside(WATCHER, "ended: job", 0),
        inside(WATCHER, "#ended:reason:", 0),
        inside(WATCHER, "#ended:reason:", 1),
        inside(WATCHER, "ended: self", 0),
    ] {
        let plan = service
            .plan_rename(&file, from, "done:why:")
            .unwrap_or_else(|refusal| panic!("{}", refusal.message));
        let mut symbols: Vec<_> = plan
            .confirmed
            .iter()
            .filter(|edit| edit.new_text == "#done:why:")
            .map(|edit| edit.span.start())
            .collect();
        symbols.sort_unstable();
        symbols.dedup();
        assert_eq!(symbols.len(), 2, "{:?}", plan.confirmed);
        // Two keywords each of the definition and the plain send.
        assert_eq!(plan.confirmed.len(), 6, "{:?}", plan.confirmed);
        assert_eq!(plan.candidates.len(), 1, "{:?}", plan.candidates);
        let zoo = u32::try_from(WATCHER.find("Zoo").unwrap()).unwrap();
        assert!(plan.candidates[0][0].span.start() > zoo);
    }
}

#[test]
fn completion_after_a_watch_offers_the_methods_that_fit() {
    let offered = |class: &str, written: &str| {
        let source = format!(
            "{class}\n  ended: job reason: reason => reason\n  look: x => x\n  \
             start: job => {written}"
        );
        let mut service = SimpleLanguageService::new();
        let file = Utf8PathBuf::from("typing.bt");
        service.update_file(file.clone(), source.clone());
        let column = source.lines().last().unwrap().len();
        service
            .completions(&file, Position::new(3, u32::try_from(column).unwrap()))
            .into_iter()
            .map(|completion| completion.label.to_string())
            .collect::<Vec<_>>()
    };
    for written in [
        "self watch: job then: #",
        "self watch: job then: #en",
        "self watch: (self at: 1) then: #",
        "self look: 1; watch: job then: #",
    ] {
        assert_eq!(
            offered("Actor subclass: Watch", written),
            ["ended:reason:"],
            "{written}"
        );
    }
    for (class, written) in [
        ("Object subclass: Zoo", "self watch: job then: #"),
        ("Actor subclass: Watch", "job watch: job then: #"),
        ("Actor subclass: Watch", "self other: job then: #"),
    ] {
        assert_ne!(offered(class, written), ["ended:reason:"], "{written}");
    }
}

#[test]
fn a_cast_of_a_watch_offers_to_remove_the_bang() {
    let source = "Actor subclass: Watch\n  ended: job reason: reason => reason\n  \
        start: job => self watch: job then: #ended:reason:!\n";
    let mut service = SimpleLanguageService::new();
    let file = Utf8PathBuf::from("bang.bt");
    service.update_file(file.clone(), source.to_string());
    let at = u32::try_from(source.find("watch:").unwrap()).unwrap();
    let actions: Vec<_> = service
        .code_actions(&file, at, at)
        .into_iter()
        .filter(|action| action.title.contains("Remove the `!`"))
        .collect();
    assert_eq!(actions.len(), 1, "{actions:?}");
    let mut fixed = source.to_string();
    fixed.replace_range(
        actions[0].edits[0].span.as_range(),
        &actions[0].edits[0].new_text,
    );
    assert_eq!(fixed, source.replace('!', ""));
}

const ASKER: &str = "typed Actor subclass: Agent\n  \
    run: x :: Integer -> String => x printString\n\n\
    typed Actor subclass: Asker\n  \
    state: agent :: Agent\n  \
    /// Note the answer.\n  \
    answered: answer :: Result(String, Exception) -> Nil => nil\n  \
    start -> PendingCall => (self ask: self.agent then: #answered:) run: 1\n";

/// Both halves of `(self ask: agent then: #answered:) run: 1` lead to their method,
/// each in its own class.
#[test]
fn a_question_leads_to_both_methods() {
    let mut service = SimpleLanguageService::new();
    let file = Utf8PathBuf::from("asker.bt");
    service.update_file(file.clone(), ASKER.to_string());
    for (at, class, starts) in [
        (inside(ASKER, "#answered:", 0), "Asker", "answered: answer"),
        (inside(ASKER, "run: 1", 0), "Agent", "run: x"),
    ] {
        let hover = service.hover(&file, at).expect("hover");
        assert_eq!(hover.class_name.as_deref(), Some(class), "{hover:?}");
        let definition = service.goto_definition(&file, at).expect("definition");
        assert!(ASKER[definition.span.start() as usize..].starts_with(starts));
    }
    for selector in ["run:", "answered:"] {
        let senders = service.find_selector_send_sites_across_files(selector);
        assert_eq!(senders.len(), 1, "{selector}: {senders:?}");
    }
    let plan = service
        .plan_rename(&file, inside(ASKER, "answered: answer", 0), "heard:")
        .unwrap_or_else(|refusal| panic!("{}", refusal.message));
    let mut texts: Vec<_> = plan
        .confirmed
        .iter()
        .map(|edit| edit.new_text.as_str())
        .collect();
    texts.sort_unstable();
    assert_eq!(texts, ["#heard:", "heard:"]);
    assert!(plan.candidates.is_empty(), "{:?}", plan.candidates);
}

#[test]
fn completion_in_a_question_offers_the_methods_that_fit() {
    let offered = |written: &str| {
        let source = format!(
            "typed Actor subclass: Agent\n  run: x :: Integer -> String => \"a\"\n\n\
             typed Actor subclass: Asker\n  state: agent :: Agent\n  \
             answered: answer :: Object -> Nil => nil\n  \
             answered: answer :: Object for: x :: Integer -> Nil => nil\n  \
             plain -> Nil => nil\n  start -> Object => {written}"
        );
        let mut service = SimpleLanguageService::new();
        let file = Utf8PathBuf::from("typing.bt");
        service.update_file(file.clone(), source.clone());
        let column = source.lines().last().unwrap().len();
        let mut labels = service
            .completions(&file, Position::new(8, u32::try_from(column).unwrap()))
            .into_iter()
            .map(|completion| completion.label.to_string())
            .collect::<Vec<_>>();
        labels.sort_unstable();
        labels
    };
    for written in [
        "self ask: self.agent then: #",
        "(self ask: self.agent then: #an",
    ] {
        assert_eq!(
            offered(written),
            ["answered:", "answered:for:"],
            "{written}"
        );
    }
    let messages = offered("(self ask: self.agent then: #answered:) ");
    assert!(messages.contains(&"run:".to_string()), "{messages:?}");
    assert!(!messages.contains(&"plain".to_string()), "{messages:?}");
}

/// The actions offered at `needle` whose title holds `title`, applied.
fn fixed(source: &str, needle: &str, title: &str) -> Vec<String> {
    let mut service = SimpleLanguageService::new();
    let file = Utf8PathBuf::from("fix.bt");
    service.update_file(file.clone(), source.to_string());
    let at = u32::try_from(source.find(needle).unwrap()).unwrap();
    service
        .code_actions(&file, at, at)
        .into_iter()
        .filter(|action| action.title.contains(title))
        .map(|action| {
            let mut fixed = source.to_string();
            fixed.replace_range(action.edits[0].span.as_range(), &action.edits[0].new_text);
            fixed
        })
        .collect()
}

#[test]
fn a_cast_of_a_question_offers_to_remove_the_bang() {
    let source = ASKER.replace("run: 1\n", "run: 1!\n");
    assert_eq!(fixed(&source, "run: 1!", "Remove the `!`"), [ASKER]);
}

/// The fix of the deprecated `PendingCall send:to:`.
#[test]
fn a_pending_call_offers_the_question() {
    for (call, question) in [
        (
            "PendingCall send: #value to: worker",
            "(self ask: worker then: #answered:) value",
        ),
        (
            "PendingCall send: #run:for: to: self.agent withArguments: #(x + 1, a at: 1)",
            "(self ask: self.agent then: #answered:) run: (x + 1) for: (a at: 1)",
        ),
        (
            "PendingCall send: #run: to: (a at: 1) withArguments: #(\"x\")",
            "(self ask: (a at: 1) then: #answered:) run: \"x\"",
        ),
        (
            "PendingCall send: #+ to: worker withArguments: #(-1)",
            "(self ask: worker then: #answered:) + (-1)",
        ),
        (
            "PendingCall send: #run: to: worker withArguments: #(x |> size)",
            "(self ask: worker then: #answered:) run: (x |> size)",
        ),
        (
            "PendingCall send: name to: worker withArguments: list",
            "(self ask: worker then: #answered:) perform: name withArguments: list",
        ),
        (
            "PendingCall send: name to: worker",
            "(self ask: worker then: #answered:) perform: name",
        ),
    ] {
        let source = |written: &str| {
            format!(
                "Actor subclass: Asker\n  state: call = nil\n  \
                 start: worker x: x a: a name: name list: list =>\n    self.call := {written}\n"
            )
        };
        assert_eq!(
            fixed(&source(call), "PendingCall", "ask:then:"),
            [source(question)],
            "{call}"
        );
    }
    // In a method that stands alone too.
    let alone =
        |written: &str| format!("Actor subclass: Asker\n\nAsker >> start: x =>\n  {written}\n");
    assert_eq!(
        fixed(
            &alone("PendingCall send: #value to: x"),
            "PendingCall",
            "ask:then:"
        ),
        [alone("(self ask: x then: #answered:) value")]
    );
    // There is no `self ask:` outside an actor.
    let source = "Object subclass: Zoo\n  start: x => PendingCall send: #value to: x\n";
    assert_eq!(
        fixed(source, "PendingCall", "ask:then:"),
        Vec::<String>::new()
    );
}
