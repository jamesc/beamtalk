// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7071: `inlined_receivers` names every stdlib selector that compiled code
//! answers without a send, and no other.
//!
//! A send that is only a send compiles to the same code as a send of a selector
//! nobody knows, up to the name. So each stdlib selector is compiled next to an
//! unknown one of the same shape; where the two differ, the compiler does
//! something else for it.

use std::collections::{BTreeMap, BTreeSet};

use beamtalk_codegen::core_erlang::inlined_methods::inlined_receivers_of;
use beamtalk_codegen::core_erlang::{CodegenOptions, generate_module};
use beamtalk_core::semantic_analysis::class_hierarchy::ClassHierarchy;
use beamtalk_core::test_helpers::test_support::parse_source;

/// Sends the compiler writes in its own way, but still sends: a new method is
/// found.
const STILL_SENT: [&str; 2] = [">>", "fieldNames"];

/// The arguments of each probe, the last one second: a value, a class, and
/// blocks that assign a captured variable, which only a construct compiled in place can take.
const ARGUMENTS: [(&str, &str); 6] = [
    ("y", "y"),
    ("y", "Integer"),
    ("y", "[n := n + 1]"),
    ("y", "[:e | n := n + 1]"),
    ("y", "[:e :f | n := n + 1]"),
    ("[:e | n := n + 1]", "[n := n + 1]"),
];

/// The receivers of each probe: a value of any class, a block, which the loops canonicalise, and
/// the classes that are read in place when the receiver is known to be of them.
const RECEIVERS: [&str; 4] = ["x", "[y]", "aList", "aTuple"];

fn is_binary(selector: &str) -> bool {
    !selector.starts_with(char::is_alphabetic)
}

/// `receiver selector`, with `last` as the last argument and `others` before it.
fn send(receiver: &str, selector: &str, others: &str, last: &str) -> String {
    if is_binary(selector) {
        return format!("{receiver} {selector} {last}");
    }
    let parts: Vec<&str> = selector.split_inclusive(':').collect();
    let mut send = receiver.to_string();
    for (i, part) in parts.iter().enumerate() {
        send.push(' ');
        send.push_str(part);
        if part.ends_with(':') {
            send.push(' ');
            send.push_str(match i + 1 {
                n if n == parts.len() => last,
                // `at: key ifPresent: [...] ifAbsent: [...]`
                1 if parts.len() > 2 => "y",
                _ => others,
            });
        }
    }
    send
}

/// The generated function of a method that evaluates `send`, or `None` when the
/// compiler refuses it.
fn compiled(send: &str) -> Option<String> {
    let source = format!(
        "Object subclass: Probe\n  probe: x with: y list: aList :: List tuple: aTuple :: Tuple =>\n    n := 0\n    r := {send}\n    #(r, n)\n"
    );
    let code = generate_module(&parse_source(&source), CodegenOptions::new("probe")).ok()?;
    let start = code
        .find("\n'__method_probe:with:list:tuple:'/")
        .expect("the method's function");
    let method = &code[start + 1..];
    Some(method[..method.find("\n\n'").unwrap_or(method.len())].to_string())
}

/// A selector of the shape of `selector` that nothing defines.
fn unknown_like(selector: &str) -> String {
    if is_binary(selector) {
        // No class defines it (`docs/beamtalk-language-features.md`).
        "->".to_string()
    } else if selector.contains(':') {
        ('A'..='Z')
            .take(selector.matches(':').count())
            .flat_map(|part| ['z', 'z', part, ':'])
            .collect()
    } else {
        "zzUnknown".to_string()
    }
}

/// `code` with the parts of the selector `from` replaced by those of `to`.
fn renamed(code: &str, from: &str, to: &str) -> String {
    from.split_inclusive(':')
        .zip(to.split_inclusive(':'))
        .fold(code.to_string(), |code, (from, to)| code.replace(from, to))
}

#[test]
fn inlined_receivers_names_the_selectors_that_compile_to_more_than_a_send() {
    let hierarchy = ClassHierarchy::with_builtins();
    let selectors: BTreeSet<String> = hierarchy
        .class_names()
        .filter_map(|class| hierarchy.get_class(class))
        .flat_map(|class| class.methods.iter().map(|m| m.selector.to_string()))
        .collect();
    let mut plain_sends: BTreeMap<String, Option<String>> = BTreeMap::new();
    let mut compiled_in_place: BTreeSet<&str> = BTreeSet::new();
    for selector in &selectors {
        let unknown = unknown_like(selector);
        let takes_argument = is_binary(selector) || selector.contains(':');
        let arguments = &ARGUMENTS[..if takes_argument { ARGUMENTS.len() } else { 1 }];
        let differs = RECEIVERS.iter().any(|receiver| {
            arguments.iter().any(|(others, last)| {
                let unknown_send = send(receiver, &unknown, others, last);
                let plain = plain_sends
                    .entry(unknown_send)
                    .or_insert_with_key(|unknown_send| compiled(unknown_send));
                let plain = plain.as_ref().map(|code| renamed(code, &unknown, selector));
                compiled(&send(receiver, selector, others, last)) != plain
            })
        });
        if differs && !STILL_SENT.contains(&selector.as_str()) {
            compiled_in_place.insert(selector);
        }
    }
    let named: BTreeSet<&str> = selectors
        .iter()
        .map(String::as_str)
        .filter(|selector| inlined_receivers_of(selector).is_some())
        .collect();
    let unnamed: Vec<_> = compiled_in_place.difference(&named).collect();
    let only_sent: Vec<_> = named.difference(&compiled_in_place).collect();
    assert!(
        unnamed.is_empty() && only_sent.is_empty(),
        "{unnamed:?} compile to more than a send: name each in `inlined_receivers` with the \
         receivers it is compiled in place for, or list it in STILL_SENT when it is still sent. \
         {only_sent:?} are named there and compile to a send."
    );
}
