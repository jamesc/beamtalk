// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6946: a selector the compiler lowers in place is still a message to a
//! receiver the lowering is not for.
//!
//! **Invariant**: a send is inlined only where the receiver's type is known or
//! a run-time test has proved it; every other receiver is sent the message, so
//! a class's own method of that selector runs.
//!
//! [`every_stdlib_selector_is_sent_to_an_unproven_receiver`] proves it over
//! every instance selector the stdlib defines, read from the class hierarchy
//! rather than listed here, and a few operators it does not define: a class
//! defines the selector and sends it to an untyped, an `Object`-typed and a
//! correctly typed receiver and to `self`, with every argument shape a lowering
//! keys on. Each send must hold the ordinary send of that selector in its Core
//! Erlang. A new lowering that ignores its receiver fails this test; the ones
//! that do so on purpose are in [`EXCEPTIONS`], each with its reason, and an
//! entry no send needs fails too.
//!
//! What the sends answer is checked by running them
//! (`stdlib/test/user_defined_intrinsic_selector_test.bt`, and
//! `user_concat_operator_test.bt` for `++`).

use crate::core_erlang::CodeGenError;
use beamtalk_core::semantic_analysis::ClassHierarchy;
use std::collections::{BTreeMap, BTreeSet};
use std::fmt::Write as _;

/// Selectors lowered whatever the receiver is, and why.
const EXCEPTIONS: &[(&str, &str)] = &[
    ("==", EQUALITY),
    ("/=", EQUALITY),
    ("=:=", EQUALITY),
    ("=/=", EQUALITY),
    ("class", REFLECTION),
    ("perform:withArguments:timeout:", REFLECTION),
    ("isNil", NIL_TEST),
    ("notNil", NIL_TEST),
    ("ifNil:", NIL_TEST),
    ("ifNotNil:", NIL_TEST),
    ("ifNil:ifNotNil:", NIL_TEST),
    ("ifNotNil:ifNil:", NIL_TEST),
    ("error:", ERROR),
    ("subclassResponsibility", ABSTRACT_BODY),
];

const EQUALITY: &str = "Erlang's comparison of the two terms (ADR 0002); a class that defines it \
                        is a compile error, so no method is missed";
const REFLECTION: &str = "answered by the runtime for every object, like the sealed `perform:` and \
                          `respondsTo:`";
const NIL_TEST: &str = "a test for `nil`, never a send; whether a class may replace it is open \
                        (BT-6845)";
const ERROR: &str = "`self error:` raises in place; open with the nil tests (BT-6845)";
const ABSTRACT_BODY: &str = "`self subclassResponsibility` as a whole method body marks the method \
                             abstract, and raises with its selector";

/// Binary operators no stdlib class defines.
const OTHER_OPERATORS: &[&str] = &["->"];

/// The receivers: what they are, the declaration of the parameter `r`, and the
/// receiver expression.
const RECEIVERS: &[(&str, &str, &str)] = &[
    ("untyped", "r", "r"),
    ("Object-typed", "r :: Object", "r"),
    ("typed", "r :: Own", "r"),
    ("self", "r", "self"),
];

fn arity(selector: &str) -> usize {
    let keywords = selector.matches(':').count();
    if keywords > 0 {
        keywords
    } else {
        usize::from(is_binary(selector))
    }
}

fn is_binary(selector: &str) -> bool {
    !selector.starts_with(|c: char| c.is_alphabetic() || c == '_')
}

/// `selector` with `args` in its places: a send without its receiver, or a
/// method pattern when `args` are parameter names.
fn message(selector: &str, args: &[String]) -> String {
    if args.is_empty() {
        return selector.to_string();
    }
    if is_binary(selector) {
        return format!("{selector} {}", args[0]);
    }
    selector
        .split_inclusive(':')
        .zip(args)
        .map(|(part, arg)| format!("{part} {arg}"))
        .collect::<Vec<_>>()
        .join(" ")
}

/// The argument lists to send: all plain; a literal block of 0 to 2 parameters
/// in one place, the rest plain; and such a block in every place.
fn argument_shapes(count: usize) -> Vec<Vec<String>> {
    let plain: Vec<String> = (0..count).map(|i| format!("a{i}")).collect();
    let mut shapes = vec![plain.clone()];
    for block in ["[1]", "[:x | 1]", "[:x :y | 1]"] {
        for i in 0..count {
            let mut shape = plain.clone();
            shape[i] = block.to_string();
            shapes.push(shape);
        }
        if count > 1 {
            shapes.push(vec![block.to_string(); count]);
        }
    }
    shapes
}

/// One class that defines `selector` and sends it with the arguments `shape`,
/// in one probe method per receiver: the sends, and the source.
fn source(selector: &str, shape: &[String]) -> (Vec<String>, String) {
    let params: Vec<String> = (0..arity(selector)).map(|i| format!("a{i}")).collect();
    let extra: String = params.iter().fold(String::new(), |mut s, p| {
        let _ = write!(s, " {p}: {p}");
        s
    });
    // `probe`: a `native:` right after the header would be part of it.
    let mut src = format!(
        "Value subclass: Own\n  probe => 1\n  {} => 1\n",
        message(selector, &params)
    );
    let sent = message(selector, shape);
    let mut probes = Vec::new();
    for (kind, declaration, receiver) in RECEIVERS {
        let _ = writeln!(
            src,
            "  probe{}: {declaration}{extra} => {receiver} {sent}",
            probes.len()
        );
        probes.push(format!("{receiver} {sent} ({kind})"));
    }
    (probes, src)
}

/// The Core Erlang of `probe<n>`'s method in the module `core`.
fn probe_core(core: &str, n: usize) -> &str {
    let start = core
        .find(&format!("\n'__method_probe{n}:"))
        .unwrap_or_else(|| panic!("no method for probe {n} in\n{core}"));
    let body = &core[start + 1..];
    body.find("\n'").map_or(body, |end| &body[..end])
}

/// Whether `core` holds the send of `selector`: through the runtime, or bound
/// to the class's own method behind the test that the receiver is its instance.
fn sends(core: &str, selector: &str) -> bool {
    let runtime = core
        .split("call 'beamtalk_message_dispatch':'send'(")
        .skip(1)
        .any(|call| {
            call.split_once(", ")
                .is_some_and(|(_, rest)| rest.starts_with(&format!("'{selector}', [")))
        });
    runtime || core.contains(&format!("apply '{selector}'/"))
}

/// The sends of `selector` with the arguments `shape` whose Core Erlang holds
/// no send of it. `None` when the compiler refuses the program because the
/// selector's block takes another number of parameters: nothing runs then, so
/// nothing is answered wrongly.
fn sends_missed(selector: &str, shape: &[String]) -> Option<Vec<String>> {
    let (probes, src) = source(selector, shape);
    let (module, parse) = super::parse_normalised(&src);
    assert!(
        parse
            .iter()
            .all(|d| d.severity != beamtalk_core::source_analysis::Severity::Error),
        "'{selector}' failed to parse: {parse:?}\n{src}"
    );
    let analysis = beamtalk_core::semantic_analysis::analyse_full(
        &module,
        beamtalk_core::semantic_analysis::AnalysisContext::default(),
    );
    let generated = crate::core_erlang::generate_analysed_module(
        analysis,
        crate::core_erlang::CodegenOptions::new("own"),
    );
    let core = match generated {
        Ok(core) => core,
        Err(CodeGenError::BlockArityError { .. } | CodeGenError::BlockArityMismatch { .. }) => {
            return None;
        }
        Err(e) => panic!("'{selector}': codegen refused the send: {e}\n{src}"),
    };
    Some(
        probes
            .into_iter()
            .enumerate()
            .filter(|(n, _)| !sends(probe_core(&core, *n), selector))
            .map(|(_, probe)| probe)
            .collect(),
    )
}

/// [`sends_missed`] over every argument shape, at least one of which compiles.
fn all_sends_missed(selector: &str) -> Vec<String> {
    let compiled: Vec<_> = argument_shapes(arity(selector))
        .iter()
        .filter_map(|shape| sends_missed(selector, shape))
        .collect();
    assert!(!compiled.is_empty(), "'{selector}': no send of it compiles");
    compiled.into_iter().flatten().collect()
}

#[test]
fn every_stdlib_selector_is_sent_to_an_unproven_receiver() {
    let hierarchy = ClassHierarchy::with_builtins();
    // A class cannot define a selector sealed in one of its ancestors, so a
    // send of it never misses the class's own method.
    let sealed: BTreeSet<_> = hierarchy
        .all_methods("Value")
        .into_iter()
        .filter(|m| m.is_sealed)
        .map(|m| m.selector)
        .collect();
    let selectors: BTreeSet<String> = hierarchy
        .iter_classes()
        .flat_map(|(_, class)| &class.methods)
        .filter(|m| !sealed.contains(&m.selector))
        .map(|m| m.selector.to_string())
        .chain(OTHER_OPERATORS.iter().map(ToString::to_string))
        .collect();
    assert!(
        selectors.len() > 500 && selectors.contains("inject:into:"),
        "the stdlib's selectors were not read: {}",
        selectors.len()
    );

    let missed: BTreeMap<String, Vec<String>> = selectors
        .iter()
        .map(|s| (s.clone(), all_sends_missed(s)))
        .filter(|(_, probes)| !probes.is_empty())
        .collect();

    let excepted = |s: &str| EXCEPTIONS.iter().any(|(e, _)| *e == s);
    let mut report = String::new();
    for (selector, probes) in missed.iter().filter(|(s, _)| !excepted(s)) {
        let _ = writeln!(
            report,
            "{selector}: {} probes, e.g. {}",
            probes.len(),
            probes
                .iter()
                .take(5)
                .cloned()
                .collect::<Vec<_>>()
                .join(" ; ")
        );
    }
    for (selector, _) in EXCEPTIONS {
        if !missed.contains_key(*selector) {
            let _ = writeln!(
                report,
                "{selector}: stale exception, every send of it is sent"
            );
        }
    }
    assert!(
        report.is_empty(),
        "{} selectors; lowered without proving the receiver (sealed: {sealed:?}):\n{report}",
        selectors.len()
    );
}
