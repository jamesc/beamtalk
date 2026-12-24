// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7110: neighbouring `match:` arms that one clause each can match share
//! one `case`. `erlc` then tests what their patterns have in common once,
//! where one `case` per arm tried the arms one after the other.
//!
//! [`one_case_answers_what_one_case_per_arm_answers`] compares the two forms
//! over generated matches; the other tests pin the shape.

use std::fmt::Write as _;

use super::codegen;
use super::match_fallthrough_goto::{binary_match_report, probe_results};

fn run_method(arms: &[&str]) -> String {
    format!(
        "Object subclass: Foo\n  run: x =>\n    x match: [\n      {}\n    ]\n",
        arms.join(";\n      ")
    )
}

/// The Core of `run:` in `src`.
fn run_core(src: &str) -> String {
    let out = codegen(src);
    let at = out.find("'run:'/2 = ").expect("run: is generated");
    let rest = &out[at..];
    let end = rest.find("\n\n").unwrap_or(rest.len());
    rest[..end].to_string()
}

/// How often `run:` unwraps a `String` for a binary `case`.
fn unwraps(core: &str) -> usize {
    core.matches("<{'beamtalk_string', ").count()
}

/// How often `run:` has a clause for "no arm so far".
fn fallthroughs(core: &str) -> usize {
    core.matches("<_NoMatch").count()
}

#[test]
fn flat_binary_arms_share_one_case() {
    let core = run_core(&run_method(&[
        "<<$a, r/binary>> -> {1, r}",
        "<<$b, r/binary>> when: [r =:= 3] -> {2, r}",
        "<<$c, n:16, r/binary>> -> {n, r}",
        "<<\"de\", r/binary>> -> {4, r}",
        "<<>> -> 5",
    ]));
    assert_eq!(unwraps(&core), 1, "{core}");
    assert_eq!(fallthroughs(&core), 1, "{core}");
    // In source order.
    let at = |needle: &str| {
        core.find(needle)
            .unwrap_or_else(|| panic!("{needle}: {core}"))
    };
    assert!(at("#<97>") < at("#<98>"), "{core}");
    assert!(at("#<98>") < at("#<99>"), "{core}");
    assert!(at("#<99>") < at("#<25701>"), "{core}");
}

/// A binary arm matches unwrapped bytes and any other arm the value itself,
/// so a run ends where the scrutinee changes.
#[test]
fn a_run_ends_where_the_scrutinee_changes() {
    let core = run_core(&run_method(&[
        "<<$a, r/binary>> -> r",
        "<<$b, r/binary>> -> r",
        "nil -> 0",
        "{a, b} -> a",
        "v when: [v =:= 7] -> v",
        "<<$c, r/binary>> -> r",
        "<<$d, r/binary>> -> r",
    ]));
    assert_eq!(unwraps(&core), 2, "{core}");
    assert_eq!(fallthroughs(&core), 3, "{core}");
}

/// Arms that take more than one clause stay on their own, and the arms on
/// either side of them are runs of their own.
#[test]
fn arms_that_need_more_than_a_clause_stay_apart() {
    for between in [
        "v :: Integer -> v",
        "#[p, q] -> p",
        "<<n:8, p:n/binary, r/binary>> -> p",
        "{#ok, <<$z, r/binary>>} -> r",
        "{#ok, n :: Integer} -> n",
        "#{#a => a, ?#b => b} -> a",
    ] {
        let core = run_core(&run_method(&[
            "<<$a, r/binary>> -> 1",
            "<<$b, r/binary>> -> 2",
            between,
            "<<$c, r/binary>> -> 3",
            "<<$d, r/binary>> -> 4",
        ]));
        for (first, second) in [("#<97>", "#<98>"), ("#<99>", "#<100>")] {
            let from = core
                .find(first)
                .unwrap_or_else(|| panic!("{first}: {core}"));
            let to = core
                .find(second)
                .unwrap_or_else(|| panic!("{second}: {core}"));
            let (from, to) = (from.min(to), from.max(to));
            assert!(
                !core[from..to].contains("case "),
                "`{between}`: {first} and {second} share a `case`:\n{core}"
            );
        }
    }
}

/// The Core of a sealed class with the method `run: x`, whose body is `body`.
fn sealed_run_core(body: &str) -> String {
    codegen(&format!(
        "sealed Object subclass: Foo\n  run: x =>\n    {body}\n"
    ))
}

/// A method that ends in a match of its argument and recurses on the rest hands
/// on `erlc`'s match context: no binary is made of the rest for every call.
/// Unwrapping a `String` before the match prevented that.
#[test]
fn a_match_that_ends_a_method_keeps_the_match_context() {
    let core = sealed_run_core("x match: [<<$a, r/binary>> -> self run: r; _ -> 0]");
    assert!(core.contains("letrec '_MatchBytes@"), "{core}");
    if let Some(report) = binary_match_report(&core) {
        assert!(
            report.contains("OPTIMIZED: match context reused"),
            "{report}\n{core}"
        );
    }
}

/// Elsewhere the function would add a frame to stack traces, and a match that
/// binds no rest has no context to hand on.
#[test]
fn only_a_match_that_ends_a_method_and_binds_the_rest_is_a_function() {
    for body in [
        "x match: [<<$a, r/binary>> -> r; _ -> 0]",
        "^x match: [<<$a, r/binary>> -> r; _ -> 0]",
        "k := 1\n    x match: [<<$a>> -> k; <<$b, r/bitstring>> -> r]",
        "x match: [nil -> 0; <<$a, r/binary>> -> r]",
    ] {
        let core = sealed_run_core(body);
        assert_eq!(core.matches("letrec '_MatchBytes@").count(), 1, "{core}");
    }
    for body in [
        "x match: [<<$a, _:8>> -> 1; <<n:16>> -> n; _ -> 0]",
        "t := x match: [<<$a, r/binary>> -> r; _ -> 0]\n    t",
        "{x match: [<<$a, r/binary>> -> r; _ -> 0], 1}",
        "x match: [<<$a, r/binary>> -> #(1) do: [:e | ^r]; _ -> 0]",
        "x isNil ifTrue: [x match: [<<$a, r/binary>> -> r; _ -> 0]] ifFalse: [1]",
    ] {
        let core = sealed_run_core(body);
        assert!(!core.contains("_MatchBytes@"), "{core}");
    }
}

/// Arms a generated `match:` is made of, `{N}` standing for the arm's number,
/// so that the answer names the arm that matched and shows what it bound.
/// `k` is a local bound to 4.
const ARMS: &[&str] = &[
    "<<$a, r/binary>> -> {{N}, r}",
    "<<$b, r/binary>> -> {{N}, r}",
    "<<$a, $b, r/binary>> -> {{N}, r}",
    "<<\"ab\", r/binary>> -> {{N}, r}",
    "<<\"abc\">> -> {N}",
    "<<$a, b, r/binary>> when: [b > 98] -> {{N}, b, r}",
    "<<$a, b, r/binary>> when: [b =:= r] -> {{N}, b, r}",
    "<<c, r/binary>> when: [c > 97] -> {{N}, c, r}",
    "<<c, _/binary>> when: [(c + nil) > 3] -> {{N}, c}",
    "<<c>> -> {{N}, c}",
    "<<c/utf8, r/binary>> -> {{N}, c, r}",
    "<<$é/utf8, r/binary>> -> {{N}, r}",
    "<<c/utf16, r/binary>> -> {{N}, c, r}",
    "<<n:16, r/binary>> -> {{N}, n, r}",
    "<<n:16/little, r/binary>> when: [n < 25000] -> {{N}, n, r}",
    "<<n:16/signed, r/binary>> when: [n < 0] -> {{N}, n, r}",
    "<<24930:16, r/binary>> -> {{N}, r}",
    "<<300:8, r/binary>> -> {{N}, r}",
    "<<6:4, x:4, r/bitstring>> -> {{N}, x, r}",
    "<<x:k, r/bitstring>> when: [x =:= 7] -> {{N}, x, r}",
    "<<1:1, r/bitstring>> -> {{N}, r}",
    "<<f/float, r/binary>> -> {{N}, f, r}",
    "<<0/float, r/binary>> -> {{N}, r}",
    "<<h:2/binary, r/binary>> -> {{N}, h, r}",
    "<<h:k/binary, $b, _/binary>> -> {{N}, h}",
    "<<>> -> {N}",
    "<<r/binary>> -> {{N}, r}",
    "<<r/bitstring>> -> {{N}, r}",
    "<<n:8, p:n/binary, r/binary>> -> {{N}, n, p, r}",
    "<<p:(k * 2), r/binary>> -> {{N}, p, r}",
    "nil -> {N}",
    "1 -> {N}",
    "1.5 -> {N}",
    "$a -> {N}",
    "#foo -> {N}",
    "\"ab\" -> {N}",
    "{a, b} -> {{N}, a, b}",
    "{#foo, b} -> {{N}, b}",
    "{{a, b}, c} -> {{N}, a, b, c}",
    "{#ok, <<$a, r/binary>>} -> {{N}, r}",
    "#() -> {N}",
    "#(h | t) -> {{N}, h, t}",
    "#(1, b | _) when: [b > 1] -> {{N}, b}",
    "v when: [v > 1] -> {{N}, v}",
    "v when: [v =:= #foo] -> {{N}, v}",
    "v :: Integer -> {{N}, v}",
    "v :: Tuple -> {{N}, v}",
];

/// The values every generated `match:` is run with.
const VALUES: &[&str] = &[
    "<<>>",
    "<<\"a\">>",
    "<<\"b\">>",
    "<<\"ab\">>",
    "<<\"abc\">>",
    "<<\"acb\">>",
    "<<\"ba\">>",
    "<<\"bcdeb\">>",
    "<<\"abcdb\">>",
    "<<\"z\">>",
    "<<0,1,2,3>>",
    "<<2,7,8,9>>",
    "<<44,1>>",
    "<<200,100,97,98>>",
    "<<195,169,97>>",
    "<<0:64>>",
    "<<63,240,0,0,0,0,0,0,97>>",
    "<<5:3>>",
    "<<97,1:1>>",
    "<<6:4,7:4,1:2>>",
    "{beamtalk_string,<<\"ab\">>}",
    "{beamtalk_string,<<\"abc\">>}",
    "{beamtalk_string,<<>>}",
    "nil",
    "1",
    "2",
    "97",
    "1.5",
    "foo",
    "[]",
    "[1]",
    "[1,2,3]",
    "{foo,1}",
    "{{1,2},3}",
    "{{beamtalk_string,<<\"ab\">>},3}",
    "{ok,<<\"ab\">>}",
    "{ok,{beamtalk_string,<<\"ab\">>}}",
    "{1,2,3}",
];

/// Never matches one of [`VALUES`], and is no clause of a shared `case`.
const APART: &str = "#[p, q] -> {0, p, q}";

/// A match with its arms next to each other answers, for every value, what
/// the same match with every arm in a `case` of its own does. The latter has
/// an `Array` arm, which no value matches, between every two arms. Both end
/// their method; a third match is a value the method goes on to use, which
/// unwraps a `String` before its arms and not after them.
#[test]
fn one_case_answers_what_one_case_per_arm_answers() {
    const MATCHES: usize = 120;
    // Numerical Recipes' LCG: the same matches on every run.
    let mut seed: u32 = 7110;
    let mut pick = |n: usize| {
        seed = seed.wrapping_mul(1_664_525).wrapping_add(1_013_904_223);
        (seed >> 16) as usize % n
    };
    let mut src = "Object subclass: Foo\n".to_string();
    for m in 0..MATCHES {
        let mut arms: Vec<String> = Vec::new();
        for i in 1..=(3 + pick(8)) {
            // Half of the matches have binary arms only.
            let arm = ARMS[pick(if m % 2 == 0 { 30 } else { ARMS.len() })];
            arms.push(arm.replace("{N}", &i.to_string()));
        }
        arms.push("_ -> #none".to_string());
        for (name, separator) in [
            ("value", ";\n      ".to_string()),
            ("together", ";\n      ".to_string()),
            ("apart", format!(";\n      {APART};\n      ")),
        ] {
            let arms = arms.join(&separator);
            let body = if name == "value" {
                format!("t := x match: [\n      {arms}\n    ]\n    t")
            } else {
                format!("x match: [\n      {arms}\n    ]")
            };
            write!(src, "\n  {name}{m}: x =>\n    k := 4\n    {body}\n").expect("write to String");
        }
    }
    let core = codegen(&src);
    let names: Vec<(String, &str)> = ["value", "together", "apart"]
        .iter()
        .flat_map(|name| {
            (0..MATCHES).flat_map(move |m| VALUES.iter().map(move |v| (format!("{name}{m}:"), *v)))
        })
        .collect();
    let probes: Vec<(&str, String)> = names
        .iter()
        .map(|(name, value)| (name.as_str(), format!("[#{{}}, {value}]")))
        .collect();
    let Some(results) = probe_results("test", &core, &probes) else {
        return;
    };
    assert_eq!(results.len(), names.len());
    let (value, others) = results.split_at(results.len() / 3);
    let (together, apart) = others.split_at(value.len());
    let mut arms_taken = std::collections::BTreeSet::new();
    for (i, one) in value.iter().enumerate() {
        assert_eq!(one, &together[i], "{} of {}\n{src}", names[i].0, names[i].1);
        assert_eq!(one, &apart[i], "{} of {}\n{src}", names[i].0, names[i].1);
        assert!(
            !one.contains("EXIT"),
            "{} of {}: {one}",
            names[i].0,
            names[i].1
        );
        arms_taken.insert(one.clone());
    }
    assert!(
        arms_taken.len() > 100,
        "the matches have thinned out: {arms_taken:?}"
    );
}
