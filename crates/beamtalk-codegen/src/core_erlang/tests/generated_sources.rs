// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-4020 / BT-5982: the generated actor-program corpus (the construct matrix,
//! the statement corpus and the drawn programs) shared by `paren_transparency`,
//! and the check that its construct matrix compiles through `erlc`. (The
//! bracket site probe that used to live here went with the cell brackets.)

use crate::core_erlang::CodegenOptions;
use crate::core_erlang::dropped_assignment_probe::{PRELUDE, corpus};
use beamtalk_core::ast::MessageSelector;
use beamtalk_core::source_analysis::{lex_with_eof, parse};
use beamtalk_core::test_helpers::test_support::draw_programs;
use beamtalk_core::unparse::unparse_module;
use std::panic::{AssertUnwindSafe, catch_unwind};

/// Programs per generated module.
const BATCH: usize = 128;

/// [`generated_sources`] for `n` programs. Shared with `paren_transparency`.
pub(super) fn generated_sources_of(n: usize) -> Vec<String> {
    let mut drawn = draw_programs("GenSitesProbe", n);
    let mut sources = Vec::new();
    while !drawn.is_empty() {
        let rest = drawn.split_off(drawn.len().min(BATCH));
        let mut batch = std::mem::replace(&mut drawn, rest);
        let mut module = batch.remove(0);
        for (i, program) in batch.into_iter().enumerate() {
            let mut run = program.classes[0].methods[0].clone();
            run.selector = MessageSelector::Unary(format!("run{}", i + 1).into());
            module.classes[0].methods.push(run);
        }
        sources.push(unparse_module(&module).replacen(
            "Object subclass: GenSitesProbe",
            "Actor subclass: GenSitesProbe",
            1,
        ));
    }
    sources
}

/// The statement-position corpus of `dropped_assignment_probe`, as actor methods.
pub(super) fn statement_sources() -> Vec<String> {
    corpus()
        .into_iter()
        .map(|body| {
            let mut indented = String::new();
            for line in format!("{PRELUDE}\n{body}").lines() {
                indented.push_str("    ");
                indented.push_str(line);
                indented.push('\n');
            }
            format!("Actor subclass: AgreeActor\n  state: n = 0\n\n  go =>\n{indented}")
        })
        .collect()
}

/// User-code expressions: calls that may run user code, in several shapes.
const PAYLOADS: &[&str] = &[
    "o foo",
    "o foo: 1",
    "a + b",
    "a < b",
    "self printString",
    "self bar",
    "o foo: (a + b)",
    "xs size",
    "o foo: (a < b)",
];

/// Constructs a payload `@P` can sit in: every position of every inlined
/// construct the code generator lowers specially, nested ones included.
const CONSTRUCTS: &[&str] = &[
    "@P",
    "x := @P",
    "self.n := @P",
    "^ @P",
    "a ifTrue: [@P] ifFalse: [0]",
    "a ifTrue: [@P]",
    "a ifFalse: [@P]",
    "(a ifTrue: [1] ifFalse: [2]) + (@P)",
    "(@P) ifTrue: [1] ifFalse: [2]",
    "a ifNil: [@P] ifNotNil: [:v | v]",
    "a and: [@P]",
    "(@P) and: [a]",
    "a or: [@P]",
    "[@P. a] whileTrue: [b]",
    "[a] whileTrue: [@P]",
    "[a] whileFalse: [@P]",
    "[@P] whileFalse: [b]",
    "1 to: 3 do: [:i | @P]",
    "1 to: 3 by: 2 do: [:i | @P]",
    "3 timesRepeat: [@P]",
    "xs do: [:e | @P]",
    "xs collect: [:e | @P]",
    "xs select: [:e | @P]",
    "xs reject: [:e | @P]",
    "xs inject: 0 into: [:acc :e | @P]",
    "xs detect: [:e | @P] ifNone: [nil]",
    "xs anySatisfy: [:e | @P]",
    "xs count: [:e | @P]",
    "xs doWithKey: [:k :e | @P]",
    "[@P] on: Error do: [:e | @P]",
    "[a] on: Error do: [:e | @P]",
    "[@P] ensure: [@P]",
    "[@P] value",
    "[:p | @P] value: 1",
    "[:p | p] value: (@P)",
    "d at: #k ifAbsent: [@P]",
    "d keysAndValuesDo: [:k :v | @P]",
    "o foo: (@P)",
    "a ifTrue: [1] ifFalse: [^0] printString",
    "(a ifTrue: [1] ifFalse: [2]) < (@P)",
    "[a] whileTrue: [b] printString",
    "(@P) foo",
    "#(1, (@P))",
    "#{#k => (@P)}",
    "o foo; bar: (@P)",
    "x := xs collect: [:e | @P]. x",
    "xs do: [:e | a ifTrue: [@P]]",
    "[a] whileTrue: [xs do: [:e | @P]]",
    "xs do: [:e | [@P] on: Error do: [:z | 0]]",
    "1 to: 3 do: [:i | xs do: [:e | @P]]",
    "xs do: [:e | (x := @P) > 0]",
    "[a] whileTrue: [(x := @P) > 0]",
    "1 to: 3 do: [:i | (x := @P) > 0]",
    "xs do: [:e | self.n := @P]",
    "[a] whileTrue: [self.n := @P]",
    "a ifTrue: [self.n := @P] ifFalse: [self.n := 0]",
    "[self.n := @P] on: Error do: [:e | 0]",
];

/// Statements ahead of the construct, so it is not always the first one.
const PREFIXES: &[&str] = &["", "t := 0.", "self.n := self.n + 1.", "x := o foo."];

/// The construct matrix, every payload x construct x prefix, as actor methods.
pub(super) fn construct_sources() -> Vec<String> {
    let mut out = Vec::new();
    for payload in PAYLOADS {
        for construct in CONSTRUCTS {
            for prefix in PREFIXES {
                let stmt = construct.replace("@P", payload);
                let body = format!("{prefix}\n    {stmt}");
                out.push(format!(
                    "Actor subclass: ConstructProbe\n  state: n = 0\n\n  bar => 1\n\n  go: o with: a with: b over: xs and: d =>\n    {body}\n"
                ));
            }
        }
    }
    out
}

/// BT-4180: stateless loops that bracket a guarded operator, wrapping a read
/// payload `@P` placed after it (nested loops included): every actor-state
/// read in them must take the cell, or the checkout logs a `stale-read` site.
const BRACKETED_CONSTRUCTS: &[&str] = &[
    "xs do: [:e | x := x + e. @P]",
    "xs collect: [:e | x := x + e. @P]",
    "xs inject: 0 into: [:acc :e | acc + e. @P]",
    "[a] whileTrue: [x := x + 1. @P]",
    "[@P. x < b] whileTrue: [x := x + 1]",
    "1 to: 3 do: [:i | x := x + i. @P]",
    "3 timesRepeat: [x := x + b. @P]",
    "1 to: 3 do: [:i | x := x + i. xs do: [:e | @P]]",
    "xs do: [:e | xs do: [:f | x := x + f. @P]]",
    "d keysAndValuesDo: [:k :v | x := x + v. @P]",
];

/// BT-4180: actor-state reads of every site kind the choke point covers.
const READ_PAYLOADS: &[&str] = &[
    "self.n",
    "n",
    "t := self.n",
    "[self.n] on: Error do: [:e | self.n]",
    "a ifTrue: [self.n]",
    "a ifTrue: [self.n] ifFalse: [0]",
    "[:q | self.n]",
    "t := [:q | self.n]",
    "^ self.n",
    "[self.n] ensure: [0]",
];

/// BT-4180: the bracketed-loop matrix, every read payload x bracketed
/// construct x prefix, as actor methods.
pub(super) fn bracketed_read_sources() -> Vec<String> {
    let mut out = Vec::new();
    for payload in READ_PAYLOADS {
        for construct in BRACKETED_CONSTRUCTS {
            for prefix in PREFIXES {
                let stmt = construct.replace("@P", payload);
                let body = format!("{prefix}\n    {stmt}");
                out.push(format!(
                    "Actor subclass: ConstructProbe\n  state: n = 0\n\n  bar => 1\n\n  go: o with: a with: b over: xs and: d =>\n    x := 0.\n    {body}\n"
                ));
            }
        }
    }
    out
}

/// The construct matrix compiled through `erlc`, one test per construct family
/// (BT-6076, as BT-3888 did for the corpus tier): a bracket must never produce
/// an unbound `State` version or any other `erlc` failure; failures are listed
/// with their source. As one test this took 182 seconds and set the floor for
/// a CI shard.
///
/// A family is one payload of [`PAYLOADS`] (every construct x prefix of it) or
/// one read payload of [`READ_PAYLOADS`] (every bracketed construct x prefix of
/// it). Every `BT4020_ERLC_STRIDE`-th source of the whole matrix (default 8; every
/// `stride.div_ceil(4)`-th of the bracketed list) is
/// compiled, counted over the unsplit list, so the families together compile
/// exactly the sources the single test did and no assertion is dropped.
fn check_family_compiles_through_erlc(
    family: impl Iterator<Item = (usize, String)>,
    stride: usize,
) {
    if !super::erlc_available() {
        return;
    }
    let compile = |module: &beamtalk_core::ast::Module| {
        catch_unwind(AssertUnwindSafe(|| {
            crate::core_erlang::generate_module(module, CodegenOptions::new("probe"))
        }))
        .ok()
        .and_then(Result::ok)
    };
    let through_erlc = |code: &str| {
        catch_unwind(AssertUnwindSafe(|| {
            super::assert_compiles_through_erlc("probe", code);
        }))
        .is_ok()
    };
    let mut failures: Vec<String> = Vec::new();
    for (_, src) in family.filter(|(i, _)| i % stride == 0) {
        let (module, _) = parse(lex_with_eof(&src));
        let Some(code) = compile(&module) else {
            continue;
        };
        if !through_erlc(&code) {
            failures.push(src);
        }
    }
    assert!(
        failures.is_empty(),
        "BT-4020: {} construct(s) do not compile through erlc:\n{}",
        failures.len(),
        failures.join("\n---\n")
    );
}

fn erlc_stride() -> usize {
    std::env::var("BT4020_ERLC_STRIDE")
        .ok()
        .and_then(|v| v.parse().ok())
        .unwrap_or(8)
}

/// `N` equal-size families of `per` entries each, in order: the index ranges
/// `per_family_tests!` slices the enumerated source list by.
const fn equal_families<const N: usize>(per: usize) -> [std::ops::Range<usize>; N] {
    let mut out = [const { 0..0 }; N];
    let mut i = 0;
    while i < N {
        out[i] = i * per..(i + 1) * per;
        i += 1;
    }
    out
}

/// A source of the whole matrix with its index in the whole list, which the
/// sampling stride is counted over.
type Indexed = (usize, String);

fn check_construct_family(family: &[Indexed]) {
    check_family_compiles_through_erlc(family.iter().cloned(), erlc_stride());
}

fn check_bracketed_family(family: &[Indexed]) {
    check_family_compiles_through_erlc(family.iter().cloned(), erlc_stride().div_ceil(4));
}

fn indexed(sources: Vec<String>) -> Vec<Indexed> {
    sources.into_iter().enumerate().collect()
}

/// One family per payload of [`PAYLOADS`]: every construct x prefix of it.
const CONSTRUCT_FAMILIES: [std::ops::Range<usize>; PAYLOADS.len()] =
    equal_families(CONSTRUCTS.len() * PREFIXES.len());

/// One family per read payload of [`READ_PAYLOADS`]: every bracketed construct
/// x prefix of it.
const BRACKETED_FAMILIES: [std::ops::Range<usize>; READ_PAYLOADS.len()] =
    equal_families(BRACKETED_CONSTRUCTS.len() * PREFIXES.len());

// `per_family_tests!` (BT-3888) also emits the test that fails when a family is
// skipped, overlapped or given no (or two) tests, so a payload added to either
// list, or a copied line with its index not bumped, cannot silently stop being
// compiled.
mod construct_families {
    use super::*;

    beamtalk_core::per_family_tests! {
        list = indexed(construct_sources()),
        families = &CONSTRUCT_FAMILIES,
        check = check_construct_family,
        partition = the_construct_family_tests_cover_every_payload,
        construct_matrix_compiles_through_erlc_payload_o_foo => 0,
        construct_matrix_compiles_through_erlc_payload_o_foo_arg => 1,
        construct_matrix_compiles_through_erlc_payload_a_plus_b => 2,
        construct_matrix_compiles_through_erlc_payload_a_less_b => 3,
        construct_matrix_compiles_through_erlc_payload_self_print_string => 4,
        construct_matrix_compiles_through_erlc_payload_self_bar => 5,
        construct_matrix_compiles_through_erlc_payload_o_foo_sum => 6,
        construct_matrix_compiles_through_erlc_payload_xs_size => 7,
        construct_matrix_compiles_through_erlc_payload_o_foo_compare => 8,
    }
}

mod bracketed_families {
    use super::*;

    beamtalk_core::per_family_tests! {
        list = indexed(bracketed_read_sources()),
        families = &BRACKETED_FAMILIES,
        check = check_bracketed_family,
        partition = the_bracketed_family_tests_cover_every_read_payload,
        bracketed_matrix_compiles_through_erlc_read_self_n => 0,
        bracketed_matrix_compiles_through_erlc_read_n => 1,
        bracketed_matrix_compiles_through_erlc_read_assign => 2,
        bracketed_matrix_compiles_through_erlc_read_on_do => 3,
        bracketed_matrix_compiles_through_erlc_read_if_true => 4,
        bracketed_matrix_compiles_through_erlc_read_if_true_false => 5,
        bracketed_matrix_compiles_through_erlc_read_block_param => 6,
        bracketed_matrix_compiles_through_erlc_read_block_assign => 7,
        bracketed_matrix_compiles_through_erlc_read_return => 8,
        bracketed_matrix_compiles_through_erlc_read_ensure => 9,
    }
}
