// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7410: [`refusal_of_analysed_module`], which `beamtalk check` runs, refuses
//! what a build refuses and says where. That a protocol's method is reported in
//! the protocol's file is tested on `check` itself.

use crate::core_erlang::{
    CodeGenError, CodegenOptions, generate_analysed_module_with_warnings,
    refusal_of_analysed_module,
};
use beamtalk_core::semantic_analysis::{AnalysedModule, AnalysisContext, analyse_full};
use beamtalk_core::source_analysis::{Diagnostic, Severity};

/// The analysis of `source`; `None` if it finds an error, since neither a build
/// nor a check generates code then.
fn analysed(source: &str, stdlib: bool) -> Option<AnalysedModule> {
    let (module, parsed) = super::parse_normalised(source);
    let has_error = |found: &[Diagnostic]| found.iter().any(|d| d.severity == Severity::Error);
    if has_error(&parsed) {
        return None;
    }
    let context = AnalysisContext {
        stdlib_mode: stdlib,
        ..Default::default()
    };
    let analysed = analyse_full(&module, context);
    (!has_error(&analysed.result.diagnostics)).then_some(analysed)
}

fn options(source: &str, stdlib: bool) -> CodegenOptions {
    CodegenOptions::new("refusals")
        .with_stdlib_mode(stdlib)
        .with_source(source)
}

/// The refusal of `source` as `check` gets it and the error of a build, both
/// `None` if the code is generated.
fn refusals(source: &str, stdlib: bool) -> Option<(Option<Diagnostic>, Option<String>)> {
    let analysed = analysed(source, stdlib)?;
    let checked = refusal_of_analysed_module(analysed.clone(), options(source, stdlib));
    let built = generate_analysed_module_with_warnings(analysed, options(source, stdlib))
        .err()
        .map(CodeGenError::message_without_offset);
    Some((checked, built))
}

/// Each mistake is shown at the code that is wrong, whatever class and method it
/// is in. `«»` mark the code in question.
#[test]
fn a_refusal_is_at_the_code_that_is_refused() {
    let mistakes = [
        "x foo ifNotNil: «[:a :b | a]»",
        "[x foo] ensure: «[:a | a]»",
        "[x foo] on: Error do: «[:a :b | a]»",
        "1 to: x do: «[:a :b | a]»",
        "x foo: [^ x bar ifNotNil: «[:a :b | a]»]",
        "x foo ifTrue: [x bar ifNotNil: «[:a :b | a]»]",
    ];
    let heads = [
        "Object subclass: Case\n\n  first => 1\n\n  go: x =>\n",
        "Object subclass: Case\n\n  class go: x =>\n",
        "Value subclass: Case\n  field: n = 0\n\n  go: x =>\n",
        "Actor subclass: Case\n  state: n = 0\n\n  go: x =>\n",
        "Actor subclass: Case\n  state: n = 0\n\n  class go: x =>\n",
    ];
    for head in heads {
        for mistake in mistakes {
            let marked = format!("{head}    1 printString.\n    {mistake}\n");
            let start = marked.find('«').expect("a start mark");
            let source = marked.replace('«', "");
            let end = source.find('»').expect("an end mark");
            let source = source.replace('»', "");
            let (checked, built) = refusals(&source, false)
                .unwrap_or_else(|| panic!("the analysis must pass this:\n{source}"));
            let refusal = checked.unwrap_or_else(|| panic!("not refused:\n{source}"));
            let shown = &source[refusal.span.start() as usize..refusal.span.end() as usize];
            assert_eq!(shown, &source[start..end], "in\n{source}");
            assert_eq!(Some(refusal.message.to_string()), built);
            assert!(refusal.provision.is_none());
        }
    }
}

/// Over every second file of this repository's Beamtalk code, from the `first` one
/// on: `check` refuses exactly what a build does, and leaves out only what cannot
/// refuse. Two halves, so that each is far from the limit for one test.
fn assert_check_refuses_what_a_build_refuses(first: usize) {
    let root = super::repo_root();
    let sources = super::corpus_files(&root, &["stdlib/src", "stdlib/test", "examples"]);
    let mut generated = 0;
    for path in sources.iter().skip(first).step_by(2) {
        let source = std::fs::read_to_string(path).expect("a readable source file");
        let stdlib = path.starts_with(root.join("stdlib/src"));
        let Some((checked, built)) = refusals(&source, stdlib) else {
            continue;
        };
        generated += usize::from(built.is_none());
        let checked = checked.map(|refusal| refusal.message.to_string());
        assert_eq!(checked, built, "{}", path.display());
    }
    assert!(generated > 250, "only {generated} files were generated");
}

#[test]
fn check_refuses_what_a_build_refuses_over_the_corpus_even_files() {
    assert_check_refuses_what_a_build_refuses(0);
}

#[test]
fn check_refuses_what_a_build_refuses_over_the_corpus_odd_files() {
    assert_check_refuses_what_a_build_refuses(1);
}
