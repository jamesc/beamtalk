// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Lint: warn when the same receiver has 3+ consecutive message sends in a
//! statement sequence that could be written as a cascade.
//!
//! **DDD Context:** Compilation
//!
//! ```text
//! // Bad — three separate sends to the same receiver
//! arr add: 1.
//! arr add: 2.
//! arr add: 3.
//!
//! // Good — use cascade syntax
//! arr add: 1; add: 2; add: 3
//! ```
//!
//! Only simple receivers (local variables, `self`, class references) are
//! checked.  Complex receiver expressions (e.g. `(foo bar) baz`) are skipped
//! because they may have side effects and are not straightforward to extract
//! into a single cascade receiver.
//!
//! A run on a value receiver whose sends answer updated copies
//! (`p withX: 1. p withY: 2. p withZ: 3.`) is not suggested: the cascade it
//! would become is exactly what the `cascade-drops-update` warning flags
//! (ADR 0145 § 3). The run is skipped when any send but the last draws that
//! warning, judged by the same predicate the type checker uses
//! ([`cascade_drops_update`]) against the module's inferred receiver types.

use std::cell::OnceCell;

use crate::{LintContext, LintPass};
use beamtalk_core::ast::{
    Block, ClassDefinition, Expression, ExpressionStatement, Identifier, Module,
};
use beamtalk_core::ast_walker::for_each_child;
use beamtalk_core::semantic_analysis::type_checker::cascade_drops_update;
use beamtalk_core::semantic_analysis::{ClassHierarchy, TypeMap, infer_types};
use beamtalk_core::source_analysis::Diagnostic;

/// Lint pass that warns on 3+ consecutive message sends to the same simple
/// receiver that could be rewritten as a cascade.
pub(crate) struct CascadeCandidatePass;

impl LintPass for CascadeCandidatePass {
    fn check(&self, module: &Module, ctx: &LintContext<'_>, diagnostics: &mut Vec<Diagnostic>) {
        let types = Types {
            module,
            hierarchy: ctx.hierarchy,
            map: OnceCell::new(),
        };
        // Skip module.expressions — top-level sequences are used in bootstrap-test
        // files as individual test assertions (each paired with its own `// =>`
        // comment). Converting those to a cascade would change the semantics
        // because only the last send's result would be asserted. Only check
        // method bodies and standalone method definitions.
        for class in &module.classes {
            // Skip classes that inherit from TestCase — test methods naturally
            // have many consecutive sends to the same actor/object for setup
            // and assertion, and cascading would change return semantics.
            if is_test_case(class, ctx.hierarchy) {
                continue;
            }
            for method in class.methods.iter().chain(class.class_methods.iter()) {
                check_sequence(&method.body, &types, diagnostics);
            }
        }
        for standalone in &module.method_definitions {
            check_sequence(&standalone.method.body, &types, diagnostics);
        }
    }
}

/// Whether `class` inherits from `TestCase`, at any depth and through classes
/// of other files and packages (BT-7284). Matched by name, like every other
/// `TestCase` exemption ([`ClassHierarchy::is_testcase_subclass`]).
///
/// A `pkg@Name` superclass of another package than the one holding `Name` is
/// no class here (BT-7188). `analyse_full` unlinks such a superclass, but the
/// module-local hierarchy of `run_lint_passes` doesn't, so the direct one is
/// checked here. Known gap of that module-local hierarchy only: with
/// `json@TestCase subclass: A` and `A subclass: B`, `B` is still skipped.
fn is_test_case(class: &ClassDefinition, hierarchy: &ClassHierarchy) -> bool {
    if let (Some(pkg), Some(sup)) = (&class.superclass_package, &class.superclass)
        && hierarchy.qualified_ref_names_other_class(&sup.name, Some(&pkg.name))
    {
        return false;
    }
    hierarchy.is_testcase_subclass(&class.name.name)
}

/// The module's inferred types, computed on first use: only a candidate run
/// needs them, so a module with none never pays for type inference.
struct Types<'a> {
    module: &'a Module,
    hierarchy: &'a ClassHierarchy,
    map: OnceCell<TypeMap>,
}

impl Types<'_> {
    /// Whether turning `run` (sends to one simple receiver) into a cascade
    /// would draw the `cascade-drops-update` warning: some send but the last
    /// answers an updated copy of a value receiver.
    fn cascade_would_drop_update(&self, run: &[ExpressionStatement]) -> bool {
        let Some((_last, non_final)) = run.split_last() else {
            return false;
        };
        non_final.iter().any(|stmt| {
            let Expression::MessageSend {
                receiver, selector, ..
            } = &stmt.expression
            else {
                return false;
            };
            let map = self
                .map
                .get_or_init(|| infer_types(self.module, self.hierarchy, None));
            map.get(receiver.span())
                .is_some_and(|ty| cascade_drops_update(self.hierarchy, ty, &selector.name()))
        })
    }
}

/// Returns the simple receiver name if `expr` is a synchronous `MessageSend`
/// whose receiver is an identifier (variable, `self`) or a class reference.
///
/// Cast sends (`is_cast: true`) are excluded because `CascadeMessage` does not
/// support cast semantics — a cast cannot appear in a cascade.
fn simple_receiver_name(expr: &Expression) -> Option<&str> {
    if let Expression::MessageSend {
        receiver, is_cast, ..
    } = expr
    {
        if *is_cast {
            return None;
        }
        match receiver.as_ref() {
            Expression::Identifier(Identifier { name, .. }) => Some(name.as_str()),
            Expression::ClassReference { name, .. } => Some(name.name.as_str()),
            _ => None,
        }
    } else {
        None
    }
}

/// Check a flat sequence of statements for runs of 3+ consecutive sends to
/// the same simple receiver, then recurse into nested expressions.
fn check_sequence(
    exprs: &[ExpressionStatement],
    types: &Types<'_>,
    diagnostics: &mut Vec<Diagnostic>,
) {
    let mut i = 0;
    while i < exprs.len() {
        if let Some(recv) = simple_receiver_name(&exprs[i].expression) {
            let run_start = i;
            while i < exprs.len() && simple_receiver_name(&exprs[i].expression) == Some(recv) {
                i += 1;
            }
            let run_len = i - run_start;
            // Skip `self` — consecutive sends to `self` in method bodies are
            // typically independent assertions or setup steps (e.g. BUnit's
            // `self assert:…`) that should remain as separate statements for
            // readability and debuggability.  Cascading them would merge
            // logically-distinct operations and make test failures harder to
            // isolate.
            if run_len >= 3
                && recv != "self"
                && !types.cascade_would_drop_update(&exprs[run_start..i])
            {
                let first_span = exprs[run_start].expression.span();
                let last_span = exprs[i - 1].expression.span();
                let span = first_span.merge(last_span);
                diagnostics.push(
                    Diagnostic::lint(
                        format!(
                            "`{recv}` receives {run_len} consecutive messages; consider using a cascade"
                        ),
                        span,
                    )
                    .with_hint(format!(
                        "Replace the {run_len} separate sends with a cascade: \
                         `{recv} msg1; msg2; ...`"
                    )),
                );
            }
            // Recurse into each expression in the run
            for stmt in &exprs[run_start..i] {
                recurse(&stmt.expression, types, diagnostics);
            }
        } else {
            recurse(&exprs[i].expression, types, diagnostics);
            i += 1;
        }
    }
}

/// Recurse into nested statement sequences (block bodies, etc.) that may
/// themselves contain cascade candidates.
fn recurse(expr: &Expression, types: &Types<'_>, diagnostics: &mut Vec<Diagnostic>) {
    match expr {
        Expression::Block(Block { body, .. }) => check_sequence(body, types, diagnostics),
        _ => for_each_child(expr, &mut |child| recurse(child, types, diagnostics)),
    }
}

#[cfg(test)]
mod tests {
    use crate::run_lint_passes;
    use beamtalk_core::source_analysis::{DiagnosticCategory, Severity, lex_with_eof, parse};

    fn lint(source: &str) -> Vec<beamtalk_core::source_analysis::Diagnostic> {
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        run_lint_passes(&module)
    }

    #[test]
    fn three_consecutive_sends_flagged() {
        let diags = lint(
            "Object subclass: Foo\n  add: arr =>\n    arr add: 1\n    arr add: 2\n    arr add: 3\n",
        );
        assert_eq!(
            diags.len(),
            1,
            "expected one lint diagnostic, got: {diags:?}"
        );
        assert_eq!(diags[0].severity, Severity::Lint);
        assert!(
            diags[0].message.contains("cascade"),
            "message: {}",
            diags[0].message
        );
    }

    #[test]
    fn four_consecutive_sends_flagged_once() {
        let diags = lint(
            "Object subclass: Foo\n  add: arr =>\n    arr add: 1\n    arr add: 2\n    arr add: 3\n    arr add: 4\n",
        );
        assert_eq!(
            diags.len(),
            1,
            "expected one diagnostic for the whole run, got: {diags:?}"
        );
        assert!(
            diags[0].message.contains('4'),
            "message should mention run length: {}",
            diags[0].message
        );
    }

    #[test]
    fn two_consecutive_sends_not_flagged() {
        let diags = lint("Object subclass: Foo\n  add: arr =>\n    arr add: 1\n    arr add: 2\n");
        assert!(
            diags.is_empty(),
            "two sends should not be flagged, got: {diags:?}"
        );
    }

    #[test]
    fn interleaved_sends_not_flagged() {
        let diags = lint(
            "Object subclass: Foo\n  add: arr with: other =>\n    arr add: 1\n    other add: 99\n    arr add: 2\n    arr add: 3\n",
        );
        assert!(
            diags.is_empty(),
            "non-consecutive sends should not be flagged, got: {diags:?}"
        );
    }

    #[test]
    fn lint_has_category_and_hint() {
        let diags = lint(
            "Object subclass: Foo\n  add: arr =>\n    arr add: 1\n    arr add: 2\n    arr add: 3\n",
        );
        assert_eq!(diags.len(), 1);
        assert_eq!(diags[0].category, Some(DiagnosticCategory::Lint));
        assert!(diags[0].hint.is_some(), "expected a hint");
    }

    #[test]
    fn self_receiver_not_flagged() {
        // Consecutive sends to `self` (e.g. BUnit assertions) are intentionally
        // exempt from the cascade lint — they represent independent operations
        // that should remain as separate statements for debuggability.
        let diags =
            lint("Object subclass: Foo\n  run =>\n    self doA\n    self doB\n    self doC\n");
        assert!(
            diags.is_empty(),
            "self sends should NOT be flagged, got: {diags:?}"
        );
    }

    #[test]
    fn complex_receiver_not_flagged() {
        let diags = lint(
            "Object subclass: Foo\n  run: x =>\n    (x builder) add: 1\n    (x builder) add: 2\n    (x builder) add: 3\n",
        );
        assert!(
            diags.is_empty(),
            "complex receivers should not be flagged, got: {diags:?}"
        );
    }

    #[test]
    fn cascade_in_block_body_flagged() {
        let diags = lint(
            "Object subclass: Foo\n  run: arr =>\n    [:x | arr add: 1. arr add: 2. arr add: 3]\n",
        );
        assert_eq!(
            diags.len(),
            1,
            "consecutive sends in block body should be flagged, got: {diags:?}"
        );
    }

    #[test]
    fn mixed_selector_types_flagged() {
        // Unary + keyword sends to the same receiver are still a cascade candidate.
        let diags = lint(
            "Object subclass: Foo\n  run: arr =>\n    arr add: 1\n    arr sort\n    arr add: 2\n",
        );
        assert_eq!(
            diags.len(),
            1,
            "mixed selector types should still be flagged, got: {diags:?}"
        );
    }

    #[test]
    fn cast_send_breaks_run() {
        // Cast sends (`!`) cannot appear in a cascade, so they break the run.
        let diags = lint(
            "Object subclass: Foo\n  run: arr =>\n    arr add: 1\n    arr fire!\n    arr add: 2\n",
        );
        assert!(
            diags.is_empty(),
            "cast send should break the run, got: {diags:?}"
        );
    }

    #[test]
    fn expect_directive_breaks_run() {
        // `@expect` directives are separate expression nodes that break runs.
        // This is correct: an @expect-annotated send has different semantics.
        let diags = lint(
            "Object subclass: Foo\n  run: arr =>\n    arr add: 1\n    @expect dnu\n    arr add: 2\n    arr add: 3\n",
        );
        assert!(
            diags.is_empty(),
            "@expect should break the run, got: {diags:?}"
        );
    }

    #[test]
    fn test_case_subclass_not_flagged() {
        // TestCase subclasses have many consecutive sends to actors for setup —
        // these should not trigger the cascade lint.
        let diags = lint(
            "TestCase subclass: MyTest\n  testSomething =>\n    actor setX: 1\n    actor setY: 2\n    actor start\n",
        );
        assert!(
            diags.is_empty(),
            "TestCase methods should NOT be flagged, got: {diags:?}"
        );
    }

    #[test]
    fn a_test_case_of_another_package_is_not_the_stdlibs() {
        let diags = lint(
            "json@TestCase subclass: MyTest\n  testSomething =>\n    actor setX: 1\n    actor setY: 2\n    actor start\n",
        );
        assert_eq!(diags.len(), 1, "got: {diags:?}");
    }

    const THREE_SENDS: &str =
        "  testSomething =>\n    actor setX: 1\n    actor setY: 2\n    actor start\n";

    #[test]
    fn a_deeper_test_case_subclass_not_flagged() {
        // BT-7284: inheriting from `TestCase` through a class in between is
        // still a test case.
        let diags = lint(&format!(
            "TestCase subclass: MyCase\n\nMyCase subclass: BTest\n{THREE_SENDS}"
        ));
        assert!(diags.is_empty(), "got: {diags:?}");
    }

    /// `source` linted with `other_file`'s classes injected the way
    /// `analyse_full` injects out-of-file classes (`add_from_beam_meta`),
    /// those classes held by `package`, filtered to this pass's diagnostics.
    fn lint_with_other_file(
        source: &str,
        other_file: &str,
        package: Option<&str>,
    ) -> Vec<beamtalk_core::source_analysis::Diagnostic> {
        use beamtalk_core::semantic_analysis::{ClassHierarchy, infer_types};
        let (other, other_diags) = parse(lex_with_eof(other_file));
        assert!(other_diags.is_empty(), "{other_diags:?}");
        let (module, parse_diags) = parse(lex_with_eof(source));
        assert!(parse_diags.is_empty(), "{parse_diags:?}");
        let mut hierarchy = crate::module_hierarchy_for_test(&module);
        let mut infos = ClassHierarchy::extract_class_infos(&other);
        for info in &mut infos {
            info.package = package.map(Into::into);
        }
        hierarchy.add_from_beam_meta(infos);
        let type_map = infer_types(&module, &hierarchy, None);
        crate::run_lint_passes_with_hierarchy(&module, &hierarchy, &type_map)
            .into_iter()
            .filter(|d| {
                d.message
                    .contains("consecutive messages; consider using a cascade")
            })
            .collect()
    }

    #[test]
    fn a_test_case_subclass_whose_parent_is_in_another_file_not_flagged() {
        let source = format!("MyCase subclass: BTest\n{THREE_SENDS}");
        // Without the other file `MyCase` is unknown, so the lint fires.
        assert_eq!(lint(&source).len(), 1);
        let diags = lint_with_other_file(&source, "TestCase subclass: MyCase\n", None);
        assert!(diags.is_empty(), "got: {diags:?}");
    }

    #[test]
    fn a_test_case_subclass_through_a_dependency_class_not_flagged() {
        let source = format!("MyCase subclass: BTest\n{THREE_SENDS}");
        let diags = lint_with_other_file(&source, "TestCase subclass: MyCase\n", Some("testkit"));
        assert!(diags.is_empty(), "got: {diags:?}");
    }

    #[test]
    fn a_subclass_of_stdlib_at_test_case_not_flagged() {
        let diags = lint(&format!("stdlib@TestCase subclass: T\n{THREE_SENDS}"));
        assert!(diags.is_empty(), "got: {diags:?}");
    }

    #[test]
    fn a_subclass_of_an_ordinary_class_still_flagged() {
        let diags = lint(&format!(
            "Object subclass: Base\n\nBase subclass: Sub\n{THREE_SENDS}"
        ));
        assert_eq!(diags.len(), 1, "got: {diags:?}");
    }

    #[test]
    fn a_user_class_named_test_case_is_matched_by_name() {
        // Like every other `TestCase` exemption (`is_testcase_subclass`), the
        // lint matches by name, so a user's own `TestCase` is exempt too.
        let diags = lint(&format!(
            "Object subclass: TestCase\n\nTestCase subclass: Mine\n{THREE_SENDS}"
        ));
        assert!(diags.is_empty(), "got: {diags:?}");
    }

    #[test]
    fn class_method_body_flagged() {
        let diags = lint(
            "Object subclass: Foo\n  class\n  setup: arr =>\n    arr add: 1\n    arr add: 2\n    arr add: 3\n",
        );
        assert_eq!(
            diags.len(),
            1,
            "class method body should be checked, got: {diags:?}"
        );
    }

    #[test]
    fn value_run_that_would_drop_updates_not_flagged() {
        // BT-4512 (ADR 0145 § 3): as a cascade, `p withX: 1; withY: 2;
        // withZ: 3` would draw `cascade-drops-update`, so the lint must not
        // suggest it.
        let diags = lint(
            "Value subclass: Point\n  field: x :: Integer = 0\n  field: y :: Integer = 0\n  field: z :: Integer = 0\n\nObject subclass: Foo\n  run: p :: Point =>\n    p withX: 1\n    p withY: 2\n    p withZ: 3\n",
        );
        assert!(
            diags.is_empty(),
            "a run the cascade-drops-update warning would flag should NOT be suggested, got: {diags:?}"
        );
    }

    #[test]
    fn dictionary_run_that_would_drop_updates_not_flagged() {
        let diags = lint(
            "Object subclass: Foo\n  run: d :: Dictionary =>\n    d at: #a put: 1\n    d at: #b put: 2\n    d at: #c put: 3\n",
        );
        assert!(diags.is_empty(), "got: {diags:?}");
    }

    #[test]
    fn value_run_answering_other_types_still_flagged() {
        // Sends that do not answer an updated copy (`printString`, `x`) cascade
        // safely, so the suggestion stands.
        let diags = lint(
            "Value subclass: Point\n  field: x :: Integer = 0\n\nObject subclass: Foo\n  run: p :: Point =>\n    p printString\n    p x\n    p withX: 3\n",
        );
        assert_eq!(diags.len(), 1, "got: {diags:?}");
    }
}
