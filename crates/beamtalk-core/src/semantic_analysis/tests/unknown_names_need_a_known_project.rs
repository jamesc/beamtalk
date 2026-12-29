// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6982: a package with no other class still knows its names, so an unknown
//! one is reported; a file analysed without its project, or with a part of it
//! missing (BT-7014), stays silent.

use super::*;
use crate::semantic_analysis::PackageContext;
use crate::semantic_analysis::class_hierarchy::ClassHierarchy;

/// Each way of naming a class, with the name `Gone`.
const USES: [(&str, &str); 4] = [
    ("send", "Object subclass: A\n  go => Gone new\n"),
    (
        "comparison",
        "Object subclass: A\n  go: x => x class == Gone\n",
    ),
    ("annotation", "Object subclass: A\n  go: x :: Gone => x\n"),
    (
        "type pattern",
        "Object subclass: A\n  go: x => x match: [y :: Gone -> y; _ -> nil]\n",
    ),
];

fn parsed(src: &str) -> Module {
    let (module, diagnostics) =
        crate::source_analysis::parse(crate::source_analysis::lex_with_eof(src));
    assert!(diagnostics.is_empty(), "{src}: {diagnostics:?}");
    module
}

/// The diagnostics about `Gone` when `src` is analysed beside `other_files`.
fn about_gone(src: &str, other_files: &[&str], knowledge_scope: KnowledgeScope) -> Vec<String> {
    let others = other_files
        .iter()
        .flat_map(|file| ClassHierarchy::extract_class_infos(&parsed(file)));
    let package = PackageContext::new().with_classes(others.collect());
    let context = AnalysisContext {
        knowledge_scope,
        ..AnalysisContext::default()
    };
    analyse_full(&parsed(src), context.with_package(&package))
        .diagnostics
        .iter()
        .filter(|d| (d.message.contains("called Gone.") || d.message.contains("`Gone`")))
        .map(|d| d.message.to_string())
        .collect()
}

#[test]
fn a_whole_project_with_one_class_reports_an_unknown_one() {
    for (use_kind, src) in USES {
        let found = about_gone(src, &[], KnowledgeScope::ProjectComplete);
        assert_eq!(found.len(), 1, "{use_kind}: {found:?}");
    }
}

#[test]
fn a_file_without_its_project_reports_nothing() {
    for (use_kind, src) in USES {
        let found = about_gone(src, &[], KnowledgeScope::ModuleOnly);
        assert!(found.is_empty(), "{use_kind}: {found:?}");
    }
}

/// BT-7014: `Gone` may be in the part that is missing, whatever else is in view.
#[test]
fn a_project_with_a_missing_part_reports_nothing() {
    for (use_kind, src) in USES {
        for others in [&[][..], &["Object subclass: B\n"]] {
            let found = about_gone(src, others, KnowledgeScope::Incomplete);
            assert!(found.is_empty(), "{use_kind}, {others:?}: {found:?}");
        }
    }
}

/// BT-7014: a project that loads file by file knows a name before its class.
#[test]
fn a_declared_name_without_its_class_is_not_unknown() {
    let names = std::iter::once("Gone".into()).collect();
    let package = PackageContext::new().with_declared_names(std::sync::Arc::new(names));
    for (use_kind, src) in USES {
        let context = AnalysisContext {
            knowledge_scope: KnowledgeScope::ProjectComplete,
            ..AnalysisContext::default()
        };
        let analysed = analyse_full(&parsed(src), context.with_package(&package));
        let found = &analysed.result.diagnostics;
        assert!(
            !found
                .iter()
                .any(|d| (d.message.contains("called Gone.") || d.message.contains("`Gone`"))),
            "{use_kind}: {found:?}"
        );
    }
}

/// At the prompt the compiler port does not claim the whole project, but the workspace's
/// live classes reach past the module.
#[test]
fn other_classes_in_view_report_an_unknown_one() {
    for (use_kind, src) in USES {
        let found = about_gone(src, &["Object subclass: B\n"], KnowledgeScope::ModuleOnly);
        assert_eq!(found.len(), 1, "{use_kind}: {found:?}");
    }
}

#[test]
fn a_whole_project_with_one_class_accepts_the_names_it_has() {
    let src = "Value subclass: A\n  go: x :: A => (x class == A) and: [A new class == Integer]\n";
    let context = AnalysisContext {
        knowledge_scope: KnowledgeScope::ProjectComplete,
        ..AnalysisContext::default()
    };
    let analysed = analyse_full(&parsed(src), context);
    let diagnostics = &analysed.result.diagnostics;
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
}
