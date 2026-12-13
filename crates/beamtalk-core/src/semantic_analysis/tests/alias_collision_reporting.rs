// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! A package's pre-loaded alias collisions are reported once, against the file
//! that declares the colliding alias, instead of being rediscovered in every
//! file's analysis (BT-6135).

use super::*;
use crate::semantic_analysis::PackageContext;

/// `src`'s aliases, declared in `file` of package `app`.
fn aliases_in(file: &str, src: &str) -> Vec<AliasInfo> {
    AliasRegistry::extract_package_alias_infos(&parse_bt(src), Some("app"), Some(file))
}

/// A package where `a.bt` and `b.bt` declare `Shared` differently and `c.bt`
/// declares an alias named like the class `Widget`.
fn package() -> PackageContext {
    let mut all = aliases_in("src/a.bt", "type Shared = Integer\n");
    all.extend(aliases_in("src/b.bt", "type Shared = String\n"));
    all.extend(aliases_in("src/c.bt", "type Widget = Integer\n"));
    PackageContext::new()
        .with_classes(declared_by("app", "Object subclass: Widget\n  go => 1\n"))
        .with_aliases(all)
}

fn analyse_plain_file(package: &PackageContext) -> Vec<crate::source_analysis::Diagnostic> {
    let ctx = AnalysisContext::default()
        .with_package(package)
        .with_current_package("app")
        .excluding_own_classes();
    analyse_full(&parse_bt("Object subclass: Widget\n  go => 1\n"), ctx)
        .diagnostics
        .clone()
}

fn collisions_in(diagnostics: &[crate::source_analysis::Diagnostic]) -> usize {
    diagnostics
        .iter()
        .filter(|d| {
            d.subject == Some(crate::source_analysis::DiagnosticSubject::PreLoadedAliasCollision)
        })
        .count()
}

/// Each collision comes back once, attributed to the file of the alias that
/// collides — the second `Shared` and the alias named like a class.
#[test]
fn alias_collisions_are_attributed_to_the_declaring_file() {
    let collisions = package().alias_collisions(Some("app"));
    let found: Vec<_> = collisions
        .iter()
        .map(|c| (c.file.as_deref(), c.diagnostic.message.as_str()))
        .collect();
    assert_eq!(collisions.len(), 2, "{found:?}");
    assert!(
        found
            .iter()
            .any(|(file, m)| *file == Some("src/b.bt") && m.contains("`Shared` collides")),
        "{found:?}"
    );
    assert!(
        found
            .iter()
            .any(|(file, m)| *file == Some("src/c.bt") && m.contains("`Widget`")),
        "{found:?}"
    );
}

/// The collisions are found once for the package, however often they are asked for.
#[test]
fn alias_collisions_are_found_once_per_package() {
    let package = package();
    let first = package.alias_collisions(Some("app"));
    let second = package.alias_collisions(Some("app"));
    assert_eq!(first, second);
    let seeding = package.alias_seeding(Some("app"), || panic!("the collisions were found again"));
    assert_eq!(seeding.collisions, first);
}

/// A caller that does not report the collisions itself keeps seeing them in
/// every file, as before; one that does, sees none in any file.
#[test]
fn a_file_repeats_the_collisions_only_when_the_caller_does_not_report_them() {
    assert_eq!(
        collisions_in(&analyse_plain_file(&package())),
        2,
        "default: each file still reports them"
    );
    let reported_by_caller = package().with_alias_collisions_reported_by_caller();
    assert_eq!(
        collisions_in(&analyse_plain_file(&reported_by_caller)),
        0,
        "the caller reports them once: no file does"
    );
    // The package-level report is the same either way.
    assert_eq!(
        reported_by_caller.alias_collisions(Some("app")),
        package().alias_collisions(Some("app"))
    );
}

/// The same holds for a file that seeds for itself because it declares an alias.
#[test]
fn a_file_with_its_own_alias_leaves_out_the_reported_collisions_too() {
    let analyse = |package: &PackageContext| {
        let ctx = AnalysisContext::default()
            .with_package(package)
            .with_current_package("app")
            .excluding_own_classes();
        analyse_full(
            &parse_bt("Object subclass: Widget\n  go => 1\n\ntype Mine = Integer\n"),
            ctx,
        )
        .diagnostics
        .clone()
    };
    assert_eq!(collisions_in(&analyse(&package())), 2);
    assert_eq!(
        collisions_in(&analyse(
            &package().with_alias_collisions_reported_by_caller()
        )),
        0
    );
}

/// The declaring file of an alias named like a class: the clash is reported
/// once, by the package, not also by the file's own registration of the alias
/// ("already defined as a class").
#[test]
fn the_declaring_file_does_not_repeat_a_class_clash_the_package_reports() {
    let declaring = |package: &PackageContext| {
        let ctx = AnalysisContext::default()
            .with_package(package)
            .with_current_package("app")
            .excluding_own_classes();
        let diagnostics = analyse_full(&parse_bt("type Widget = Integer\n"), ctx)
            .diagnostics
            .clone();
        diagnostics
            .iter()
            .filter(|d| d.message.contains("Widget"))
            .count()
    };
    // Without the opt-in the file still reports it itself, as before.
    assert_eq!(declaring(&package()), 1);
    // With it, the file leaves it to the package's single report.
    let reported = package().with_alias_collisions_reported_by_caller();
    assert_eq!(declaring(&reported), 0);
    let package_level: Vec<_> = reported
        .alias_collisions(Some("app"))
        .into_iter()
        .filter(|c| c.alias == "Widget")
        .collect();
    assert_eq!(package_level.len(), 1);
}
