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

fn aliases_of(package: &str, file: &str, src: &str) -> Vec<AliasInfo> {
    AliasRegistry::extract_package_alias_infos(&parse_bt(src), Some(package), Some(file))
}

/// A project alias that clashes with a dependency's or the stdlib's is
/// reported on the project's own declaration, naming the other file — in
/// whichever order the two are seeded. The other file is never blamed.
#[test]
fn a_clash_with_a_dependency_or_stdlib_alias_is_reported_on_the_project_alias() {
    for (other_package, other_file) in [("dep", "deps/dep/src/b.bt"), ("stdlib", "stdlib/src/s.bt")]
    {
        let own = aliases_of("app", "src/a.bt", "type Shared = Integer\n");
        let other = aliases_of(other_package, other_file, "type Shared = String\n");
        for order in [
            [own.clone(), other.clone()].concat(),
            [other.clone(), own.clone()].concat(),
        ] {
            let collisions = PackageContext::new()
                .with_aliases(order)
                .alias_collisions(Some("app"));
            assert_eq!(collisions.len(), 1, "{other_package}: {collisions:?}");
            let collision = &collisions[0];
            assert_eq!(
                collision.file.as_deref(),
                Some("src/a.bt"),
                "{other_package}"
            );
            assert!(
                collision.diagnostic.message.contains(other_file),
                "names the other file: {}",
                collision.diagnostic.message
            );
            assert_eq!(collision.diagnostic.span, own[0].span);
        }
    }
}

/// Two project files still report the clash on the declaring (second) file.
#[test]
fn a_clash_between_two_project_files_stays_on_the_declaring_file() {
    let mut all = aliases_of("app", "src/a.bt", "type Shared = Integer\n");
    all.extend(aliases_of("app", "src/b.bt", "type Shared = String\n"));
    let collisions = PackageContext::new()
        .with_aliases(all)
        .alias_collisions(Some("app"));
    assert_eq!(collisions.len(), 1);
    assert_eq!(collisions[0].file.as_deref(), Some("src/b.bt"));
}

/// A session alias has no file, so its clash with a typed class has no span in
/// the text to use either: it is marked at the typed name, with or without a
/// workspace.
#[test]
fn a_session_alias_clash_is_marked_at_the_typed_class_name() {
    let session = AliasRegistry::extract_alias_infos(&parse_bt("\n\ntype Widget = Integer\n"));
    let package = PackageContext::new().with_aliases(session);
    let module = parse_bt("Object subclass: Widget\n  go => 1\n");
    let typed = module.classes[0].name.span;
    for package in [
        package.clone().with_alias_problems_left_to_the_build(),
        package,
    ] {
        let ctx = AnalysisContext::default().with_package(&package);
        let diagnostics = analyse_full(&module, ctx).diagnostics.clone();
        assert!(
            diagnostics
                .iter()
                .any(|d| d.message.contains("`Widget`") && d.span == typed),
            "{diagnostics:?}"
        );
    }
}

/// How often `diagnostics` reports a recursive alias.
fn cycles_in(diagnostics: &[crate::source_analysis::Diagnostic]) -> usize {
    diagnostics
        .iter()
        .filter(|d| d.message.contains("type alias cycle"))
        .count()
}

/// The diagnostics of `src`, a file of package `app` that declares no class.
fn analyse_in(package: &PackageContext, src: &str) -> Vec<crate::source_analysis::Diagnostic> {
    let ctx = AnalysisContext::default()
        .with_package(package)
        .with_current_package("app")
        .excluding_own_classes();
    analyse_full(&parse_bt(src), ctx).diagnostics.clone()
}

/// BT-7404: a cycle is a fact about the package too. It is reported once, at
/// the declaration it starts from, and by no file: not by one that declares
/// nothing, not by one with an alias of its own, not by the declaring one.
#[test]
fn a_cycle_is_reported_once_at_its_declaration() {
    for (files, declared_in, message) in [
        (
            vec![("src/a.bt", "\n\ntype Loop = Loop | Integer\n")],
            "src/a.bt",
            "`Loop` \u{2192} `Loop`",
        ),
        // Among two files: at the first alias of the cycle, wherever that is.
        (
            vec![
                ("src/a.bt", "type Bc = Ab | Nil\n"),
                ("src/b.bt", "\n\ntype Ab = Bc | Integer\n"),
            ],
            "src/b.bt",
            "`Ab` \u{2192} `Bc` \u{2192} `Ab`",
        ),
    ] {
        let mut aliases = Vec::new();
        for (file, src) in &files {
            aliases.extend(aliases_in(file, src));
        }
        let default = PackageContext::new().with_aliases(aliases);
        assert_eq!(
            cycles_in(&analyse_in(&default, "1 + 1\n")),
            1,
            "a caller that does not report it itself still sees it"
        );

        let package = default.with_alias_collisions_reported_by_caller();
        let reported = package.alias_collisions(Some("app"));
        assert_eq!(reported.len(), 1, "{reported:?}");
        assert_eq!(reported[0].file.as_deref(), Some(declared_in));
        assert!(
            reported[0].diagnostic.message.contains(message),
            "{reported:?}"
        );
        let (_, declaring) = files.iter().find(|(file, _)| *file == declared_in).unwrap();
        assert_eq!(
            reported[0].diagnostic.span.start() as usize,
            declaring.find("type ").unwrap(),
            "the span lies in the declaring file"
        );

        for src in ["1 + 1\n", "type Mine = Integer\n"]
            .into_iter()
            .chain(files.iter().map(|(_, src)| *src))
        {
            assert_eq!(cycles_in(&analyse_in(&package, src)), 0, "{src}");
        }
    }
}

/// A cycle the caller's package does not have (the text under analysis closes
/// it) is still reported by the file: nothing else would.
#[test]
fn a_cycle_the_package_does_not_have_is_reported_by_the_file() {
    let package = PackageContext::new()
        .with_aliases(aliases_in("src/a.bt", "type Bc = Ab | Nil\n"))
        .with_alias_collisions_reported_by_caller();
    assert_eq!(package.alias_collisions(Some("app")), Vec::new());
    assert_eq!(
        cycles_in(&analyse_in(&package, "type Ab = Bc | Integer\n")),
        1
    );
}
