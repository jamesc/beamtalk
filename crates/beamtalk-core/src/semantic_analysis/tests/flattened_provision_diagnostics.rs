// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0127 §3 ("Source locations", "Name resolution") / BT-3663:
//! diagnostics raised inside a flattened trait provision are attributed to
//! the protocol, reported once across its users, and the provision's free
//! class names resolve in the protocol's package.

use super::*;
use crate::ast::ProtocolDefinition;
use crate::source_analysis::{Diagnostic, merge_provision_diagnostics};
use crate::test_helpers::test_support::parse_clean;

fn protocol_defs(source: &str) -> Vec<ProtocolDefinition> {
    parse_clean(source).protocols
}

/// A provision with a type error in its body: `Integer` has no `bogus`.
const BAD_TRAIT: &str = "Protocol define: Broken
  name -> String

  probe -> Integer => 3 bogus
";

fn analyse_user(user: &str, defs: &[ProtocolDefinition]) -> Vec<Diagnostic> {
    let module = parse_clean(user);
    let package = crate::semantic_analysis::PackageContext::new().with_protocol_defs(defs.to_vec());
    analyse_full(&module, AnalysisContext::default().with_package(&package))
        .result
        .diagnostics
}

fn provision_diagnostics(diagnostics: Vec<Diagnostic>) -> Vec<Diagnostic> {
    diagnostics
        .into_iter()
        .filter(|d| d.provision.is_some())
        .collect()
}

#[test]
fn provision_type_error_is_tagged_with_its_protocol_and_user() {
    let defs = protocol_defs(BAD_TRAIT);
    let diagnostics = analyse_user(
        "Object subclass: Alpha\n  uses: Broken\n  name -> String => \"a\"\n",
        &defs,
    );
    let tagged = provision_diagnostics(diagnostics);
    assert_eq!(tagged.len(), 1, "{tagged:?}");
    let origin = tagged[0].provision.as_ref().unwrap();
    assert_eq!(origin.protocol.as_str(), "Broken");
    assert_eq!(origin.users, vec![ecow::EcoString::from("Alpha")]);
    assert!(
        tagged[0]
            .notes
            .iter()
            .any(|n| n.message == "while flattening into Alpha"),
        "{:?}",
        tagged[0].notes
    );
}

#[test]
fn provision_type_error_shared_by_two_users_is_reported_once() {
    let defs = protocol_defs(BAD_TRAIT);
    let mut all = Vec::new();
    for user in ["Alpha", "Beta"] {
        all.extend(analyse_user(
            &format!("Object subclass: {user}\n  uses: Broken\n  name -> String => \"x\"\n"),
            &defs,
        ));
    }
    assert_eq!(provision_diagnostics(all.clone()).len(), 2);

    let merged = merge_provision_diagnostics(all);
    let tagged = provision_diagnostics(merged);
    assert_eq!(tagged.len(), 1, "{tagged:?}");
    assert_eq!(
        tagged[0].provision.as_ref().unwrap().users,
        vec![
            ecow::EcoString::from("Alpha"),
            ecow::EcoString::from("Beta")
        ]
    );
    let flattening_notes: Vec<_> = tagged[0]
        .notes
        .iter()
        .filter(|n| n.message.starts_with("while flattening into"))
        .collect();
    assert_eq!(flattening_notes.len(), 1, "{:?}", tagged[0].notes);
    assert_eq!(
        flattening_notes[0].message,
        "while flattening into Alpha, Beta"
    );
}

#[test]
fn a_users_own_diagnostic_is_not_tagged() {
    let defs = protocol_defs(BAD_TRAIT);
    let diagnostics = analyse_user(
        "Object subclass: Alpha\n  uses: Broken\n  name -> String => 3 bogus\n",
        &defs,
    );
    let (tagged, own): (Vec<_>, Vec<_>) =
        diagnostics.into_iter().partition(|d| d.provision.is_some());
    assert_eq!(tagged.len(), 1, "{tagged:?}");
    assert!(
        own.iter().any(|d| d.message.contains("bogus")),
        "the user's own type error stays untagged: {own:?}"
    );
}

// ── Name resolution in the protocol's package (ADR 0127 §3) ──────────────

use crate::semantic_analysis::class_hierarchy::ClassInfo;
use crate::semantic_analysis::{ClassHierarchy, ProtocolSource, ProtocolSourceMap};

/// Class infos of a source file, stamped as belonging to `package`.
fn package_classes(source: &str, package: &str) -> Vec<ClassInfo> {
    let mut infos = ClassHierarchy::extract_class_infos(&parse_clean(source));
    ClassHierarchy::stamp_package_on_infos(&mut infos, package);
    infos
}

fn sources_in_package(protocols: &[&str], package: &str) -> ProtocolSourceMap {
    protocols
        .iter()
        .map(|name| {
            (
                ecow::EcoString::from(*name),
                ProtocolSource {
                    path: Some(format!("{package}/{name}.bt").into()),
                    text: "".into(),
                    package: Some(package.into()),
                },
            )
        })
        .collect()
}

/// Analyses `user` (package `app`) against protocol definitions and the
/// given pre-loaded classes; `sources` carries the protocols' package identity.
fn analyse_in_app(
    user: &str,
    defs: &[ProtocolDefinition],
    classes: Vec<ClassInfo>,
    sources: ProtocolSourceMap,
) -> Vec<Diagnostic> {
    let module = parse_clean(user);
    let options = crate::CompilerOptions {
        current_package: Some("app".into()),
        ..Default::default()
    };
    let package = crate::semantic_analysis::PackageContext::new()
        .with_classes(classes)
        .with_protocol_defs(defs.to_vec())
        .with_protocol_sources(sources);
    analyse_full(
        &module,
        AnalysisContext::default()
            .with_options(&options)
            .with_package(&package),
    )
    .result
    .diagnostics
}

const JSON_PARSER: &str = "Object subclass: Parser
  class parse: text :: String -> Integer => 42
";

const RUNS_TRAIT: &str = "Protocol define: Runs
  run: text :: String -> Integer => Parser parse: text
";

/// The user's package defines its own `Parser` — without `parse:`.
const APP_USER: &str = "Object subclass: Parser
  size -> Integer => 0

Object subclass: Job
  uses: Runs
";

#[test]
fn same_named_user_class_captures_a_provision_reference_without_package_identity() {
    // Control: with no package identity for the protocol, `Parser` in the
    // provision resolves to the user's `Parser` (today's behaviour), which
    // has no class-side `parse:`.
    let diagnostics = analyse_in_app(
        APP_USER,
        &protocol_defs(RUNS_TRAIT),
        package_classes(JSON_PARSER, "json"),
        ProtocolSourceMap::new(),
    );
    assert!(
        diagnostics.iter().any(|d| d.message.contains("parse:")),
        "expected the capture to surface as a `parse:` diagnostic: {diagnostics:?}"
    );
}

#[test]
fn same_named_user_class_does_not_capture_a_provision_reference() {
    let diagnostics = analyse_in_app(
        APP_USER,
        &protocol_defs(RUNS_TRAIT),
        package_classes(JSON_PARSER, "json"),
        sources_in_package(&["Runs"], "json"),
    );
    assert!(
        !diagnostics.iter().any(|d| d.message.contains("parse:")),
        "the provision's `Parser` is json's, not the user's: {diagnostics:?}"
    );
}

fn resolved_receiver_package(package_of_protocol: &str) -> Option<String> {
    let mut protocols: crate::semantic_analysis::trait_expansion::ProtocolDefMap =
        protocol_defs(RUNS_TRAIT)
            .into_iter()
            .map(|p| (p.name.name.clone(), std::sync::Arc::new(p)))
            .collect();
    crate::semantic_analysis::trait_expansion::resolve_provision_names(
        &mut protocols,
        &sources_in_package(&["Runs"], package_of_protocol),
        &package_classes(JSON_PARSER, package_of_protocol),
        Some("app"),
    );
    let body = &protocols["Runs"].provided_methods[0].body[0].expression;
    let Expression::MessageSend { receiver, .. } = body else {
        panic!("expected a message send, got {body:?}");
    };
    let Expression::ClassReference { package, .. } = receiver.as_ref() else {
        panic!("expected a class reference receiver, got {receiver:?}");
    };
    package.as_ref().map(|p| p.name.to_string())
}

#[test]
fn provision_reference_is_emitted_package_qualified() {
    assert_eq!(resolved_receiver_package("json").as_deref(), Some("json"));
}

#[test]
fn provision_reference_in_the_users_own_package_is_left_unqualified() {
    assert_eq!(resolved_receiver_package("app"), None);
}

// ── `internal` (ADR 0071) is checked against the protocol's package ──────

const INTERNAL_HELPER: &str = "internal Object subclass: Helper
  help -> Integer => 1
";

const USES_HELPER_TRAIT: &str = "Protocol define: Helps
  assist -> Integer => Helper new help
";

const HELPS_USER: &str = "Object subclass: Job
  uses: Helps
";

#[test]
fn provision_may_use_its_own_packages_internal_class() {
    let diagnostics = analyse_in_app(
        HELPS_USER,
        &protocol_defs(USES_HELPER_TRAIT),
        package_classes(INTERNAL_HELPER, "json"),
        sources_in_package(&["Helps"], "json"),
    );
    assert!(
        !diagnostics
            .iter()
            .any(|d| d.message.contains("internal to package")),
        "json's provision may use json's internal Helper: {diagnostics:?}"
    );

    // Control: without the protocol's package the reference is checked
    // against the user's package and is (falsely) a visibility error.
    let control = analyse_in_app(
        HELPS_USER,
        &protocol_defs(USES_HELPER_TRAIT),
        package_classes(INTERNAL_HELPER, "json"),
        ProtocolSourceMap::new(),
    );
    assert!(
        control
            .iter()
            .any(|d| d.message.contains("internal to package")),
        "{control:?}"
    );
}

#[test]
fn provision_may_not_use_another_packages_internal_class() {
    let diagnostics = analyse_in_app(
        HELPS_USER,
        &protocol_defs(USES_HELPER_TRAIT),
        package_classes(INTERNAL_HELPER, "other"),
        sources_in_package(&["Helps"], "json"),
    );
    let visibility: Vec<_> = diagnostics
        .iter()
        .filter(|d| d.message.contains("internal to package"))
        .collect();
    assert_eq!(visibility.len(), 1, "{diagnostics:?}");
    assert!(
        visibility[0]
            .message
            .contains("cannot be referenced from 'json'"),
        "{}",
        visibility[0].message
    );
    let origin = visibility[0].provision.as_ref().expect("attributed");
    assert_eq!(origin.protocol.as_str(), "Helps");
}

/// Two carried protocols share a name (e.g. project and a dependency): the
/// first wins, consistent with `ProtocolRegistry::add_pre_loaded`.
#[test]
fn same_named_carried_protocols_resolve_first_wins() {
    let mut defs = protocol_defs(BAD_TRAIT);
    defs.extend(protocol_defs(
        "Protocol define: Broken\n  name -> String\n\n  probe -> Integer => 3\n",
    ));
    let tagged = provision_diagnostics(analyse_user(
        "Object subclass: Alpha\n  uses: Broken\n  name -> String => \"a\"\n",
        &defs,
    ));
    assert!(
        !tagged.is_empty(),
        "the first (broken) definition must be the one flattened"
    );
}

// ── A cross-file trait user's provisions are visible to other files ──────
// (BT-3668)

const TAGGED_TRAIT: &str = "Protocol define: Tagged
  tag -> String => \"tag\"
";

const WIDGET: &str = "Object subclass: Widget
  uses: Tagged
";

const WIDGET_CALLER: &str = "Object subclass: Caller
  describe: w :: Widget -> String => w tag
";

fn dnu_diagnostics(widget_infos: Vec<ClassInfo>) -> Vec<Diagnostic> {
    let module = parse_clean(WIDGET_CALLER);
    let package = crate::semantic_analysis::PackageContext::new().with_classes(widget_infos);
    analyse_full(&module, AnalysisContext::default().with_package(&package))
        .result
        .diagnostics
        .into_iter()
        .filter(|d| d.message.contains("does not understand"))
        .collect()
}

fn tagged_defs() -> crate::semantic_analysis::trait_expansion::ProtocolDefMap {
    protocol_defs(TAGGED_TRAIT)
        .into_iter()
        .map(|p| (p.name.name.clone(), std::sync::Arc::new(p)))
        .collect()
}

#[test]
fn unflattened_class_info_of_a_cross_file_trait_user_reports_dnu() {
    // Control: the class's own body alone has no `tag`, which is the gap
    // `extract_flattened_class_infos` closes.
    let infos = ClassHierarchy::extract_class_infos(&parse_clean(WIDGET));
    assert_eq!(dnu_diagnostics(infos).len(), 1);
}

#[test]
fn flattened_class_info_of_a_cross_file_trait_user_has_its_provisions() {
    let infos = crate::semantic_analysis::trait_expansion::extract_flattened_class_infos(
        &parse_clean(WIDGET),
        &tagged_defs(),
        None,
    );
    let tag = infos[0]
        .methods
        .iter()
        .find(|m| m.selector == "tag")
        .expect("`tag` is flattened into Widget's info");
    assert_eq!(tag.defined_in.as_str(), "Widget");
    assert_eq!(tag.origin.as_deref(), Some("Tagged"));
    assert!(dnu_diagnostics(infos).is_empty());
}

#[test]
fn flattened_class_info_keeps_a_class_body_method_over_the_provision() {
    let widget = "Object subclass: Widget\n  uses: Tagged\n  tag -> String => \"own\"\n";
    let infos = crate::semantic_analysis::trait_expansion::extract_flattened_class_infos(
        &parse_clean(widget),
        &tagged_defs(),
        None,
    );
    let tags: Vec<_> = infos[0]
        .methods
        .iter()
        .filter(|m| m.selector == "tag")
        .collect();
    assert_eq!(tags.len(), 1);
    assert_eq!(tags[0].origin, None);
}

// BT-4929: the package-qualifier check walks what the author wrote. A
// provision's body is spliced into every using class by the flattener, but the
// qualifier in it was written once, in the protocol — so it is reported once,
// in the protocol's file, however many classes use the protocol.

const QUALIFIED_TRAIT: &str = "Protocol define: Greets
  name -> String

  greet -> Object => nosuchpkg@Widget new
";

fn unknown_package_errors(diagnostics: &[Diagnostic]) -> Vec<&Diagnostic> {
    diagnostics
        .iter()
        .filter(|d| d.message.contains("Unknown package 'nosuchpkg'"))
        .collect()
}

fn known(packages: &[&str]) -> std::collections::HashSet<String> {
    packages.iter().map(|p| (*p).to_string()).collect()
}

#[test]
fn unknown_qualifier_in_provision_is_reported_once_with_a_user_in_the_same_file() {
    let module = parse_clean(&format!(
        "{QUALIFIED_TRAIT}\nObject subclass: W\n  uses: Greets\n  name -> String => \"w\"\n"
    ));
    let diagnostics = analyse_full(
        &module,
        AnalysisContext::default().with_known_packages(known(&["json"])),
    )
    .result
    .diagnostics;
    let errors = unknown_package_errors(&diagnostics);
    assert_eq!(errors.len(), 1, "{errors:?}");
}

#[test]
fn unknown_qualifier_in_provision_is_reported_once_across_two_users_in_the_same_file() {
    let module = parse_clean(&format!(
        "{QUALIFIED_TRAIT}\n\
         Object subclass: A\n  uses: Greets\n  name -> String => \"a\"\n\n\
         Object subclass: B\n  uses: Greets\n  name -> String => \"b\"\n"
    ));
    let diagnostics = analyse_full(
        &module,
        AnalysisContext::default().with_known_packages(known(&["json"])),
    )
    .result
    .diagnostics;
    let errors = unknown_package_errors(&diagnostics);
    assert_eq!(errors.len(), 1, "{errors:?}");
}

/// The protocol lives in another file: the user's file must not report the
/// protocol's qualifier (its span is an offset into the other file).
#[test]
fn unknown_qualifier_in_a_carried_provision_is_not_reported_against_the_user() {
    let defs = protocol_defs(QUALIFIED_TRAIT);
    let module = parse_clean("Object subclass: W\n  uses: Greets\n  name -> String => \"w\"\n");
    let package = crate::semantic_analysis::PackageContext::new().with_protocol_defs(defs);
    let diagnostics = analyse_full(
        &module,
        AnalysisContext::default()
            .with_package(&package)
            .with_known_packages(known(&["json"])),
    )
    .result
    .diagnostics;
    let errors = unknown_package_errors(&diagnostics);
    assert!(errors.is_empty(), "{errors:?}");
}

/// And the protocol's own file still reports it.
#[test]
fn unknown_qualifier_in_a_provision_is_reported_in_the_protocols_own_file() {
    let module = parse_clean(QUALIFIED_TRAIT);
    let diagnostics = analyse_full(
        &module,
        AnalysisContext::default().with_known_packages(known(&["json"])),
    )
    .result
    .diagnostics;
    let errors = unknown_package_errors(&diagnostics);
    assert_eq!(errors.len(), 1, "{errors:?}");
}

#[test]
fn an_undefined_name_in_a_provision_is_tagged_and_reported_once() {
    let defs = protocol_defs("Protocol define: Broken\n  shout => nowhere\n");
    let mut all = Vec::new();
    for user in ["Alpha", "Beta"] {
        all.extend(analyse_user(
            &format!("Object subclass: {user}\n  uses: Broken\n"),
            &defs,
        ));
    }
    let merged = merge_provision_diagnostics(all);
    let found: Vec<_> = merged
        .iter()
        .filter(|d| d.message.contains("nowhere"))
        .collect();
    assert_eq!(found.len(), 1, "{merged:?}");
    let origin = found[0].provision.as_ref().expect("tagged");
    assert_eq!(origin.protocol.as_str(), "Broken");
    assert_eq!(origin.users.len(), 2);
}

/// Validators know nothing about provisions; their findings are attributed all
/// the same, and the class's own are not.
#[test]
fn a_validator_finding_in_a_provision_is_tagged() {
    let defs =
        protocol_defs("Protocol define: Broken\n  shout =>\n    x := 1\n    x := x\n    x\n");
    let diagnostics = analyse_user(
        "Object subclass: Alpha\n  uses: Broken\n  own =>\n    y := 1\n    y := y\n    y\n",
        &defs,
    );
    let tags: Vec<_> = diagnostics
        .iter()
        .filter(|d| d.message.contains("Redundant assignment"))
        .map(|d| d.provision.as_ref().map(|origin| origin.protocol.as_str()))
        .collect();
    assert_eq!(tags.len(), 2, "{diagnostics:?}");
    assert!(tags.contains(&Some("Broken")), "{diagnostics:?}");
    assert!(tags.contains(&None), "{diagnostics:?}");
}

/// The passes outside the validators attribute what they find too: the sealed
/// override check, the annotation lints and block analysis.
#[test]
fn findings_of_other_passes_in_a_provision_are_tagged() {
    for (provision, needle) in [
        ("greet => 2", "sealed"),
        ("shout =>\n    x :: Integer := 3\n    x", "annotation"),
        (
            "shout =>\n    n := 0\n    #(1) do: [:e | n := n + e]\n    b := [n := 1]\n    b",
            "is assigned in a block",
        ),
    ] {
        let defs = protocol_defs(&format!("Protocol define: Broken\n  {provision}\n"));
        let user = if needle == "sealed" {
            "Object subclass: Base\n  sealed greet => 1\n\nBase subclass: Alpha\n  \
             uses: Broken overriding: #(#greet)\n"
        } else {
            "Object subclass: Alpha\n  uses: Broken\n"
        };
        let diagnostics = analyse_user(user, &defs);
        let found = diagnostics
            .iter()
            .find(|d| d.message.contains(needle))
            .unwrap_or_else(|| panic!("no `{needle}` in {diagnostics:?}"));
        let origin = found.provision.as_ref();
        assert_eq!(
            origin.map(|origin| origin.protocol.as_str()),
            Some("Broken"),
            "{found:?}"
        );
    }
}

/// Two users in one buffer (the editor shows this, though one class per file is
/// the rule) are both named, for a sealed override and for a validator's
/// finding alike.
#[test]
fn two_users_of_a_provision_in_one_file_are_both_named() {
    for (body, needle) in [("greet => 2", "sealed"), ("probe => nope", "nope")] {
        let defs = protocol_defs(&format!(
            "Protocol define: Greets\n  name -> String\n\n  {body}\n"
        ));
        let diagnostics = analyse_user(
            "Object subclass: Base\n  sealed greet => 1\n\n\
             Base subclass: Alpha\n  uses: Greets\n  name -> String => \"a\"\n\n\
             Base subclass: Beta\n  uses: Greets\n  name -> String => \"b\"\n",
            &defs,
        );
        let found: Vec<_> = diagnostics
            .into_iter()
            .filter(|d| d.message.contains(needle))
            .collect();
        assert!(
            found.iter().all(|d| d.provision.is_some()),
            "{body}: {found:?}"
        );
        let mut users: Vec<_> = found
            .iter()
            .flat_map(|d| d.provision.iter().flat_map(|p| p.users.clone()))
            .collect();
        users.sort();
        users.dedup();
        assert_eq!(users.len(), 2, "{body}: {found:?}");
    }
}

/// A sealed override names the users that are at fault, and only those, also
/// when the sealing class is in another file.
#[test]
fn a_sealed_override_names_the_users_at_fault() {
    let defs = protocol_defs("Protocol define: Greets\n  greet => 2\n");
    let users = |names: &str, superclass: &str| {
        format!("{superclass} subclass: {names}\n  uses: Greets\n\n")
    };
    let cases = [
        // Only the second user overrides a sealed method.
        (
            format!(
                "Object subclass: Base\n  sealed greet => 1\n\n{}{}",
                users("Alpha", "Object"),
                users("Beta", "Base")
            ),
            vec!["Beta"],
        ),
        // The users have different sealing ancestors.
        (
            format!(
                "Object subclass: One\n  sealed greet => 1\n\n\
                 Object subclass: Two\n  sealed greet => 1\n\n{}{}",
                users("Alpha", "One"),
                users("Beta", "Two")
            ),
            vec!["Alpha", "Beta"],
        ),
    ];
    for (source, expected) in cases {
        assert_eq!(
            sealed_users(&analyse_user(&source, &defs)),
            expected,
            "{source}"
        );
    }

    let base = parse_clean("Object subclass: Base\n  sealed greet => 1\n");
    let classes = ClassHierarchy::extract_class_infos(&base);
    let package = crate::semantic_analysis::PackageContext::new()
        .with_protocol_defs(defs.clone())
        .with_classes(classes);
    let module = parse_clean(&format!(
        "{}{}",
        users("Alpha", "Object"),
        users("Beta", "Base")
    ));
    let diagnostics = analyse_full(&module, AnalysisContext::default().with_package(&package))
        .result
        .diagnostics;
    assert_eq!(sealed_users(&diagnostics), vec!["Beta"]);
}

/// The users that the sealed-override errors name, sorted; every error names one.
fn sealed_users(diagnostics: &[Diagnostic]) -> Vec<String> {
    let mut users: Vec<String> = diagnostics
        .iter()
        .filter(|d| d.message.contains("sealed method"))
        .flat_map(|d| {
            let origin = d.provision.as_ref().unwrap_or_else(|| panic!("{d:?}"));
            origin.users.iter().map(ToString::to_string)
        })
        .collect();
    users.sort();
    users
}
