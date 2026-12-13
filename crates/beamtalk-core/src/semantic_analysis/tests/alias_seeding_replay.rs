// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The package's alias seeding is found once and replayed into each file whose
//! own declarations cannot change it (BT-6044). Replaying must be
//! indistinguishable from seeding per file: the same diagnostics, the same
//! registry, and the same consulted surface (which the incremental build keys on).

use super::*;
use crate::semantic_analysis::consulted::ConsultedScope;
use crate::semantic_analysis::protocol_registry::ProtocolRegistry;
use crate::semantic_analysis::{PackageContext, without_alias_seeding_replay};

fn aliases(package: &str, src: &str) -> Vec<AliasInfo> {
    AliasRegistry::extract_package_alias_infos(&parse_bt(src), Some(package))
}

/// A package whose aliases collide with a class, a protocol and each other, with
/// a cycle, an internal alias of a dependency, and a stdlib alias's name.
fn package() -> PackageContext {
    let mut classes = declared_by("app", "Object subclass: Widget\n  go => 1\n");
    classes.extend(declared_by("app", "Object subclass: Alpha\n  go => 1\n"));
    classes.extend(declared_by("app", "Object subclass: Gamma\n  go => 1\n"));
    let mut aliases_all = aliases(
        "app",
        "type Foo = Integer | String\n\
         type Cyc1 = Cyc2\n\
         type Cyc2 = Cyc1\n\
         type Widget = Integer\n\
         type Wired = Integer\n\
         type Timeout = Integer\n\
         internal type Hidden = Integer\n",
    );
    aliases_all.extend(aliases("app", "type Foo = Float | String\n"));
    aliases_all.extend(aliases(
        "dep",
        "internal type DepHidden = String\ntype DepPublic = String\n",
    ));
    let protocols = ProtocolRegistry::extract_protocol_infos(&parse_bt(
        "Protocol define: Wired\n  class label -> String\n",
    ));
    PackageContext::new()
        .with_classes(classes)
        .with_protocols(protocols)
        .with_aliases(aliases_all)
}

/// What analysing `src` against `package` yields, as a comparable value.
fn outcome(
    package: &PackageContext,
    src: &str,
    current_package: Option<&str>,
) -> (String, AliasRegistry, consulted::ConsultedSurface) {
    let scope = ConsultedScope::begin();
    let mut ctx = AnalysisContext::default()
        .with_package(package)
        .excluding_own_classes();
    if let Some(name) = current_package {
        ctx = ctx.with_current_package(name);
    }
    let analysed = analyse_full(&parse_bt(src), ctx);
    let surface = scope.finish();
    let diagnostics = format!("{:#?}", analysed.diagnostics);
    (diagnostics, analysed.alias_registry.clone(), surface)
}

const FILES: &[(&str, &str)] = &[
    // Eligible: its classes are the package's, it declares no alias or protocol.
    (
        "a class of the package",
        "Object subclass: Gamma\n  go => 1\n",
    ),
    ("no declarations", "Value subclass: Gamma\n  go => 1\n"),
    ("an empty file", ""),
    // Not eligible: each seeds for itself.
    (
        "a class the package lacks",
        "Object subclass: Delta\n  go => 1\n",
    ),
    (
        "an alias of its own",
        "Object subclass: Alpha\n  go => 1\n\ntype Foo = Integer\n",
    ),
    (
        "an alias named like a collision",
        "Object subclass: Alpha\n  go => 1\n\ntype Widget = Integer\n",
    ),
    (
        "a cycle member of its own",
        "Object subclass: Alpha\n  go => 1\n\ntype Cyc1 = Integer\n",
    ),
    (
        "a protocol of its own",
        "Protocol define: Wired\n  class label -> String\n",
    ),
];

#[test]
fn replaying_the_packages_alias_seeding_is_the_same_as_seeding_per_file() {
    for current_package in [Some("app"), Some("dep"), None] {
        for (what, src) in FILES {
            let pkg = package();
            let replayed = outcome(&pkg, src, current_package);
            let per_file =
                without_alias_seeding_replay(|| outcome(&package(), src, current_package));
            assert_eq!(
                replayed.0, per_file.0,
                "diagnostics differ: {what}, package {current_package:?}"
            );
            assert_eq!(
                replayed.1, per_file.1,
                "alias registry differs: {what}, package {current_package:?}"
            );
            assert_eq!(
                replayed.2, per_file.2,
                "consulted surface differs: {what}, package {current_package:?}"
            );
        }
    }
}

/// The collisions are found once for the package: after one file has been
/// analysed, asking for the seeding again must not build it.
#[test]
fn the_packages_alias_seeding_is_built_once() {
    let pkg = package();
    for src in ["Object subclass: Gamma\n  go => 1\n", ""] {
        let _ = outcome(&pkg, src, Some("app"));
    }
    let seeding = pkg.alias_seeding(Some("app"), || {
        panic!("the seeding was built again for a second file")
    });
    // The collisions the files replayed are the ones it holds.
    assert!(
        seeding
            .diagnostics
            .iter()
            .any(|d| d.message.contains("`Foo` collides")),
        "{:?}",
        seeding.diagnostics
    );
}

/// A change to the package drops what was found about it.
#[test]
fn changing_the_package_drops_its_alias_seeding() {
    let pkg = package();
    let _ = outcome(&pkg, "", Some("app"));
    let pkg = pkg.with_aliases(aliases("app", "type Solo = Integer\n"));
    let seeding = pkg.alias_seeding(Some("app"), || {
        crate::semantic_analysis::package_context::AliasSeeding {
            registry: AliasRegistry::new(),
            diagnostics: Vec::new(),
            scanned: false,
            consulted_names: Vec::new(),
        }
    });
    assert!(seeding.diagnostics.is_empty(), "stale seeding was reused");
}
