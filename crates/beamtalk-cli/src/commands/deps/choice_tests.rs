// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Which versions a graph uses (ADR 0171): the choice over releases held in
//! memory, and the resolver against a local registry of `file://` repositories.

use super::cli::run_update;
use super::fit::{self, Project, Versions};
use super::graph::{Needs, Overridden, Raised};
use super::lockfile::Lockfile;
use super::shelf::{Shelf, dependencies};
use super::update_tests::{Registry, locked_version, project, resolve, set_deps, try_resolve};
use beamtalk_project::dependencies::Overrides;
use camino::Utf8Path;
use std::collections::BTreeMap;
use std::fs;

// ---------------------------------------------------------------------------
// The choice
// ---------------------------------------------------------------------------

/// The versions that a project with `needs` uses, on Beamtalk 0.11.0, or what
/// is in the way.
fn choose(mut shelf: Shelf, needs: &[&str]) -> Result<Versions, Box<fit::Clash>> {
    choose_from(&mut shelf, needs)
}

fn choose_from(shelf: &mut Shelf, needs: &[&str]) -> Result<Versions, Box<fit::Clash>> {
    choose_with(shelf, needs, "")
}

/// [`choose_from`] with `overrides` as the lines of `[overrides]`.
fn choose_with(
    shelf: &mut Shelf,
    needs: &[&str],
    overrides: &str,
) -> Result<Versions, Box<fit::Clash>> {
    let overrides = Overrides::parse(Some(&toml::from_str(overrides).unwrap())).unwrap();
    let dependencies = dependencies(needs);
    let project = Project {
        name: "app",
        root: Utf8Path::new("project"),
        dependencies: &dependencies,
        overrides: &overrides,
        beamtalk: Some("0.11.0"),
    };
    let found = fit::resolve(&project, &Versions::new(), shelf).unwrap();
    match found.clashes.into_iter().next() {
        None => Ok(found.versions),
        Some(clash) => Err(Box::new(clash)),
    }
}

fn chosen(shelf: Shelf, needs: &[&str]) -> Vec<String> {
    choose(shelf, needs)
        .unwrap()
        .iter()
        .map(|(name, version)| format!("{name} {version}"))
        .collect()
}

/// `http` 0.3 and 0.4, and libraries that name some of them.
fn libraries() -> Shelf {
    Shelf::default()
        .with("http 0.3.6", &[])
        .with("http 0.3.11", &[])
        .with("http 0.4.0", &[])
        .with("linear 0.1.4", &["http 0.3.6"])
        .with("linear 0.1.5", &["http 0.4.0"])
        .with("oauth 0.2.1", &["http 0.3.11"])
}

#[test]
fn the_highest_version_named_is_used_whoever_names_it() {
    // The project's own pin is higher, lower, and not there at all.
    for (needs, http) in [
        (vec!["http 0.3.11", "linear 0.1.4"], "http 0.3.11"),
        (vec!["http 0.3.6", "oauth 0.2.1"], "http 0.3.11"),
        (vec!["linear 0.1.4", "oauth 0.2.1"], "http 0.3.11"),
        (vec!["linear 0.1.4"], "http 0.3.6"),
    ] {
        assert_eq!(chosen(libraries(), &needs)[0], http, "{needs:?}");
    }
}

#[test]
fn versions_of_different_series_clash() {
    let clash = choose(libraries(), &["http 0.3.11", "linear 0.1.5"]).unwrap_err();
    assert_eq!(clash.package, "http");
    assert!(matches!(clash.kind, fit::ClashKind::With(_)), "{clash:?}");
}

#[test]
fn a_version_that_lost_has_no_say() {
    // `mid` 0.1.0 loses. What it names is higher, lower, of another series, not
    // there, or needs a newer Beamtalk.
    for lost in [
        "low 0.1.9",
        "low 0.1.0",
        "low 0.2.0",
        "low 0.1.7",
        "low 0.1.8",
    ] {
        let shelf = Shelf::default()
            .with("low 0.1.0", &[])
            .with("low 0.1.1", &[])
            .with("low 0.1.8", &[])
            .needing_beamtalk("low 0.1.8", "0.12.0")
            .with("low 0.1.9", &[])
            .with("low 0.2.0", &[])
            .with("mid 0.1.0", &[lost])
            .with("mid 0.1.1", &["low 0.1.1"])
            .with("top 0.1.0", &["mid 0.1.1"]);
        assert_eq!(
            chosen(shelf, &["mid 0.1.0", "top 0.1.0"]),
            ["low 0.1.1", "mid 0.1.1", "top 0.1.0"],
            "{lost}"
        );
    }
}

#[test]
fn a_raised_version_that_needs_a_newer_beamtalk_is_the_doing_of_who_raised_it() {
    let shelf = Shelf::default()
        .with("http 0.4.0", &[])
        .with("http 0.4.1", &[])
        .needing_beamtalk("http 0.4.1", "0.12.0")
        .with("linear 0.1.6", &["http 0.4.1"]);
    let clash = choose(shelf, &["http 0.4.0", "linear 0.1.6"]).unwrap_err();
    assert_eq!(clash.kind, fit::ClashKind::NeedsBeamtalk("0.12.0".into()));
    assert_eq!(clash.first.by(), Some(("linear", "0.1.6")));
}

#[test]
fn an_override_wins_over_every_version_named() {
    for (needs, http) in [
        // Lower, higher, and of another series than what others name.
        (["http 0.3.11", "linear 0.1.4"], "0.3.6"),
        (["http 0.3.6", "linear 0.1.4"], "0.3.11"),
        (["http 0.3.11", "linear 0.1.5"], "0.3.11"),
        (["oauth 0.2.1", "linear 0.1.5"], "0.4.0"),
    ] {
        let line = format!("http = \"{http}\"");
        let found = choose_with(&mut libraries(), &needs, &line).unwrap();
        assert_eq!(found["http"], http, "{needs:?}");
    }
    // A copy on disk is not a version.
    let line = "http = { path = \"../http\" }";
    let needs = ["http 0.3.11", "linear 0.1.5"];
    let found = choose_with(&mut libraries(), &needs, line).unwrap();
    assert_eq!(found.keys().collect::<Vec<_>>(), ["linear"]);
}

#[test]
fn an_override_that_needs_a_newer_beamtalk_clashes() {
    let mut shelf = libraries().needing_beamtalk("http 0.3.11", "0.12.0");
    let clash = choose_with(&mut shelf, &["linear 0.1.5"], "http = \"0.3.11\"").unwrap_err();
    assert_eq!(clash.kind, fit::ClashKind::NeedsBeamtalk("0.12.0".into()));
}

/// The example of ADR 0171: `b` 0.1.0 with `c` 0.1.1 would do, and so would
/// `b` 0.1.1 with `c` 0.1.0.
#[test]
fn a_circle_over_the_versions_read_is_an_error() {
    let shelf = Shelf::default()
        .with("a 0.1.0", &["b 0.1.0", "c 0.1.0"])
        .with("b 0.1.0", &["c 0.1.1"])
        .with("b 0.1.1", &[])
        .with("c 0.1.0", &["b 0.1.1"])
        .with("c 0.1.1", &[]);
    let clash = choose(shelf, &["a 0.1.0"]).unwrap_err();
    let fit::ClashKind::Circle(around) = clash.kind else {
        panic!("{clash:?}");
    };
    assert_eq!(fit::way_round(&around), "b 0.1.0 -> c 0.1.0 -> b");
}

/// All releases that the registry had on 2026-12-26 (19:44 UTC), a line each, with
/// the registry versions that they name: the numbers in ADR 0171.
#[test]
fn projects_that_resolved_with_exact_pins_get_the_same_versions() {
    let releases: Vec<(&str, Vec<&str>)> = include_str!("registry_2026_12_26.txt")
        .lines()
        .map(|line| match line.split_once(": ") {
            Some((release, needs)) => (release, needs.split(", ").collect()),
            None => (line, Vec::new()),
        })
        .collect();
    let needs: BTreeMap<&str, &Vec<&str>> = releases.iter().map(|(r, n)| (*r, n)).collect();
    // Every package at the one version that all name, or nothing.
    let exact = |project: &[&str]| -> Option<Versions> {
        let mut used = Versions::new();
        let mut open: Vec<&str> = project.to_vec();
        while let Some(release) = open.pop() {
            let (name, version) = release.split_once(' ').unwrap();
            match used.insert(name.to_string(), version.to_string()) {
                None => open.extend(needs[release]),
                Some(before) if before == version => {}
                Some(_) => return None,
            }
        }
        Some(used)
    };
    let mut shelf = releases
        .iter()
        .fold(Shelf::default(), |shelf, (release, needs)| {
            shelf.with(release, needs)
        });

    let stack = [
        "linear",
        "oauth",
        "exdura",
        "http",
        "buccaneer",
        "mint",
        "catalina",
        "hpack",
    ];
    let of_stack: Vec<(&str, &str)> = releases
        .iter()
        .map(|(release, _)| (release.split_once(' ').unwrap().0, *release))
        .filter(|(name, _)| stack.contains(name))
        .collect();
    let (mut pairs, mut resolved_before, mut resolve_now) = (0, 0, 0);
    for (at, (name, release)) in of_stack.iter().enumerate() {
        for (_, other) in of_stack[at + 1..].iter().filter(|(n, _)| n != name) {
            let project = [*release, *other];
            let before = exact(&project);
            let now = choose_from(&mut shelf, &project).ok();
            pairs += 1;
            resolved_before += usize::from(before.is_some());
            resolve_now += usize::from(now.is_some());
            assert!(
                before.is_none() || before == now,
                "{project:?}: {before:?}, {now:?}"
            );
        }
    }
    assert_eq!((pairs, resolved_before, resolve_now), (2295, 782, 1985));
}

/// A small generator of pseudo-random numbers, so that a failure repeats.
struct Dice(u64);

impl Dice {
    fn below(&mut self, limit: usize) -> usize {
        self.0 = self
            .0
            .wrapping_mul(6_364_136_223_846_793_005)
            .wrapping_add(1_442_695_040_888_963_407);
        usize::try_from(self.0 >> 33).unwrap() % limit
    }
}

/// Without a circle the packages can be put in an order in which each one comes
/// after those that name it. Going through them once in that order gives the
/// answer directly. The walk does not know the order, and has to find the same
/// however the packages are called, which decides the order in which it meets
/// them.
#[test]
fn generated_graphs_have_the_one_answer_whatever_the_order_of_the_walk() {
    const PACKAGES: usize = 7;
    const VERSIONS: usize = 4;
    let mut dice = Dice(171);
    let mut raised = 0;
    for case in 0..400 {
        // What version `v` of package `p` names: (a later package, version).
        // The project is package 0, in version 0.
        let mut names: BTreeMap<(usize, usize), Vec<(usize, usize)>> = BTreeMap::new();
        for package in 0..PACKAGES {
            for version in 0..VERSIONS {
                let needs = (package + 1..PACKAGES)
                    .filter(|_| dice.below(100) < 45)
                    .map(|needed| (needed, 0))
                    .collect::<Vec<_>>();
                let needs = needs
                    .into_iter()
                    .map(|(needed, _)| (needed, dice.below(VERSIONS)))
                    .collect();
                names.insert((package, version), needs);
            }
        }

        let mut used: BTreeMap<usize, usize> = BTreeMap::from([(0, 0)]);
        for package in 0..PACKAGES {
            let Some(version) = used.get(&package).copied() else {
                continue;
            };
            for (needed, at_least) in &names[&(package, version)] {
                let used = used.entry(*needed).or_insert(*at_least);
                raised += usize::from(*used != *at_least);
                *used = (*used).max(*at_least);
            }
        }

        for order in [0, 1, 2] {
            let call = |package: usize| match order {
                0 => format!("p{package}"),
                1 => format!("p{}", PACKAGES - package),
                _ => format!("p{}", package * 3 % PACKAGES),
            };
            let line =
                |(package, version): &(usize, usize)| format!("{} 0.1.{version}", call(*package));
            let mut shelf = Shelf::default();
            for (release, needs) in &names {
                let needs: Vec<String> = needs.iter().map(line).collect();
                let needs: Vec<&str> = needs.iter().map(String::as_str).collect();
                shelf = shelf.with(&line(release), &needs);
            }
            let needs: Vec<String> = names[&(0, 0)].iter().map(line).collect();
            let needs: Vec<&str> = needs.iter().map(String::as_str).collect();
            let mut expected: Vec<String> = used
                .iter()
                .filter(|(package, _)| **package != 0)
                .map(|(package, version)| line(&(*package, *version)))
                .collect();
            expected.sort();
            assert_eq!(
                chosen(shelf, &needs),
                expected,
                "case {case}, order {order}"
            );
        }
    }
    assert!(raised > 100, "the graphs hardly disagree: {raised}");
}

// ---------------------------------------------------------------------------
// The resolver
// ---------------------------------------------------------------------------

/// `http` 0.4.0 and 0.4.1 and 0.3.11, `linear` that needs 0.4.1.
fn registry() -> Registry {
    let mut registry = Registry::new();
    registry.publish("http", "0.3.11", &[]);
    registry.publish("http", "0.4.0", &[]);
    registry.publish("http", "0.4.1", &[]);
    registry.publish("linear", "0.1.5", &[("http", "0.4.0")]);
    registry.publish("linear", "0.1.6", &[("http", "0.4.1")]);
    registry
}

/// A workspace picks these lines out of what `deps build` prints
/// (`beamtalk_workspace_dependency_build:version_notes/1`), and its test reads the same
/// file.
#[test]
fn a_line_about_versions_reads_as_the_workspace_expects() {
    let path = Utf8Path::new(env!("CARGO_MANIFEST_DIR")).join(
        "../../runtime/apps/beamtalk_runtime/test/fixtures/dependency_version_notes_conformance.json",
    );
    let cases: serde_json::Value =
        serde_json::from_str(&fs::read_to_string(path).unwrap()).unwrap();
    let mut shown = 0;
    for case in cases.as_array().unwrap() {
        if case["shown"] == false {
            continue;
        }
        let text = |key: &str| case[key].as_str().unwrap().to_string();
        let line = if let Some(needs) = case["needs"].as_array() {
            let needs = needs.iter().map(|need| {
                let part = |at: usize| need[at].as_str().unwrap();
                Needs::unmet((part(0), part(1)), part(2), &text("version")).unwrap()
            });
            Overridden {
                name: text("name"),
                version: text("version"),
                needs: needs.collect(),
            }
            .to_string()
        } else {
            Raised {
                name: text("name"),
                from: text("from"),
                to: text("to"),
                by: (text("by"), text("by_version")),
            }
            .to_string()
        };
        assert_eq!(line, text("line"));
        shown += 1;
    }
    assert_eq!(shown, 4);
}

fn checked_out(root: &Utf8Path, name: &str) -> String {
    let manifest = root.join("_build/deps").join(name).join("beamtalk.toml");
    let manifest = fs::read_to_string(manifest).unwrap();
    let line = manifest.lines().find(|l| l.starts_with("version")).unwrap();
    line.to_string()
}

#[test]
fn a_pin_that_is_too_low_is_raised_and_the_manifest_is_not_edited() {
    let registry = registry();
    let (_dir, root) = project(&registry, &[("http", "0.4.0"), ("linear", "0.1.6")]);
    assert_eq!(locked_version(&root, "http").as_deref(), Some("0.4.1"));
    assert_eq!(checked_out(&root, "http"), "version = \"0.4.1\"");
    let manifest = fs::read_to_string(root.join("beamtalk.toml")).unwrap();
    assert!(manifest.contains("http = \"0.4.0\""), "{manifest}");
}

#[test]
fn a_locked_graph_needs_neither_the_index_nor_a_version_that_lost() {
    let registry = registry();
    let (_dir, root) = project(&registry, &[("http", "0.4.0"), ("linear", "0.1.6")]);
    let locked = fs::read_to_string(root.join("beamtalk.lock")).unwrap();
    registry.delete_tag("http", "0.4.0");
    fs::remove_dir_all(registry.index_root().join("packages")).unwrap();
    resolve(&root);
    // Without the checkouts too.
    fs::remove_dir_all(root.join("_build")).unwrap();
    resolve(&root);
    assert_eq!(
        fs::read_to_string(root.join("beamtalk.lock")).unwrap(),
        locked
    );
}

#[test]
fn a_version_goes_down_again_when_nobody_needs_the_higher_one() {
    let registry = registry();
    let (_dir, root) = project(&registry, &[("http", "0.4.0"), ("linear", "0.1.6")]);
    set_deps(&root, &registry, &[("http", "0.4.0"), ("linear", "0.1.5")]);
    resolve(&root);
    assert_eq!(locked_version(&root, "http").as_deref(), Some("0.4.0"));
    assert_eq!(checked_out(&root, "http"), "version = \"0.4.0\"");
}

#[test]
fn a_pin_of_an_older_series_is_an_error_although_the_highest_is_locked() {
    let registry = registry();
    let (_dir, root) = project(&registry, &[("http", "0.4.0"), ("linear", "0.1.6")]);
    let locked = fs::read_to_string(root.join("beamtalk.lock")).unwrap();
    set_deps(&root, &registry, &[("http", "0.3.11"), ("linear", "0.1.6")]);
    let error = format!("{:?}", try_resolve(&root).unwrap_err());
    for text in [
        "Version conflict for dependency 'http'",
        "'linear' 0.1.6 needs 0.4.1 or a later 0.4 release",
        "'my_app' needs 0.3.11 or a later 0.3 release",
        "beamtalk deps upgrade http",
    ] {
        assert!(error.contains(text), "no {text:?} in {error}");
    }
    assert_eq!(
        fs::read_to_string(root.join("beamtalk.lock")).unwrap(),
        locked
    );
}

/// The locked `http` cannot be fetched any more, but is not needed either.
#[test]
fn a_locked_version_that_loses_need_not_exist() {
    let mut registry = registry();
    let (_dir, root) = project(&registry, &[("http", "0.4.0"), ("linear", "0.1.5")]);
    registry.delete_tag("http", "0.4.0");
    registry.publish("http", "0.4.2", &[]);
    fs::remove_dir_all(root.join("_build")).unwrap();
    set_deps(&root, &registry, &[("http", "0.4.2"), ("linear", "0.1.5")]);
    resolve(&root);
    assert_eq!(locked_version(&root, "http").as_deref(), Some("0.4.2"));
}

#[test]
fn updating_one_dependency_keeps_the_chosen_version() {
    let env = &beamtalk_cli::env::Env::from_process();
    let registry = registry();
    let (_dir, root) = project(&registry, &[("http", "0.4.0"), ("linear", "0.1.6")]);
    for name in [Some("http"), Some("linear"), None] {
        run_update(env, &root, name).unwrap();
        assert_eq!(
            locked_version(&root, "http").as_deref(),
            Some("0.4.1"),
            "{name:?}"
        );
    }
    let lock = Lockfile::read(&root).unwrap().unwrap();
    assert_eq!(lock.packages.len(), 2);
}

/// `b` 0.1.0 names `c` 0.1.1 and `c` 0.1.0 names `b` 0.1.1: no answer without a
/// lockfile, but a locked project keeps building.
#[test]
fn a_circle_through_a_version_that_lost_shows_only_in_a_fresh_resolve() {
    let mut registry = Registry::new();
    registry.publish("b", "0.1.0", &[("c", "0.1.1")]);
    registry.publish("b", "0.1.1", &[]);
    registry.publish("c", "0.1.1", &[]);
    let (_dir, root) = project(&registry, &[("b", "0.1.0")]);
    registry.publish("c", "0.1.0", &[("b", "0.1.1")]);
    set_deps(&root, &registry, &[("b", "0.1.0"), ("c", "0.1.0")]);
    resolve(&root);
    fs::remove_file(root.join("beamtalk.lock")).unwrap();
    let error = format!("{:?}", try_resolve(&root).unwrap_err());
    assert!(error.contains("Circular dependency detected"), "{error}");
    assert!(error.contains("read to choose the versions"), "{error}");
}
