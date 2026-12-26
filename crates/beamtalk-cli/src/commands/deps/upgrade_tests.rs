// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Tests of `deps upgrade` (BT-7220): the search over manifests held in memory,
//! the edit of `beamtalk.toml`, and the whole command against a local registry
//! whose packages are real `file://` repositories.

use super::super::fit::{Facts, Location};
use super::super::update_tests::{Registry, lock, locked_version, project as real_project};
use super::*;
use camino::Utf8PathBuf;
use std::fs;

// ---------------------------------------------------------------------------
// The search
// ---------------------------------------------------------------------------

/// Releases held in memory. What is not there is a release that cannot be used.
#[derive(Default)]
struct Shelf {
    releases: BTreeMap<(String, String), Facts>,
    loaded: BTreeMap<(String, Location), Result<Facts, String>>,
}

impl Shelf {
    /// Add `release` (`"http 0.4.0"`) with what it needs (`"yaml 0.3.0"`).
    fn with(mut self, release: &str, needs: &[&str]) -> Self {
        let (name, version) = release.split_once(' ').unwrap();
        let facts = Facts {
            version: version.to_string(),
            min_beamtalk: None,
            dependencies: dependencies(needs),
        };
        self.releases
            .insert((name.to_string(), version.to_string()), facts);
        self
    }

    fn needing_beamtalk(mut self, release: &str, min: &str) -> Self {
        let (name, version) = release.split_once(' ').unwrap();
        self.releases
            .get_mut(&(name.to_string(), version.to_string()))
            .unwrap()
            .min_beamtalk = Some(min.to_string());
        self
    }

    /// The versions of `name`, newest first, down to `pin`.
    fn candidates(&self, name: &str, pin: &str) -> Vec<String> {
        let mut versions: Vec<String> = self
            .releases
            .keys()
            .filter(|(n, v)| n == name && compare_versions(v, pin) != Ordering::Less)
            .map(|(_, v)| v.clone())
            .collect();
        versions.sort_by(|a, b| compare_versions(b, a));
        versions
    }
}

impl Manifests for Shelf {
    fn get(&self, name: &str, location: &Location) -> Option<Result<&Facts, &str>> {
        self.loaded
            .get(&(name.to_string(), location.clone()))
            .map(|facts| facts.as_ref().map_err(String::as_str))
    }

    fn load(&mut self, wanted: &[(String, Location)]) -> Result<()> {
        for (name, location) in wanted {
            let facts = match location {
                Location::Registry { version } => self
                    .releases
                    .get(&(name.clone(), version.clone()))
                    .cloned()
                    .ok_or_else(|| "it is broken".to_string()),
                _ => Ok(Facts::default()),
            };
            self.loaded.insert((name.clone(), location.clone()), facts);
        }
        Ok(())
    }
}

/// `"http 0.4.0"` as a registry dependency, any other text as a line of
/// `[dependencies]`.
fn dependencies(needs: &[&str]) -> DependencyMap {
    let lines: Vec<String> = needs
        .iter()
        .map(|need| match need.split_once(' ') {
            Some((name, version)) if !need.contains('=') => format!("{name} = \"{version}\""),
            _ => (*need).to_string(),
        })
        .collect();
    let text = format!(
        "[package]\nname = \"p\"\nversion = \"0.1.0\"\n\n[dependencies]\n{}\n",
        lines.join("\n")
    );
    manifest::parse_manifest_text(&text, Utf8Path::new("beamtalk.toml"))
        .unwrap()
        .dependencies
}

/// Upgrade `names` (all when empty) of a project that needs `needs`, on
/// Beamtalk 0.11.0. One line per selected dependency, or the clash's error.
fn search(shelf: Shelf, needs: &[&str], names: &[&str]) -> Result<Vec<String>, String> {
    let mut shelf = shelf;
    let dependencies = dependencies(needs);
    let pins = registry_pins(&dependencies);
    let candidates: Candidates = pins
        .iter()
        .filter(|(name, _)| names.is_empty() || names.contains(&name.as_str()))
        .map(|(name, pin)| (name.clone(), shelf.candidates(name, pin)))
        .collect();
    let project = Project {
        name: "app",
        root: Utf8Path::new("project"),
        dependencies: &dependencies,
        beamtalk: Some("0.11.0"),
    };
    let chosen = newest_fitting(&project, &pins, &candidates, &mut shelf)
        .unwrap()
        .map_err(|clash| nothing_fits(&clash).to_string())?;
    Ok(candidates
        .iter()
        .map(|(name, versions)| {
            let to = &chosen[name];
            if *to == versions[0] {
                return format!("{name} {to}");
            }
            let held = held_by(&project, name, &versions[0], &chosen, &mut shelf)
                .unwrap()
                .expect("a version that is not taken has a reason");
            let by = held.by.as_deref().unwrap_or("-");
            format!("{name} {to} [{}, {by}: {}]", held.version, held.reason)
        })
        .collect())
}

/// The example of BT-7220.
fn linear_holds_http() -> Shelf {
    Shelf::default()
        .with("http 0.3.6", &[])
        .with("http 0.4.0", &[])
        .with("http 0.4.1", &[])
        .with("linear 0.1.3", &["http 0.3.6"])
        .with("linear 0.1.5", &["http 0.4.0"])
}

#[test]
fn a_dependency_stops_where_another_one_needs_it() {
    let found = search(linear_holds_http(), &["http 0.3.6", "linear 0.1.3"], &[]);
    assert_eq!(
        found.unwrap(),
        [
            "http 0.4.0 [0.4.1, linear: linear 0.1.5 needs 0.4.0]",
            "linear 0.1.5"
        ]
    );
}

#[test]
fn versions_that_do_not_fit_are_repaired_when_newer_ones_do() {
    let shelf = linear_holds_http().with("http 0.3.11", &[]);
    let found = search(shelf, &["http 0.3.11", "linear 0.1.5"], &[]).unwrap();
    assert_eq!(
        found[0],
        "http 0.4.0 [0.4.1, linear: linear 0.1.5 needs 0.4.0]"
    );
}

#[test]
fn a_named_dependency_moves_only_as_far_as_the_others_allow() {
    let needs = ["http 0.3.6", "linear 0.1.3"];
    assert_eq!(
        search(linear_holds_http(), &needs, &["http"]).unwrap(),
        ["http 0.3.6 [0.4.1, linear: linear 0.1.3 needs 0.3.6]"]
    );
    assert_eq!(
        search(linear_holds_http(), &needs, &["linear"]).unwrap(),
        ["linear 0.1.3 [0.1.5, http: it needs http 0.4.0, beamtalk.toml names http 0.3.6]"]
    );
}

#[test]
fn a_dependency_of_a_dependency_can_be_the_one_that_holds() {
    let shelf = Shelf::default()
        .with("web 1.0.0", &["pool 1.0.0"])
        .with("pool 1.0.0", &["tls 1.0.0"])
        .with("tls 1.0.0", &[])
        .with("tls 1.1.0", &[]);
    assert_eq!(
        search(shelf, &["web 1.0.0", "tls 1.0.0"], &[]).unwrap(),
        [
            "tls 1.0.0 [1.1.0, pool: pool 1.0.0 (used by web) needs 1.0.0]",
            "web 1.0.0"
        ]
    );
}

#[test]
fn two_dependencies_that_share_a_third_agree_on_it() {
    let shelf = Shelf::default()
        .with("a 1.0.0", &["shared 1.0.0"])
        .with("a 1.1.0", &["shared 1.1.0"])
        .with("b 1.0.0", &["shared 1.0.0"])
        .with("shared 1.0.0", &[])
        .with("shared 1.1.0", &[]);
    assert_eq!(
        search(shelf, &["a 1.0.0", "b 1.0.0"], &[]).unwrap(),
        [
            "a 1.0.0 [1.1.0, b: it needs shared 1.1.0, b 1.0.0 needs shared 1.0.0]",
            "b 1.0.0"
        ]
    );
}

#[test]
fn the_reason_names_who_needs_the_held_package_not_what_it_would_drag_along() {
    // b 1.1.0 also needs another c, but moving c would not help: a needs b.
    let shelf = Shelf::default()
        .with("a 1.0.0", &["b 1.0.0"])
        .with("b 1.0.0", &["c 1.0.0"])
        .with("b 1.1.0", &["c 1.1.0"])
        .with("c 1.0.0", &[])
        .with("c 1.1.0", &[]);
    let found = search(shelf, &["c 1.0.0", "b 1.0.0", "a 1.0.0"], &[]).unwrap();
    assert_eq!(found[1], "b 1.0.0 [1.1.0, a: a 1.0.0 needs 1.0.0]");
    assert_eq!(found[2], "c 1.0.0 [1.1.0, b: b 1.0.0 needs 1.0.0]");
}

#[test]
fn a_release_that_needs_an_older_dependency_than_the_one_before_is_still_found() {
    // The steps down reach a 1.0.0; a 1.2.0 fits all the same.
    let shelf = Shelf::default()
        .with("a 1.0.0", &["b 1.0.0"])
        .with("a 1.1.0", &["b 1.2.0"])
        .with("a 1.2.0", &["b 1.0.0"])
        .with("b 1.0.0", &[])
        .with("b 1.1.0", &[])
        .with("b 1.2.0", &[])
        .with("c 1.0.0", &["b 1.0.0"]);
    let found = search(shelf, &["a 1.0.0", "b 1.0.0", "c 1.0.0"], &[]).unwrap();
    assert_eq!(found[0], "a 1.2.0");
}

#[test]
fn a_release_that_needs_a_newer_beamtalk_is_not_taken() {
    let shelf = Shelf::default()
        .with("a 1.0.0", &[])
        .with("a 1.1.0", &["b 1.1.0"])
        .with("b 1.0.0", &[])
        .with("b 1.1.0", &[])
        .needing_beamtalk("b 1.1.0", "0.12.0");
    assert_eq!(
        search(shelf, &["a 1.0.0", "b 1.0.0"], &[]).unwrap(),
        [
            "a 1.0.0 [1.1.0, b: it needs b 1.1.0, beamtalk.toml names b 1.0.0]",
            "b 1.0.0 [1.1.0, -: it needs Beamtalk 0.12.0]"
        ]
    );
}

#[test]
fn a_release_that_uses_a_package_for_a_newer_beamtalk_is_not_taken() {
    let shelf = Shelf::default()
        .with("a 1.0.0", &[])
        .with("a 1.1.0", &["b 1.1.0"])
        .with("b 1.1.0", &[])
        .needing_beamtalk("b 1.1.0", "0.12.0");
    assert_eq!(
        search(shelf, &["a 1.0.0"], &[]).unwrap(),
        ["a 1.0.0 [1.1.0, b: it uses b, which needs Beamtalk 0.12.0]"]
    );
}

#[test]
fn a_broken_release_is_passed_over() {
    let shelf = Shelf::default()
        .with("a 1.0.0", &[])
        .with("a 1.1.0", &[])
        .with("a 1.2.0", &["gone 1.0.0"]);
    assert_eq!(
        search(shelf, &["a 1.0.0"], &[]).unwrap(),
        ["a 1.1.0 [1.2.0, gone: it uses gone: it is broken]"]
    );
}

#[test]
fn a_release_that_would_make_a_circle_is_not_taken() {
    let shelf = Shelf::default()
        .with("a 1.0.0", &[])
        .with("a 1.1.0", &["b 1.0.0"])
        .with("b 1.0.0", &["a 1.1.0"])
        .with("c 1.0.0", &[])
        .with("c 1.1.0", &["app 1.0.0"])
        .with("app 1.0.0", &[]);
    assert_eq!(
        search(shelf, &["a 1.0.0", "c 1.0.0"], &[]).unwrap(),
        [
            "a 1.0.0 [1.1.0, b: it would depend on itself: a -> b -> a]",
            "c 1.0.0 [1.1.0, app: it would depend on itself: app -> c -> app]"
        ]
    );
}

#[test]
fn a_git_or_path_dependency_of_the_project_holds_a_version_that_names_it_otherwise() {
    for (line, source) in [
        (
            "b = { git = \"https://example.invalid/b.git\", tag = \"v1\" }",
            "from git",
        ),
        ("b = { path = \"../b\" }", "from the path"),
    ] {
        let shelf = Shelf::default()
            .with("a 1.0.0", &[])
            .with("a 1.1.0", &["b 1.0.0"])
            .with("b 1.0.0", &[]);
        let found = search(shelf, &["a 1.0.0", line], &[]).unwrap();
        assert!(found[0].starts_with("a 1.0.0 [1.1.0, b: "), "{found:?}");
        assert!(found[0].contains(source), "{found:?}");
    }
}

#[test]
fn no_set_that_fits_names_both_sides() {
    let shelf = Shelf::default()
        .with("a 1.0.0", &["b 1.0.0"])
        .with("b 1.0.0", &[])
        .with("b 1.1.0", &[]);
    let error = search(shelf, &["a 1.0.0", "b 1.1.0"], &[]).unwrap_err();
    assert!(error.contains("beamtalk.toml names b 1.1.0"), "{error}");
    assert!(error.contains("a 1.0.0 needs b 1.0.0"), "{error}");
}

// ---------------------------------------------------------------------------
// The edit
// ---------------------------------------------------------------------------

fn pins(pairs: &[(&str, &str)]) -> Pins {
    pairs
        .iter()
        .map(|(name, version)| ((*name).to_string(), (*version).to_string()))
        .collect()
}

#[test]
fn only_the_versions_change_in_the_manifest() {
    let before = "# top\r\n[package]\nname = \"app\"\nversion = \"0.3.6\"\n\n\
                  [dependencies]\n# why this one\nhttp   =  \"0.3.6\"  # 0.3.6 é\n\
                  \"yaml\" = '0.2.1'\nlocal = { path = \"../local\" }\n\n[run]\nentry = \"Main\"";
    let after = set_versions(before, &pins(&[("http", "0.4.0"), ("yaml", "0.3.0")])).unwrap();
    assert_eq!(
        after,
        before
            .replace("\"0.3.6\"  # 0.3.6", "\"0.4.0\"  # 0.3.6")
            .replace("'0.2.1'", "'0.3.0'")
    );
}

#[test]
fn an_inline_or_dotted_dependencies_table_is_edited_too() {
    for (before, after) in [
        (
            "dependencies = { a = \"1.0.0\", b = \"1.0.0\" }\n",
            "dependencies = { a = \"1.0.0\", b = \"1.10.0\" }\n",
        ),
        (
            "dependencies.b = \"1.0.0\"\n",
            "dependencies.b = \"1.10.0\"\n",
        ),
    ] {
        assert_eq!(
            set_versions(before, &pins(&[("b", "1.10.0")])).unwrap(),
            after
        );
    }
}

// ---------------------------------------------------------------------------
// The command, against real repositories
// ---------------------------------------------------------------------------

fn upgrade(root: &Utf8Path, names: &[&str], dry_run: bool) -> Result<()> {
    let names: Vec<String> = names.iter().map(ToString::to_string).collect();
    run(
        &Env::from_process(),
        root,
        &names,
        dry_run,
        OutputFormat::Text,
    )
}

fn files(root: &Utf8Path) -> (String, String) {
    (
        fs::read_to_string(root.join("beamtalk.toml")).unwrap(),
        fs::read_to_string(root.join("beamtalk.lock")).unwrap(),
    )
}

/// `app` on http 0.3.6 and linear 0.1.3, built once; then the newer releases of
/// the issue's example come out, and linear no longer needs `old_dep`.
fn issue_example() -> (Registry, tempfile::TempDir, Utf8PathBuf) {
    let mut registry = Registry::new();
    registry.publish("old_dep", "1.0.0", &[]);
    registry.publish("http", "0.3.6", &[]);
    registry.publish(
        "linear",
        "0.1.3",
        &[("http", "0.3.6"), ("old_dep", "1.0.0")],
    );
    let (dir, root) = real_project(&registry, &[("http", "0.3.6"), ("linear", "0.1.3")]);
    registry.publish("http", "0.4.0", &[]);
    registry.publish("http", "0.4.1", &[]);
    registry.publish("linear", "0.1.5", &[("http", "0.4.0")]);
    (registry, dir, root)
}

#[test]
fn upgrade_writes_the_manifest_and_the_lockfile() {
    let (_registry, _dir, root) = issue_example();
    let (before, _) = files(&root);
    assert!(locked_version(&root, "old_dep").is_some());

    upgrade(&root, &[], false).unwrap();

    let (after, _) = files(&root);
    assert_eq!(
        after,
        before
            .replace("\"0.3.6\"", "\"0.4.0\"")
            .replace("\"0.1.3\"", "\"0.1.5\"")
    );
    assert_eq!(locked_version(&root, "http").as_deref(), Some("0.4.0"));
    assert_eq!(locked_version(&root, "linear").as_deref(), Some("0.1.5"));
    assert!(lock(&root).get("old_dep").is_none(), "nothing uses it now");
}

#[test]
fn a_dry_run_writes_nothing() {
    let (_registry, _dir, root) = issue_example();
    let before = files(&root);
    upgrade(&root, &[], true).unwrap();
    assert_eq!(files(&root), before);
}

#[test]
fn a_failure_to_resolve_leaves_both_files_as_they_were() {
    let (_registry, _dir, root) = issue_example();
    let before = files(&root);
    // The checkout of http cannot be replaced: a file is where `deps/` goes.
    let deps = root.join("_build/deps");
    fs::remove_dir_all(&deps).unwrap();
    fs::write(&deps, "in the way").unwrap();
    let error = upgrade(&root, &[], false).unwrap_err();
    assert!(error.to_string().contains("left unchanged"), "{error:?}");
    assert_eq!(files(&root), before);
}

#[test]
fn a_release_whose_tag_holds_another_version_is_not_taken() {
    let mut registry = Registry::new();
    registry.publish("a", "1.0.0", &[]);
    let (_dir, root) = real_project(&registry, &[("a", "1.0.0")]);
    registry.publish("a", "1.1.0", &[]);
    let entry = registry.index_root().join("packages/a.toml");
    let text = fs::read_to_string(&entry).unwrap();
    let url = text.split("git = ").nth(1).unwrap().lines().next().unwrap();
    let lie = format!("{text}\n[[versions]]\nversion = \"1.2.0\"\ngit = {url}\ntag = \"v1.1.0\"\n");
    fs::write(&entry, lie).unwrap();
    upgrade(&root, &[], false).unwrap();
    assert_eq!(locked_version(&root, "a").as_deref(), Some("1.1.0"));
}

#[test]
fn a_locked_version_whose_tag_is_gone_is_usable_while_it_is_checked_out() {
    let mut registry = Registry::new();
    registry.publish("a", "0.9.0", &[]);
    registry.publish("a", "1.0.0", &[]);
    registry.publish("b", "1.0.0", &[]);
    registry.publish("c", "1.0.0", &[]);
    let (_dir, root) = real_project(&registry, &[("a", "1.0.0"), ("b", "1.0.0"), ("c", "1.0.0")]);
    registry.publish("b", "1.1.0", &[]);
    registry.delete_tag("a", "1.0.0");
    upgrade(&root, &[], false).unwrap();
    let manifest = fs::read_to_string(root.join("beamtalk.toml")).unwrap();
    assert!(manifest.contains("1.1.0"), "{manifest}");

    // Without the checkout a build can't have it either, and a dry run says so.
    registry.publish("c", "1.1.0", &[]);
    fs::remove_dir_all(root.join("_build/deps")).unwrap();
    for dry_run in [true, false] {
        let error = upgrade(&root, &[], dry_run).unwrap_err();
        assert!(format!("{error:?}").contains("a 1.0.0"), "{error:?}");
    }
}

#[test]
fn a_locked_version_that_left_the_index_is_read_from_the_lockfile() {
    let mut registry = Registry::new();
    registry.publish("a", "1.0.0", &[]);
    registry.publish("b", "1.0.0", &[]);
    let (_dir, root) = real_project(&registry, &[("a", "1.0.0"), ("b", "1.0.0")]);
    registry.publish("b", "1.1.0", &[]);
    fs::remove_file(registry.index_root().join("packages/a.toml")).unwrap();
    fs::remove_dir_all(root.join("_build/deps")).unwrap();
    upgrade(&root, &["b"], false).unwrap();
    let manifest = fs::read_to_string(root.join("beamtalk.toml")).unwrap();
    assert!(manifest.contains("1.1.0"), "{manifest}");
}
