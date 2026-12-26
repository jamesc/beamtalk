// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `beamtalk deps outdated` (BT-6217): which direct registry dependencies have
//! a newer published release than the one `beamtalk.toml` pins.
//!
//! **DDD Context:** Build System
//!
//! Registry pins are exact on purpose (`docs/beamtalk-packages.md`), so keeping
//! them current is a manifest edit. This command only *reports*, and says which
//! of the newer releases fit the other dependencies; `deps upgrade`
//! (`upgrade.rs`) and the weekly bump workflow
//! (`.github/workflows/package-deps-bump.yml`) do the editing.
//! "Latest" is the same answer `deps add` without a version gives
//! ([`RegistryEntry::latest_version`]), read from a freshly refreshed index.

use beamtalk_cli::env::Env;
use beamtalk_core::compilation::DependencySource;
use beamtalk_process::{errln, outln};
use camino::Utf8Path;
use miette::{Result, WrapErr};
use serde_json::json;
use std::cmp::Ordering;

use beamtalk_package::manifest;

use super::fit;
use super::lockfile::{LockEntry, Lockfile};
use super::registry;
use super::upgrade::{self, Held, Step};
use crate::commands::OutputFormat;
use crate::commands::git_exec;

/// Exit status of `deps outdated --check` when at least one registry
/// dependency is outdated. `0` means nothing is outdated, `1` is a failure
/// (an unreachable index, an unreadable manifest), `2` is a usage error.
pub const OUTDATED_EXIT_CODE: i32 = 3;

/// How a direct dependency compares with its registry index.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Status {
    /// The version in use is the highest published one (or higher).
    UpToDate,
    /// A higher version is published.
    Outdated,
    /// Git and path dependencies have no registry to compare with.
    NotChecked,
}

impl Status {
    fn as_str(&self) -> &'static str {
        match self {
            Self::UpToDate => "up_to_date",
            Self::Outdated => "outdated",
            Self::NotChecked => "not_checked",
        }
    }
}

/// One direct dependency's row.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Row {
    pub name: String,
    /// `"registry"`, `"git"` or `"path"`.
    pub source: &'static str,
    /// The exact version pinned in `beamtalk.toml` (registry dependencies only).
    pub pinned: Option<String>,
    /// The version in use: `pinned`, or the locked one when another package
    /// needs a higher one (registry dependencies only).
    pub in_use: Option<String>,
    /// The highest version in the index (registry dependencies only).
    pub latest: Option<String>,
    pub status: Status,
    /// Whether `[overrides]` says where it comes from. Then it is not checked:
    /// its line in `[dependencies]` has no effect.
    pub overridden: bool,
    /// What `deps upgrade` would do; `None` when nothing is outdated or it
    /// could not be found out ([`run`] fills it in).
    pub(super) step: Option<Step>,
}

impl Row {
    /// The version `deps upgrade` would take, if any.
    fn available(&self) -> Option<&str> {
        let step = self.step.as_ref()?;
        // Not one that another package already raised it to.
        let in_use = self.in_use.as_deref().unwrap_or(&step.from);
        let higher = registry::compare_versions(&step.to, in_use) == Ordering::Greater;
        higher.then_some(step.to.as_str())
    }

    fn held(&self) -> Option<&Held> {
        self.step.as_ref()?.held.as_ref()
    }
}

/// Compare every direct dependency in `beamtalk.toml` with the registry index.
///
/// The index is refreshed once, and only when there is a registry dependency
/// to check, so a project with only git/path dependencies never touches the
/// network.
///
/// # Errors
///
/// Returns an error if the manifest cannot be read, the index is unreachable
/// or invalid, or a pinned package has no entry (or no releases) in it.
pub fn compute(env: &Env, project_root: &Utf8Path) -> Result<Vec<Row>> {
    let manifest = manifest::parse_manifest_full(&project_root.join("beamtalk.toml"))?;
    let has_registry_dep = manifest
        .dependencies
        .iter()
        .filter(|(name, _)| manifest.overrides.get(name).is_none())
        .any(|(_, spec)| matches!(spec.source, DependencySource::Registry { .. }));

    let location =
        registry::resolve_registry_location(env, project_root, manifest.registry.as_ref());
    let mut index_root = if has_registry_dep {
        Some(
            registry::ensure_index(env, &location, project_root, true).wrap_err_with(|| {
                format!(
                    "Cannot check for outdated dependencies: the registry index ({location}) \
                     is not reachable"
                )
            })?,
        )
    } else {
        None
    };

    let lockfile = Lockfile::read(project_root)?.unwrap_or_default();
    let graph = super::discover_all_dep_roots(project_root, &manifest)?;
    // Whether every manifest is there to say which versions it names, and is
    // the one that was locked.
    let all_read = graph.iter().all(|dep| {
        dep.root.join("beamtalk.toml").is_file()
            // A path is not locked; an entry for its name is left over.
            && (matches!(dep.source, DependencySource::Path { .. })
                || lockfile.get(&dep.name).is_none_or(|entry| {
                    super::git::verify_checkout(&dep.name, &dep.root, &entry.resolved_sha)
                }))
    });
    let mut rows = Vec::new();
    for (name, spec) in &manifest.dependencies {
        if let Some(source) = manifest.overrides.get(name) {
            rows.push(Row {
                overridden: true,
                ..not_checked(name, upgrade::source_kind(source))
            });
            continue;
        }
        let row = match &spec.source {
            DependencySource::Path { .. } => not_checked(name, "path"),
            DependencySource::Git { .. } => not_checked(name, "git"),
            DependencySource::Registry { version } => {
                let root = index_root
                    .take()
                    .expect("index resolved when a registry dependency exists");
                let (root, entry) =
                    registry::read_entry_recovering(env, &location, project_root, root, name)?;
                index_root = Some(root);
                let latest = entry
                    .as_ref()
                    .and_then(registry::RegistryEntry::latest_version)
                    .map(|r| r.version.clone())
                    .ok_or_else(|| {
                        miette::miette!(
                            "Package '{name}' has no published releases in the registry \
                             ({location}), so its latest version cannot be determined."
                        )
                    })?;
                let named = |locked: &str| {
                    graph
                        .iter()
                        .filter(|dep| dep.name == *name)
                        .flat_map(|dep| &dep.named_by)
                        .any(|by| {
                            matches!(&by.source, DependencySource::Registry { version }
                                if version == locked)
                        })
                };
                let in_use = in_use(version, lockfile.get(name), |v| !all_read || named(v));
                let status = if registry::compare_versions(&latest, in_use) == Ordering::Greater {
                    Status::Outdated
                } else {
                    Status::UpToDate
                };
                Row {
                    name: name.clone(),
                    source: "registry",
                    pinned: Some(version.clone()),
                    in_use: Some(in_use.to_string()),
                    latest: Some(latest),
                    status,
                    overridden: false,
                    step: None,
                }
            }
        };
        rows.push(row);
    }
    Ok(rows)
}

/// The version in use of a package that `beamtalk.toml` names in version
/// `pinned`: the locked one when that is higher and in the same series, so that
/// the pin allows it, and still `named` by a package.
fn in_use<'a>(
    pinned: &'a str,
    locked: Option<&'a LockEntry>,
    named: impl Fn(&str) -> bool,
) -> &'a str {
    locked
        .and_then(|entry| entry.registry_version.as_ref())
        .map(|locked| locked.version.as_str())
        .filter(|locked| fit::series(locked) == fit::series(pinned) && named(locked))
        .and_then(|locked| fit::highest([pinned, locked]))
        .unwrap_or(pinned)
}

fn not_checked(name: &str, source: &'static str) -> Row {
    Row {
        name: name.to_string(),
        source,
        pinned: None,
        in_use: None,
        latest: None,
        status: Status::NotChecked,
        overridden: false,
        step: None,
    }
}

/// Find out which of the newer releases `deps upgrade` would take. That reads
/// the packages' repositories, so without a network the report goes out without
/// it, and a warning says so.
fn add_steps(env: &Env, project_root: &Utf8Path, rows: &mut [Row]) {
    let steps =
        manifest::parse_manifest_full(&project_root.join("beamtalk.toml")).and_then(|root| {
            let selected = rows
                .iter()
                .filter(|row| row.status != Status::NotChecked)
                .map(|row| row.name.clone())
                .collect();
            upgrade::plan(
                env,
                project_root,
                &root,
                &selected,
                git_exec::probe_timeout(env),
                // `compute` has just done that.
                false,
            )
        });
    match steps {
        Ok(mut steps) => {
            for row in rows.iter_mut().filter(|r| r.status == Status::Outdated) {
                row.step = steps.remove(&row.name);
            }
        }
        Err(e) => errln!("warning: could not check which newer versions fit together: {e:#}"),
    }
}

/// The process exit status for `rows`: [`OUTDATED_EXIT_CODE`] when `check` is
/// set and something is outdated, else `0`.
#[must_use]
pub fn exit_code(rows: &[Row], check: bool) -> i32 {
    if check && rows.iter().any(|r| r.status == Status::Outdated) {
        OUTDATED_EXIT_CODE
    } else {
        0
    }
}

/// The `--format json` document: one array, one object per direct dependency
/// in manifest order. Every key is always present (`null` when it does not
/// apply). Schema: `docs/cli-json-output.md`.
#[must_use]
pub fn to_json(rows: &[Row]) -> serde_json::Value {
    serde_json::Value::Array(
        rows.iter()
            .map(|r| {
                json!({
                    "name": r.name,
                    "source": r.source,
                    "pinned": r.pinned,
                    "in_use": r.in_use,
                    "latest": r.latest,
                    "status": r.status.as_str(),
                    "overridden": r.overridden,
                    "available": r.available(),
                    "held_by": r.held().and_then(|h| h.by.as_ref()),
                    "held_reason": r.held().map(|h| &h.reason),
                })
            })
            .collect(),
    )
}

/// The human-readable listing.
#[must_use]
pub fn to_text(rows: &[Row]) -> String {
    if rows.is_empty() {
        return "No dependencies declared in beamtalk.toml".to_string();
    }
    let width = rows.iter().map(|r| r.name.len()).max().unwrap_or(0);
    rows.iter()
        .map(|r| {
            let detail = match (&r.status, &r.in_use, &r.latest) {
                (Status::Outdated, Some(p), Some(l)) => {
                    let line = format!("{p} -> {l}  (outdated)");
                    match (r.held(), r.available()) {
                        (Some(held), Some(available)) => format!(
                            "{line}  {available} can be taken, {} not yet: {}",
                            held.version, held.reason
                        ),
                        (Some(held), None) => format!(
                            "{line}  {} can't be taken yet: {}",
                            held.version, held.reason
                        ),
                        (None, _) => line,
                    }
                }
                (Status::UpToDate, Some(p), _) => match &r.pinned {
                    Some(pinned) if pinned != p => {
                        format!("{p}  (up to date; beamtalk.toml says {pinned})")
                    }
                    _ => format!("{p}  (up to date)"),
                },
                _ if r.overridden => "not checked (override)".to_string(),
                _ => format!("not checked ({} dependency)", r.source),
            };
            format!("  {:<width$}  {detail}", r.name)
        })
        .collect::<Vec<_>>()
        .join("\n")
}

/// Run `deps outdated`: print the report, and return the exit status.
///
/// # Errors
///
/// See [`compute`].
pub fn run(env: &Env, project_root: &Utf8Path, format: OutputFormat, check: bool) -> Result<i32> {
    let mut rows = compute(env, project_root)?;
    let outdated = rows.iter().any(|r| r.status == Status::Outdated);
    if outdated {
        add_steps(env, project_root, &mut rows);
    }
    match format {
        OutputFormat::Json => outln!("{}", to_json(&rows)),
        OutputFormat::Text => outln!("{}", to_text(&rows)),
    }
    if format == OutputFormat::Text && rows.iter().any(|r| r.available().is_some()) {
        outln!("\nRun `beamtalk deps upgrade` to take the newest versions that fit together.");
    }
    Ok(exit_code(&rows, check))
}

#[cfg(test)]
mod tests {
    use super::*;
    use camino::Utf8PathBuf;
    use std::fmt::Write as _;
    use tempfile::TempDir;

    /// A local-directory registry index (no git, no network): `(package,
    /// versions)` per entry. The `git` URLs are never fetched — `outdated`
    /// only reads the index.
    fn index(entries: &[(&str, &[&str])]) -> (TempDir, Utf8PathBuf) {
        let dir = TempDir::new().unwrap();
        let root = Utf8PathBuf::from_path_buf(dir.path().to_path_buf()).unwrap();
        std::fs::create_dir_all(root.join("packages")).unwrap();
        for (name, versions) in entries {
            let mut toml = format!("name = \"{name}\"\n");
            for v in *versions {
                let _ = write!(
                    toml,
                    "\n[[versions]]\nversion = \"{v}\"\ngit = \"https://example.invalid/{name}.git\"\n"
                );
            }
            std::fs::write(root.join("packages").join(format!("{name}.toml")), toml).unwrap();
        }
        (dir, root)
    }

    /// A project whose manifest declares `deps` (raw `[dependencies]` lines)
    /// and the registry at `registry_url`.
    fn project(deps: &str, registry_url: &str) -> (TempDir, Utf8PathBuf) {
        let dir = TempDir::new().unwrap();
        let root = Utf8PathBuf::from_path_buf(dir.path().to_path_buf()).unwrap();
        std::fs::write(
            root.join("beamtalk.toml"),
            format!(
                "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\n{deps}\n\n\
                 [registry]\nurl = '{registry_url}'\n"
            ),
        )
        .unwrap();
        (dir, root)
    }

    fn compute_rows(root: &Utf8Path) -> Result<Vec<Row>> {
        compute(&Env::from_process(), root)
    }

    #[test]
    fn up_to_date_dependency_is_reported_and_exits_zero() {
        let (_i, idx) = index(&[("yaml", &["0.1.0", "0.2.0"])]);
        let (_p, root) = project("yaml = \"0.2.0\"", idx.as_str());
        let rows = compute_rows(&root).unwrap();
        assert_eq!(rows.len(), 1);
        assert_eq!(rows[0].status, Status::UpToDate);
        assert_eq!(rows[0].latest.as_deref(), Some("0.2.0"));
        assert_eq!(exit_code(&rows, true), 0);
    }

    #[test]
    fn one_outdated_dependency_names_pinned_and_latest() {
        let (_i, idx) = index(&[
            ("yaml", &["0.2.0", "0.10.0", "0.9.1"]),
            ("json", &["1.0.0"]),
        ]);
        let (_p, root) = project("json = \"1.0.0\"\nyaml = \"0.9.1\"", idx.as_str());
        let rows = compute_rows(&root).unwrap();
        let yaml = rows.iter().find(|r| r.name == "yaml").unwrap();
        // 0.10.0 beats 0.9.1 numerically, not lexically.
        assert_eq!(yaml.status, Status::Outdated);
        assert_eq!(yaml.pinned.as_deref(), Some("0.9.1"));
        assert_eq!(yaml.latest.as_deref(), Some("0.10.0"));
        let json = rows.iter().find(|r| r.name == "json").unwrap();
        assert_eq!(json.status, Status::UpToDate);
        let text = to_text(&rows);
        assert!(text.contains("0.9.1 -> 0.10.0  (outdated)"), "{text}");
    }

    #[test]
    fn pinned_version_ahead_of_the_index_is_not_outdated() {
        let (_i, idx) = index(&[("yaml", &["0.1.0"])]);
        let (_p, root) = project("yaml = \"0.2.0\"", idx.as_str());
        assert_eq!(compute_rows(&root).unwrap()[0].status, Status::UpToDate);
    }

    #[test]
    fn git_and_path_dependencies_are_not_checked() {
        let (_i, idx) = index(&[("yaml", &["0.1.0"])]);
        let (_p, root) = project(
            "g = { git = \"https://example.invalid/g.git\", tag = \"v1.0.0\" }\n\
             p = { path = \"../p\" }",
            idx.as_str(),
        );
        let rows = compute_rows(&root).unwrap();
        assert_eq!(rows.len(), 2);
        assert!(rows.iter().all(|r| r.status == Status::NotChecked));
        assert!(
            rows.iter()
                .all(|r| r.pinned.is_none() && r.latest.is_none())
        );
        assert_eq!(exit_code(&rows, true), 0);
        assert!(to_text(&rows).contains("not checked (git dependency)"));
    }

    #[test]
    fn git_only_project_never_reads_the_index() {
        // The registry location does not exist; with no registry dependency
        // that must not matter.
        let (_p, root) = project(
            "g = { git = \"https://example.invalid/g.git\", tag = \"v1.0.0\" }",
            "/definitely/not/a/registry",
        );
        assert!(compute_rows(&root).is_ok());
    }

    #[test]
    fn unreachable_index_is_a_clear_error() {
        // A path that is not an existing directory is a git index: it is cloned
        // (and fails offline) into a throwaway cache, never the user's.
        let _cache = registry::test_support::IsolatedRegistryCache::new();
        let missing = TempDir::new().unwrap();
        let url = format!("{}/nope", missing.path().display());
        let (_p, root) = project("yaml = \"0.2.0\"", &url);
        let err = format!("{:?}", compute_rows(&root).unwrap_err());
        assert!(
            err.contains("Cannot check for outdated dependencies"),
            "{err}"
        );
        assert!(err.contains("not reachable"), "{err}");
    }

    #[test]
    fn package_missing_from_the_index_is_an_error() {
        let (_i, idx) = index(&[("json", &["1.0.0"])]);
        let (_p, root) = project("yaml = \"0.2.0\"", idx.as_str());
        let err = format!("{:?}", compute_rows(&root).unwrap_err());
        assert!(err.contains("yaml"), "{err}");
    }

    #[test]
    fn json_has_a_fixed_shape_for_every_source_kind() {
        let (_i, idx) = index(&[("yaml", &["0.2.0", "0.3.0"])]);
        let (_p, root) = project(
            "g = { git = \"https://example.invalid/g.git\", tag = \"v1.0.0\" }\nyaml = \"0.2.0\"",
            idx.as_str(),
        );
        let json = to_json(&compute_rows(&root).unwrap());
        let arr = json.as_array().unwrap();
        assert_eq!(arr.len(), 2);
        assert_eq!(arr[0]["name"], "g");
        assert_eq!(arr[0]["status"], "not_checked");
        assert!(arr[0]["pinned"].is_null() && arr[0]["latest"].is_null());
        assert_eq!(arr[1]["name"], "yaml");
        assert_eq!(arr[1]["source"], "registry");
        assert_eq!(arr[1]["pinned"], "0.2.0");
        assert_eq!(arr[1]["latest"], "0.3.0");
        assert_eq!(arr[1]["status"], "outdated");
        let keys0: Vec<_> = arr[0].as_object().unwrap().keys().collect();
        let keys1: Vec<_> = arr[1].as_object().unwrap().keys().collect();
        assert_eq!(keys0, keys1);
    }

    #[test]
    fn check_controls_the_exit_code() {
        let (_i, idx) = index(&[("yaml", &["0.2.0", "0.3.0"])]);
        let (_p, root) = project("yaml = \"0.2.0\"", idx.as_str());
        let rows = compute_rows(&root).unwrap();
        assert_eq!(exit_code(&rows, false), 0);
        assert_eq!(exit_code(&rows, true), OUTDATED_EXIT_CODE);
    }

    #[test]
    fn empty_dependencies_print_a_message_and_empty_json() {
        assert_eq!(to_json(&[]), serde_json::json!([]));
        assert_eq!(to_text(&[]), "No dependencies declared in beamtalk.toml");
    }
}
