// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The `min-beamtalk` check: does the running toolchain support a project and
//! every package it depends on (BT-6837, ADR 0154 § 10)?
//!
//! **DDD Context:** Build System
//!
//! A package declares the oldest Beamtalk it works on with `[package]
//! min-beamtalk = "0.10.0"`. This leaf holds the one comparison, the one
//! message and the offline scan, for every surface that must agree on them:
//! `beamtalk build` / `test` / `run` / `deps` (which feed it the graph they
//! have just resolved), `beamtalk doctor`, and the compiler port, which runs
//! it when a workspace loads a project for the REPL or MCP.
//!
//! The manifest is read with a plain TOML parse, not the validated reader: a
//! package written for a newer Beamtalk may use keys this one rejects, and
//! that is when its `min-beamtalk` matters most. A malformed value is ignored
//! here (the project's own manifest reader reports its own).

use std::collections::BTreeSet;
use std::fmt::Write as _;

use beamtalk_env::ALLOW_OLDER_TOOLCHAIN_ENV;
use camino::{Utf8Path, Utf8PathBuf};

use crate::dependencies::{read_manifest_dependencies, validate_exact_version};
use crate::dependency_graph::{OfflinePolicy, dependency_checkouts_dir, walk_dependencies};
use beamtalk_core::compilation::DependencySource;

/// A dependency to check, as a caller's walk of the graph found it.
#[derive(Debug, Clone)]
pub struct CheckedDependency {
    /// The name it is declared under.
    pub name: String,
    /// Its checkout root, the directory of its `beamtalk.toml`.
    pub root: Utf8PathBuf,
    /// Whether it comes from the package registry.
    pub from_registry: bool,
    /// Everyone who names it: the package, `None` for the project, and the
    /// registry version it names, if any.
    pub named_by: Vec<(Option<String>, Option<String>)>,
}

/// Which published version of a registry package to use instead.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub enum Alternative {
    /// Not a registry package, or its index entry is not on this machine.
    #[default]
    Unknown,
    /// Every published version needs a newer Beamtalk.
    NoneSupported,
    /// The newest version whose declared minimum the toolchain meets.
    Supported(String),
    /// The newest version that does not need a newer toolchain, but declares
    /// no minimum, so nothing says it was tried on this one.
    Undeclared(String),
}

/// A package that needs a newer Beamtalk than the one running.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TooNew {
    /// The package name.
    pub name: String,
    /// Its version (`?` when the manifest has none).
    pub version: String,
    /// Its `min-beamtalk`.
    pub needs: String,
    /// The packages that depend on it, sorted; empty for the project itself.
    /// Not one that names a lower version than the one in use, which another
    /// package raised (ADR 0171).
    pub required_by: Vec<String>,
    /// Whether it comes from the package registry.
    pub from_registry: bool,
    /// The version to use instead, filled in by a caller that can read the
    /// registry index.
    pub alternative: Alternative,
}

/// `version` without any `-prerelease` and `+build`: the release that a
/// development build counts as.
#[must_use]
pub fn release(version: &str) -> &str {
    version.split(['-', '+']).next().unwrap_or(version)
}

/// `major.minor.patch` of the [`release`] of `version`.
fn release_of(version: &str) -> Option<(u64, u64, u64)> {
    let mut segments = release(version).split('.').map(|s| s.parse::<u64>().ok());
    let release = (segments.next()??, segments.next()??, segments.next()??);
    segments.next().is_none().then_some(release)
}

/// Whether the toolchain `running` meets a `min-beamtalk` of `min`.
///
/// A development build counts as its release: `0.10.0-dev+abc` and
/// `0.10.0-edge+abc` meet `0.10.0`, although `SemVer` sorts a pre-release
/// below it. A malformed `min` ([`validate_exact_version`]) is no requirement.
#[must_use]
pub fn supports(running: &str, min: &str) -> bool {
    if validate_exact_version(min).is_err() {
        return true;
    }
    match (release_of(running), release_of(min)) {
        (Some(running), Some(min)) => running >= min,
        _ => true,
    }
}

/// `[package]` name, version and `min-beamtalk` of the manifest in `root`.
fn read_package(root: &Utf8Path) -> Option<(Option<String>, Option<String>, String)> {
    let content = std::fs::read_to_string(root.join("beamtalk.toml")).ok()?;
    let manifest: toml::Table = content.parse().ok()?;
    let package = manifest.get("package")?;
    let text = |key: &str| Some(package.get(key)?.as_str()?.to_string());
    Some((text("name"), text("version"), text("min-beamtalk")?))
}

/// The project at `project_root` and those of `dependencies` that need a newer
/// Beamtalk than `running`: the project first, the rest in the order given.
#[must_use]
pub fn too_new(
    running: &str,
    project_root: &Utf8Path,
    dependencies: &[CheckedDependency],
) -> Vec<TooNew> {
    let mut found = Vec::new();
    if let Some((name, version, needs)) = read_package(project_root)
        && !supports(running, &needs)
    {
        found.push(TooNew {
            name: name.unwrap_or_else(|| "this project".to_string()),
            version: version.unwrap_or_else(|| "?".to_string()),
            needs,
            required_by: Vec::new(),
            from_registry: false,
            alternative: Alternative::Unknown,
        });
    }
    let project_name = || {
        crate::package::read_package_name(project_root.as_std_path())
            .unwrap_or_else(|| "this project".to_string())
    };
    for dependency in dependencies {
        let Some((_, version, needs)) = read_package(&dependency.root) else {
            continue;
        };
        if supports(running, &needs) {
            continue;
        }
        let names_it = |only_in_use: bool| -> BTreeSet<String> {
            dependency
                .named_by
                .iter()
                .filter(|(_, named)| !only_in_use || named.is_none() || *named == version)
                .map(|(package, _)| package.clone().unwrap_or_else(project_name))
                .collect()
        };
        let mut required_by = names_it(true);
        if required_by.is_empty() {
            // The checkout is older than the manifests.
            required_by = names_it(false);
        }
        found.push(TooNew {
            name: dependency.name.clone(),
            version: version.unwrap_or_else(|| "?".to_string()),
            needs,
            required_by: required_by.into_iter().collect(),
            from_registry: dependency.from_registry,
            alternative: Alternative::Unknown,
        });
    }
    found
}

/// [`too_new`] over whatever is on disk: the project's manifest and the
/// checkouts of its transitive dependencies. Never touches the network; a
/// dependency that was not fetched yet is not checked.
#[must_use]
pub fn too_new_on_disk(running: &str, project_root: &Utf8Path) -> Vec<TooNew> {
    let direct =
        read_manifest_dependencies(&project_root.join("beamtalk.toml")).unwrap_or_default();
    let Ok(outcome) = walk_dependencies(
        project_root,
        direct,
        &dependency_checkouts_dir(project_root),
        &mut OfflinePolicy,
    );
    let dependencies: Vec<CheckedDependency> = outcome
        .dependencies
        .into_iter()
        .map(|d| CheckedDependency {
            from_registry: matches!(d.source, DependencySource::Registry { .. }),
            // An override is the project's own doing, whoever else names it.
            named_by: if d.overridden {
                vec![(None, None)]
            } else {
                d.named_by
                    .into_iter()
                    .map(|by| match by.source {
                        DependencySource::Registry { version } => (by.package, Some(version)),
                        _ => (by.package, None),
                    })
                    .collect()
            },
            name: d.name,
            root: d.root,
        })
        .collect();
    too_new(running, project_root, &dependencies)
}

/// Whether the value of [`ALLOW_OLDER_TOOLCHAIN_ENV`] asks for a warning
/// instead of an error.
#[must_use]
pub fn allowed_by(value: Option<&str>) -> bool {
    value == Some("1")
}

/// The message naming every package in `packages`, the same on every surface.
#[must_use]
pub fn message(running: &str, packages: &[TooNew]) -> String {
    let running_release = release(running);
    let mut out =
        format!("This project needs a newer Beamtalk than the one running ({running}):\n\n");
    for package in packages {
        let role = if package.required_by.is_empty() {
            " (this project)".to_string()
        } else {
            format!(" (required by {})", package.required_by.join(", "))
        };
        let _ = writeln!(
            out,
            "  {} {}{role} needs Beamtalk {} or newer",
            package.name, package.version, package.needs
        );
        let _ = match &package.alternative {
            Alternative::Unknown => Ok(()),
            Alternative::NoneSupported => writeln!(
                out,
                "    no published version supports Beamtalk {running_release}"
            ),
            Alternative::Supported(version) => writeln!(
                out,
                "    the newest version that supports Beamtalk {running_release} is {version}"
            ),
            Alternative::Undeclared(version) => writeln!(
                out,
                "    the newest version that does not ask for a newer Beamtalk is {version} \
                 (it declares no min-beamtalk)"
            ),
        };
    }
    let remedy = if packages.iter().all(|p| p.required_by.is_empty()) {
        "Update Beamtalk."
    } else {
        "Update Beamtalk, or depend on versions that support this one."
    };
    let _ = write!(
        out,
        "\n{remedy} To continue anyway, set {ALLOW_OLDER_TOOLCHAIN_ENV}=1; \
         the code may then fail to compile, or crash while it runs."
    );
    out
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::fs;

    fn utf8(dir: &tempfile::TempDir) -> Utf8PathBuf {
        Utf8PathBuf::from_path_buf(dir.path().to_path_buf()).unwrap()
    }

    fn write_package(root: &Utf8Path, name: &str, min: Option<&str>, rest: &str) {
        fs::create_dir_all(root).unwrap();
        let min = min.map_or_else(String::new, |m| format!("min-beamtalk = \"{m}\"\n"));
        fs::write(
            root.join("beamtalk.toml"),
            format!("[package]\nname = \"{name}\"\nversion = \"0.3.0\"\n{min}{rest}"),
        )
        .unwrap();
    }

    #[test]
    fn supports_compares_releases_numerically() {
        for (running, min, expected) in [
            ("0.10.0", "0.10.0", true),
            ("0.10.1", "0.10.0", true),
            ("0.10.0", "0.9.9", true),
            ("1.0.0", "0.10.0", true),
            ("0.9.0", "0.10.0", false),
            ("0.10.0", "0.10.1", false),
        ] {
            assert_eq!(supports(running, min), expected, "{running} vs {min}");
        }
    }

    #[test]
    fn a_development_build_counts_as_its_release() {
        for running in [
            "0.10.0-dev+abc1234",
            "0.10.0-dev+abc1234.dirty.0f3a",
            "0.10.0-edge+4150efd",
            "0.10.0-nightly+4150efd",
        ] {
            assert!(supports(running, "0.10.0"), "{running}");
            assert!(!supports(running, "0.10.1"), "{running}");
        }
    }

    #[test]
    fn a_malformed_minimum_is_no_requirement() {
        for min in [">=99.0", "99", "99.0.0.0", "99.0.0-rc.1", ""] {
            assert!(supports("0.9.0", min), "{min}");
        }
    }

    #[test]
    fn a_raised_version_is_required_by_who_raised_it() {
        let temp = tempfile::TempDir::new().unwrap();
        let root = utf8(&temp).join("app");
        write_package(
            &root,
            "app",
            None,
            "\n[dependencies]\nhttp = \"0.2.0\"\nlinear = \"0.3.0\"\n",
        );
        let deps = dependency_checkouts_dir(&root);
        write_package(
            &deps.join("linear"),
            "linear",
            None,
            "\n[dependencies]\nhttp = \"0.3.0\"\n",
        );
        write_package(&deps.join("http"), "http", Some("0.12.0"), "");
        let found = too_new_on_disk("0.11.0", &root);
        assert_eq!(found[0].name, "http");
        assert_eq!(found[0].required_by, ["linear"]);
    }

    #[test]
    fn on_disk_scan_covers_the_project_path_git_and_indirect_dependencies() {
        let temp = tempfile::TempDir::new().unwrap();
        let root = utf8(&temp).join("app");
        write_package(
            &root,
            "app",
            Some("0.11.0"),
            "\n[dependencies]\nlocal = { path = \"../local\" }\nfetched = \"0.3.0\"\n\
             old = { git = \"https://example.com/old\", tag = \"v0.3.0\" }\n",
        );
        write_package(&utf8(&temp).join("local"), "local", Some("0.10.0"), "");
        let deps = dependency_checkouts_dir(&root);
        write_package(
            &deps.join("fetched"),
            "fetched",
            None,
            "\n[dependencies]\ndeep = { git = \"https://example.com/deep\", tag = \"v0.3.0\" }\n",
        );
        write_package(&deps.join("deep"), "deep", Some("0.12.0"), "");
        write_package(&deps.join("old"), "old", Some("0.9.0"), "");

        let found = too_new_on_disk("0.9.0", &root);
        let summary: Vec<_> = found
            .iter()
            .map(|p| (p.name.as_str(), p.needs.as_str(), p.required_by.join(",")))
            .collect();
        assert_eq!(
            summary,
            [
                ("app", "0.11.0", String::new()),
                ("local", "0.10.0", "app".to_string()),
                ("deep", "0.12.0", "fetched".to_string()),
            ]
        );
        assert!(too_new_on_disk("0.12.0-dev+abc", &root).is_empty());
    }

    #[test]
    fn a_manifest_this_toolchain_cannot_parse_is_still_checked() {
        let temp = tempfile::TempDir::new().unwrap();
        let root = utf8(&temp);
        write_package(
            &root,
            "app",
            Some("0.11.0"),
            "new-key = 1\n\n[dependencies]\nx = { oci = \"later\" }\n",
        );
        assert_eq!(too_new_on_disk("0.9.0", &root).len(), 1);
    }

    #[test]
    fn message_names_every_package_once() {
        let package = |name: &str, required_by: &[&str], alternative| TooNew {
            name: name.to_string(),
            version: "0.3.0".to_string(),
            needs: "0.10.0".to_string(),
            required_by: required_by.iter().map(ToString::to_string).collect(),
            from_registry: true,
            alternative,
        };
        let text = message(
            "0.9.0-dev+abc",
            &[
                package("app", &[], Alternative::Unknown),
                package("exdura", &["app"], Alternative::Supported("0.2.1".into())),
                package(
                    "yaml",
                    &["app", "exdura"],
                    Alternative::Undeclared("0.2.0".into()),
                ),
                package("json", &["yaml"], Alternative::NoneSupported),
            ],
        );
        assert_eq!(
            text,
            "This project needs a newer Beamtalk than the one running (0.9.0-dev+abc):\n\n  \
             app 0.3.0 (this project) needs Beamtalk 0.10.0 or newer\n  \
             exdura 0.3.0 (required by app) needs Beamtalk 0.10.0 or newer\n    \
             the newest version that supports Beamtalk 0.9.0 is 0.2.1\n  \
             yaml 0.3.0 (required by app, exdura) needs Beamtalk 0.10.0 or newer\n    \
             the newest version that does not ask for a newer Beamtalk is 0.2.0 \
             (it declares no min-beamtalk)\n  \
             json 0.3.0 (required by yaml) needs Beamtalk 0.10.0 or newer\n    \
             no published version supports Beamtalk 0.9.0\n\n\
             Update Beamtalk, or depend on versions that support this one. To continue \
             anyway, set BEAMTALK_ALLOW_OLDER_TOOLCHAIN=1; the code may then fail to \
             compile, or crash while it runs."
        );
    }

    #[test]
    fn only_the_value_1_allows_an_older_toolchain() {
        assert!(allowed_by(Some("1")));
        assert!(!allowed_by(Some("0")));
        assert!(!allowed_by(Some("")));
        assert!(!allowed_by(None));
    }
}
