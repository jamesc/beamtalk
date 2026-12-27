// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! A package registry of local repositories.

#![allow(dead_code)]

use std::collections::BTreeMap;
use std::fmt::Write as _;
use std::path::{Path, PathBuf};
use tempfile::TempDir;

/// A git registry index and one repository per package, whose tags are its
/// releases. Most tests need one package, `yaml`.
pub struct Registry {
    dir: TempDir,
    versions: BTreeMap<String, Vec<String>>,
}

impl Registry {
    pub fn with_releases(versions: &[&'static str]) -> Self {
        let dir = tempfile::tempdir().unwrap();
        let mut registry = Self {
            dir,
            versions: BTreeMap::new(),
        };
        registry.init_repository("index");
        registry.init_repository("yaml");
        for version in versions {
            registry.publish(version);
        }
        registry
    }

    fn init_repository(&self, name: &str) {
        let repository = self.dir.path().join(name);
        std::fs::create_dir_all(&repository).unwrap();
        super::git(&repository, &["init", "--quiet"]);
    }

    pub fn index(&self) -> PathBuf {
        self.dir.path().join("index")
    }

    /// The repository that the releases of `name` are in.
    #[allow(dead_code)] // some test binaries don't call every helper
    pub fn repository(&self, name: &str) -> PathBuf {
        self.dir.path().join(name)
    }

    pub fn publish(&mut self, version: &str) {
        self.publish_package("yaml", version, "");
    }

    /// Tag `version` in the repository of `name`, with one class, and add it to
    /// the index. `deps` are its `[dependencies]` lines.
    pub fn publish_package(&mut self, name: &str, version: &str, deps: &str) {
        let class = format!("{}{}", name[..1].to_uppercase(), &name[1..]);
        let source = format!("Object subclass: {class}\n");
        self.publish_source(name, version, deps, &format!("src/{class}.bt"), &source);
    }

    /// Like [`Self::publish_package`], with `source` in `file`.
    pub fn publish_source(
        &mut self,
        name: &str,
        version: &str,
        deps: &str,
        file: &str,
        source: &str,
    ) {
        self.publish_files(name, version, deps, &[(file, source)]);
    }

    /// Like [`Self::publish_source`], for a package of several files.
    pub fn publish_files(&mut self, name: &str, version: &str, deps: &str, files: &[(&str, &str)]) {
        let package = self.dir.path().join(name);
        if !package.exists() {
            self.init_repository(name);
        }
        let manifest = super::manifest(name, &format!("[dependencies]\n{deps}\n"));
        super::write_files(&package, &[("beamtalk.toml", &manifest)]);
        super::write_files(&package, files);
        set_version(&package, version);
        commit(&package, version);
        super::git(&package, &["tag", &format!("v{version}")]);

        let versions = self.versions.entry(name.to_string()).or_default();
        versions.push(version.to_string());
        let mut entry = format!("name = \"{name}\"\n");
        for v in versions {
            let _ = write!(
                entry,
                "\n[[versions]]\nversion = \"{v}\"\ngit = \"{}\"\n",
                super::file_url(&package)
            );
        }
        super::write_files(&self.index(), &[(&format!("packages/{name}.toml"), &entry)]);
        commit(&self.index(), version);
    }

    /// Make the index unreachable, as it is to a machine with no network.
    pub fn go_offline(&self) {
        std::fs::rename(self.index(), self.dir.path().join("index.gone")).unwrap();
    }

    /// A new project using this registry, with `deps` as its dependencies.
    pub fn project(&self, deps: &str) -> TempDir {
        let dir = tempfile::tempdir().unwrap();
        let rest = format!(
            "\n[dependencies]\n{deps}\n\n[registry]\nurl = \"{}\"\n",
            super::file_url(&self.index())
        );
        super::write_files(
            dir.path(),
            &[("beamtalk.toml", &super::manifest("app", &rest))],
        );
        dir
    }
}

fn set_version(package: &Path, version: &str) {
    let path = package.join("beamtalk.toml");
    let manifest = std::fs::read_to_string(&path).unwrap();
    let manifest = manifest
        .lines()
        .map(|line| {
            if line.starts_with("version") {
                format!("version = \"{version}\"")
            } else {
                line.to_string()
            }
        })
        .collect::<Vec<_>>()
        .join("\n");
    std::fs::write(path, manifest).unwrap();
}

pub fn commit(repo: &Path, message: &str) {
    super::git(repo, &["add", "."]);
    super::git(
        repo,
        &[
            "-c",
            "commit.gpgsign=false",
            "commit",
            "--quiet",
            "-m",
            message,
        ],
    );
}
