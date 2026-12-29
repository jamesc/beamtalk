// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The record a build leaves of what each `.bt` file of the project was compiled
//! from and against: the beam-hash sidecar in the build directory.
//!
//! **DDD Context:** Build System
//!
//! `beamtalk build` writes it and decides with it which files to compile
//! (`build::changes` in `beamtalk-cli`). A running workspace asks the compiler port
//! with it, when a dependency changed, which files that cannot have reached
//! ([`unaffected`], BT-7365). So its format is here, once.

use std::collections::{BTreeSet, HashMap};
use std::time::UNIX_EPOCH;

use beamtalk_core::semantic_analysis::consulted::ConsultedSurface;
use camino::{Utf8Path, Utf8PathBuf};
use serde::{Deserialize, Serialize};

use crate::content_hash::content_hash_of;
use crate::file_declarations::FileDeclarations;

/// Name of the sidecar file recording, for each source file, the content
/// hash that produced its currently-compiled `.beam`.
pub const BEAM_HASH_CACHE_FILENAME: &str = ".beamtalk-beam-hashes.json";

/// Format version for the beam-hash sidecar. Bump when the layout changes or
/// the meaning of a stored key does (2: a file keys on the slice of the
/// cross-file surface it consulted, BT-4690).
pub const BEAM_HASH_CACHE_VERSION: u32 = 2;

/// On-disk representation of the beam-hash sidecar.
#[derive(Debug, Default, Serialize, Deserialize)]
pub struct BeamHashCache {
    /// Format version — if this doesn't match `BEAM_HASH_CACHE_VERSION` the
    /// cache is discarded silently (every file is then treated as changed
    /// until the next successful build repopulates it).
    pub version: u32,
    /// The version of the compiler that wrote it. Another one can look up other names for the
    /// same source, so its record tells a workspace nothing ([`unaffected`]). `beamtalk build`
    /// compiles all files then anyway, by its provenance stamp. Compilers built from different
    /// uncommitted edits are not told apart.
    #[serde(default)]
    pub compiler: String,
    /// Source path (as string) → content hash of the source that produced
    /// the `.beam` currently on disk for it.
    pub hashes: HashMap<String, String>,
}

/// Marks a sidecar key stored relative to the sidecar's own directory
/// (BT-5391). No real path starts with `\0`.
const RELATIVE_KEY_MARKER: char = '\0';

/// The on-disk form of the per-file key `key` (a source path, possibly with a
/// `\0own`-style suffix) in a sidecar under `build_dir` (BT-5391).
///
/// Source paths are spelled however the build was asked for: `beamtalk build`
/// gives `./src/a.bt`, `beamtalk run .` an absolute `/home/u/app/src/a.bt`.
/// Both name the same file, and `build_dir` is spelled with the same prefix
/// (`./_build/dev/ebin`, `/home/u/app/_build/dev/ebin`), so storing the key
/// relative to `build_dir` (`\0../../../src/a.bt`) gives one entry whichever
/// command built last. A key that shares no such prefix with `build_dir` is
/// stored as it is.
#[must_use]
pub fn stored_key(build_dir: &Utf8Path, key: &str) -> String {
    use camino::Utf8Component;
    let key_path = Utf8Path::new(key);
    if key_path.is_absolute() != build_dir.is_absolute() {
        return key.to_string();
    }
    let base: Vec<Utf8Component<'_>> = build_dir.components().collect();
    let parts: Vec<Utf8Component<'_>> = key_path.components().collect();
    let common = base.iter().zip(&parts).take_while(|(a, b)| a == b).count();
    let ups = &base[common..];
    let rest = &parts[common..];
    // Only plain names on both sides: a `..` in `ups` cannot be climbed back
    // out of, and one in `rest` would read as another climb on load.
    let plain = |c: &Utf8Component<'_>| matches!(c, Utf8Component::Normal(_));
    if rest.is_empty() || !ups.iter().all(plain) || !rest.iter().all(plain) {
        return key.to_string();
    }
    let mut relative = String::new();
    relative.push(RELATIVE_KEY_MARKER);
    for _ in ups {
        relative.push_str("../");
    }
    relative.push_str(rest.iter().collect::<Utf8PathBuf>().as_str());
    relative
}

/// The inverse of [`stored_key`]: the in-memory key for the stored `key`,
/// spelled with `build_dir`'s prefix. `None` (the entry is dropped, a cache
/// miss) when the relative key climbs above all of `build_dir`.
#[must_use]
pub fn loaded_key(build_dir: &Utf8Path, key: &str) -> Option<String> {
    let Some(mut relative) = key.strip_prefix(RELATIVE_KEY_MARKER) else {
        return Some(key.to_string());
    };
    let mut base = build_dir.to_path_buf();
    while let Some(rest) = relative.strip_prefix("../") {
        if !base.pop() {
            return None;
        }
        relative = rest;
    }
    Some(base.join(relative).into_string())
}

/// The synthetic sidecar key stashing `source_file`'s own-content-only hash
/// (as opposed to its combined-with-protocols hash, stored under the file's
/// own path) — see `detect_changes`'s doc for why this shares the existing
/// beam-hash sidecar rather than needing a second cache file. `\0` can never
/// appear in a real path, so this can never collide with one.
#[must_use]
pub fn own_hash_key(source_file: &Utf8Path) -> String {
    format!("{source_file}\u{0}own")
}

/// The synthetic sidecar key stashing the content hash of the `.beam` that
/// `source_file` compiled to (BT-5417), so a build notices an output that was
/// changed or corrupted after it was written. `\0` can never appear in a real
/// path, so this can never collide with one.
#[must_use]
pub fn beam_output_key(source_file: &Utf8Path) -> String {
    format!("{source_file}\u{0}beam")
}

/// The sidecar key stashing a file's consulted surface next to its beam hash
/// (the way `own_hash_key` stashes the own-content hash). `\0` can never
/// appear in a real path, so this cannot collide with one.
#[must_use]
pub fn consulted_key(source_file: &camino::Utf8Path) -> String {
    format!("{source_file}\u{0}consulted")
}

/// Encode a consulted surface for the sidecar.
#[must_use]
pub fn encode_surface(surface: &ConsultedSurface) -> String {
    serde_json::json!({
        "n": surface.names.iter().map(AsRef::as_ref).collect::<Vec<&str>>(),
        "c": surface.scanned_classes,
        "p": surface.scanned_protocols,
        "a": surface.scanned_aliases,
        "s": surface.alias_seeding,
    })
    .to_string()
}

/// Decode a sidecar entry; `None` for anything unreadable, which makes the
/// file key on the full hash.
#[must_use]
pub fn decode_surface(text: &str) -> Option<ConsultedSurface> {
    let value: serde_json::Value = serde_json::from_str(text).ok()?;
    let flag = |k: &str| value.get(k).and_then(serde_json::Value::as_bool);
    Some(ConsultedSurface {
        names: value
            .get("n")?
            .as_array()?
            .iter()
            .map(|n| n.as_str().map(Into::into))
            .collect::<Option<_>>()?,
        scanned_classes: flag("c")?,
        scanned_protocols: flag("p")?,
        scanned_aliases: flag("a")?,
        alias_seeding: flag("s")?,
    })
}

/// The names that changed in the dependencies of a project.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Changed {
    /// Classes, protocols and `type` aliases.
    pub names: BTreeSet<String>,
}

impl Changed {
    /// Add everything that `source`, a file that is new, gone or another one, declares.
    /// `false` when that cannot be told, as it does not parse.
    #[must_use]
    pub fn add_source(&mut self, source: &str) -> bool {
        let FileDeclarations {
            classes,
            protocols,
            type_aliases,
            complete,
        } = crate::file_declarations::of_source(source);
        self.names.extend(classes);
        self.names.extend(protocols);
        self.names
            .extend(type_aliases.iter().map(|alias| alias.name.to_string()));
        complete
    }

    /// Whether a compile that looked up `surface` could come out another way now. That it
    /// took in the aliases there are (`alias_seeding`) is for the warnings about two of one
    /// name, and does not change its code.
    fn reaches(&self, surface: &ConsultedSurface) -> bool {
        surface.scanned_all()
            || surface
                .names
                .iter()
                .any(|name| self.names.contains(name.as_str()))
    }
}

/// Those of `files`, each a source with the module it is compiled to, that `changed`
/// cannot have reached: the `.beam` in `build_dir` is the one the last build made from
/// the source as it is now, and that compile looked up nothing that changed.
///
/// `changed` must have every name that changed since `since`, in seconds of Unix time. An
/// older record is of a build that did not see the dependencies as they were then, so it
/// does not count, nor does one of another compiler than `compiler`. A file that the record
/// does not tell about is not in the answer.
#[must_use]
pub fn unaffected(
    build_dir: &Utf8Path,
    compiler: &str,
    since: u64,
    changed: &Changed,
    files: Vec<(Utf8PathBuf, String)>,
) -> Vec<Utf8PathBuf> {
    let path = build_dir.join(BEAM_HASH_CACHE_FILENAME);
    let Some(record) = std::fs::metadata(&path)
        .and_then(|metadata| metadata.modified())
        .ok()
        .and_then(|written| written.duration_since(UNIX_EPOCH).ok())
        .filter(|written| written.as_secs() >= since)
        .and_then(|_| std::fs::read_to_string(&path).ok())
        .and_then(|text| serde_json::from_str::<BeamHashCache>(&text).ok())
        .filter(|record| record.version == BEAM_HASH_CACHE_VERSION && record.compiler == compiler)
    else {
        return Vec::new();
    };
    let recorded = |key: String| record.hashes.get(&stored_key(build_dir, &key));
    let is_hash_of = |key: String, file: &Utf8Path| {
        recorded(key).is_some_and(|hash| content_hash_of(file).as_ref() == Some(hash))
    };
    files
        .into_iter()
        .filter(|(source, module)| {
            // A build that failed takes away this one alone.
            recorded(source.to_string()).is_some()
                && recorded(consulted_key(source))
                    .and_then(|text| decode_surface(text))
                    .is_some_and(|surface| !changed.reaches(&surface))
                && is_hash_of(own_hash_key(source), source)
                && is_hash_of(
                    beam_output_key(source),
                    &build_dir.join(format!("{module}.beam")),
                )
        })
        .map(|(source, _)| source)
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    /// BT-5391: a key is stored relative to the sidecar's directory, so the
    /// relative and absolute spellings of one project share it, and loading
    /// gives it back in the loader's own spelling.
    #[cfg(unix)] // the expected strings use `/`
    #[test]
    fn stored_keys_are_spelling_independent() {
        let rel_dir = Utf8Path::new("./_build/dev/ebin");
        let abs_dir = Utf8Path::new("/home/u/app/_build/dev/ebin");
        for suffix in ["", "\u{0}own", "\u{0}consulted"] {
            let rel = stored_key(rel_dir, &format!("./src/a.bt{suffix}"));
            let abs = stored_key(abs_dir, &format!("/home/u/app/src/a.bt{suffix}"));
            assert_eq!(rel, abs);
            assert_eq!(
                loaded_key(rel_dir, &abs).unwrap(),
                format!("./src/a.bt{suffix}")
            );
            assert_eq!(
                loaded_key(abs_dir, &rel).unwrap(),
                format!("/home/u/app/src/a.bt{suffix}")
            );
        }
        // A manifest-less single-file build: `build/` beside `a.bt`.
        let key = stored_key(Utf8Path::new("build"), "a.bt");
        assert_eq!(loaded_key(Utf8Path::new("build"), &key).unwrap(), "a.bt");
        // Keys with no shared prefix, and keys from before BT-5391, load as
        // they are.
        assert_eq!(stored_key(abs_dir, "src/a.bt"), "src/a.bt");
        let outside = stored_key(Utf8Path::new("./_build/dev/ebin"), "./../lib/a.bt");
        assert_eq!(
            outside, "./../lib/a.bt",
            "a `..` below the prefix is kept as is"
        );
        assert_eq!(loaded_key(abs_dir, "./src/a.bt").unwrap(), "./src/a.bt");
        // A key that climbs above the directory is a miss, not a wrong path.
        assert_eq!(loaded_key(Utf8Path::new("ebin"), "\u{0}../../a.bt"), None);
    }

    #[test]
    fn a_surface_survives_the_sidecar_round_trip() {
        let original = ConsultedSurface {
            names: ["A", "B"].iter().map(|n| (*n).into()).collect(),
            scanned_classes: true,
            scanned_protocols: false,
            scanned_aliases: true,
            alias_seeding: true,
        };
        assert_eq!(decode_surface(&encode_surface(&original)), Some(original));
    }

    #[test]
    fn an_unreadable_sidecar_entry_decodes_to_nothing() {
        for text in ["", "not json", "{}", "{\"n\":[1],\"c\":false}", "[]"] {
            assert_eq!(decode_surface(text), None, "{text:?}");
        }
    }

    /// A project with the built files `a.bt`, which looked up `Low`, and `b.bt`, which
    /// looked up `Other`, and what is not reached when `changed` did.
    struct Built {
        _dir: tempfile::TempDir,
        root: Utf8PathBuf,
        hashes: HashMap<String, String>,
        /// The one that asks. `1.0` wrote the record.
        compiler: &'static str,
    }

    impl Built {
        fn new(surface: impl Fn(&str) -> ConsultedSurface) -> Self {
            let dir = tempfile::tempdir().expect("tempdir");
            let root = Utf8PathBuf::from_path_buf(dir.path().to_path_buf()).expect("utf-8");
            let build_dir = root.join("_build/dev/ebin");
            std::fs::create_dir_all(&build_dir).expect("mkdir");
            let mut hashes = HashMap::new();
            for name in ["a", "b"] {
                let source = root.join(format!("{name}.bt"));
                let beam = build_dir.join(format!("bt@{name}.beam"));
                std::fs::write(&source, format!("source of {name}")).expect("write");
                std::fs::write(&beam, format!("beam of {name}")).expect("write");
                for (key, value) in [
                    (source.to_string(), "all of its inputs".to_string()),
                    (own_hash_key(&source), content_hash_of(&source).unwrap()),
                    (beam_output_key(&source), content_hash_of(&beam).unwrap()),
                    (consulted_key(&source), encode_surface(&surface(name))),
                ] {
                    hashes.insert(stored_key(&build_dir, &key), value);
                }
            }
            Self {
                _dir: dir,
                root,
                hashes,
                compiler: "1.0",
            }
        }

        fn looked_up(name: &str) -> ConsultedSurface {
            ConsultedSurface {
                names: [if name == "a" { "Low" } else { "Other" }.into()].into(),
                alias_seeding: true,
                ..ConsultedSurface::default()
            }
        }

        fn unaffected(&self, version: u32, changed: &Changed) -> Vec<String> {
            self.unaffected_since(0, version, changed)
        }

        fn unaffected_since(&self, since: u64, version: u32, changed: &Changed) -> Vec<String> {
            let build_dir = self.root.join("_build/dev/ebin");
            let record = BeamHashCache {
                version,
                compiler: "1.0".to_string(),
                hashes: self.hashes.clone(),
            };
            let text = serde_json::to_string(&record).expect("json");
            std::fs::write(build_dir.join(BEAM_HASH_CACHE_FILENAME), text).expect("write");
            let files = ["a", "b", "new"]
                .map(|name| (self.root.join(format!("{name}.bt")), format!("bt@{name}")));
            unaffected(&build_dir, self.compiler, since, changed, files.into())
                .iter()
                .map(|path| path.file_stem().unwrap_or_default().to_string())
                .collect()
        }
    }

    fn changed(source: &str) -> Changed {
        let mut changed = Changed::default();
        assert!(changed.add_source(source));
        changed
    }

    #[test]
    fn a_file_that_looked_up_what_changed_is_affected() {
        let built = Built::new(Built::looked_up);
        let ask = |source| built.unaffected(BEAM_HASH_CACHE_VERSION, &changed(source));
        assert_eq!(ask("Object subclass: Low\n"), ["b"]);
        assert_eq!(ask("Protocol define: Other\n  one -> Integer\n"), ["a"]);
        assert_eq!(ask("Object subclass: Third\n"), ["a", "b"]);
        assert_eq!(ask("type Low = Integer\n"), ["b"]);
    }

    #[test]
    fn a_file_that_went_through_all_classes_is_affected_by_any() {
        let built = Built::new(|name| ConsultedSurface {
            scanned_classes: name == "a",
            ..Built::looked_up(name)
        });
        let third = changed("Object subclass: Third\n");
        assert_eq!(built.unaffected(BEAM_HASH_CACHE_VERSION, &third), ["b"]);
    }

    #[test]
    fn a_file_that_is_not_as_it_was_built_is_affected() {
        let third = changed("Object subclass: Third\n");
        let built = Built::new(Built::looked_up);
        std::fs::write(built.root.join("a.bt"), "edited").expect("write");
        assert_eq!(built.unaffected(BEAM_HASH_CACHE_VERSION, &third), ["b"]);
        std::fs::write(built.root.join("_build/dev/ebin/bt@b.beam"), "other").expect("write");
        assert!(built.unaffected(BEAM_HASH_CACHE_VERSION, &third).is_empty());
    }

    #[test]
    fn a_file_of_a_build_that_failed_is_affected() {
        let mut built = Built::new(Built::looked_up);
        let build_dir = built.root.join("_build/dev/ebin");
        let source = built.root.join("a.bt");
        built
            .hashes
            .remove(&stored_key(&build_dir, source.as_str()));
        let third = changed("Object subclass: Third\n");
        assert_eq!(built.unaffected(BEAM_HASH_CACHE_VERSION, &third), ["b"]);
    }

    #[test]
    fn a_record_of_another_version_or_an_earlier_time_tells_nothing() {
        let mut built = Built::new(Built::looked_up);
        let third = changed("Object subclass: Third\n");
        let in_an_hour = std::time::SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .expect("now")
            .as_secs()
            + 3600;
        let early = built.unaffected_since(in_an_hour, BEAM_HASH_CACHE_VERSION, &third);
        assert!(early.is_empty());
        assert!(
            built
                .unaffected(BEAM_HASH_CACHE_VERSION + 1, &third)
                .is_empty()
        );
        built.compiler = "1.1";
        assert!(built.unaffected(BEAM_HASH_CACHE_VERSION, &third).is_empty());
    }

    #[test]
    fn a_source_that_does_not_parse_is_not_known() {
        assert!(!Changed::default().add_source("Object subclass: A\n  one => (\n"));
    }
}
