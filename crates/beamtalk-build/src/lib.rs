// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Shared build-script helpers for beamtalk crates.
//!
//! Provides `emit_beamtalk_version` which reads the workspace `VERSION` file
//! and git state, then exposes the `BEAMTALK_VERSION` compile-time env var
//! (exact-match identity) and `BEAMTALK_BUILD_ID` (human-facing, BT-4812).
//! Also provides `emit_spec_mapping_stamp`, which hashes
//! `beamtalk_spec_reader.erl` and exposes the result as
//! `BEAMTALK_SPEC_MAPPING_STAMP`.
//!
//! # Usage
//!
//! In a crate's `build.rs`:
//!
//! ```rust,ignore
//! fn main() {
//!     let manifest_dir = std::env::var("CARGO_MANIFEST_DIR").expect("CARGO_MANIFEST_DIR not set");
//!     let workspace_root = std::path::Path::new(&manifest_dir)
//!         .parent()
//!         .and_then(std::path::Path::parent)
//!         .expect("Cannot find workspace root");
//!     beamtalk_build::emit_beamtalk_version(workspace_root);
//! }
//! ```

use beamtalk_cerl_doc::hash::fnv1a_64;
use std::fs;
use std::path::Path;
use std::process::Command;

/// Read VERSION file and git state, then expose `BEAMTALK_VERSION` at compile time.
///
/// On a release tag: `0.2.0`
/// Off a tag:        `0.2.0-dev+abc1234`
/// Edge / nightly:   `0.2.0-edge+abc1234` (from `BEAMTALK_BUILD_CHANNEL`)
///
/// # Panics
///
/// Panics if the `VERSION` file cannot be read, is empty, or contains
/// characters outside `[A-Za-z0-9.+-]`.
pub fn emit_beamtalk_version(workspace_root: &Path) {
    let version_file = workspace_root.join("VERSION");
    println!("cargo:rerun-if-changed={}", version_file.display());

    // Track git state so version is recomputed on new commits/tags.
    // Uses `git rev-parse --git-path` to resolve each path correctly in both
    // regular repos and worktrees (where HEAD is worktree-private but refs
    // and packed-refs live in the shared git-common-dir).
    // Only paths that exist: Cargo reruns a build script on every build while
    // one of its rerun-if-changed paths is missing, and a fresh CI checkout has
    // no `packed-refs`, so beamtalk-cli and beamtalk-compiler-port (and every
    // crate above them) recompiled on every cargo command (BT-3879). Refs
    // packed into a later `packed-refs` leave `refs/heads`/`refs/tags`, so
    // that change still reruns the script.
    for p in ["HEAD", "refs/heads", "refs/tags", "packed-refs"] {
        if let Some(path) = git_path(p).filter(|path| Path::new(path).exists()) {
            println!("cargo:rerun-if-changed={path}");
        }
    }

    let base = fs::read_to_string(&version_file)
        .unwrap_or_else(|e| panic!("Failed to read {}: {e}", version_file.display()));
    let base = base.trim();
    assert!(
        !base.is_empty(),
        "VERSION file is empty: {}",
        version_file.display()
    );
    assert!(
        base.chars()
            .all(|c| c.is_ascii_alphanumeric() || matches!(c, '.' | '-' | '+')),
        "VERSION contains invalid characters (allowed: [A-Za-z0-9.+-]): {}",
        version_file.display()
    );

    println!("cargo:rerun-if-env-changed={ENV_BUILD_CHANNEL}");
    println!("cargo:rerun-if-env-changed={ENV_BUILD_COMMIT}");
    let channel = env_nonempty(ENV_BUILD_CHANNEL);
    let on_tag = git_on_tag();

    // The exact-match identity: the workspace handshake, the build stamp,
    // release provenance and (via `scripts/version.escript`, which applies
    // the same rule) the Erlang app `vsn`. An edge/nightly build names its
    // channel here too (BT-5378), so a release it builds never says `-dev`.
    let sha = build_commit();
    let version = compose_version(&BuildInputs {
        base,
        on_tag,
        sha: sha.as_deref(),
        dirty: false,
        channel: channel.as_deref(),
        date: None,
    });
    println!("cargo:rustc-env=BEAMTALK_VERSION={version}");

    // Human-facing build identity (BT-4812): `BEAMTALK_VERSION` plus a
    // `dirty` marker and the commit date for `--version`.
    let index = git_path("index").filter(|path| Path::new(path).exists());
    if let Some(path) = index {
        // `git add`/`commit`/`status` rewrite the index, so a dirty marker is
        // refreshed on the next build after the tree is staged or committed.
        println!("cargo:rerun-if-changed={path}");
    }
    let date = sha.as_deref().and_then(git_commit_date);
    let id = compose_build_id(&BuildInputs {
        base,
        on_tag,
        sha: sha.as_deref(),
        dirty: git_dirty(),
        channel: channel.as_deref(),
        date: date.as_deref(),
    });
    println!("cargo:rustc-env=BEAMTALK_BUILD_ID={id}");
}

/// Expose `BEAMTALK_DIRTY_TAG` at compile time (BT-5074).
///
/// `BEAMTALK_VERSION` is the exact-match identity (handshake, app `vsn`,
/// release provenance) and carries no dirty marker, so two different
/// uncommitted compilers share one version string. The provenance stamp also
/// records this tag, which names the uncommitted compiler sources themselves:
/// `dirty.<hash>` over the tracked diff plus every untracked, non-ignored file
/// under the compiler's source paths, empty for a clean tree.
///
/// Call it from one crate's build script (the CLI, the only reader): it
/// watches the sources, so every crate calling it would rebuild on each edit.
pub fn emit_dirty_tag(workspace_root: &Path) {
    for path in DIRTY_PATHS {
        println!(
            "cargo:rerun-if-changed={}",
            workspace_root.join(path).display()
        );
    }
    println!(
        "cargo:rustc-env=BEAMTALK_DIRTY_TAG={}",
        dirty_tag(workspace_root).unwrap_or_default()
    );
}

/// The paths whose uncommitted state makes a compiler "dirty".
const DIRTY_PATHS: [&str; 4] = ["crates", "Cargo.toml", "Cargo.lock", "VERSION"];

fn dirty_tag(workspace_root: &Path) -> Option<String> {
    let git = |args: &[&str]| {
        Command::new("git")
            .current_dir(workspace_root)
            .args(args)
            .args(["--"])
            .args(DIRTY_PATHS)
            .output()
            .ok()
            .filter(|o| o.status.success())
            .map(|o| o.stdout)
            .unwrap_or_default()
    };
    // Pin the format so the hash depends only on the tree: `--binary` keeps
    // binary edits distinct, and the `--no-*` flags ignore machine-local
    // `diff.external` / `textconv` / colour config.
    let diff = git(&[
        "diff",
        "--binary",
        "--no-ext-diff",
        "--no-textconv",
        "--no-color",
        "HEAD",
    ]);
    let untracked = git(&["ls-files", "--others", "--exclude-standard", "-z"]);
    let mut input = diff;
    for rel in untracked.split(|b| *b == 0).filter(|p| !p.is_empty()) {
        // Delimit each record (NUL-framed path, length-prefixed content) so
        // different file sets cannot produce the same bytes.
        input.push(0);
        input.extend_from_slice(rel);
        input.push(0);
        if let Ok(rel) = std::str::from_utf8(rel) {
            let content = fs::read(workspace_root.join(rel)).unwrap_or_default();
            input.extend_from_slice(&(content.len() as u64).to_le_bytes());
            input.extend(content);
        }
    }
    compose_dirty_tag(!input.is_empty(), &input)
}

/// The marker for `content` (the uncommitted diff and untracked files):
/// `None` when the tree is clean, otherwise `dirty.<hash of content>` so each
/// distinct set of uncommitted compiler edits is a distinct provenance.
#[must_use]
pub fn compose_dirty_tag(dirty: bool, content: &[u8]) -> Option<String> {
    dirty.then(|| format!("dirty.{:016x}", fnv1a_64(content)))
}

/// Env var naming the distribution channel (`edge`, `nightly`) of a CI build.
/// Set by `edge.yml` / `nightly.yml`; unset for local and release builds.
const ENV_BUILD_CHANNEL: &str = "BEAMTALK_BUILD_CHANNEL";
/// Env var carrying the commit being built, for builds without a `.git`
/// directory (source tarballs). Falls back to `git rev-parse` when unset.
const ENV_BUILD_COMMIT: &str = "BEAMTALK_BUILD_COMMIT";
const SHORT_SHA_LEN: usize = 7;

/// Everything [`compose_build_id`] needs, gathered by [`emit_beamtalk_version`].
#[derive(Debug, Clone, Copy)]
pub struct BuildInputs<'a> {
    /// Trimmed contents of the workspace `VERSION` file.
    pub base: &'a str,
    /// `HEAD` is exactly a git tag.
    pub on_tag: bool,
    /// Short commit, from `BEAMTALK_BUILD_COMMIT` or `git rev-parse`.
    pub sha: Option<&'a str>,
    /// The working tree has uncommitted changes to tracked files.
    pub dirty: bool,
    /// `edge` / `nightly` from `BEAMTALK_BUILD_CHANNEL`; `None` otherwise.
    pub channel: Option<&'a str>,
    /// Commit date (`YYYY-MM-DD`) of `sha`, when git can tell.
    pub date: Option<&'a str>,
}

/// Compose the human-facing build identity shown by `--version` and the REPL
/// banner. Always begins with the plain `VERSION` so anything parsing
/// `beamtalk <semver>` keeps working.
///
/// | Build                    | Result                                  |
/// |--------------------------|-----------------------------------------|
/// | Tagged release, clean    | `0.4.0`                                 |
/// | Edge / nightly           | `0.4.0-edge+2ce49a8 (2026-11-14)`       |
/// | Local checkout           | `0.4.0-dev+2ce49a8 (2026-11-14)`        |
/// | Local, uncommitted edits | `0.4.0-dev+2ce49a8.dirty (2026-11-14)`  |
/// | No git metadata          | `0.4.0`                                 |
///
/// An explicit channel beats the tag check, so a rolling `edge` tag that
/// happens to point at `HEAD` cannot masquerade as a release.
///
/// # Panics
///
/// Panics if `channel` contains characters outside `[A-Za-z0-9-]` (it ends up
/// in a semver pre-release identifier).
#[must_use]
pub fn compose_build_id(inputs: &BuildInputs<'_>) -> String {
    let BuildInputs {
        base,
        on_tag,
        dirty,
        date,
        ..
    } = *inputs;
    // A dirty tagged checkout is not a release.
    let version = compose_version(&BuildInputs {
        on_tag: on_tag && !dirty,
        ..*inputs
    });
    if version == base {
        // A release, or no git metadata: the plain `VERSION`.
        return version;
    }
    let dirty = if dirty { ".dirty" } else { "" };
    let date = date.map(|d| format!(" ({d})")).unwrap_or_default();
    format!("{version}{dirty}{date}")
}

/// Compose the exact-match version identity (`BEAMTALK_VERSION`): the
/// [`compose_build_id`] semver without its `dirty` marker or date
/// (`dirty` and `date` are ignored).
///
/// | Build                    | Result               |
/// |--------------------------|----------------------|
/// | Tagged release           | `0.4.0`              |
/// | Edge / nightly           | `0.4.0-edge+2ce49a8` |
/// | Local checkout           | `0.4.0-dev+2ce49a8`  |
/// | No git metadata          | `0.4.0`              |
///
/// `scripts/version.escript` applies the same rule to the Erlang app `vsn`;
/// `tests::runtime_vsn_matches_cli_version_for_channel_builds` holds the two
/// together.
///
/// # Panics
///
/// Panics if `channel` contains characters outside `[A-Za-z0-9-]`.
#[must_use]
pub fn compose_version(inputs: &BuildInputs<'_>) -> String {
    let BuildInputs {
        base,
        on_tag,
        sha,
        channel,
        ..
    } = *inputs;
    if let Some(c) = channel {
        assert!(
            !c.is_empty() && c.chars().all(|ch| ch.is_ascii_alphanumeric() || ch == '-'),
            "{ENV_BUILD_CHANNEL} must match [A-Za-z0-9-]+: {c:?}"
        );
    }
    match sha {
        Some(sha) if !on_tag || channel.is_some() => {
            format!("{base}-{}+{sha}", channel.unwrap_or("dev"))
        }
        _ => base.to_string(),
    }
}

fn env_nonempty(name: &str) -> Option<String> {
    std::env::var(name)
        .ok()
        .map(|v| v.trim().to_string())
        .filter(|v| !v.is_empty())
}

/// The commit both identities name: `BEAMTALK_BUILD_COMMIT` (cut to
/// [`SHORT_SHA_LEN`]) when set, else `git rev-parse --short HEAD`.
/// `scripts/version.escript` resolves it the same way.
fn build_commit() -> Option<String> {
    env_nonempty(ENV_BUILD_COMMIT)
        .map(|c| c.chars().take(SHORT_SHA_LEN).collect::<String>())
        .or_else(git_short_sha)
}

fn git_dirty() -> bool {
    Command::new("git")
        .args(["status", "--porcelain", "--untracked-files=no"])
        .output()
        .ok()
        .filter(|o| o.status.success())
        .is_some_and(|o| !o.stdout.iter().all(u8::is_ascii_whitespace))
}

fn git_commit_date(sha: &str) -> Option<String> {
    Command::new("git")
        .args(["show", "-s", "--format=%cs", sha])
        .output()
        .ok()
        .filter(|o| o.status.success())
        .map(|o| String::from_utf8_lossy(&o.stdout).trim().to_string())
        .filter(|d| !d.is_empty())
}

fn git_on_tag() -> bool {
    Command::new("git")
        .args(["describe", "--exact-match", "--tags", "HEAD"])
        .stdout(std::process::Stdio::null())
        .stderr(std::process::Stdio::null())
        .status()
        .is_ok_and(|s| s.success())
}

fn git_path(path: &str) -> Option<String> {
    Command::new("git")
        .args(["rev-parse", "--git-path", path])
        .output()
        .ok()
        .filter(|o| o.status.success())
        .map(|o| String::from_utf8_lossy(&o.stdout).trim().to_string())
}

fn git_short_sha() -> Option<String> {
    Command::new("git")
        .args(["rev-parse", "--short", "HEAD"])
        .output()
        .ok()
        .filter(|o| o.status.success())
        .map(|o| String::from_utf8_lossy(&o.stdout).trim().to_string())
}

/// Hash `runtime/apps/beamtalk_compiler/src/beamtalk_spec_reader.erl` and
/// expose the result as the `BEAMTALK_SPEC_MAPPING_STAMP` compile-time env var.
///
/// The FFI type-spec cache (`_build/type_cache/`, and the shared
/// OTP-version-keyed tier) keys cached specs by module name, `.beam` mtime,
/// and OTP version only — none of which change just because the *compiler's*
/// Erlang→Beamtalk type-mapping logic (`beamtalk_spec_reader.erl`'s
/// `map_type/1` and friends) changed. Baking a content hash of that file into
/// the binary at compile time gives cache entries a stamp to compare against:
/// a build whose mapping logic differs produces a different stamp, so stale
/// entries are detected as a miss rather than silently reused forever.
///
/// Deriving the stamp from a hash (rather than a hand-maintained constant)
/// means there is nothing to remember to bump — any change to the reader's
/// source, including comment-only edits, rotates the stamp automatically.
/// The hash itself runs once per `cargo build` (via `rerun-if-changed`), not
/// per `beamtalk` invocation, so comparing it at runtime is a cheap string
/// comparison against a `&'static str` baked in via `env!()`.
///
/// # Panics
///
/// Panics if `beamtalk_spec_reader.erl` cannot be read — this file is
/// committed source, so its absence indicates a broken checkout.
pub fn emit_spec_mapping_stamp(workspace_root: &Path) {
    let reader_path = workspace_root
        .join("runtime")
        .join("apps")
        .join("beamtalk_compiler")
        .join("src")
        .join("beamtalk_spec_reader.erl");
    println!("cargo:rerun-if-changed={}", reader_path.display());

    let content = fs::read(&reader_path)
        .unwrap_or_else(|e| panic!("Failed to read {}: {e}", reader_path.display()));

    let hash = fnv1a_64(&content);
    println!("cargo:rustc-env=BEAMTALK_SPEC_MAPPING_STAMP={hash:016x}");
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn dirty_tag_is_absent_when_clean_and_tracks_the_content() {
        assert_eq!(compose_dirty_tag(false, b""), None);
        let a = compose_dirty_tag(true, b"diff a").unwrap();
        let b = compose_dirty_tag(true, b"diff b").unwrap();
        assert!(a.starts_with("dirty."));
        assert_ne!(a, b);
        assert_eq!(a, compose_dirty_tag(true, b"diff a").unwrap());
    }

    fn inputs() -> BuildInputs<'static> {
        BuildInputs {
            base: "0.4.0",
            on_tag: false,
            sha: Some("2ce49a8"),
            dirty: false,
            channel: None,
            date: Some("2026-11-14"),
        }
    }

    #[test]
    fn release_build_prints_plain_version() {
        let id = compose_build_id(&BuildInputs {
            on_tag: true,
            ..inputs()
        });
        assert_eq!(id, "0.4.0");
    }

    #[test]
    fn edge_build_names_channel_commit_and_date() {
        let id = compose_build_id(&BuildInputs {
            channel: Some("edge"),
            ..inputs()
        });
        assert_eq!(id, "0.4.0-edge+2ce49a8 (2026-11-14)");
    }

    #[test]
    fn nightly_channel_beats_a_tag_pointing_at_head() {
        let id = compose_build_id(&BuildInputs {
            on_tag: true,
            channel: Some("nightly"),
            ..inputs()
        });
        assert_eq!(id, "0.4.0-nightly+2ce49a8 (2026-11-14)");
    }

    #[test]
    fn no_git_metadata_prints_plain_version() {
        let id = compose_build_id(&BuildInputs {
            sha: None,
            date: None,
            ..inputs()
        });
        assert_eq!(id, "0.4.0");
        // A channel with nothing to name still degrades to the plain version.
        let id = compose_build_id(&BuildInputs {
            sha: None,
            date: None,
            channel: Some("edge"),
            ..inputs()
        });
        assert_eq!(id, "0.4.0");
    }

    #[test]
    fn local_checkout_is_dev_and_marks_dirty_trees() {
        assert_eq!(
            compose_build_id(&inputs()),
            "0.4.0-dev+2ce49a8 (2026-11-14)"
        );
        let id = compose_build_id(&BuildInputs {
            dirty: true,
            ..inputs()
        });
        assert_eq!(id, "0.4.0-dev+2ce49a8.dirty (2026-11-14)");
    }

    #[test]
    fn dirty_tagged_checkout_is_not_a_release() {
        let id = compose_build_id(&BuildInputs {
            on_tag: true,
            dirty: true,
            date: None,
            ..inputs()
        });
        assert_eq!(id, "0.4.0-dev+2ce49a8.dirty");
    }

    #[test]
    fn missing_date_is_omitted() {
        let id = compose_build_id(&BuildInputs {
            date: None,
            ..inputs()
        });
        assert_eq!(id, "0.4.0-dev+2ce49a8");
    }

    #[test]
    fn version_identity_names_the_channel_and_drops_dirty_and_date() {
        let v = |on_tag, channel, dirty| {
            compose_version(&BuildInputs {
                on_tag,
                dirty,
                channel,
                ..inputs()
            })
        };
        assert_eq!(v(true, None, false), "0.4.0");
        assert_eq!(v(false, None, true), "0.4.0-dev+2ce49a8");
        assert_eq!(v(false, Some("edge"), false), "0.4.0-edge+2ce49a8");
        // BT-5378: a channel build is never `-dev`, even on a tagged commit.
        assert_eq!(v(true, Some("nightly"), false), "0.4.0-nightly+2ce49a8");
        assert_eq!(
            compose_version(&BuildInputs {
                sha: None,
                channel: Some("edge"),
                ..inputs()
            }),
            "0.4.0"
        );
    }

    /// BT-5378: the runtime apps' `vsn` (`scripts/version.escript`, which
    /// rebar3 runs for every `.app.src`) must be the CLI's `BEAMTALK_VERSION`,
    /// and for a channel build the same string as `beamtalk --version`.
    /// `edge.yml` / `nightly.yml` set `BEAMTALK_BUILD_CHANNEL` for the whole
    /// job, so this runs the escript with that variable, as CI does, and with
    /// it unset (a local or tagged build), and with `BEAMTALK_BUILD_COMMIT`.
    #[test]
    fn runtime_vsn_matches_cli_version_for_channel_builds() {
        let root = Path::new(env!("CARGO_MANIFEST_DIR"))
            .parent()
            .and_then(Path::parent)
            .expect("workspace root");
        let base = fs::read_to_string(root.join("VERSION")).expect("read VERSION");
        let git_sha = git_short_sha().expect("the test runs in a git checkout");
        let on_tag = git_on_tag();
        let cases = [
            (None, None, git_sha.as_str()),
            (Some("edge"), None, git_sha.as_str()),
            (Some("nightly"), None, git_sha.as_str()),
            (Some("edge"), Some("abcdef0123456789"), "abcdef0"),
        ];
        for (channel, commit, sha) in cases {
            let mut escript = Command::new("escript");
            escript
                .arg(root.join("scripts/version.escript"))
                .current_dir(root)
                .env_remove(ENV_BUILD_CHANNEL)
                .env_remove(ENV_BUILD_COMMIT);
            if let Some(c) = channel {
                escript.env(ENV_BUILD_CHANNEL, c);
            }
            if let Some(c) = commit {
                escript.env(ENV_BUILD_COMMIT, c);
            }
            let out = escript
                .output()
                .expect("run `escript scripts/version.escript` (Erlang/OTP must be on PATH)");
            assert!(out.status.success(), "version.escript failed: {out:?}");
            let runtime = String::from_utf8(out.stdout).expect("utf-8");
            let inputs = BuildInputs {
                base: base.trim(),
                on_tag,
                sha: Some(sha),
                dirty: false,
                channel,
                date: None,
            };
            assert_eq!(
                runtime,
                compose_version(&inputs),
                "runtime vsn and the CLI's BEAMTALK_VERSION disagree ({channel:?}, {commit:?})"
            );
            if let Some(c) = channel {
                assert_eq!(
                    runtime,
                    compose_build_id(&inputs),
                    "runtime vsn and `beamtalk --version` disagree for a {c} build"
                );
            }
        }
    }

    /// BT-7118: git's output could be lost on Windows, which gave `0.2.0-nightly+`.
    /// A stand-in `git` that succeeds and prints nothing is that case.
    #[cfg(unix)]
    #[test]
    fn runtime_vsn_never_has_an_empty_commit() {
        use std::os::unix::fs::PermissionsExt;

        let root = Path::new(env!("CARGO_MANIFEST_DIR"))
            .parent()
            .and_then(Path::parent)
            .expect("workspace root");
        let dir = tempfile::tempdir().expect("tempdir");
        let git = dir.path().join("git");
        fs::write(&git, "#!/bin/sh\nexit 0\n").expect("write git");
        fs::set_permissions(&git, fs::Permissions::from_mode(0o755)).expect("chmod");
        let path = std::env::var("PATH").expect("PATH");
        let out = Command::new("escript")
            .arg(root.join("scripts/version.escript"))
            .current_dir(root)
            .env("PATH", format!("{}:{path}", dir.path().display()))
            .env(ENV_BUILD_CHANNEL, "nightly")
            .env_remove(ENV_BUILD_COMMIT)
            .output()
            .expect("run `escript scripts/version.escript`");
        let base = fs::read_to_string(root.join("VERSION")).expect("read VERSION");
        assert_eq!(String::from_utf8_lossy(&out.stdout), base.trim());
    }

    #[test]
    #[should_panic(expected = "BEAMTALK_BUILD_CHANNEL")]
    fn rejects_channel_with_invalid_characters() {
        let _ = compose_build_id(&BuildInputs {
            channel: Some("ed ge"),
            ..inputs()
        });
    }
}
