// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Reading an OTP installation's identity and ebin directories from disk,
//! without booting a BEAM (BT-5990).
//!
//! **DDD Context:** Compilation (toolchain discovery)
//!
//! `erl -noshell -eval ...` costs ~220 ms per start, and `check` / `build` /
//! `test` used to start it twice before doing any work. Everything those probes
//! print is also on disk in an installed OTP tree:
//!
//! * the OTP release is the name of the `releases/<N>/` directory (which holds
//!   an `OTP_VERSION` file),
//! * the ERTS version is the suffix of the `erts-<vsn>/` directory,
//! * `code:lib_dir(App)` is `lib/<App>-<vsn>`.
//!
//! The erl root is located from the first `erl` (or `erl.exe`) on `PATH`:
//! a launcher script's `ROOTDIR=` line (upstream/Debian installs), else the
//! parent of the binary's `bin/` directory (Windows `erl.exe`, symlinked
//! installs). An `erl` that is a version manager's shim (mise, asdf) names no
//! root: the manager is asked which `erl` the shim would run here
//! ([`erl_behind_shim`], as for starting a node).
//! Every step is validated, and anything unexpected — several `releases/*` or
//! `erts-*` directories, a missing app, a manager that fails — returns `None` so
//! the caller falls back to the `erl` probe.

use std::collections::HashSet;
use std::ffi::OsStr;
use std::path::{Path, PathBuf};

use beamtalk_process::erl::{erl_behind_shim, small_script};

/// Apps whose ebins feed spec extraction. `erts` is included so `erlang.beam`
/// (BIFs like `whereis/1`) is covered — its specs are on disk even though
/// `code:which(erlang)` returns `preloaded`.
pub(crate) const COMMON_APPS: &[&str] = &[
    "stdlib", "kernel", "erts", "crypto", "ssl", "inets", "mnesia", "os_mon",
];

/// What the `erl` probe reports, read from disk instead.
#[derive(Debug, Default, PartialEq, Eq)]
pub(crate) struct FsDiscovery {
    /// `<otp_release>-<erts_version>`, the shared type-spec cache key.
    pub version: String,
    /// Stems of every `.beam` under `<root>/lib/*/ebin`.
    pub module_names: HashSet<String>,
    /// `.beam` files in the [`COMMON_APPS`] ebins.
    pub beam_files: Vec<PathBuf>,
}

/// Locate the erl root using the process `PATH`.
pub(crate) fn locate_erl_root() -> Option<PathBuf> {
    locate_erl_root_in(std::env::var_os("PATH").as_deref())
}

/// Locate the erl root of the first `erl` / `erl.exe` in `path_var`, or `None`
/// when it cannot be determined with confidence.
pub(crate) fn locate_erl_root_in(path_var: Option<&OsStr>) -> Option<PathBuf> {
    let path_var = path_var?;
    let erl = std::env::split_paths(path_var).find_map(|dir| {
        ["erl", "erl.exe"]
            .iter()
            .map(|name| dir.join(name))
            .find(|p| p.is_file())
    })?;
    root_from_erl_executable(&erl).or_else(|| root_from_erl_executable(&erl_behind_shim(path_var)?))
}

fn root_from_erl_executable(erl: &Path) -> Option<PathBuf> {
    // Upstream and Debian `bin/erl` is a shell script with `ROOTDIR="<root>"`.
    if let Some(root) = rootdir_from_script(erl)
        && is_valid_root(&root)
    {
        return Some(root);
    }
    // A real binary (Windows `erl.exe`) or a symlink into `<root>/bin`. A
    // mise shim links to mise itself, whose parent is not a root, so
    // validation rejects it.
    let real = std::fs::canonicalize(erl).ok()?;
    let root = real.parent()?.parent()?.to_path_buf();
    is_valid_root(&root).then_some(root)
}

fn rootdir_from_script(erl: &Path) -> Option<PathBuf> {
    parse_rootdir(&small_script(erl)?)
}

/// The value of the first `ROOTDIR=` assignment in a launcher script.
pub(crate) fn parse_rootdir(script: &str) -> Option<PathBuf> {
    if !script.starts_with("#!") {
        return None;
    }
    script.lines().find_map(|line| {
        let value = line.trim().strip_prefix("ROOTDIR=")?;
        let value = value.trim().trim_matches(|c| c == '"' || c == '\'');
        (!value.is_empty() && !value.contains('$')).then(|| PathBuf::from(value))
    })
}

fn is_valid_root(root: &Path) -> bool {
    version_key_from_root(root).is_some()
}

/// Names of the subdirectories of `dir` for which `keep` holds.
fn subdirs(dir: &Path, keep: impl Fn(&str) -> bool) -> Vec<String> {
    let Ok(entries) = std::fs::read_dir(dir) else {
        return Vec::new();
    };
    entries
        .flatten()
        .filter(|e| e.path().is_dir())
        .filter_map(|e| e.file_name().into_string().ok())
        .filter(|name| keep(name))
        .collect()
}

/// `<otp_release>-<erts_version>` for the OTP tree at `root`, or `None` unless
/// it is unambiguous: exactly one `releases/<N>/OTP_VERSION` and exactly one
/// `erts-<vsn>` directory.
pub(crate) fn version_key_from_root(root: &Path) -> Option<String> {
    let releases = root.join("releases");
    let mut release = subdirs(&releases, |n| {
        !n.is_empty()
            && n.bytes().all(|b| b.is_ascii_digit())
            && releases.join(n).join("OTP_VERSION").is_file()
    });
    let mut erts = subdirs(root, |n| {
        n.strip_prefix("erts-")
            .is_some_and(|v| v.starts_with(|c: char| c.is_ascii_digit()))
    });
    if release.len() != 1 || erts.len() != 1 {
        return None;
    }
    let release = release.pop()?;
    let erts = erts.pop()?;
    Some(format!("{release}-{}", erts.strip_prefix("erts-")?))
}

/// `lib/<app>-<vsn>/ebin` for `app`, when exactly one version is installed.
fn app_ebin(lib: &Path, app: &str) -> Option<PathBuf> {
    let prefix = format!("{app}-");
    let mut dirs = subdirs(lib, |n| {
        n.strip_prefix(&prefix)
            .is_some_and(|v| v.starts_with(|c: char| c.is_ascii_digit()))
    });
    if dirs.len() != 1 {
        return None;
    }
    Some(lib.join(dirs.pop()?).join("ebin"))
}

fn collect_beams(ebin: &Path, mut each: impl FnMut(PathBuf, String)) {
    let Ok(entries) = std::fs::read_dir(ebin) else {
        return;
    };
    for file in entries.flatten() {
        let path = file.path();
        if path.extension().is_some_and(|e| e == "beam")
            && let Some(stem) = path.file_stem().and_then(|s| s.to_str())
        {
            let stem = stem.to_string();
            each(path, stem);
        }
    }
}

/// Everything the probe reports, read from the OTP tree at `root`.
///
/// `None` (so the caller probes) unless the layout is the standard one: a
/// unique version key, a unique `stdlib`/`kernel`/`erts` ebin, and
/// `erlang.beam` present (the preloaded modules the probe lists are its
/// neighbours in `erts`'s ebin).
pub(crate) fn discover_from_root(root: &Path) -> Option<FsDiscovery> {
    let version = version_key_from_root(root)?;
    let lib = root.join("lib");

    let mut module_names = HashSet::new();
    let mut beam_files = Vec::new();
    for app in COMMON_APPS {
        let Some(ebin) = app_ebin(&lib, app) else {
            // The probe skips an app `code:lib_dir/1` cannot find, but a
            // missing core app means a layout we do not understand.
            if matches!(*app, "stdlib" | "kernel" | "erts") {
                return None;
            }
            continue;
        };
        collect_beams(&ebin, |path, stem| {
            module_names.insert(stem);
            beam_files.push(path);
        });
    }
    // Every installed application, not just the common ones.
    for app in subdirs(&lib, |_| true) {
        collect_beams(&lib.join(app).join("ebin"), |_, stem| {
            module_names.insert(stem);
        });
    }
    if !module_names.contains("erlang") {
        return None;
    }
    Some(FsDiscovery {
        version,
        module_names,
        beam_files,
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A minimal OTP tree: `releases/<rel>/OTP_VERSION`, `erts-<erts>/`, and
    /// the apps given as `(dir name, [beam stems])` under `lib/`.
    fn make_root(
        dir: &Path,
        rel: &str,
        erts: &str,
        apps: &[(&str, &[&str])],
    ) -> std::io::Result<()> {
        std::fs::create_dir_all(dir.join("releases").join(rel))?;
        std::fs::write(dir.join("releases").join(rel).join("OTP_VERSION"), "27.0\n")?;
        std::fs::create_dir_all(dir.join(format!("erts-{erts}")))?;
        for (app, beams) in apps {
            let ebin = dir.join("lib").join(app).join("ebin");
            std::fs::create_dir_all(&ebin)?;
            for b in *beams {
                std::fs::write(ebin.join(format!("{b}.beam")), "")?;
            }
        }
        Ok(())
    }

    const STD_APPS: &[(&str, &[&str])] = &[
        ("stdlib-6.0", &["lists", "maps"]),
        ("kernel-10.0", &["file"]),
        ("erts-15.0", &["erlang", "init"]),
        ("public_key-1.0", &["public_key"]),
    ];

    #[test]
    fn version_key_reads_release_dir_and_erts_dir() {
        let tmp = tempfile::tempdir().unwrap();
        make_root(tmp.path(), "27", "15.0.1", &[]).unwrap();
        assert_eq!(
            version_key_from_root(tmp.path()).as_deref(),
            Some("27-15.0.1")
        );
    }

    #[test]
    fn version_key_none_when_otp_version_file_missing() {
        let tmp = tempfile::tempdir().unwrap();
        make_root(tmp.path(), "27", "15.0.1", &[]).unwrap();
        std::fs::remove_file(tmp.path().join("releases/27/OTP_VERSION")).unwrap();
        assert_eq!(version_key_from_root(tmp.path()), None);
    }

    #[test]
    fn version_key_none_when_erts_dir_missing() {
        let tmp = tempfile::tempdir().unwrap();
        make_root(tmp.path(), "27", "15.0.1", &[]).unwrap();
        std::fs::remove_dir(tmp.path().join("erts-15.0.1")).unwrap();
        assert_eq!(version_key_from_root(tmp.path()), None);
    }

    #[test]
    fn version_key_none_when_ambiguous() {
        let tmp = tempfile::tempdir().unwrap();
        make_root(tmp.path(), "27", "15.0.1", &[]).unwrap();
        std::fs::create_dir_all(tmp.path().join("erts-14.2")).unwrap();
        assert_eq!(version_key_from_root(tmp.path()), None);
    }

    #[test]
    fn version_key_none_for_nonexistent_root() {
        let tmp = tempfile::tempdir().unwrap();
        assert_eq!(version_key_from_root(&tmp.path().join("nope")), None);
    }

    #[test]
    fn parse_rootdir_handles_quotes_and_rejects_non_scripts() {
        let script = "#!/bin/sh\nERL_ROOT=x\nROOTDIR=\"/usr/lib/erlang\"\n";
        assert_eq!(
            parse_rootdir(script),
            Some(PathBuf::from("/usr/lib/erlang"))
        );
        assert_eq!(
            parse_rootdir("#!/bin/sh\nROOTDIR='/opt/erl'\n"),
            Some(PathBuf::from("/opt/erl"))
        );
        // A shell expression is not a literal path: let the probe decide.
        assert_eq!(parse_rootdir("#!/bin/sh\nROOTDIR=\"$HOME/erl\"\n"), None);
        assert_eq!(parse_rootdir("ROOTDIR=/x\n"), None);
        assert_eq!(parse_rootdir("#!/bin/sh\necho hi\n"), None);
    }

    #[test]
    fn locate_uses_rootdir_from_launcher_script() {
        let tmp = tempfile::tempdir().unwrap();
        let root = tmp.path().join("otp");
        make_root(&root, "27", "15.0.1", STD_APPS).unwrap();
        let bin = tmp.path().join("bin");
        std::fs::create_dir_all(&bin).unwrap();
        std::fs::write(
            bin.join("erl"),
            format!("#!/bin/sh\nROOTDIR=\"{}\"\nexec x\n", root.display()),
        )
        .unwrap();
        let found = locate_erl_root_in(Some(bin.as_os_str()));
        assert_eq!(found.as_deref(), Some(root.as_path()));
    }

    #[test]
    fn locate_uses_parent_of_bin_for_real_binary() {
        let tmp = tempfile::tempdir().unwrap();
        make_root(tmp.path(), "27", "15.0.1", STD_APPS).unwrap();
        let bin = tmp.path().join("bin");
        std::fs::create_dir_all(&bin).unwrap();
        // Not a script (no shebang): stands in for Windows `erl.exe`.
        std::fs::write(bin.join("erl.exe"), [0x4d, 0x5a, 0, 0]).unwrap();
        let found = locate_erl_root_in(Some(bin.as_os_str()));
        assert_eq!(
            found.map(|p| std::fs::canonicalize(p).unwrap()),
            Some(std::fs::canonicalize(tmp.path()).unwrap())
        );
    }

    #[test]
    fn locate_rejects_shim_without_a_root() {
        let tmp = tempfile::tempdir().unwrap();
        let shims = tmp.path().join("shims");
        std::fs::create_dir_all(&shims).unwrap();
        std::fs::write(
            shims.join("erl"),
            "#!/bin/sh\nexec mise exec -- erl \"$@\"\n",
        )
        .unwrap();
        assert_eq!(locate_erl_root_in(Some(shims.as_os_str())), None);
    }

    /// Behind a shim the root is that of the `erl` the version manager names, if it
    /// is one.
    #[cfg(unix)]
    #[test]
    fn locate_asks_the_version_manager_of_a_shim() {
        use std::os::unix::fs::PermissionsExt as _;
        let locate = |is_otp: bool| {
            let tmp = tempfile::tempdir().unwrap();
            let executable = |name: &str, body: &str| {
                let path = tmp.path().join(name);
                std::fs::create_dir_all(path.parent().unwrap()).unwrap();
                std::fs::write(&path, format!("#!/bin/sh\n{body}\n")).unwrap();
                std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
                path
            };
            let root = tmp.path().join("otp");
            if is_otp {
                make_root(&root, "28", "16.4", STD_APPS).unwrap();
            }
            let erl = executable("otp/bin/erl", &format!("ROOTDIR=\"{}\"", root.display()));
            let manager = executable("mise", &format!("echo '{}'", erl.display()));
            let shims = tmp.path().join("shims");
            std::fs::create_dir_all(&shims).unwrap();
            std::os::unix::fs::symlink(manager, shims.join("erl")).unwrap();
            (locate_erl_root_in(Some(shims.as_os_str())), root)
        };
        let (located, root) = locate(true);
        assert_eq!(located, Some(root));
        assert_eq!(
            locate(false).0,
            None,
            "an `erl` that belongs to no OTP tree"
        );
    }

    /// An `erl` that is no shim runs its own OTP, whatever a manager on `PATH` has.
    #[cfg(unix)]
    #[test]
    fn locate_asks_no_manager_about_an_erl_that_is_no_shim() {
        use std::os::unix::fs::PermissionsExt as _;
        let tmp = tempfile::tempdir().unwrap();
        let executable = |name: &str, body: &str| {
            let path = tmp.path().join(name);
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(&path, format!("#!/bin/sh\n{body}\n")).unwrap();
            std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
            path
        };
        let other_root = tmp.path().join("managed");
        make_root(&other_root, "28", "16.4", STD_APPS).unwrap();
        let managed_erl = executable(
            "managed/bin/erl",
            &format!("ROOTDIR=\"{}\"", other_root.display()),
        );
        let manager = executable("manager/mise", &format!("echo '{}'", managed_erl.display()));

        // Upgraded in place, so its layout does not tell which version runs.
        let own = tmp.path().join("own");
        make_root(&own, "27", "15.0", STD_APPS).unwrap();
        std::fs::create_dir_all(own.join("erts-15.1")).unwrap();
        let own_erl = executable("own/bin/erl", &format!("ROOTDIR=\"{}\"", own.display()));

        let path =
            std::env::join_paths([own_erl.parent().unwrap(), manager.parent().unwrap()]).unwrap();
        assert_eq!(locate_erl_root_in(Some(&path)), None);
    }

    #[test]
    fn locate_none_without_erl_or_path() {
        let tmp = tempfile::tempdir().unwrap();
        assert_eq!(locate_erl_root_in(Some(tmp.path().as_os_str())), None);
        assert_eq!(locate_erl_root_in(None), None);
    }

    #[test]
    fn discover_reads_modules_and_common_beams() {
        let tmp = tempfile::tempdir().unwrap();
        make_root(tmp.path(), "27", "15.0.1", STD_APPS).unwrap();
        let d = discover_from_root(tmp.path()).unwrap();
        assert_eq!(d.version, "27-15.0.1");
        for m in ["lists", "maps", "file", "erlang", "init", "public_key"] {
            assert!(d.module_names.contains(m), "missing {m}");
        }
        // `public_key` is not a COMMON_APP: known, but not spec-extracted.
        assert_eq!(d.beam_files.len(), 5);
        assert!(d.beam_files.iter().all(|p| p.is_absolute()));
    }

    #[test]
    fn discover_none_when_core_app_missing_or_ambiguous() {
        let tmp = tempfile::tempdir().unwrap();
        make_root(tmp.path(), "27", "15.0.1", STD_APPS).unwrap();
        std::fs::create_dir_all(tmp.path().join("lib/stdlib-5.0/ebin")).unwrap();
        assert_eq!(discover_from_root(tmp.path()), None);

        let tmp = tempfile::tempdir().unwrap();
        make_root(tmp.path(), "27", "15.0.1", &[("stdlib-6.0", &["lists"])]).unwrap();
        assert_eq!(discover_from_root(tmp.path()), None);
    }
}
