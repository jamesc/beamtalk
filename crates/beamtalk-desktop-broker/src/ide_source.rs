// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Where `beamtalk ide` and the desktop app get the IDE from (BT-7276,
//! BT-7348): a folder the person names (the command only), the build in
//! Beamtalk's own source tree, or the archive that was published for exactly
//! this version, downloaded once.
//!
//! **DDD Context:** Desktop Shell

use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};
use std::time::SystemTime;

use beamtalk_process::erl::Env;
use beamtalk_process::file_lock::{locking_disabled, open_and_lock};
use beamtalk_workspace::sha256_hex;
use miette::{Context, IntoDiagnostic, Result, miette};

use crate::ide_release::{embedded_version, same_build, version_file};
use crate::reap;
use crate::spawn::LAUNCHER_IN_RELEASE;

/// The folder `just dist-liveview` builds the IDE into.
const BUILD_FOLDER: &str = "dist-liveview";

/// Where the IDE archives are published.
const RELEASES: &str = "https://github.com/jamesc/beamtalk/releases";

/// Prefix of the folders a download is unpacked in, before it is put in place.
const STAGING_PREFIX: &str = ".download-";

/// A built IDE on this computer.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Ide {
    pub root: PathBuf,
    /// The version it was built as; `None` if it doesn't say.
    pub version: Option<String>,
    /// The Beamtalk source tree it was built in, for that kind of IDE.
    pub source_tree: Option<PathBuf>,
}

impl Ide {
    /// The IDE in `root`, or `None` if there is none.
    #[must_use]
    pub fn at(root: PathBuf) -> Option<Self> {
        root.join(LAUNCHER_IN_RELEASE).is_file().then(|| Self {
            version: embedded_version(&root),
            root,
            source_tree: None,
        })
    }

    /// The program that starts it.
    #[must_use]
    pub fn launcher(&self) -> PathBuf {
        self.root.join(LAUNCHER_IN_RELEASE)
    }

    /// What the person should know before this IDE runs with the command of
    /// `cli_version`: that the versions differ, or that a build in the source
    /// tree is older than its sources.
    #[must_use]
    pub fn warning(&self, cli_version: &str) -> Option<String> {
        let Some(version) = &self.version else {
            return Some(format!(
                "The IDE in {} doesn't say which version it is; this command is {cli_version}.",
                self.root.display()
            ));
        };
        let Some(tree) = &self.source_tree else {
            return (version != cli_version).then(|| {
                format!(
                    "The IDE in {} is version {version}, but this command is {cli_version}.",
                    self.root.display()
                )
            });
        };
        if !same_build(version, cli_version) {
            return Some(format!(
                "The IDE in {} is version {version}, but this command is {cli_version}. \
                 `just dist-liveview` in {} builds it again.",
                self.root.display(),
                tree.display()
            ));
        }
        is_older_than_its_sources(&self.root, tree).then(|| {
            format!(
                "The IDE in {} is older than its sources. `just dist-liveview` in {} builds it \
                 again.",
                self.root.display(),
                tree.display()
            )
        })
    }
}

/// Whether a file the IDE is built from changed after the build in `root`.
fn is_older_than_its_sources(root: &Path, tree: &Path) -> bool {
    let modified = |path: &Path| std::fs::metadata(path).and_then(|m| m.modified()).ok();
    let Some(built) = modified(&version_file(root)) else {
        return false;
    };
    let liveview = tree.join("editors").join("liveview");
    [
        "lib", "config", "rel", "assets", "priv", "mix.exs", "mix.lock",
    ]
    .iter()
    .any(|part| has_newer_file(&liveview.join(part), built))
}

/// Whether `path` is, or holds, a file modified after `built`. Leaves out what
/// the build itself writes or fetches.
fn has_newer_file(path: &Path, built: SystemTime) -> bool {
    if path.ends_with("node_modules") || path.ends_with("priv/static") {
        return false;
    }
    let Ok(meta) = std::fs::symlink_metadata(path) else {
        return false;
    };
    if meta.is_dir() {
        return std::fs::read_dir(path).is_ok_and(|entries| {
            entries
                .flatten()
                .any(|entry| has_newer_file(&entry.path(), built))
        });
    }
    meta.is_file() && meta.modified().is_ok_and(|modified| modified > built)
}

/// The folder below the Beamtalk home `root` that `beamtalk ide` keeps its things in.
#[must_use]
pub fn ide_home(root: &Path) -> PathBuf {
    root.join("ide")
}

/// Whether `text` has the form of a version. It becomes the name of a folder
/// and a part of an address, and the app takes it from a workspace's files.
fn is_version(text: &str) -> bool {
    text.starts_with(|c: char| c.is_ascii_digit())
        && text
            .chars()
            .all(|c| c.is_ascii_alphanumeric() || matches!(c, '.' | '-' | '+'))
}

/// The first release whose IDE the desktop app takes from anywhere but itself. Earlier ones were
/// never opened in its window, and those before 0.10 lack the page it shows.
const FIRST_FOR_THE_APP: (u32, u32) = (0, 11);

/// Whether the IDE of `version` works in a window of the desktop app.
fn works_in_the_app(version: &str) -> bool {
    let mut numbers = version.split('.').map(str::parse);
    match (numbers.next(), numbers.next()) {
        (Some(Ok(major)), Some(Ok(minor))) => (major, minor) >= FIRST_FOR_THE_APP,
        _ => false,
    }
}

/// The variable that names the folder of a built IDE to `beamtalk ide`.
pub const IDE_DIR_VAR: &str = "BEAMTALK_IDE_DIR";

/// The source tree that the program `cli` was built in, if it still is there; a
/// link to it counts.
#[must_use]
pub fn source_tree_of(cli: &Path) -> Option<PathBuf> {
    beamtalk_env::source_tree_from_exe_path(&cli.canonicalize().ok()?)
}

/// The IDE for a workspace that the desktop app opens.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Choice {
    /// It is on this computer.
    Here(Ide),
    /// It is published, but not on this computer.
    Published(Archive),
    /// There is none for that version.
    None,
}

/// The IDE that fits a workspace running Beamtalk `version`: the build in
/// `source_tree`, else the download, else the app's own in `bundled`, else the
/// published one for `platform` (see [`platform`]). Of a version whose IDE never
/// worked in the app, only its own.
///
/// Unlike [`find`], it takes no build of another version: there the person asks
/// for the IDE of the tree, here for a project that may run anything.
#[must_use]
pub fn choose(
    root: &Path,
    source_tree: Option<&Path>,
    bundled: &Path,
    version: &str,
    platform: &str,
) -> Choice {
    if !is_version(version) {
        return Choice::None;
    }
    let outside = works_in_the_app(version);
    let here = [
        source_tree
            .filter(|_| outside)
            .map(|tree| tree.join(BUILD_FOLDER)),
        outside.then(|| ide_home(root).join(version)),
        Some(bundled.to_path_buf()),
    ]
    .into_iter()
    .flatten()
    .filter_map(Ide::at)
    .find(|ide| {
        ide.version
            .as_deref()
            .is_some_and(|built| same_build(built, version))
    });
    match here {
        Some(ide) => Choice::Here(ide),
        None if outside => {
            Archive::published_for(version, platform, None).map_or(Choice::None, Choice::Published)
        }
        None => Choice::None,
    }
}

/// The IDE to start: the one in `named` (`--ide-dir` or `BEAMTALK_IDE_DIR`), else
/// the build in `source_tree`, else the one downloaded for `cli_version`.
/// `None` if there is none.
///
/// # Errors
///
/// If `named` holds no IDE: another one is never used in its place.
pub fn find(
    root: &Path,
    named: Option<&Path>,
    source_tree: Option<&Path>,
    cli_version: &str,
) -> Result<Option<Ide>> {
    if let Some(dir) = named {
        // Absolute: the IDE's own launcher changes folders.
        let dir = std::path::absolute(dir).into_diagnostic()?;
        return Ide::at(dir.clone()).map(Some).ok_or_else(|| {
            miette!(
                help = "name the folder that `just dist-liveview` built, or an unpacked \
                        beamtalk-ide archive (`--ide-dir` or `BEAMTALK_IDE_DIR`)",
                "there is no built IDE in {}: it has no {LAUNCHER_IN_RELEASE}",
                dir.display()
            )
        });
    }
    if let Some(tree) = source_tree
        && let Some(ide) = Ide::at(tree.join(BUILD_FOLDER))
    {
        return Ok(Some(Ide {
            source_tree: Some(tree.to_path_buf()),
            ..ide
        }));
    }
    Ok(Ide::at(ide_home(root).join(cli_version)))
}

/// A published IDE archive.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Archive {
    tag: String,
    label: String,
    platform: String,
}

impl Archive {
    /// Whether tomorrow's archive takes the place of this one.
    #[must_use]
    pub fn is_nightly(&self) -> bool {
        self.tag == "nightly"
    }

    /// The archive published for `cli_version` on `platform` (see [`platform`]).
    ///
    /// # Errors
    ///
    /// If there is none, with a help line that says what to do instead.
    pub fn published_for(
        cli_version: &str,
        platform: &str,
        source_tree: Option<&Path>,
    ) -> Result<Self> {
        let none = |why: String, instead: String| Err(miette!(help = instead, "{why}"));
        let (tag, label) = match cli_version.split_once('-') {
            None => (format!("v{cli_version}"), cli_version),
            Some((_, channel)) if channel.starts_with("nightly+") => {
                ("nightly".to_string(), "nightly")
            }
            Some(_) => {
                return none(
                    format!(
                        "no IDE is published for Beamtalk {cli_version}; only releases and \
                         nightlies have one"
                    ),
                    match source_tree {
                        Some(tree) => format!(
                            "build it with `just dist-liveview` in {}, then run `beamtalk ide` \
                             again",
                            tree.display()
                        ),
                        None => "build one with `just dist-liveview` in a Beamtalk source tree \
                                 and name its folder: `beamtalk ide --ide-dir <DIR>`"
                            .to_string(),
                    },
                );
            }
        };
        match platform {
            "linux-x86_64" | "macos-arm64" | "macos-x86_64" => Ok(Self {
                tag,
                label: label.to_string(),
                platform: platform.to_string(),
            }),
            "windows-x86_64" => none(
                "no IDE archive is published for Windows".to_string(),
                format!(
                    "install the desktop app, which brings the IDE with it: {RELEASES}/tag/{tag}"
                ),
            ),
            _ => none(
                format!("no IDE archive is published for {platform}"),
                "build one with `just dist-liveview` in a Beamtalk source tree and name its \
                 folder: `beamtalk ide --ide-dir <DIR>`; the desktop app is published for \
                 Linux and Windows on x86_64 and for macOS"
                    .to_string(),
            ),
        }
    }

    fn file_name(&self) -> String {
        format!("beamtalk-ide-{}-{}.tar.gz", self.label, self.platform)
    }

    /// What to ask before it is downloaded.
    #[must_use]
    pub fn question(&self, version: &str) -> String {
        format!(
            "The IDE for Beamtalk {version} isn't on this computer yet. Download it (up to 40 MB, \
             once) from {}?",
            self.url()
        )
    }

    /// Its address.
    #[must_use]
    pub fn url(&self) -> String {
        format!("{RELEASES}/download/{}/{}", self.tag, self.file_name())
    }

    /// Fetch the archive, check it against its published checksum, unpack it
    /// and put it in place for `cli_version`. Nothing is unpacked, let alone
    /// run, unless the checksum matches; the folder appears complete or not at
    /// all. `announce` is called if another process downloads at the moment and
    /// is waited for.
    ///
    /// # Errors
    ///
    /// If any of that fails, or the archive holds another version.
    pub fn install(
        &self,
        env: &Env,
        root: &Path,
        cli_version: &str,
        fetch: impl Fn(&str) -> Result<Vec<u8>>,
        announce: impl FnOnce(),
    ) -> Result<Ide> {
        if !is_version(cli_version) {
            return Err(miette!("'{cli_version}' is no version of Beamtalk"));
        }
        let home = ide_home(root);
        std::fs::create_dir_all(&home)
            .into_diagnostic()
            .wrap_err_with(|| format!("cannot create {}", home.display()))?;
        let _lock = (!locking_disabled(env))
            .then(|| open_and_lock(&home.join(".lock"), "IDE download", announce))
            .transpose()
            .into_diagnostic()?;
        let target = home.join(cli_version);
        if let Some(ide) = Ide::at(target.clone()) {
            return Ok(ide); // the other one got it
        }
        remove_leftovers(&home);

        let checksum = fetch(&format!("{}.sha256", self.url()))?;
        let expected = published_checksum(&checksum, &self.file_name())?;
        let bytes = fetch(&self.url())?;
        let actual = sha256_hex(&bytes);
        if actual != expected {
            return Err(miette!(
                help = "try again; a nightly may have been replaced during the download",
                "{} doesn't match its published checksum (expected {expected}, got {actual}); \
                 nothing was unpacked",
                self.file_name()
            ));
        }

        let staging = tempfile::Builder::new()
            .prefix(STAGING_PREFIX)
            .tempdir_in(&home)
            .into_diagnostic()?;
        tar::Archive::new(flate2::read::GzDecoder::new(bytes.as_slice()))
            .unpack(staging.path())
            .into_diagnostic()
            .wrap_err_with(|| format!("cannot unpack {}", self.file_name()))?;
        let unpacked = staging.path().join(format!("beamtalk-ide-{}", self.label));
        let ide = Ide::at(unpacked)
            .ok_or_else(|| miette!("{} holds no {LAUNCHER_IN_RELEASE}", self.file_name()))?;
        if ide.version.as_deref() != Some(cli_version) {
            return Err(miette!(
                help = "a nightly is replaced every day: install the current nightly of \
                        Beamtalk, then try again",
                "the IDE published as {} is version {}, not {cli_version}",
                self.label,
                ide.version.as_deref().unwrap_or("unknown")
            ));
        }
        // A folder without a launcher (see above): what is left of an IDE that
        // somebody removed in part.
        if target.exists() {
            std::fs::remove_dir_all(&target).into_diagnostic()?;
        }
        std::fs::rename(&ide.root, &target)
            .into_diagnostic()
            .wrap_err_with(|| format!("cannot put the IDE in place at {}", target.display()))?;
        remove_old_downloads(root, cli_version);
        Ok(Ide {
            root: target,
            ..ide
        })
    }
}

/// This computer in the words of the archive names (`linux-x86_64`).
#[must_use]
pub fn platform() -> String {
    let arch = match (std::env::consts::OS, std::env::consts::ARCH) {
        ("macos", "aarch64") => "arm64",
        (_, arch) => arch,
    };
    format!("{}-{arch}", std::env::consts::OS)
}

/// The checksum in a published `.sha256` file (`<hex>  <file name>`), which
/// must be the one of `file_name`.
fn published_checksum(content: &[u8], file_name: &str) -> Result<String> {
    let text = String::from_utf8_lossy(content);
    let mut words = text.split_whitespace();
    match (words.next(), words.next(), words.next()) {
        (Some(hex), Some(name), None)
            if hex.len() == 64
                && hex.bytes().all(|b| b.is_ascii_hexdigit())
                && name.trim_start_matches('*') == file_name =>
        {
            Ok(hex.to_ascii_lowercase())
        }
        _ => Err(miette!(
            "the published checksum of {file_name} can't be read; nothing was unpacked"
        )),
    }
}

/// Remove what a killed download left behind. Only under the download lock.
fn remove_leftovers(home: &Path) {
    for entry in std::fs::read_dir(home).into_iter().flatten().flatten() {
        if entry
            .file_name()
            .to_string_lossy()
            .starts_with(STAGING_PREFIX)
        {
            let _ = std::fs::remove_dir_all(entry.path());
        }
    }
}

/// Keep the IDE just downloaded for `current` and the newest other one, and
/// remove the rest: a nightly user would otherwise gather one a day. Leaves
/// alone what `beamtalk ide` or the desktop app has running and everything that
/// is no download. Only under the download lock.
fn remove_old_downloads(root: &Path, current: &str) {
    let home = ide_home(root);
    // Without knowing all that runs, nothing is removed.
    let (Ok((mut running, true)), Ok((of_the_app, true))) = (
        reap::load_records(&home.join("running")),
        reap::load_records(&reap::state_dir_in(root)),
    ) else {
        return;
    };
    // An app from before BT-7348 names no version: it runs only its own IDE.
    running.extend(of_the_app);
    let in_use = |version: &str| {
        running
            .iter()
            .filter_map(|front| front.owner.as_ref())
            .any(|owner| owner.ide_version == version)
    };
    let mut others: Vec<(SystemTime, PathBuf)> = std::fs::read_dir(&home)
        .into_iter()
        .flatten()
        .flatten()
        .filter_map(|entry| {
            let name = entry.file_name().to_string_lossy().into_owned();
            let ide = Ide::at(entry.path())?;
            let is_download = ide.version.as_deref() == Some(&name)
                && entry.file_type().is_ok_and(|kind| kind.is_dir());
            if !is_download || name == current {
                return None;
            }
            let built = std::fs::metadata(version_file(&ide.root)).ok()?;
            Some((built.modified().ok()?, ide.root))
        })
        .collect();
    others.sort();
    others.pop();
    for (_, root) in others {
        let version = root.file_name().unwrap_or_default().to_string_lossy();
        if in_use(&version) {
            continue;
        }
        if let Err(e) = std::fs::remove_dir_all(&root) {
            tracing::warn!(error = %e, "could not remove the old IDE in {}", root.display());
        }
    }
}

/// Fetch `url` with `curl`, over HTTPS only.
///
/// # Errors
///
/// If `curl` is missing or the download fails.
pub fn fetch(url: &str) -> Result<Vec<u8>> {
    // A file, not a pipe: after a stall curl can start it anew.
    let file = tempfile::NamedTempFile::new().into_diagnostic()?;
    let output = Command::new("curl")
        .args(["--proto", "=https", "--proto-redir", "=https"])
        .args(["--fail", "--location", "--silent", "--show-error"])
        // A transfer that stalls ends too: others wait for it.
        .args([
            "--connect-timeout",
            "30",
            "--speed-limit",
            "1",
            "--speed-time",
            "60",
        ])
        .args(["--retry", "3", "--output"])
        .arg(file.path())
        .args(["--", url])
        .stdin(Stdio::null())
        .output()
        .map_err(|e| {
            miette!(
                help = "install curl, or download the archive yourself and name its folder with \
                        `--ide-dir`",
                "cannot run `curl` to download the IDE: {e}"
            )
        })?;
    if output.status.success() {
        return std::fs::read(file.path()).into_diagnostic();
    }
    Err(miette!(
        "cannot download {url}: {}",
        String::from_utf8_lossy(&output.stderr).trim()
    ))
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::cell::RefCell;
    use std::time::Duration;

    const NIGHTLY: &str = "0.12.0-nightly+abc1234";

    fn write(path: &Path, content: &str) {
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, content).unwrap();
    }

    fn build_ide(root: &Path, version: &str) {
        write(&root.join(LAUNCHER_IN_RELEASE), "");
        write(&version_file(root), &format!("15.2 {version}"));
    }

    fn home() -> (tempfile::TempDir, PathBuf) {
        let tmp = tempfile::TempDir::new().unwrap();
        let paths = tmp.path().join("home");
        (tmp, paths)
    }

    fn help(report: &miette::Report) -> String {
        report.help().map(|h| h.to_string()).unwrap_or_default()
    }

    #[test]
    fn a_named_folder_comes_first_then_the_build_then_the_download() {
        let (tmp, paths) = home();
        let (named, tree) = (tmp.path().join("named"), tmp.path().join("tree"));
        let found = |named: Option<&Path>| find(&paths, named, Some(&tree), "1.0.0").unwrap();
        assert_eq!(found(None), None);

        let downloaded = ide_home(&paths).join("1.0.0");
        build_ide(&downloaded, "1.0.0");
        assert_eq!(found(None).unwrap().root, downloaded);

        build_ide(&tree.join(BUILD_FOLDER), "1.0.0");
        let built = found(None).unwrap();
        assert_eq!(built.root, tree.join(BUILD_FOLDER));
        assert_eq!(built.source_tree.as_deref(), Some(tree.as_path()));

        build_ide(&named, "0.9.0");
        assert_eq!(found(Some(&named)).unwrap().root, named);
    }

    #[test]
    fn a_project_gets_the_ide_that_fits_what_it_runs() {
        let (tmp, root) = home();
        let (tree, bundled) = (tmp.path().join("tree"), tmp.path().join("bundled"));
        let on = |platform, version| choose(&root, Some(&tree), &bundled, version, platform);
        let of = |version| on("macos-arm64", version);
        let here = |choice| match choice {
            Choice::Here(ide) => ide.root,
            other => panic!("{other:?}"),
        };
        build_ide(&bundled, "0.12.0");
        // The app's own spares a download, but comes last.
        assert_eq!(here(of("0.12.0")), bundled);
        let downloaded = ide_home(&root).join("0.12.0");
        build_ide(&downloaded, "0.12.0");
        assert_eq!(here(of("0.12.0")), downloaded);
        build_ide(&tree.join(BUILD_FOLDER), "0.12.0");
        assert_eq!(here(of("0.12.0")), tree.join(BUILD_FOLDER));
        assert_eq!(here(of("0.12.0-dev+abc1234")), tree.join(BUILD_FOLDER));

        // None of them fits: only then is one fetched.
        let url = "https://github.com/jamesc/beamtalk/releases/download/v0.11.0/beamtalk-ide-0.11.0-macos-arm64.tar.gz";
        assert!(matches!(of("0.11.0"), Choice::Published(archive) if archive.url() == url));
        assert!(matches!(of("1.2.0"), Choice::Published(_)));
        assert_eq!(of("0.11.0-dev+abc1234"), Choice::None);
        // Its IDE has no page `/next`.
        assert_eq!(of("0.9.0"), Choice::None);
        build_ide(&tree.join(BUILD_FOLDER), "0.9.0");
        assert_eq!(of("0.9.0"), Choice::None);
        assert_eq!(on("windows-x86_64", "0.11.0"), Choice::None);
    }

    #[test]
    fn what_has_not_the_form_of_a_version_never_becomes_a_path() {
        let (tmp, root) = home();
        build_ide(&root, "0.12.0");
        for version in ["..", "../../x", "", "unknown", "0.1/../..", "1 2"] {
            let choice = choose(&root, None, tmp.path(), version, "linux-x86_64");
            assert_eq!(choice, Choice::None, "{version}");
            let refused = Archive::published_for("0.12.0", "linux-x86_64", None)
                .unwrap()
                .install(
                    &Env::default(),
                    &root,
                    version,
                    |_| panic!("fetched for {version}"),
                    || {},
                );
            assert!(refused.is_err(), "{version}");
        }
        assert!(Ide::at(root).is_some());
    }

    #[test]
    fn a_named_folder_without_an_ide_is_an_error_not_a_fallback() {
        let (tmp, paths) = home();
        build_ide(&ide_home(&paths).join("1.0.0"), "1.0.0");
        let err = find(&paths, Some(&tmp.path().join("empty")), None, "1.0.0").unwrap_err();
        assert!(err.to_string().contains("no built IDE"), "{err}");
        assert!(help(&err).contains("BEAMTALK_IDE_DIR"));
    }

    #[test]
    fn a_download_of_another_version_is_not_found() {
        let (_tmp, paths) = home();
        build_ide(&ide_home(&paths).join("1.0.0"), "1.0.0");
        assert_eq!(find(&paths, None, None, "1.0.1").unwrap(), None);
    }

    #[test]
    fn a_differing_version_is_named() {
        let (tmp, _paths) = home();
        let root = tmp.path().join("ide");
        build_ide(&root, "0.11.0");
        let ide = Ide::at(root.clone()).unwrap();
        assert_eq!(ide.warning("0.11.0"), None);
        let warning = ide.warning("0.12.0").unwrap();
        assert!(warning.contains("0.11.0") && warning.contains("0.12.0"));

        std::fs::remove_file(version_file(&root)).unwrap();
        let unknown = Ide::at(root).unwrap().warning("0.12.0").unwrap();
        assert!(unknown.contains("doesn't say which version"), "{unknown}");
    }

    #[test]
    fn a_build_in_the_source_tree_is_compared_with_its_sources() {
        let (tmp, _paths) = home();
        let tree = tmp.path().to_path_buf();
        let root = tree.join(BUILD_FOLDER);
        build_ide(&root, "0.12.0");
        let source = tree.join("editors/liveview/lib/page.ex");
        write(&source, "");
        // Written by the build itself, so newer than it in a normal tree.
        let generated = tree.join("editors/liveview/priv/static/assets/app.js");
        write(&generated, "");
        let built = std::fs::metadata(version_file(&root))
            .unwrap()
            .modified()
            .unwrap();
        let touch = |path: &Path, time| {
            std::fs::File::options()
                .write(true)
                .open(path)
                .unwrap()
                .set_modified(time)
                .unwrap();
        };
        touch(&source, built - Duration::from_secs(10));
        touch(&generated, built + Duration::from_secs(10));
        let ide = Ide {
            source_tree: Some(tree),
            ..Ide::at(root).unwrap()
        };
        assert_eq!(ide.warning("0.12.0-dev+abc1234"), None);
        assert!(
            ide.warning("0.13.0-dev+abc1234")
                .unwrap()
                .contains("0.13.0")
        );

        touch(&source, built + Duration::from_secs(10));
        let warning = ide.warning("0.12.0-dev+abc1234").unwrap();
        assert!(warning.contains("older than its sources"), "{warning}");
    }

    #[test]
    fn releases_and_nightlies_have_an_archive() {
        let url = |version, platform| {
            Archive::published_for(version, platform, None)
                .unwrap()
                .url()
        };
        assert_eq!(
            url("0.11.0", "macos-arm64"),
            "https://github.com/jamesc/beamtalk/releases/download/v0.11.0/beamtalk-ide-0.11.0-macos-arm64.tar.gz"
        );
        assert_eq!(
            url(NIGHTLY, "linux-x86_64"),
            "https://github.com/jamesc/beamtalk/releases/download/nightly/beamtalk-ide-nightly-linux-x86_64.tar.gz"
        );
    }

    #[test]
    fn without_an_archive_the_error_says_what_to_do_instead() {
        let instead = |version, platform, tree: Option<&Path>| {
            let err = Archive::published_for(version, platform, tree).unwrap_err();
            help(&err)
        };
        let dev = "0.12.0-dev+abc1234";
        assert!(
            instead(dev, "macos-arm64", Some(Path::new("/src")))
                .contains("`just dist-liveview` in /src")
        );
        assert!(instead(dev, "macos-arm64", None).contains("--ide-dir"));
        assert!(instead("0.12.0-edge+abc1234", "macos-arm64", None).contains("--ide-dir"));
        assert!(instead("0.11.0", "windows-x86_64", None).contains("desktop app"));
        assert!(instead("0.11.0", "linux-aarch64", None).contains("desktop app"));
    }

    /// The archive that `scripts/ci/package-liveview-release.sh` makes.
    fn packed(label: &str, version: &str) -> Vec<u8> {
        let tmp = tempfile::TempDir::new().unwrap();
        build_ide(tmp.path(), version);
        let gz = flate2::write::GzEncoder::new(Vec::new(), flate2::Compression::fast());
        let mut tar = tar::Builder::new(gz);
        tar.append_dir_all(format!("beamtalk-ide-{label}"), tmp.path())
            .unwrap();
        tar.into_inner().unwrap().finish().unwrap()
    }

    fn sha256_line(bytes: &[u8], name: &str) -> Vec<u8> {
        let hex = sha256_hex(bytes);
        format!("{hex}  {name}\n").into_bytes()
    }

    fn entries(dir: &Path) -> Vec<String> {
        let mut names: Vec<_> = std::fs::read_dir(dir)
            .unwrap()
            .map(|e| e.unwrap().file_name().to_string_lossy().into_owned())
            .filter(|name| name != ".lock")
            .collect();
        names.sort();
        names
    }

    /// Install the nightly from `archive`, published with `checksum`; also
    /// returns the addresses that were fetched.
    fn install(paths: &Path, archive: &[u8], checksum: &[u8]) -> (Result<Ide>, Vec<String>) {
        let fetched = RefCell::new(Vec::new());
        let result = Archive::published_for(NIGHTLY, "linux-x86_64", None)
            .unwrap()
            .install(
                &Env::default(),
                paths,
                NIGHTLY,
                |url| {
                    fetched.borrow_mut().push(url.to_string());
                    let sum = Path::new(url).extension().is_some_and(|e| e == "sha256");
                    Ok(if sum { checksum } else { archive }.to_vec())
                },
                || {},
            );
        (result, fetched.into_inner())
    }

    const ASSET: &str = "beamtalk-ide-nightly-linux-x86_64.tar.gz";

    #[test]
    fn a_checked_archive_is_put_in_place_and_not_fetched_again() {
        let (_tmp, paths) = home();
        let archive = packed("nightly", NIGHTLY);
        let checksum = sha256_line(&archive, ASSET);
        let ide_home = ide_home(&paths);
        // Left behind by a download that was killed.
        write(&ide_home.join(".download-old/x"), "");

        let (ide, _) = install(&paths, &archive, &checksum);
        assert_eq!(ide.unwrap().root, ide_home.join(NIGHTLY));
        assert_eq!(entries(&ide_home), [NIGHTLY]);
        assert!(find(&paths, None, None, NIGHTLY).unwrap().is_some());

        let (again, fetched) = install(&paths, &archive, &checksum);
        assert!(again.is_ok());
        assert_eq!(fetched, Vec::<String>::new());
    }

    #[test]
    fn a_download_leaves_the_newest_other_one_and_what_runs() {
        let (_tmp, paths) = home();
        let ide_home = ide_home(&paths);
        let now = SystemTime::now();
        for (version, days) in [
            ("0.7.0", 5),
            ("0.8.0", 4),
            ("0.9.0", 3),
            ("0.10.0", 2),
            ("0.11.0", 1),
        ] {
            build_ide(&ide_home.join(version), version);
            std::fs::File::options()
                .write(true)
                .open(version_file(&ide_home.join(version)))
                .unwrap()
                .set_modified(now - Duration::from_secs(days * 86_400))
                .unwrap();
        }
        // Somebody's own copy: it has another name than a download.
        build_ide(&ide_home.join("mine"), "0.8.0");
        let front = reap::FrontRecord {
            workspace_id: "w".to_string(),
            port: 4000,
            pid: std::process::id(),
            node_name: "n@localhost".to_string(),
            start_time: None,
            instance_id: "i".to_string(),
            owner: Some(reap::FrontOwner::this_process("0.9.0")),
        };
        let running = ide_home.join("running");
        reap::save_record(&running, &front).unwrap();
        let of_the_app = reap::FrontRecord {
            owner: Some(reap::FrontOwner::this_process("0.7.0")),
            ..front
        };
        reap::save_record(&reap::state_dir_in(&paths), &of_the_app).unwrap();
        // What this one says about a running IDE can't be read.
        let unreadable = running.join("half-written.json");
        write(&unreadable, "{");

        let archive = packed("nightly", NIGHTLY);
        let checksum = sha256_line(&archive, ASSET);
        install(&paths, &archive, &checksum).0.unwrap();
        assert!(ide_home.join("0.8.0").exists());

        std::fs::remove_file(unreadable).unwrap();
        std::fs::remove_dir_all(ide_home.join(NIGHTLY)).unwrap();
        install(&paths, &archive, &checksum).0.unwrap();
        assert_eq!(
            entries(&ide_home),
            ["0.11.0", NIGHTLY, "0.7.0", "0.9.0", "mine", "running"]
        );
    }

    #[test]
    fn an_archive_that_does_not_match_its_checksum_is_not_unpacked() {
        let (_tmp, paths) = home();
        let archive = packed("nightly", NIGHTLY);
        let wrong = [
            sha256_line(b"something else", ASSET),
            sha256_line(&archive, "beamtalk-ide-nightly-macos-arm64.tar.gz"),
            b"<html>not found</html>".to_vec(),
            Vec::new(),
        ];
        for checksum in wrong {
            let (result, _) = install(&paths, &archive, &checksum);
            let message = result.unwrap_err().to_string();
            assert!(message.contains("nothing was unpacked"), "{message}");
            assert_eq!(entries(&ide_home(&paths)), Vec::<String>::new());
        }
    }

    #[test]
    fn an_archive_of_another_version_is_refused() {
        let (_tmp, paths) = home();
        let archive = packed("nightly", "0.12.0-nightly+fffffff");
        let (result, _) = install(&paths, &archive, &sha256_line(&archive, ASSET));
        let err = result.unwrap_err();
        assert!(err.to_string().contains("0.12.0-nightly+fffffff"), "{err}");
        assert!(help(&err).contains("current nightly"));
        assert_eq!(entries(&ide_home(&paths)), Vec::<String>::new());
    }
}
