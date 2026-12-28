// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `beamtalk ide --app` (BT-7348): the project in the desktop app. On macOS the
//! command also installs and updates the app, in `~/Applications`; elsewhere it
//! opens the one that the person installed.
//!
//! People keep other things in `~/Applications`, so only an app with
//! Beamtalk's own identifier is ever replaced, in one step, and never while it
//! runs. macOS asks about an app that a browser downloaded, by a mark on it;
//! what this command fetches has no such mark, and it removes none.
//!
//! **DDD Context:** CLI

use std::io;
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};

use beamtalk_cli::env::{BeamtalkPaths, Env};
use beamtalk_desktop_broker::published::{self, RELEASES, fetch_checked, platform, release_number};
use beamtalk_desktop_broker::{browser, ide_source, search_path};
use beamtalk_process::{errln, outln};
use miette::{Context, IntoDiagnostic, Result, miette};

use crate::commands::dir_lock::lock_file_announcing;
use crate::diagnostic::with_help;

/// The app, as `desktop/src-tauri/tauri.conf.json` names it.
const BUNDLE: &str = "Beamtalk.app";
const IDENTIFIER: &str = "dev.beamtalk.desktop";
const PROGRAM: &str = "beamtalk-desktop";

/// Prefix of the folder a download is unpacked in, before it is put in place.
const STAGING_PREFIX: &str = ".beamtalk-download-";

/// The app to open the project with.
pub(super) enum App {
    /// A bundle, on macOS.
    Bundle(PathBuf),
    /// The program on the `PATH`.
    Program,
}

/// Find the app, and on macOS install or update it first. `version` is this
/// command's; with `download` nothing is asked.
///
/// # Errors
///
/// If there is no app to open, with what to do about it.
pub(super) fn ready(
    env: &Env,
    paths: &BeamtalkPaths,
    version: &str,
    download: bool,
) -> Result<App> {
    if cfg!(target_os = "macos") {
        return ready_on_macos(env, paths, version, download).map(App::Bundle);
    }
    let path = env.var_os("PATH").unwrap_or_default();
    if !search_path::has_program(path, PROGRAM) {
        return Err(not_installed(std::env::consts::OS, version));
    }
    if !browser::has_screen(env) {
        miette::bail!("there is no screen to open the desktop app on");
    }
    Ok(App::Program)
}

/// What to do where this command can't install the app.
fn not_installed(os: &str, version: &str) -> miette::Report {
    let from = match release_number(version) {
        Some(_) => format!("{RELEASES}/tag/v{version}"),
        None => format!("{RELEASES}/latest"),
    };
    let how = match os {
        "windows" => {
            "with its installer (`-setup.exe`), and open the project from the Start \
                      menu's Beamtalk"
        }
        _ => "(the `.deb`), then run this again",
    };
    with_help(
        miette!(
            "`beamtalk ide --app` installs the desktop app on macOS only, and there is no \
             `{PROGRAM}` on your PATH"
        ),
        format!("install it from {from} {how}; without the app, `beamtalk ide` opens your browser"),
    )
}

/// Open the project's workspace in the app, which goes on by itself. One that
/// runs already opens it.
///
/// # Errors
///
/// If the app can't be started.
pub(super) fn open(app: &App, workspace_id: &str) -> Result<()> {
    let args = ["--workspace", workspace_id];
    match app {
        App::Program => browser::start_program(PROGRAM, &args).into_diagnostic(),
        App::Bundle(bundle) => {
            // `-n`: macOS else only shows an app that runs, and tells it
            // nothing. The second one hands over to the first and ends.
            let opened = Command::new("open")
                .arg("-n")
                .arg(bundle)
                .arg("--args")
                .args(args)
                .stdin(Stdio::null())
                .status()
                .into_diagnostic()?;
            if !opened.success() {
                miette::bail!("macOS did not open {}", bundle.display());
            }
            Ok(())
        }
    }
}

/// What is at a path where the app belongs.
#[derive(Debug, PartialEq, Eq)]
enum Found {
    Nothing,
    /// The Beamtalk app, and its version if it says so.
    Ours(Option<String>),
    /// Anything else, also a link: it is not this command's to replace.
    Another,
}

impl Found {
    fn at(bundle: &Path) -> Self {
        let Ok(what) = std::fs::symlink_metadata(bundle) else {
            return Self::Nothing;
        };
        let info = std::fs::read_to_string(bundle.join("Contents/Info.plist")).unwrap_or_default();
        if what.is_dir() && plist_text(&info, "CFBundleIdentifier") == Some(IDENTIFIER) {
            let version = plist_text(&info, "CFBundleShortVersionString");
            Self::Ours(version.map(str::to_string))
        } else {
            Self::Another
        }
    }
}

/// The text of `key` in an `Info.plist` written as XML, as the app's is.
fn plist_text<'a>(info: &'a str, key: &str) -> Option<&'a str> {
    let (_, after) = info.split_once(&format!("<key>{key}</key>"))?;
    let (text, _) = after
        .trim_start()
        .strip_prefix("<string>")?
        .split_once("</string>")?;
    Some(text.trim())
}

/// What to do, given what is in `~/Applications`.
#[derive(Debug, PartialEq, Eq)]
enum Plan {
    /// Open the one that is there, after saying this.
    Open(Option<String>),
    Install,
    /// From this version.
    Update(String),
    /// No app is published for this version, and none is there.
    Unpublished,
    /// Something else is there.
    NotOurs,
}

fn plan(found: &Found, version: &str, runs: bool) -> Plan {
    let release = release_number(version);
    let there = match found {
        Found::Another => return Plan::NotOurs,
        Found::Nothing if release.is_none() => return Plan::Unpublished,
        Found::Nothing => return Plan::Install,
        Found::Ours(there) => there.as_deref().unwrap_or("of an unknown version"),
    };
    if there == version {
        return Plan::Open(None);
    }
    if release.is_none() {
        return Plan::Open(Some(format!(
            "No app is published for Beamtalk {version}; this opens the app {there} that is \
             installed."
        )));
    }
    if release_number(there) > release {
        return Plan::Open(Some(format!(
            "The installed app is newer ({there}) than this command ({version}), so it stays."
        )));
    }
    if runs {
        return Plan::Open(Some(format!(
            "The app runs, so it was not updated from {there} to {version}. Quit it, then run \
             this again."
        )));
    }
    Plan::Update(there.to_string())
}

fn ready_on_macos(
    env: &Env,
    paths: &BeamtalkPaths,
    version: &str,
    download: bool,
) -> Result<PathBuf> {
    let home = paths
        .home()
        .ok_or_else(|| miette!("cannot determine the home directory"))?;
    let place = Place {
        folder: home.join("Applications"),
        lock: ide_source::ide_home(paths.root()?).join("app.lock"),
    };
    let (target, for_all) = (place.target(), Path::new("/Applications").join(BUNDLE));
    let also = matches!(Found::at(&for_all), Found::Ours(_));

    let found = Found::at(&target);
    let runs = matches!(found, Found::Ours(_)) && is_running(&target)?;
    let (question, instead) = match plan(&found, version, runs) {
        Plan::Open(note) => {
            if let Some(note) = note {
                errln!("{note}");
            }
            return Ok(target);
        }
        Plan::NotOurs => {
            return Err(with_help(
                miette!(
                    "{} is not an app that Beamtalk put there, so it stays",
                    target.display()
                ),
                "move it away, then run this again",
            ));
        }
        Plan::Unpublished if also => {
            errln!(
                "No app is published for Beamtalk {version}; this opens the one in /Applications."
            );
            return Ok(for_all);
        }
        Plan::Unpublished => return Err(unpublished(version)),
        Plan::Install => (
            format!("The desktop app isn't in {} yet.", place.folder.display()),
            None,
        ),
        Plan::Update(from) => (
            format!(
                "The desktop app in {} is version {from}.",
                place.folder.display()
            ),
            Some(target.clone()),
        ),
    };
    let archive = Archive {
        version,
        platform: &platform(),
    };
    if !download {
        if !super::is_interactive() {
            return Err(with_help(
                miette!("{question} Version {version} was not downloaded"),
                format!(
                    "`beamtalk ide --app --download` downloads it from {} and opens it",
                    archive.url()
                ),
            ));
        }
        let question = format!(
            "{question} Download version {version} (about 25 MB) from {}?",
            archive.url()
        );
        if !crate::commands::repl::confirm(&question) {
            // Without the update, the app that is there still opens.
            return instead
                .ok_or_else(|| miette!("the app was not downloaded, and nothing was opened"));
        }
    }
    outln!("Downloading the app...");
    place.install(env, &archive, published::fetch, ditto, is_running)?;
    outln!("Installed the Beamtalk app {version}: {}", target.display());
    if also {
        outln!(
            "There is another copy in /Applications. It stays as it is; you can move it to the \
             Trash."
        );
    }
    Ok(target)
}

/// What to do for a version that has no published app and none installed.
fn unpublished(version: &str) -> miette::Report {
    with_help(
        miette!("no desktop app is published for Beamtalk {version}; only releases have one"),
        format!(
            "in Beamtalk's source tree, `just dist-liveview` and `just dist-desktop-platform app` \
             build it: move desktop/src-tauri/target/release/bundle/macos/{BUNDLE} into \
             ~/Applications, then run this again. Or install a release's app from \
             {RELEASES}/latest"
        ),
    )
}

/// The app that a release publishes for macOS.
struct Archive<'a> {
    version: &'a str,
    platform: &'a str,
}

impl Archive<'_> {
    fn file_name(&self) -> String {
        format!("{PROGRAM}-{}-{}.app.zip", self.version, self.platform)
    }

    fn url(&self) -> String {
        format!("{RELEASES}/download/v{}/{}", self.version, self.file_name())
    }
}

/// Where the app is put.
struct Place {
    folder: PathBuf,
    /// Held while something is put there.
    lock: PathBuf,
}

impl Place {
    fn target(&self) -> PathBuf {
        self.folder.join(BUNDLE)
    }

    /// Fetch the app, check it against its published checksum, unpack it beside
    /// its place, check that it is what it should be, and swap it in in one
    /// step. If any of that fails, what was there is untouched.
    fn install(
        &self,
        env: &Env,
        archive: &Archive<'_>,
        fetch: impl Fn(&str) -> Result<Vec<u8>>,
        unpack: impl Fn(&Path, &Path) -> Result<()>,
        is_running: impl Fn(&Path) -> Result<bool>,
    ) -> Result<()> {
        for folder in [
            &self.folder,
            &PathBuf::from(self.lock.parent().unwrap_or(&self.folder)),
        ] {
            std::fs::create_dir_all(folder)
                .into_diagnostic()
                .wrap_err_with(|| format!("cannot create {}", folder.display()))?;
        }
        let _lock = lock_file_announcing(env, &self.lock, "app download", || {
            errln!("Waiting for another `beamtalk ide --app` that downloads the app...");
        })?;
        remove_leftovers(&self.folder);

        let bytes = fetch_checked(&archive.url(), &archive.file_name(), fetch)?;
        let staging = tempfile::Builder::new()
            .prefix(STAGING_PREFIX)
            .tempdir_in(&self.folder)
            .into_diagnostic()?;
        let zip = staging.path().join("app.zip");
        std::fs::write(&zip, bytes).into_diagnostic()?;
        unpack(&zip, staging.path())
            .wrap_err_with(|| format!("cannot unpack {}", archive.file_name()))?;
        let new = staging.path().join(BUNDLE);
        if Found::at(&new) != Found::Ours(Some(archive.version.to_string())) {
            return Err(miette!(
                "{} doesn't hold the Beamtalk app {}; nothing was installed",
                archive.file_name(),
                archive.version
            ));
        }

        // Again: the download took a while.
        let target = self.target();
        let swapped = match Found::at(&target) {
            Found::Nothing => std::fs::rename(&new, &target),
            Found::Another => {
                miette::bail!("{} is something else now, so it stays", target.display())
            }
            Found::Ours(_) if is_running(&target)? => {
                miette::bail!(
                    "the app was opened meanwhile, so it was not updated; quit it, then run this \
                     again"
                )
            }
            // The old one goes with the staging folder.
            Found::Ours(_) => swap(&new, &target),
        };
        swapped
            .into_diagnostic()
            .wrap_err_with(|| format!("cannot put the app in place at {}", target.display()))
    }
}

/// Remove what a killed download left behind. Only under the lock.
fn remove_leftovers(folder: &Path) {
    for entry in std::fs::read_dir(folder).into_iter().flatten().flatten() {
        let name = entry.file_name();
        if name.to_string_lossy().starts_with(STAGING_PREFIX) {
            let _ = std::fs::remove_dir_all(entry.path());
        }
    }
}

/// Exchange the folders `a` and `b` in one step.
#[cfg(any(target_os = "macos", target_os = "linux"))]
fn swap(a: &Path, b: &Path) -> io::Result<()> {
    use std::os::unix::ffi::OsStrExt;
    let path = |path: &Path| std::ffi::CString::new(path.as_os_str().as_bytes());
    let (a, b) = (path(a)?, path(b)?);
    #[cfg(target_os = "macos")]
    // SAFETY: both are C strings that live until the call returns.
    let done = unsafe { libc::renamex_np(a.as_ptr(), b.as_ptr(), libc::RENAME_SWAP) };
    #[cfg(target_os = "linux")]
    // SAFETY: both are C strings that live until the call returns.
    let done = unsafe {
        libc::renameat2(
            libc::AT_FDCWD,
            a.as_ptr(),
            libc::AT_FDCWD,
            b.as_ptr(),
            libc::RENAME_EXCHANGE,
        )
    };
    if done == 0 {
        Ok(())
    } else {
        Err(io::Error::last_os_error())
    }
}

#[cfg(not(any(target_os = "macos", target_os = "linux")))]
fn swap(_: &Path, _: &Path) -> io::Result<()> {
    Err(io::ErrorKind::Unsupported.into())
}

/// Unpack `zip` into `folder` as the Finder does, with links and modes.
fn ditto(zip: &Path, folder: &Path) -> Result<()> {
    let output = Command::new("ditto")
        .arg("-xk")
        .args([zip, folder])
        .stdin(Stdio::null())
        .output()
        .into_diagnostic()?;
    if output.status.success() {
        return Ok(());
    }
    Err(miette!(
        "ditto: {}",
        String::from_utf8_lossy(&output.stderr).trim()
    ))
}

/// Whether a program of `bundle` runs: the app, or an IDE that it brings.
fn is_running(bundle: &Path) -> Result<bool> {
    let output = Command::new("ps")
        .args(["-axww", "-o", "comm="])
        .stdin(Stdio::null())
        .output()
        .into_diagnostic()
        .wrap_err("cannot tell whether the app runs")?;
    if !output.status.success() {
        miette::bail!("cannot tell whether the app runs: `ps` failed");
    }
    let programs = String::from_utf8_lossy(&output.stdout).into_owned();
    let real = bundle.canonicalize().unwrap_or_else(|_| bundle.into());
    Ok([bundle, &real]
        .iter()
        .any(|bundle| one_is_in(&programs, bundle)))
}

/// Whether one of `programs`, a path on each line, is in `bundle`.
fn one_is_in(programs: &str, bundle: &Path) -> bool {
    programs
        .lines()
        .any(|program| Path::new(program.trim()).starts_with(bundle))
}

#[cfg(test)]
mod tests {
    use super::*;
    use beamtalk_workspace::sha256_hex;

    const ARCHIVE: Archive<'_> = Archive {
        version: "0.12.0",
        platform: "macos-arm64",
    };

    type Unpack<'a> = &'a dyn Fn(&Path);

    /// An app in `folder`, as much of one as this command looks at.
    fn put_app(folder: &Path, identifier: &str, version: &str) {
        let contents = folder.join(BUNDLE).join("Contents");
        std::fs::create_dir_all(&contents).unwrap();
        // As the published 0.11.0 has it.
        let info = format!(
            "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<plist version=\"1.0\">\n<dict>\n  \
             <key>CFBundleIdentifier</key>\n  <string>{identifier}</string>\n  \
             <key>CFBundleShortVersionString</key>\n  <string>{version}</string>\n</dict>\n</plist>\n"
        );
        std::fs::write(contents.join("Info.plist"), info).unwrap();
    }

    fn ours(version: &str) -> Found {
        Found::Ours(Some(version.to_string()))
    }

    fn place() -> (tempfile::TempDir, Place) {
        let home = tempfile::TempDir::new().unwrap();
        let place = Place {
            folder: home.path().join("Applications"),
            lock: home.path().join("app.lock"),
        };
        (home, place)
    }

    /// Install what `unpack` makes of the download; `intact` if its checksum fits.
    fn install(
        place: &Place,
        intact: bool,
        unpack: impl Fn(&Path),
        runs: bool,
    ) -> std::result::Result<(), String> {
        let fetch = |url: &str| {
            Ok(match url.strip_suffix(".sha256") {
                Some(of) => {
                    let name = of.rsplit('/').next().unwrap();
                    let bytes: &[u8] = if intact { b"zip" } else { b"other" };
                    format!("{}  {name}\n", sha256_hex(bytes)).into_bytes()
                }
                None => b"zip".to_vec(),
            })
        };
        place
            .install(
                &Env::default(),
                &ARCHIVE,
                fetch,
                |zip, folder| {
                    assert_eq!(std::fs::read(zip).unwrap(), b"zip");
                    unpack(folder);
                    Ok(())
                },
                |_| Ok(runs),
            )
            .map_err(|e| format!("{e:?}"))
    }

    fn help(report: &miette::Report) -> String {
        report.help().unwrap().to_string()
    }

    fn names(folder: &Path) -> Vec<String> {
        let entries = std::fs::read_dir(folder).unwrap();
        entries
            .map(|entry| entry.unwrap().file_name().into_string().unwrap())
            .collect()
    }

    #[test]
    fn only_an_app_with_our_identifier_is_ours() {
        let tmp = tempfile::TempDir::new().unwrap();
        let bundle = tmp.path().join(BUNDLE);
        assert_eq!(Found::at(&bundle), Found::Nothing);
        put_app(tmp.path(), "com.example.other", "0.11.0");
        assert_eq!(Found::at(&bundle), Found::Another);
        put_app(tmp.path(), IDENTIFIER, "0.11.0");
        assert_eq!(Found::at(&bundle), ours("0.11.0"));
        std::fs::write(bundle.join("Contents/Info.plist"), b"bplist00\xff").unwrap();
        assert_eq!(Found::at(&bundle), Found::Another);
    }

    #[cfg(unix)]
    #[test]
    fn a_link_to_the_app_is_not_replaced() {
        let (built, applications) = (
            tempfile::TempDir::new().unwrap(),
            tempfile::TempDir::new().unwrap(),
        );
        put_app(built.path(), IDENTIFIER, "0.11.0");
        let link = applications.path().join(BUNDLE);
        std::os::unix::fs::symlink(built.path().join(BUNDLE), &link).unwrap();
        assert_eq!(Found::at(&link), Found::Another);
    }

    #[test]
    fn the_app_is_the_one_that_is_built() {
        let conf: serde_json::Value = serde_json::from_str(include_str!(
            "../../../../../desktop/src-tauri/tauri.conf.json"
        ))
        .unwrap();
        assert_eq!(conf["identifier"], IDENTIFIER);
        assert_eq!(
            format!("{}.app", conf["productName"].as_str().unwrap()),
            BUNDLE
        );
    }

    #[test]
    fn an_older_app_is_updated_unless_it_runs() {
        assert_eq!(plan(&Found::Nothing, "0.12.0", false), Plan::Install);
        assert_eq!(plan(&ours("0.12.0"), "0.12.0", true), Plan::Open(None));
        assert_eq!(
            plan(&ours("0.9.0"), "0.12.0", false),
            Plan::Update("0.9.0".to_string())
        );
        let said = |found, version, runs| match plan(&found, version, runs) {
            Plan::Open(Some(note)) => note,
            other => panic!("{other:?}"),
        };
        assert!(said(ours("0.11.0"), "0.12.0", true).contains("Quit it"));
        assert!(said(ours("0.13.0"), "0.12.0", false).contains("newer"));
        assert_eq!(plan(&Found::Another, "0.12.0", false), Plan::NotOurs);
    }

    #[test]
    fn a_version_without_a_published_app_opens_what_is_there() {
        let nightly = "0.12.0-nightly+abc1234";
        assert_eq!(plan(&Found::Nothing, nightly, false), Plan::Unpublished);
        let Plan::Open(Some(note)) = plan(&ours("0.11.0"), nightly, false) else {
            panic!("the installed app was not opened");
        };
        assert!(note.contains("No app is published"), "{note}");
        assert!(help(&unpublished(nightly)).contains("dist-desktop-platform"));
    }

    #[test]
    fn where_it_cannot_install_the_command_says_so() {
        let said = help(&not_installed("linux", "0.12.0"));
        assert!(said.contains("releases/tag/v0.12.0"), "{said}");
        let said = help(&not_installed("windows", "0.12.0-dev+abc1234"));
        assert!(said.contains("releases/latest"), "{said}");
    }

    #[test]
    fn the_app_is_fetched_from_its_release() {
        assert_eq!(
            ARCHIVE.url(),
            "https://github.com/jamesc/beamtalk/releases/download/v0.12.0/beamtalk-desktop-0.12.0-macos-arm64.app.zip"
        );
    }

    #[test]
    fn the_app_is_installed_among_other_things() {
        let (_home, place) = place();
        std::fs::create_dir_all(place.folder.join("Other.app")).unwrap();
        std::fs::create_dir_all(place.folder.join(format!("{STAGING_PREFIX}killed"))).unwrap();
        install(&place, true, |to| put_app(to, IDENTIFIER, "0.12.0"), false).unwrap();
        assert_eq!(Found::at(&place.target()), ours("0.12.0"));
        let mut left = names(&place.folder);
        left.sort();
        assert_eq!(left, [BUNDLE, "Other.app"]);
    }

    #[cfg(any(target_os = "macos", target_os = "linux"))]
    #[test]
    fn an_update_takes_the_place_of_the_old_app() {
        let (_home, place) = place();
        put_app(&place.folder, IDENTIFIER, "0.11.0");
        std::fs::write(place.target().join("Contents/only-in-the-old-one"), "").unwrap();
        install(&place, true, |to| put_app(to, IDENTIFIER, "0.12.0"), false).unwrap();
        assert_eq!(Found::at(&place.target()), ours("0.12.0"));
        assert_eq!(names(&place.target().join("Contents")), ["Info.plist"]);
        assert_eq!(names(&place.folder), [BUNDLE]);
    }

    #[test]
    fn whatever_goes_wrong_the_old_app_stays() {
        let good = |to: &Path| put_app(to, IDENTIFIER, "0.12.0");
        let foreign = |to: &Path| put_app(to, "com.example.other", "0.12.0");
        let older = |to: &Path| put_app(to, IDENTIFIER, "0.10.0");
        let cases: [(bool, Unpack<'_>, bool, &str); 5] = [
            (false, &good, false, "checksum"),
            (true, &foreign, false, "nothing was installed"),
            (true, &older, false, "nothing was installed"),
            (true, &|_| {}, false, "nothing was installed"),
            (true, &good, true, "opened meanwhile"),
        ];
        for (intact, unpack, runs, why) in cases {
            let (_home, place) = place();
            put_app(&place.folder, IDENTIFIER, "0.11.0");
            let said = install(&place, intact, unpack, runs).unwrap_err();
            assert!(said.contains(why), "{said}");
            assert_eq!(Found::at(&place.target()), ours("0.11.0"));
            assert_eq!(names(&place.folder), [BUNDLE]);
        }
    }

    #[test]
    fn what_became_something_else_during_the_download_stays() {
        let (_home, place) = place();
        let meanwhile = |to: &Path| {
            put_app(to, IDENTIFIER, "0.12.0");
            put_app(&place.folder, "com.example.other", "1");
        };
        install(&place, true, meanwhile, false).unwrap_err();
        assert_eq!(Found::at(&place.target()), Found::Another);
    }

    #[test]
    fn a_program_in_the_bundle_counts_as_running() {
        let bundle = Path::new("/Users/x/Applications/Beamtalk.app");
        let programs =
            "/sbin/launchd\n/Users/x/Applications/Beamtalk.app/Contents/MacOS/beamtalk-desktop\n";
        assert!(one_is_in(programs, bundle));
        for other in [
            "/Applications/Beamtalk.app/Contents/MacOS/beamtalk-desktop\n",
            "/Users/x/Applications/Beamtalk.app.old/Contents/MacOS/x\n",
            "",
        ] {
            assert!(!one_is_in(other, bundle), "{other}");
        }
    }

    /// With the programs of macOS itself: pack an app, unpack it, start it.
    #[cfg(target_os = "macos")]
    #[test]
    fn ditto_and_ps_do_what_this_command_needs() {
        let tmp = tempfile::TempDir::new().unwrap();
        let (from, to) = (tmp.path().join("from"), tmp.path().join("to"));
        put_app(&from, IDENTIFIER, "0.12.0");
        let inside = "Contents/MacOS/sleep";
        let program = from.join(BUNDLE).join(inside);
        std::fs::create_dir(program.parent().unwrap()).unwrap();
        std::fs::copy("/bin/sleep", &program).unwrap();
        std::fs::create_dir(&to).unwrap();
        let zip = tmp.path().join("app.zip");
        // As `package-desktop-release.sh` packs it.
        let packed = Command::new("ditto")
            .args(["-c", "-k", "--sequesterRsrc", "--keepParent"])
            .args([&from.join(BUNDLE), &zip])
            .status()
            .unwrap();
        assert!(packed.success());
        ditto(&zip, &to).unwrap();
        let bundle = to.join(BUNDLE);
        assert_eq!(Found::at(&bundle), ours("0.12.0"));
        assert!(!is_running(&bundle).unwrap());
        let mut child = Command::new(bundle.join(inside)).arg("60").spawn().unwrap();
        let runs = is_running(&bundle);
        child.kill().unwrap();
        child.wait().unwrap();
        assert!(runs.unwrap());
    }
}
