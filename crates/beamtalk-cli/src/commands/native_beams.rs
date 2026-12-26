// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Incremental `erlc` for a directory of native modules (BT-6808).
//!
//! `erlc` deletes the old `.beam` before it compiles, so compiling straight
//! into an `ebin` leaves a gap in which a node running from the same `_build`
//! cannot load the module. [`compile_native_beams`] compiles only the modules
//! whose inputs changed, into a staging directory next to the `ebin`, and
//! renames each result over the old file.

use std::collections::{HashMap, HashSet};
use std::fs;
use std::time::SystemTime;

use beamtalk_cli::erlc::ErlcInvocation;
use beamtalk_core::paths::canonicalize_utf8;
use camino::{Utf8Path, Utf8PathBuf};
use miette::{Context, IntoDiagnostic, Result};
use tracing::info;

use super::build_cache::{
    NativeBeamRecord, NativeBeamRecords, load_native_beam_records, save_native_beam_records,
};
use super::util::{content_hash_of, mtime_of};
use beamtalk_package::content_hash::sha256_hex;

/// Content hashes read once per build: modules share most of their headers.
#[derive(Default)]
struct Hashes(HashMap<Utf8PathBuf, Option<String>>);

impl Hashes {
    fn of(&mut self, path: &Utf8Path) -> Option<String> {
        self.0
            .entry(path.to_owned())
            .or_insert_with(|| content_hash_of(path))
            .clone()
    }
}

/// Bring `ebin_dir` up to date with `source_files`, and remove the beams of
/// modules that have no source any more. Returns how many modules were compiled.
/// See [`compile_changed`] and [`remove_orphans`], the two steps, for an `ebin`
/// that holds the modules of more than one package.
pub(crate) fn compile_native_beams(
    ebin_dir: &Utf8Path,
    source_files: &[Utf8PathBuf],
    header_dirs: &[Utf8PathBuf],
    invocation: ErlcInvocation,
    context: &str,
) -> Result<usize> {
    let compiled = compile_changed(ebin_dir, source_files, header_dirs, invocation, context)?;
    // After the compile, and only what no source produces (BT-5074).
    remove_orphans(ebin_dir, source_files)?;
    Ok(compiled)
}

/// Remove the beams in `ebin_dir` of modules that none of `source_files` defines.
pub(crate) fn remove_orphans(ebin_dir: &Utf8Path, source_files: &[Utf8PathBuf]) -> Result<()> {
    let keep: HashSet<String> = source_files
        .iter()
        .filter_map(|f| f.file_stem().map(str::to_owned))
        .collect();
    for module in beamtalk_cli::path_util::remove_beams_not_in(ebin_dir, &keep)? {
        info!(module = %module, "Removed stale native beam (its source is gone)");
    }
    Ok(())
}

/// Compile those of `source_files` into `ebin_dir` that need it. Returns how many
/// did.
///
/// A module is compiled again when its source, a file it includes, the compiler
/// options, the include paths, the headers they offer or the OTP version changed,
/// or when its beam is not the one the last build wrote. A result with the bytes
/// of the old beam leaves the file untouched. When the compile fails, `ebin_dir`
/// stays as it was.
///
/// `header_dirs` are the project's own include directories: a header added there
/// can take precedence over the one a module included before.
pub(crate) fn compile_changed(
    ebin_dir: &Utf8Path,
    source_files: &[Utf8PathBuf],
    header_dirs: &[Utf8PathBuf],
    invocation: ErlcInvocation,
    context: &str,
) -> Result<usize> {
    if source_files.is_empty() {
        return Ok(0);
    }
    fs::create_dir_all(ebin_dir)
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to create native ebin directory '{ebin_dir}'"))?;
    let record_dir = ebin_dir.parent().unwrap_or(ebin_dir);

    // One spelling per source, however the project root was given: `erlc` stores
    // the path in the beam.
    let sources = source_files
        .iter()
        .map(|file| {
            canonicalize_utf8(file)
                .into_diagnostic()
                .wrap_err_with(|| format!("Failed to read '{file}'"))
        })
        .collect::<Result<Vec<_>>>()?;

    let common = common_inputs(&invocation, &sources, header_dirs);
    let mut hashes = Hashes::default();
    let mut records = load_native_beam_records(record_dir);
    let stale: Vec<Utf8PathBuf> = sources
        .into_iter()
        .filter(|source| !is_fresh(source, ebin_dir, &records, &common, &mut hashes))
        .collect();
    if stale.is_empty() {
        return Ok(0);
    }

    let staging = record_dir.join(STAGING_DIR);
    remove_staging(&staging)?;
    fs::create_dir_all(&staging)
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to create '{staging}'"))?;
    let started = SystemTime::now();
    let published = invocation
        .output_dir(&staging)
        .dependency_files()
        .source_files(&stale)
        .run(context)
        .and_then(|()| publish(&stale, &staging, ebin_dir, &common, started, &mut records));
    remove_staging(&staging)?;
    published?;
    save_native_beam_records(record_dir, records);
    Ok(stale.len())
}

/// Where `erlc` writes, beside the native `ebin/` its modules are then moved to.
const STAGING_DIR: &str = ".native-staging";

/// Remove the staging directory a killed native build left in `record_dir`.
/// The caller holds the project build lock, so no other build is using it, and the
/// `erlc` of the killed one ended with it ([`beamtalk_process::tether`]).
pub(crate) fn remove_leftover_staging(record_dir: &Utf8Path) {
    if let Err(e) = remove_staging(&record_dir.join(STAGING_DIR)) {
        tracing::debug!(error = %e, "native staging directory kept");
    }
}

fn remove_staging(staging: &Utf8Path) -> Result<()> {
    match fs::remove_dir_all(staging) {
        Err(e) if e.kind() != std::io::ErrorKind::NotFound => Err(e)
            .into_diagnostic()
            .wrap_err_with(|| format!("Failed to remove '{staging}'")),
        _ => Ok(()),
    }
}

/// Everything but the module's own files that decides what `erlc` writes. The
/// names of the headers stand for which file an `-include` finds; the contents of
/// the ones a module includes are among its own inputs.
fn common_inputs(
    invocation: &ErlcInvocation,
    sources: &[Utf8PathBuf],
    header_dirs: &[Utf8PathBuf],
) -> String {
    let source_dirs: HashSet<&Utf8Path> = sources.iter().filter_map(|s| s.parent()).collect();
    let mut headers = Vec::new();
    for dir in source_dirs {
        collect_headers(dir, false, &mut headers);
    }
    for dir in header_dirs {
        collect_headers(dir, true, &mut headers);
    }
    headers.sort();
    headers.dedup();
    let otp = super::build_stamp::current_otp_version().unwrap_or_default();
    format!(
        "{otp}\n{}\n{}",
        invocation.fingerprint(),
        headers.join("\n")
    )
}

fn collect_headers(dir: &Utf8Path, recursive: bool, headers: &mut Vec<String>) {
    let dir = canonicalize_utf8(dir).unwrap_or_else(|_| dir.to_owned());
    for entry in dir.read_dir_utf8().into_iter().flatten().flatten() {
        let path = entry.path();
        if recursive && path.is_dir() {
            collect_headers(path, true, headers);
        } else if path.extension() == Some("hrl") {
            headers.push(path.to_string());
        }
    }
}

fn is_fresh(
    source: &Utf8Path,
    ebin_dir: &Utf8Path,
    records: &NativeBeamRecords,
    common: &str,
    hashes: &mut Hashes,
) -> bool {
    let Some(module) = source.file_stem() else {
        return false;
    };
    records.get(module).is_some_and(|record| {
        inputs_digest(common, source, &record.files, hashes).as_ref() == Some(&record.inputs)
            && content_hash_of(&ebin_dir.join(format!("{module}.beam"))).as_ref()
                == Some(&record.output)
    })
}

/// The digest of a module's inputs, or `None` when one cannot be read.
fn inputs_digest(
    common: &str,
    source: &Utf8Path,
    files: &[String],
    hashes: &mut Hashes,
) -> Option<String> {
    let mut inputs = format!("{common}\n{source}\n");
    for file in files {
        inputs.push_str(file);
        inputs.push(' ');
        inputs.push_str(&hashes.of(Utf8Path::new(file))?);
        inputs.push('\n');
    }
    Some(sha256_hex(inputs.as_bytes()))
}

/// Rename each staged beam over the one in `ebin_dir` and record its inputs.
fn publish(
    sources: &[Utf8PathBuf],
    staging: &Utf8Path,
    ebin_dir: &Utf8Path,
    common: &str,
    started: SystemTime,
    records: &mut NativeBeamRecords,
) -> Result<()> {
    // Read again: a file may have changed since it was checked.
    let mut hashes = Hashes::default();
    for source in sources {
        let Some(module) = source.file_stem() else {
            continue;
        };
        let staged = staging.join(format!("{module}.beam"));
        let target = ebin_dir.join(format!("{module}.beam"));
        let output = content_hash_of(&staged)
            .ok_or_else(|| miette::miette!("erlc wrote no '{module}.beam' for '{source}'"))?;
        if content_hash_of(&target).as_ref() != Some(&output) {
            fs::rename(&staged, &target)
                .into_diagnostic()
                .wrap_err_with(|| format!("Failed to write '{target}'"))?;
        }
        let record = included_files(&staging.join(format!("{module}.Pbeam")), source, started)
            .and_then(|files| {
                let inputs = inputs_digest(common, source, &files, &mut hashes)?;
                Some(NativeBeamRecord {
                    files,
                    inputs,
                    output,
                })
            });
        match record {
            Some(record) => records.insert(module.to_string(), record),
            None => records.remove(module),
        };
    }
    Ok(())
}

/// The source and every file it includes, from the dependency file `erlc -MMD`
/// wrote. `None` when they do not say all that the beam depends on, so the module
/// is compiled again next time: a file written since the compile `started`, or a
/// parse transform, whose code `erlc` does not list.
fn included_files(
    dependency_file: &Utf8Path,
    source: &Utf8Path,
    started: SystemTime,
) -> Option<Vec<String>> {
    let mut files = vec![source.to_owned()];
    // The first dependency is the source itself.
    for path in parse_dependencies(&fs::read_to_string(dependency_file).ok()?)?
        .iter()
        .skip(1)
    {
        files.push(canonicalize_utf8(path).ok()?);
    }
    for file in &files {
        let text = fs::read(file).ok()?;
        let transforms = String::from_utf8_lossy(&text).contains("parse_transform");
        if transforms || mtime_of(file)? >= started {
            return None;
        }
    }
    Some(files.into_iter().map(Utf8PathBuf::into_string).collect())
}

/// The prerequisites of the one Makefile rule in `text`: separated by white space
/// or a `\` at the end of a line, with `\` before a space or `#` in a name and `$`
/// doubled.
fn parse_dependencies(text: &str) -> Option<Vec<String>> {
    let (_target, rest) = text.split_once(".beam:")?;
    let mut paths = Vec::new();
    let mut path = String::new();
    let mut chars = rest.replace("\r\n", "\n").replace("$$", "$").into_bytes();
    chars.push(b'\n');
    let text = String::from_utf8(chars).ok()?;
    let mut chars = text.chars().peekable();
    while let Some(c) = chars.next() {
        match (c, chars.peek()) {
            ('\\', Some(' ' | '#')) => path.extend(chars.next()),
            ('\\', Some('\n')) | (' ' | '\t' | '\n', _) => {
                if !path.is_empty() {
                    paths.push(std::mem::take(&mut path));
                }
            }
            _ => path.push(c),
        }
    }
    Some(paths)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn dependencies_are_read_from_a_makefile_rule() {
        let text = "/b/m.beam: src/m.erl \\\n  /with\\ space/a.hrl \\\n  /b\\#c/$$d.hrl\n";
        assert_eq!(
            parse_dependencies(text).unwrap(),
            ["src/m.erl", "/with space/a.hrl", "/b#c/$d.hrl"]
        );
        assert_eq!(parse_dependencies("nothing"), None);
    }

    /// A project with one or more native modules, and the state of its beams.
    ///
    /// A test that builds it is `#[parallel(cwd)]`: `erlc` starts in the process
    /// cwd, which a `#[serial(cwd)]` test may have moved to a directory that is
    /// deleted by then.
    struct Project {
        _temp: tempfile::TempDir,
        root: Utf8PathBuf,
    }

    impl Project {
        fn new() -> Self {
            let temp = tempfile::TempDir::new().unwrap();
            let root = canonicalize_utf8(Utf8Path::from_path(temp.path()).unwrap()).unwrap();
            fs::create_dir_all(root.join("native/include")).unwrap();
            let project = Self { _temp: temp, root };
            project.write("include/value.hrl", "-define(VALUE, 1).\n");
            project.write(
                "uses.erl",
                &module("uses", "?VALUE", "-include(\"value.hrl\").\n"),
            );
            project.write("plain.erl", &module("plain", "1", ""));
            project
        }

        fn write(&self, name: &str, text: &str) {
            let path = self.root.join("native").join(name);
            fs::write(&path, text).unwrap();
            // A file as new as the compile is not trusted, so date it back.
            let past = SystemTime::now() - std::time::Duration::from_mins(1);
            fs::File::options()
                .write(true)
                .open(&path)
                .unwrap()
                .set_modified(past)
                .unwrap();
        }

        fn ebin(&self) -> Utf8PathBuf {
            self.root.join("_build/ebin")
        }

        fn build_with(&self, options: fn(ErlcInvocation) -> ErlcInvocation) -> Result<usize> {
            let native = self.root.join("native");
            let include = native.join("include");
            compile_native_beams(
                &self.ebin(),
                &beamtalk_cli::path_util::erl_files_in(&native).unwrap(),
                std::slice::from_ref(&include),
                options(ErlcInvocation::new(self.ebin()).include_dir(&include)),
                "Native Erlang compilation",
            )
        }

        fn build(&self) -> usize {
            self.build_with(|erlc| erlc).unwrap()
        }

        /// The file's identity: another inode or time means it was written again.
        fn beam(&self, module: &str) -> (u64, SystemTime) {
            let meta = fs::metadata(self.ebin().join(format!("{module}.beam"))).unwrap();
            #[cfg(unix)]
            let inode = std::os::unix::fs::MetadataExt::ino(&meta);
            #[cfg(not(unix))]
            let inode = 0;
            (inode, meta.modified().unwrap())
        }
    }

    fn module(name: &str, value: &str, header: &str) -> String {
        format!("-module({name}).\n{header}-export([value/0]).\nvalue() -> {value}.\n")
    }

    #[test]
    #[serial_test::parallel(cwd)]
    fn a_build_with_no_change_compiles_nothing_and_leaves_the_files() {
        let project = Project::new();
        assert_eq!(project.build(), 2);
        let before = (project.beam("uses"), project.beam("plain"));
        assert_eq!(project.build(), 0);
        assert_eq!((project.beam("uses"), project.beam("plain")), before);
    }

    #[test]
    #[serial_test::parallel(cwd)]
    fn only_the_modules_a_change_affects_are_compiled() {
        let project = Project::new();
        project.build();
        let (uses, plain) = (project.beam("uses"), project.beam("plain"));

        project.write("include/value.hrl", "-define(VALUE, 2).\n");
        assert_eq!(project.build(), 1);
        assert_ne!(project.beam("uses"), uses);

        project.write("plain.erl", &module("plain", "2", ""));
        assert_eq!(project.build(), 1);
        assert_ne!(project.beam("plain"), plain);
        assert_eq!(project.build(), 0);
    }

    #[test]
    #[serial_test::parallel(cwd)]
    fn a_header_that_takes_precedence_is_noticed() {
        let project = Project::new();
        project.build();
        let uses = project.beam("uses");
        // `-include` looks next to the source first.
        project.write("value.hrl", "-define(VALUE, 3).\n");
        assert_eq!(project.build(), 2);
        assert_ne!(project.beam("uses"), uses);
    }

    #[test]
    #[serial_test::parallel(cwd)]
    fn a_changed_option_compiles_and_an_equal_result_leaves_the_file() {
        let project = Project::new();
        project.build();
        let plain = project.beam("plain");
        assert_eq!(project.build_with(ErlcInvocation::debug_info).unwrap(), 2);
        assert_ne!(project.beam("plain"), plain);

        let plain = project.beam("plain");
        crate::commands::build_cache::discard_native_beam_records(&project.root.join("_build"));
        assert_eq!(project.build_with(ErlcInvocation::debug_info).unwrap(), 2);
        assert_eq!(project.beam("plain"), plain);
    }

    #[test]
    #[serial_test::parallel(cwd)]
    fn a_damaged_or_missing_beam_is_compiled_again() {
        let project = Project::new();
        project.build();
        fs::write(project.ebin().join("plain.beam"), "damaged").unwrap();
        assert_eq!(project.build(), 1);
        fs::remove_file(project.ebin().join("uses.beam")).unwrap();
        assert_eq!(project.build(), 1);
        assert_eq!(project.build(), 0);
    }

    #[test]
    #[serial_test::parallel(cwd)]
    fn a_module_with_a_parse_transform_is_always_compiled() {
        let project = Project::new();
        project.write(
            "plain.erl",
            &module(
                "plain",
                "1",
                "-include_lib(\"stdlib/include/ms_transform.hrl\").\n",
            ),
        );
        project.build();
        let plain = project.beam("plain");
        assert_eq!(project.build(), 1);
        assert_eq!(project.beam("plain"), plain);
    }

    #[test]
    #[serial_test::parallel(cwd)]
    fn a_failed_compile_leaves_the_old_beams() {
        let project = Project::new();
        project.build();
        let before = (project.beam("uses"), project.beam("plain"));
        project.write("plain.erl", "-module(plain).\nbroken( -> ok.\n");
        project.write("include/value.hrl", "-define(VALUE, 2).\n");
        assert!(project.build_with(|erlc| erlc).is_err());
        assert_eq!((project.beam("uses"), project.beam("plain")), before);
        assert!(!project.root.join("_build/.native-staging").exists());
    }

    #[test]
    #[serial_test::parallel(cwd)]
    fn the_beam_of_a_removed_source_goes_and_the_others_stay() {
        let project = Project::new();
        project.build();
        let uses = project.beam("uses");
        fs::remove_file(project.root.join("native/plain.erl")).unwrap();
        assert_eq!(project.build(), 0);
        assert!(!project.ebin().join("plain.beam").exists());
        assert_eq!(project.beam("uses"), uses);
    }

    struct SetOnDrop<'a>(&'a std::sync::atomic::AtomicBool);

    impl Drop for SetOnDrop<'_> {
        fn drop(&mut self) {
            self.0.store(true, std::sync::atomic::Ordering::Relaxed);
        }
    }

    /// Another reader of the `ebin` finds a whole beam at every moment, while builds
    /// with and without a change run.
    #[test]
    #[serial_test::parallel(cwd)]
    fn a_reader_never_misses_a_beam_while_builds_run() {
        use std::sync::atomic::{AtomicBool, Ordering};
        let project = Project::new();
        project.build();
        let beam = project.ebin().join("plain.beam");
        let done = AtomicBool::new(false);
        std::thread::scope(|scope| {
            let reader = scope.spawn(|| {
                let mut reads = 0;
                while !done.load(Ordering::Relaxed) {
                    if !crate::commands::util::beam_file_is_well_formed(&beam) {
                        return Err(reads);
                    }
                    reads += 1;
                }
                Ok(reads)
            });
            // Stops the reader also when a build assert fails: the scope joins
            // it before the failure can be reported.
            let stop = SetOnDrop(&done);
            for value in ["2", "3", "4"] {
                project.write("plain.erl", &module("plain", value, ""));
                assert_eq!(project.build(), 1);
                assert_eq!(project.build(), 0);
            }
            drop(stop);
            assert!(reader.join().unwrap().expect("a read found no whole beam") > 0);
        });
    }
}
