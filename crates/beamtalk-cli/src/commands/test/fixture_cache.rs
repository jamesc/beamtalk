// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The compiled fixtures `beamtalk test` keeps between runs (BT-6869).
//!
//! **DDD Context:** CLI / Test System
//!
//! Every fixture is loaded in every run, because a test can reach one by name
//! at run time, which its source does not show. So all of them have to be
//! compiled, but only once: their `.beam` files stay in
//! [`BuildLayout::test_fixtures_ebin_dir`], and a run compiles the ones that
//! changed. What changed is decided by what decides it for `beamtalk build`:
//! the provenance stamp (compiler, OTP, flags) and [`detect_changes`] (a
//! file's own text, and the slice of the other files' signatures it read).
//!
//! The directory is only written, and only read, under the project build lock.
//! A run tests its own copy, so another run in the same checkout, of an edited
//! fixture or another `--optimize`, changes nothing under it.

use beamtalk_cli::env::Env;
use beamtalk_core::build_layout::{BuildLayout, stamp_path_in};
use beamtalk_package::content_hash::sha256_hex;
use beamtalk_process::errln;
use camino::{Utf8Path, Utf8PathBuf};
use ecow::EcoString;
use miette::{Context, IntoDiagnostic, Result};
use std::collections::HashMap;
use std::fs;
use tracing::{debug, info};

use super::canonical_path;
use crate::beam_compiler::{BeamProfile, CompileContext};
use crate::commands::build::compile_loop::SourceUnit;
use crate::commands::build::{
    BuildGraphEdges, CachedAst, IncrementalCompile, SurfaceInputs, analysis_surface,
    clean_stale_bt_artifacts, compile_changes, detect_changes, env_build_flags,
    fold_known_erlang_modules, fold_native_registry,
};
use crate::commands::build_cache::protocol_uses_of;
use crate::commands::build_stamp::{
    StampStatus, current_otp_version, read_stamp_status_with_flags, write_stamp_with_flags,
};
use crate::commands::dir_lock::{ProjectBuildLock, lock_project_build, locking_disabled};
use crate::commands::fixture::FixtureCompiler;
use crate::commands::util::{content_hash_of, protocol_hashes};

/// Test files are compiled fully optimised too.
const FIXTURE_PROFILE: BeamProfile = BeamProfile::Optimized;

/// The fixture files as the class indexes were built from them. The hash a
/// fixture is recorded under and the text that is compiled come from this one
/// read, so an edit during the run cannot pair one with the other.
#[derive(Default)]
pub(super) struct FixtureSources {
    asts: HashMap<Utf8PathBuf, CachedAst>,
    hashes: HashMap<String, String>,
    protocol_uses: HashMap<Utf8PathBuf, Vec<EcoString>>,
}

impl FixtureSources {
    pub(super) fn add(&mut self, file: &Utf8Path, ast: CachedAst) {
        self.hashes
            .insert(file.as_str().to_string(), sha256_hex(ast.source.as_bytes()));
        self.protocol_uses
            .insert(file.to_owned(), protocol_uses_of(&ast.module));
        self.asts.insert(file.to_owned(), ast);
    }
}

/// Both canonical paths relative to the current directory when `root` is in
/// it, as they are otherwise. The records of the cache are kept relative to
/// its directory, which needs both spelled alike, and a short path reads
/// better in a diagnostic.
pub(super) fn spelled_from_cwd(
    fixtures_dir: &Utf8Path,
    root: &Utf8Path,
) -> (Utf8PathBuf, Utf8PathBuf) {
    let cwd = canonical_path(Utf8Path::new("."));
    match (fixtures_dir.strip_prefix(&cwd), root.strip_prefix(&cwd)) {
        (Ok(dir), Ok(root)) => (dir.to_owned(), root.to_owned()),
        _ => (fixtures_dir.to_owned(), root.to_owned()),
    }
}

/// Put the `.beam` of every fixture in `units` in the compiler's output
/// directory, compiling the ones the cache in `cache_root` has no current
/// version of. Without a `cache_root`, or when it cannot be written, all of
/// them are compiled.
pub(super) fn provide_fixtures(
    env: &Env,
    cache_root: Option<&Utf8Path>,
    fixtures: &FixtureCompiler<'_>,
    units: &[SourceUnit],
    surface: &SurfaceInputs<'_>,
    sources: &mut FixtureSources,
) -> Result<()> {
    let Some((first_file, _, _)) = units.first() else {
        return Ok(());
    };
    let (options, compile_ctx) = fixtures.compile_inputs(first_file);
    let edges = fixture_edges(&options, FIXTURE_PROFILE, &compile_ctx, surface, sources);
    let compile_in = |dir: &Utf8Path, force: bool, sources: &mut FixtureSources| {
        let files: Vec<Utf8PathBuf> = units.iter().map(|(file, _, _)| file.clone()).collect();
        let mut changes = detect_changes(&files, dir, units, force, &sources.hashes, &edges);
        compile_changes(
            &IncrementalCompile {
                what: "fixtures",
                output_dir: dir,
                pairs: units,
                options: &options,
                compile_ctx: &compile_ctx,
                edges: &edges,
                beam_profile: FIXTURE_PROFILE,
            },
            &mut changes,
            &mut sources.asts,
            Vec::new(),
        )
    };

    let Some((cache_dir, _lock)) = cache_root.and_then(|root| open_cache(env, root)) else {
        compile_in(fixtures.output_dir, true, sources)?;
        return Ok(());
    };

    let stamp = cache_dir
        .parent()
        .map_or_else(|| stamp_path_in(&cache_dir), stamp_path_in);
    let flags = env_build_flags(&options);
    let stale = match read_stamp_status_with_flags(&stamp, current_otp_version(), &flags) {
        StampStatus::Fresh => false,
        StampStatus::Stale(reason) => {
            info!("Compiling all fixtures: {reason}");
            // A run killed after it replaced fixtures must not leave them
            // under the stamp of the compiler that made the previous ones.
            remove_if_present(&stamp)?;
            true
        }
    };
    compile_in(&cache_dir, stale, sources)?;

    let beams: Vec<Utf8PathBuf> = units
        .iter()
        .map(|(_, module, _)| cache_dir.join(format!("{module}.beam")))
        .collect();
    clean_stale_bt_artifacts(&cache_dir, &beams)?;
    write_stamp_with_flags(&stamp, current_otp_version(), &flags);

    for beam in &beams {
        let copy = fixtures
            .output_dir
            .join(beam.file_name().unwrap_or_default());
        fs::copy(beam, &copy)
            .into_diagnostic()
            .wrap_err_with(|| format!("Failed to copy '{beam}' to '{copy}'"))?;
    }
    Ok(())
}

/// The fixtures' directory in `root`'s `_build/`, and the lock to use it under.
/// `None`, with a warning, where nothing can be written: a run without a
/// package needs no `_build/`, so tests in a read-only directory still run.
/// `None` too where there are no locks, as another run could then replace a
/// fixture while this one copies it.
fn open_cache(env: &Env, root: &Utf8Path) -> Option<(Utf8PathBuf, ProjectBuildLock)> {
    if locking_disabled(env) {
        debug!("compiling all fixtures: without locks none are kept");
        return None;
    }
    let dir = BuildLayout::new(root).test_fixtures_ebin_dir();
    // The path of the current directory relative to itself is empty.
    let lock_root = if root.as_str().is_empty() {
        Utf8Path::new(".")
    } else {
        root
    };
    let opened = lock_project_build(env, lock_root).and_then(|lock| {
        fs::create_dir_all(&dir)
            .into_diagnostic()
            .wrap_err_with(|| format!("Failed to create '{dir}'"))?;
        // An existing directory need not be writable: the stamp's, then the
        // compiled fixtures'.
        for written in dir.parent().into_iter().chain([dir.as_path()]) {
            tempfile::tempfile_in(written)
                .into_diagnostic()
                .wrap_err_with(|| format!("Failed to write in '{written}'"))?;
        }
        Ok(lock)
    });
    match opened {
        Ok(lock) => Some((dir, lock)),
        Err(e) => {
            errln!("warning: cannot keep the compiled fixtures for the next run: {e:#}");
            None
        }
    }
}

fn remove_if_present(path: &Utf8Path) -> Result<()> {
    match fs::remove_file(path) {
        Err(e) if e.kind() != std::io::ErrorKind::NotFound => Err(e)
            .into_diagnostic()
            .wrap_err_with(|| format!("Failed to remove '{path}'")),
        _ => Ok(()),
    }
}

/// What a fixture's compile reads besides its own text. The classes, protocols
/// and aliases of other files are keyed by the names the fixture looked up;
/// everything else is the same for all fixtures and is folded into every key.
fn fixture_edges(
    options: &beamtalk_core::CompilerOptions,
    beam_profile: BeamProfile,
    compile_ctx: &CompileContext<'_>,
    surface: &SurfaceInputs<'_>,
    sources: &FixtureSources,
) -> BuildGraphEdges {
    let package = &compile_ctx.hierarchy.package;
    let (analysis_surface_hash, surface_keys) = analysis_surface(surface);
    let shared = fold_native_registry(
        shared_inputs(options, beam_profile, compile_ctx),
        compile_ctx.native_type_registry.as_deref(),
    );
    BuildGraphEdges {
        protocol_hashes: protocol_hashes(
            package.protocol_defs(),
            sources.protocol_uses.values().flatten(),
            options.current_package.as_deref(),
        ),
        file_protocol_uses: sources.protocol_uses.clone(),
        analysis_surface_hash,
        stub_inputs_hash: fold_known_erlang_modules(shared, &options.known_erlang_modules),
        surface_keys,
    }
}

/// The inputs `beamtalk build` need not key a file on, because it forces a
/// rebuild (the manifest) or reports them outside any file (alias collisions).
fn shared_inputs(
    options: &beamtalk_core::CompilerOptions,
    beam_profile: BeamProfile,
    compile_ctx: &CompileContext<'_>,
) -> String {
    let mut known_packages: Option<Vec<&String>> = options
        .known_packages
        .as_ref()
        .map(|packages| packages.iter().collect());
    if let Some(packages) = &mut known_packages {
        packages.sort_unstable();
    }
    let collisions = compile_ctx
        .hierarchy
        .package
        .alias_collisions(options.current_package.as_deref());
    let inputs = format!(
        "{:?}\n{:?}\n{known_packages:?}\n{collisions:?}\n{beam_profile:?}\n{}",
        options.current_package,
        options.knowledge_scope,
        build_worker_hash(),
    );
    sha256_hex(inputs.as_bytes())
}

/// The code that turns a fixture's Core Erlang into its `.beam`. The stamp
/// names the Rust compiler down to its uncommitted edits, but not this Erlang
/// application, which a checkout rebuilds on its own.
fn build_worker_hash() -> String {
    let Ok(runtime) = beamtalk_cli::repl_startup::discover_beam_paths() else {
        // Compiling fails with a message that names what is missing.
        return String::new();
    };
    let mut modules: Vec<Utf8PathBuf> = fs::read_dir(&runtime.paths.compiler_ebin)
        .into_iter()
        .flatten()
        .filter_map(|entry| Utf8PathBuf::from_path_buf(entry.ok()?.path()).ok())
        .filter(|path| path.extension() == Some("beam"))
        .collect();
    modules.sort_unstable();
    let hashes: Vec<Option<String>> = modules.iter().map(|path| content_hash_of(path)).collect();
    sha256_hex(format!("{hashes:?}").as_bytes())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::beam_compiler::ClassHierarchyContext;
    use crate::commands::fixture::FixtureScope;
    use beamtalk_core::CompilerOptions;
    use beamtalk_core::ffi_type_specs::KnownErlangModules;
    use beamtalk_core::semantic_analysis::type_checker::NativeTypeRegistry;
    use std::sync::Arc;

    /// What no name in a fixture's source leads to must be in every key: the
    /// FFI signatures, the project's Erlang modules, what the manifest says of
    /// packages, and the BEAM profile.
    #[test]
    fn a_changed_shared_input_changes_the_key_of_every_fixture() {
        let hierarchy = ClassHierarchyContext::default();
        let known_erlang_modules = KnownErlangModules::default();
        let compiler = FixtureCompiler {
            output_dir: Utf8Path::new("out"),
            warnings_as_errors: false,
            snapshot_only: false,
            native_type_registry: None,
            scope: FixtureScope::Package {
                hierarchy: &hierarchy,
                current_package: None,
                known_erlang_modules: &known_erlang_modules,
                suppress_warnings: false,
                optimize_beam: false,
            },
        };
        let profile_key =
            |profile, change: &dyn Fn(&mut CompilerOptions, &mut CompileContext<'_>)| {
                let (mut options, mut ctx) = compiler.compile_inputs(Utf8Path::new("a.bt"));
                change(&mut options, &mut ctx);
                let none = HashMap::new();
                let surface = SurfaceInputs {
                    class_infos: &[],
                    protocol_infos: &[],
                    alias_infos: &[],
                    class_superclass_index: &none,
                    class_module_index: &none,
                };
                fixture_edges(
                    &options,
                    profile,
                    &ctx,
                    &surface,
                    &FixtureSources::default(),
                )
                .stub_inputs_hash
            };
        let key = |change: &dyn Fn(&mut CompilerOptions, &mut CompileContext<'_>)| {
            profile_key(BeamProfile::Optimized, change)
        };

        let keys = [
            key(&|_, _| {}),
            profile_key(BeamProfile::Dev, &|_, _| {}),
            key(&|options, _| options.current_package = Some("mine".into())),
            key(&|options, _| options.known_packages = Some(["dep".into()].into())),
            key(&|options, _| {
                options.known_erlang_modules =
                    KnownErlangModules::enabled(["native".into()].into());
            }),
            key(&|_, ctx| ctx.native_type_registry = Some(Arc::new(NativeTypeRegistry::new()))),
        ];

        assert_eq!(keys[0], key(&|_, _| {}), "the same inputs, the same key");
        let distinct: std::collections::HashSet<&String> = keys.iter().collect();
        assert_eq!(distinct.len(), keys.len(), "{keys:?}");
    }
}
