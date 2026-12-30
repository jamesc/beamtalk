// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The one per-file compile loop (BT-6045): `build`, dependency compile and
//! `beamtalk test`'s fixtures and test files all compile their sources through
//! [`compile_package_sources`]. `check`, which writes nothing, has a loop of its
//! own over the same units and sinks ([`check_package_sources`]).
//!
//! What differs between them is policy, not mechanism, and each caller supplies
//! it through a [`UnitSink`]:
//!
//! * `build` skips unchanged files and replays their cached diagnostics, stops
//!   at the first failing file and re-keys each compiled file on the surface it
//!   consulted (BT-4690);
//! * `check` writes no Core Erlang and carries on past a failing file;
//! * a dependency compile and a fixture/test file collect the `.core` files for
//!   one batched `erlc` run and stop at the first error.
//!
//! The module also owns the two rules every loop applies before compiling: a
//! source file's stem must be a legal module name, and no two files may derive
//! one module ([`reject_module_collisions`], the one error shape for
//! BT-5074).

use camino::{Utf8Path, Utf8PathBuf};
use miette::{IntoDiagnostic, Result, WrapErr};
use std::collections::HashMap;
use std::sync::{Mutex, mpsc};
use tracing::{debug, trace};

use beamtalk_codegen::core_erlang::primitive_bindings::PrimitiveBindingTable;
use beamtalk_core::semantic_analysis::consulted::{ConsultedScope, ConsultedSurface};
use beamtalk_core::source_analysis::Diagnostic;

use super::class_index::CachedAst;
use crate::beam_compiler::{
    CheckedSource, CompileContext, check_source, compile_source_with_bindings, report_findings,
};

/// One source file to compile: `(source, module name, .core output)`.
pub(crate) type SourceUnit = (Utf8PathBuf, String, Utf8PathBuf);

/// What the sources being compiled belong to; picks the wording of the errors
/// the shared rules raise.
#[derive(Clone, Copy)]
pub(crate) enum UnitScope<'a> {
    /// The package being built or checked.
    Package,
    /// A dependency compiled for a downstream package.
    Dependency(&'a str),
    /// The standard library (module names come from the file stem alone).
    Stdlib,
}

/// The file stem of `file`, checked to be a legal module-name segment: only
/// alphanumerics and underscores (the Erlang atom is built from it).
///
/// # Errors
///
/// Returns an error when `file` has no name or its stem has other characters.
pub(crate) fn module_stem<'f>(file: &'f Utf8Path, scope: UnitScope<'_>) -> Result<&'f str> {
    let stem = file
        .file_stem()
        .ok_or_else(|| miette::miette!("File '{}' has no name", file))?;
    if !stem.chars().all(|c| c == '_' || c.is_ascii_alphanumeric()) {
        match scope {
            UnitScope::Dependency(dep_name) => miette::bail!(
                "Invalid module name '{stem}' in dependency '{dep_name}': \
                 must contain only alphanumeric characters and underscores"
            ),
            UnitScope::Package | UnitScope::Stdlib => miette::bail!(
                "Invalid module name '{stem}': must contain only alphanumeric characters and \
                 underscores"
            ),
        }
    }
    Ok(stem)
}

/// Fails when two sources derive the same Erlang module (BT-5074).
///
/// Module names are a lossy function of the path (snake-cased and
/// case-folded), so `src/FooBar.bt` and `src/foo_bar.bt` both become
/// `bt@pkg@foo_bar`; the second compile would silently overwrite the first and
/// a class would vanish. The package build, the dependency build and the stdlib
/// build all report it here; only the advice differs with `scope`.
///
/// # Errors
///
/// Returns an error naming the first colliding pair.
pub(crate) fn reject_module_collisions<'a>(
    sources: impl IntoIterator<Item = (&'a Utf8Path, &'a str)>,
    scope: UnitScope<'_>,
) -> Result<()> {
    let Some((first, second, module)) = crate::commands::util::find_module_collision(sources)
    else {
        return Ok(());
    };
    match scope {
        UnitScope::Package => miette::bail!(
            "Source files '{first}' and '{second}' both compile to module '{module}'. \
             Module names are lower-cased and snake-cased from the file path, so the two \
             names are the same module. Rename one of the two files."
        ),
        UnitScope::Dependency(dep_name) => miette::bail!(
            "Sources '{first}' and '{second}' in dependency '{dep_name}' both compile to \
             module '{module}'. Module names are lower-cased and snake-cased from the file \
             path, so the two names are the same module. Rename one of the two files."
        ),
        UnitScope::Stdlib => miette::bail!(
            "Stdlib sources '{first}' and '{second}' both compile to module '{module}'. \
             Module names come from the file stem alone (case-folded), and subdirectories \
             do not namespace them, so stdlib class file names must be unique across all \
             subdirectories. Rename one of the two files."
        ),
    }
}

/// Derives the unit of each `files` entry (`module_of` names its module,
/// `.core` goes under `out_dir`), rejecting an illegal stem or two files that
/// derive one module before any of them compiles.
///
/// # Errors
///
/// Returns an error for an illegal stem, a naming failure or a collision.
pub(crate) fn derive_units(
    files: &[Utf8PathBuf],
    out_dir: &Utf8Path,
    scope: UnitScope<'_>,
    mut module_of: impl FnMut(&Utf8Path, &str) -> Result<String>,
) -> Result<Vec<SourceUnit>> {
    let mut units = Vec::with_capacity(files.len());
    for file in files {
        let stem = module_stem(file, scope)?;
        let module = module_of(file, stem)?;
        let core_file = out_dir.join(format!("{module}.core"));
        units.push((file.clone(), module, core_file));
    }
    reject_module_collisions(
        units.iter().map(|(f, m, _)| (f.as_path(), m.as_str())),
        scope,
    )?;
    Ok(units)
}

/// What the units of one run are compiled against.
pub(crate) struct CompileSession<'a, 'c> {
    pub(crate) options: &'a beamtalk_core::CompilerOptions,
    pub(crate) ctx: &'a CompileContext<'c>,
    /// Primitive bindings for stdlib builds; `None` compiles with none.
    pub(crate) bindings: Option<&'a PrimitiveBindingTable>,
}

impl<'a, 'c> CompileSession<'a, 'c> {
    /// A session that writes Core Erlang with no primitive bindings.
    pub(crate) fn new(
        options: &'a beamtalk_core::CompilerOptions,
        ctx: &'a CompileContext<'c>,
    ) -> Self {
        Self {
            options,
            ctx,
            bindings: None,
        }
    }
}

/// One unit's compile result.
pub(crate) struct UnitCompiled {
    pub(crate) diagnostics: Vec<Diagnostic>,
    /// What the unit's analysis consulted (BT-4586); `None` when only analysed.
    pub(crate) surface: Option<ConsultedSurface>,
}

/// Whether a unit is compiled or already dealt with by its sink.
pub(crate) enum UnitPlan {
    Compile,
    /// The sink handled the unit itself (e.g. replayed cached diagnostics).
    Handled,
}

/// A caller's policy for the units of [`compile_package_sources`].
pub(crate) trait UnitSink<'u> {
    /// Called for every unit, in order, before it compiles.
    ///
    /// # Errors
    ///
    /// An error stops the run.
    fn plan(&mut self, _unit: &'u SourceUnit) -> Result<UnitPlan> {
        Ok(UnitPlan::Compile)
    }

    /// Called with each compiled unit's outcome. Returning an error stops the
    /// run; returning `Ok` carries on to the next unit, whatever the outcome.
    ///
    /// # Errors
    ///
    /// An error stops the run.
    fn finished(&mut self, unit: &'u SourceUnit, outcome: Result<UnitCompiled>) -> Result<()>;
}

/// Compiles `unit` in `session`.
pub(crate) fn compile_unit(
    session: &CompileSession<'_, '_>,
    unit: &SourceUnit,
    cached: Option<CachedAst>,
) -> Result<UnitCompiled> {
    let (file, module, core_file) = unit;
    debug!("Compiling {file}");
    // A recorder scope is installed for the whole per-file compile, so
    // every class / protocol / alias lookup and whole-store scan is
    // captured (BT-4586).
    let scope = ConsultedScope::begin();
    let no_bindings = PrimitiveBindingTable::new();
    let bindings = session.bindings.unwrap_or(&no_bindings);
    let result = compile_source_with_bindings(
        file,
        module,
        core_file,
        session.options,
        bindings,
        session.ctx,
        cached,
    );
    let surface = scope.finish();
    let diagnostics = result?;
    trace!(
        file = %file,
        scanned_classes = surface.scanned_classes,
        scanned_protocols = surface.scanned_protocols,
        scanned_aliases = surface.scanned_aliases,
        alias_seeding = surface.alias_seeding,
        consulted = surface.names.len(),
        names = ?surface.names,
        "Consulted analysis surface"
    );
    trace!("Generated Core Erlang: {core_file}");
    Ok(UnitCompiled {
        diagnostics,
        surface: Some(surface),
    })
}

/// Checks `units` for `beamtalk check`, on every core: files don't depend on each
/// other, and what they share is only read. The findings are printed here and
/// handed to `sink` in the order of `units`, as each file's turn comes, so the
/// output is the same however the work was divided.
///
/// # Errors
///
/// Returns the first error `sink` returns.
pub(crate) fn check_package_sources<'u>(
    session: &CompileSession<'_, '_>,
    units: &'u [SourceUnit],
    cached_asts: &mut HashMap<Utf8PathBuf, CachedAst>,
    sink: &mut impl UnitSink<'u>,
) -> Result<()> {
    let workers = std::thread::available_parallelism()
        .map_or(1, std::num::NonZero::get)
        .min(units.len());
    let no_bindings = PrimitiveBindingTable::new();
    let bindings = session.bindings.unwrap_or(&no_bindings);
    let (options, ctx) = (session.options, session.ctx);
    let waiting = Mutex::new(
        units
            .iter()
            .map(|unit| (unit, cached_asts.remove(&unit.0)))
            .enumerate(),
    );
    std::thread::scope(|scope| {
        let (results, checked) = mpsc::channel();
        for _ in 0..workers {
            let (results, waiting) = (results.clone(), &waiting);
            std::thread::Builder::new()
                .stack_size(crate::STACK_SIZE)
                .spawn_scoped(scope, move || {
                    loop {
                        let next = waiting
                            .lock()
                            .unwrap_or_else(std::sync::PoisonError::into_inner)
                            .next();
                        let Some((index, ((file, module, _), cached))) = next else {
                            return;
                        };
                        debug!("Checking {file}");
                        let result = check_source(file, module, options, bindings, ctx, cached);
                        // Nobody listens any more after an error of the sink.
                        if results.send((index, result)).is_err() {
                            return;
                        }
                    }
                })
                .into_diagnostic()
                .wrap_err("Failed to start a thread for the check")?;
        }
        drop(results);
        let mut early: HashMap<usize, Result<CheckedSource>> = HashMap::new();
        for (index, unit) in units.iter().enumerate() {
            let result = loop {
                if let Some(result) = early.remove(&index) {
                    break result;
                }
                let Ok((other, result)) = checked.recv() else {
                    // A thread panicked, and the scope passes that on.
                    return Ok(());
                };
                early.insert(other, result);
            };
            let outcome = result.map(|found| {
                report_findings(&unit.0, &found.source, &found.diagnostics, options, ctx);
                UnitCompiled {
                    diagnostics: found.diagnostics,
                    surface: None,
                }
            });
            sink.finished(unit, outcome)?;
        }
        Ok(())
    })
}

/// Compiles `units` in order through `session`, taking each unit's pre-parsed
/// AST from `cached_asts` when Pass 1 kept one, and handing every outcome to
/// `sink`.
///
/// # Errors
///
/// Returns the first error `sink` returns.
pub(crate) fn compile_package_sources<'u>(
    session: &CompileSession<'_, '_>,
    units: &'u [SourceUnit],
    cached_asts: &mut HashMap<Utf8PathBuf, CachedAst>,
    sink: &mut impl UnitSink<'u>,
) -> Result<()> {
    for unit in units {
        if matches!(sink.plan(unit)?, UnitPlan::Handled) {
            continue;
        }
        let cached = cached_asts.remove(&unit.0);
        sink.finished(unit, compile_unit(session, unit, cached))?;
    }
    Ok(())
}

/// The sink for callers that write `.core` files and batch them into BEAM
/// afterwards (dependency compile, fixtures, test files): the first failing
/// unit stops the run; every compiled unit's `.core` and module are recorded.
#[derive(Default)]
pub(crate) struct CollectCore {
    pub(crate) core_files: Vec<Utf8PathBuf>,
    pub(crate) module_names: Vec<String>,
}

impl<'u> UnitSink<'u> for CollectCore {
    fn finished(&mut self, unit: &'u SourceUnit, outcome: Result<UnitCompiled>) -> Result<()> {
        outcome?;
        self.core_files.push(unit.2.clone());
        self.module_names.push(unit.1.clone());
        Ok(())
    }
}
