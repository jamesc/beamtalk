// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `beamtalk deps build`: bring a project's compiled dependencies up to date
//! without compiling the project itself (BT-6888).
//!
//! A running workspace compiles the project's own files in memory, but takes its
//! dependencies from `_build/`. When they changed, `:sync` runs this command and
//! loads what it wrote. It is the dependency part of `beamtalk build`, so both
//! write the same files, and an error in the project's own code cannot keep its
//! dependencies from being built.

use beamtalk_cli::env::Env;
use beamtalk_project::dependency_inputs::{self, DependencyInputs};
use camino::Utf8Path;
use miette::{Context, IntoDiagnostic, Result};

use super::class_index::{build_class_module_index, reject_project_class_clashes};
use super::environment::{
    BuildEnvironment, resolve_and_validate_dependencies, setup_maybe_empty_build_environment,
};
use super::native::{NativeSources, compile_native_sources};
use super::package_inputs::DependencyInputs as DependencyExports;

/// Resolve the dependencies of the package at `project_root` and compile them:
/// their classes, their `native/` modules and the rebar3 packages they use.
/// The caller holds the project build lock.
///
/// # Errors
///
/// Returns an error if a dependency cannot be resolved or compiled, or defines
/// a class the project defines too. It names the dependency.
pub(crate) fn build_dependencies(
    env: &Env,
    project_root: &Utf8Path,
    options: &beamtalk_core::CompilerOptions,
) -> Result<()> {
    crate::commands::build_stamp::require_usable_toolchain()?;
    let build_env = setup_maybe_empty_build_environment(project_root.as_str())?;
    let Some(package) = build_env.pkg_manifest() else {
        miette::bail!("No beamtalk.toml found in '{project_root}'");
    };
    let options = super::prepare_options(&build_env, project_root.as_str(), options);

    let inputs = dependency_inputs::scan(project_root);
    let dep_ctx = resolve_and_validate_dependencies(env, &build_env, &options)?;

    // The project's class names, for the clash check and `beamtalk_classes.hrl`.
    // Not `beamtalk build`'s incremental index: updating that here would hide a
    // change from the next build.
    let (mut class_modules, _, _, _) = build_class_module_index(
        &build_env.source_files,
        build_env.source_root.as_deref(),
        &package.name,
    )?;
    reject_project_class_clashes(&build_env, &dep_ctx, &class_modules, &options)?;
    for (class, module) in DependencyExports::from_resolved(&dep_ctx.resolved_deps).class_modules {
        class_modules.entry(class).or_insert(module);
    }

    compile_native_sources(
        env,
        &build_env,
        &dep_ctx,
        &class_modules,
        NativeSources::Dependencies,
    )?;
    record_built(&build_env, &inputs)
}

/// Record what the dependencies were built from, `before` being the scan taken
/// before they were resolved.
pub(super) fn record_built(build_env: &BuildEnvironment, before: &DependencyInputs) -> Result<()> {
    if build_env.pkg_manifest().is_none() {
        return Ok(());
    }
    let project_root = &build_env.project_root;
    dependency_inputs::record_built(project_root, before)
        .into_diagnostic()
        .wrap_err_with(|| {
            format!("Failed to record what the dependencies of '{project_root}' were built from")
        })
}
