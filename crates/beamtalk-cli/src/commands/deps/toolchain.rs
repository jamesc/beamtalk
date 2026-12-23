// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The CLI's side of the `min-beamtalk` check (BT-6837): the comparison, the
//! message and the offline scan are [`beamtalk_project::min_beamtalk`]; this
//! module adds the registry's newest usable version and the
//! error-or-warning decision.
//!
//! **DDD Context:** Build System

use beamtalk_cli::env::Env;
use beamtalk_env::ALLOW_OLDER_TOOLCHAIN_ENV;
use beamtalk_process::errln;
use beamtalk_project::min_beamtalk::{self, Alternative, TooNew};
use camino::Utf8Path;
use miette::Result;

use super::registry::{self, RegistryEntry, RegistryLocation};
use crate::commands::build_stamp::current_beamtalk_version;

/// Fail when a package in `packages` needs a newer toolchain, naming all of
/// them; with [`ALLOW_OLDER_TOOLCHAIN_ENV`] set to `1`, warn instead.
///
/// # Errors
///
/// The [`min_beamtalk::message`] for `packages`, unless it is empty or allowed.
pub(super) fn enforce(
    env: &Env,
    location: &RegistryLocation,
    project_root: &Utf8Path,
    mut packages: Vec<TooNew>,
) -> Result<()> {
    if packages.is_empty() {
        return Ok(());
    }
    find_alternatives(env, location, project_root, &mut packages);
    let message = min_beamtalk::message(current_beamtalk_version(), &packages);
    if is_allowed(env) {
        warn_once(&message);
        return Ok(());
    }
    Err(miette::miette!("{message}"))
}

/// Whether the user accepted an older toolchain than the packages ask for.
pub(crate) fn is_allowed(env: &Env) -> bool {
    min_beamtalk::allowed_by(env.var(ALLOW_OLDER_TOOLCHAIN_ENV))
}

/// [`enforce`] over the project's manifest and the dependency checkouts on
/// disk, without the network: for a build that resolves nothing.
///
/// # Errors
///
/// As [`enforce`].
pub(super) fn check_on_disk(
    env: &Env,
    project_root: &Utf8Path,
    registry: Option<&beamtalk_package::manifest::RegistryConfig>,
) -> Result<()> {
    let packages = min_beamtalk::too_new_on_disk(current_beamtalk_version(), project_root);
    let location = registry::resolve_registry_location(env, project_root, registry);
    enforce(env, &location, project_root, packages)
}

/// The message for the project at `project_root` as it is on disk, or `None`
/// when this toolchain supports all of it. For `beamtalk doctor`, and for a
/// manifest that cannot be read ([`explain_manifest_error`]).
pub(crate) fn on_disk_message(env: &Env, project_root: &Utf8Path) -> Option<String> {
    let running = current_beamtalk_version();
    let mut packages = min_beamtalk::too_new_on_disk(running, project_root);
    if packages.is_empty() {
        return None;
    }
    let registry = beamtalk_package::manifest::find_manifest_full(project_root)
        .ok()
        .flatten()
        .and_then(|manifest| manifest.registry);
    let location = registry::resolve_registry_location(env, project_root, registry.as_ref());
    find_alternatives(env, &location, project_root, &mut packages);
    Some(min_beamtalk::message(running, &packages))
}

/// Put the `min-beamtalk` message in front of `error`, a failure to read the
/// manifest in `project_root`, when the project needs a newer Beamtalk: an
/// unknown key is then expected, and the version is the reason.
pub(crate) fn explain_manifest_error(
    env: &Env,
    project_root: &Utf8Path,
    error: miette::Report,
) -> miette::Report {
    match on_disk_message(env, project_root) {
        Some(message) if !is_allowed(env) => error.wrap_err(message),
        _ => error,
    }
}

/// Look up, for each registry package, the newest version this toolchain can
/// use. Reads only an index already on this machine, so an offline build gives
/// the same error, without the suggestion when there is no index.
fn find_alternatives(
    env: &Env,
    location: &RegistryLocation,
    project_root: &Utf8Path,
    packages: &mut [TooNew],
) {
    for package in packages.iter_mut().filter(|p| p.from_registry) {
        if let Some(entry) = registry::read_cached_entry(env, location, project_root, &package.name)
        {
            package.alternative =
                newest_usable(current_beamtalk_version(), &entry, &package.version);
        }
    }
}

/// The newest release in `entry`, other than `current`, that does not declare
/// a minimum above `running`.
fn newest_usable(running: &str, entry: &RegistryEntry, current: &str) -> Alternative {
    entry
        .versions
        .iter()
        .filter(|release| release.version != current)
        .filter(|release| {
            release
                .min_beamtalk
                .as_deref()
                .is_none_or(|min| min_beamtalk::supports(running, min))
        })
        .max_by(|a, b| registry::compare_versions(&a.version, &b.version))
        .map_or(Alternative::NoneSupported, |release| {
            let version = release.version.clone();
            if release.min_beamtalk.is_some() {
                Alternative::Supported(version)
            } else {
                Alternative::Undeclared(version)
            }
        })
}

/// Print `message` as a warning, once per process: one `beamtalk test`
/// resolves the same dependencies several times.
fn warn_once(message: &str) {
    static WARNED: std::sync::Mutex<std::collections::BTreeSet<String>> =
        std::sync::Mutex::new(std::collections::BTreeSet::new());
    let mut warned = WARNED
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    if warned.insert(message.to_string()) {
        errln!("warning: {message}");
    }
}

#[cfg(test)]
mod tests;
