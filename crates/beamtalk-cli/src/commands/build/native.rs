// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0072: native Erlang compilation — the generated `beamtalk_classes.hrl`
//! header, hex dependencies via bundled rebar3, `native/*.erl` via `erlc`,
//! and the cross-package native-module collision check.

use beamtalk_cli::env::Env;
use beamtalk_process::errln;
use camino::{Utf8Path, Utf8PathBuf};
use miette::{Context, IntoDiagnostic, Result};
use std::collections::{BTreeMap, HashMap, HashSet};
use std::ffi::OsString;
use std::fmt::Write;
use std::fs;
use std::path::{Path, PathBuf};
use tracing::{debug, info, instrument, warn};

use crate::commands::deps::lockfile::{NativeLockSource, NativePackageLock};
use crate::commands::git_exec;
use crate::commands::native_beams;
use crate::commands::util::write_atomic_if_changed;
use beamtalk_core::build_layout::BuildLayout;
use beamtalk_core::compilation::GitReference;
use beamtalk_package::manifest::{
    self, NativeDependency, NativeDependencyMap, NativeOverrideMap, NativeSource,
};

use super::environment::{BuildEnvironment, DependencyContext};

/// Whose `native/*.erl` a native step compiles.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum NativeSources {
    /// The project's own and its dependencies'.
    All,
    /// The dependencies' only (`beamtalk deps build`). The project's own beams
    /// stay as they are.
    Dependencies,
}

/// Compile native Erlang sources (native/*.erl and hex dependencies).
///
/// Runs after Pass 1 so the generated `beamtalk_classes.hrl` header is available
/// for native `.erl` files to include. Also validates that native files don't
/// contain hardcoded `bt@<pkg>@` references.
pub(crate) fn compile_native_sources(
    env: &Env,
    build_env: &BuildEnvironment,
    dep_ctx: &DependencyContext,
    class_module_index: &HashMap<String, String>,
    sources: NativeSources,
) -> Result<Option<Rebar3Result>> {
    let pkg_manifest = build_env.pkg_manifest();

    // Generate beamtalk_classes.hrl before native Erlang compilation.
    // This header provides ?BT_CLASS_MODULE macros so native .erl files can
    // reference Beamtalk class modules without hardcoding bt@<pkg>@<class> atoms.
    if pkg_manifest.is_some() {
        let hrl_dir = build_env.layout.native_include_dir();
        generate_class_header(&hrl_dir, class_module_index)?;
    }

    // ADR 0072: Compile native Erlang sources after Pass 1.
    // Native modules must be compiled before .bt files (Pass 2) because .bt
    // files may reference them via `(Erlang module)` FFI or `native:` annotations.
    // Moved after Pass 1 so the generated beamtalk_classes.hrl is available.
    let native_result = if pkg_manifest.is_some() && dep_ctx.has_native_deps {
        // Path B: rebar3 handles both hex deps and native/*.erl
        let full_manifest = build_env.full_manifest.as_ref().unwrap();

        // Aggregate native dependencies from all packages in the dependency graph
        let aggregated = aggregate_native_dependencies(
            &full_manifest.native_dependencies,
            &full_manifest.native_overrides,
            &dep_ctx.resolved_deps,
        );
        for warning in &aggregated.warnings {
            errln!("warning: {warning}");
        }

        let rebar3_result = compile_with_rebar3(
            env,
            &build_env.project_root,
            &aggregated.dependencies,
            &aggregated.overrides,
            false,
            &dep_ctx.resolved_deps,
            sources,
        )?;
        errln!(
            "Compiled native deps via rebar3 ({} package(s), {} ebin dir(s))",
            aggregated.dependencies.len(),
            rebar3_result.ebin_paths.len()
        );
        Some(rebar3_result)
    } else if pkg_manifest.is_some() {
        // Nothing in the dependency graph declares a native dependency, so
        // any `[[native_package]]` entries left in beamtalk.lock (e.g. from a
        // dependency that has since dropped its native deps) are orphans.
        // The runtime boots every locked native package, so they must go
        // (BT-4549).
        let pruned = crate::commands::deps::lockfile::Lockfile::prune_native_packages(
            &build_env.project_root,
        )?;
        if !pruned.is_empty() {
            errln!(
                "Pruned orphaned native package lock(s) from beamtalk.lock: {}",
                pruned.join(", ")
            );
        }

        // Path A: compile native/*.erl directly via erlc (no hex deps).
        // Uses compile_native_erlang_with_deps to also compile transitive
        // BT dependency native sources (same as Path B's post-rebar3 step).
        let native_ebin = compile_native_erlang_with_deps(
            &build_env.project_root,
            &dep_ctx.resolved_deps,
            sources,
        )?;
        let module_names = {
            use crate::beam_compiler::discover_native_modules;
            discover_native_modules(&build_env.project_root)?
        };
        match native_ebin {
            Some(ebin) => Some(Rebar3Result {
                ebin_paths: vec![ebin],
                module_names,
            }),
            None if !module_names.is_empty() => {
                // Native modules discovered but no ebin produced — shouldn't happen
                None
            }
            None => None,
        }
    } else {
        None
    };

    // Validate native .erl files for hardcoded bt@<pkg>@ module references.
    // Warns at compile time so moving a class between packages doesn't cause
    // silent runtime failures.
    if let Some(pkg) = pkg_manifest {
        validate_native_class_references(&build_env.project_root, &pkg.name, class_module_index)?;
        warn_about_old_class_tuples(&build_env.project_root)?;
    }

    Ok(native_result)
}

/// BT-5342: the native step `beamtalk check` runs so the package's own
/// `native/*.erl` `-spec`s are visible to Pass 2 on a clean tree.
///
/// Deliberately narrower than [`compile_native_sources`]: it only writes under
/// `_build` (the class header and the `erlc` output) and never runs rebar3 /
/// touches the network or rewrites `beamtalk.lock`. It is also non-fatal: a
/// native compile failure is reported as a warning and `check` still analyses
/// every `.bt` file against whatever artifacts exist, so one run keeps
/// reporting the whole error surface.
pub(crate) fn compile_own_native_for_check(
    build_env: &BuildEnvironment,
    dep_ctx: &DependencyContext,
    class_module_index: &HashMap<String, String>,
) {
    let result = (|| -> Result<()> {
        if build_env.pkg_manifest().is_some() {
            generate_class_header(&build_env.layout.native_include_dir(), class_module_index)?;
            warn_about_old_class_tuples(&build_env.project_root)?;
        }
        compile_native_erlang_with_deps(
            &build_env.project_root,
            &dep_ctx.resolved_deps,
            NativeSources::All,
        )?;
        Ok(())
    })();
    if let Err(e) = result {
        errln!(
            "warning: could not compile native Erlang sources for check ({e:#}); \
             FFI types from this package's native/ modules may be inferred as Dynamic"
        );
    }
}

// ── Class module header generation ──────────────────────────────────────────

/// Generate a `beamtalk_classes.hrl` header file with Erlang preprocessor
/// macros that map Beamtalk class names to their compiled BEAM module atoms.
///
/// For each entry in the `class_module_index`, emits:
/// ```erlang
/// -define(BT_CLASS_MODULE_HTTPResponse, 'bt@http@httpresponse').
/// ```
///
/// Native `.erl` files include this header and use `?BT_CLASS_MODULE_ClassName`
/// instead of hardcoding `'bt@<pkg>@<class>'` atoms. When a class moves
/// between packages, the macro value updates automatically on rebuild.
///
/// The header is written to `_build/dev/native/include/beamtalk_classes.hrl`
/// and is added to the erlc include path during native compilation.
pub(crate) fn generate_class_header(
    include_dir: &Utf8Path,
    class_module_index: &HashMap<String, String>,
) -> Result<()> {
    fs::create_dir_all(include_dir)
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to create native include directory '{include_dir}'"))?;

    let hrl_path = include_dir.join("beamtalk_classes.hrl");

    let mut content = String::new();
    content.push_str("%% Copyright 2026 James Casey\n");
    content.push_str("%% SPDX-License-Identifier: Apache-2.0\n\n");
    content.push_str("%% Generated by beamtalk build — do not edit.\n");
    content.push_str("%% BT-1730: Maps Beamtalk class names to compiled BEAM module atoms.\n");
    content.push_str("%%\n");
    content.push_str("%% Usage in native .erl files:\n");
    content.push_str("%%   -include(\"beamtalk_classes.hrl\").\n");
    content.push_str("%%   ?BT_CLASS_MODULE_HTTPResponse:some_function(Args).\n\n");
    content.push_str("-ifndef(BEAMTALK_CLASSES_HRL).\n");
    content.push_str("-define(BEAMTALK_CLASSES_HRL, true).\n\n");

    // Sort for deterministic output across builds.
    let mut entries: Vec<(&String, &String)> = class_module_index.iter().collect();
    entries.sort_by_key(|(class_name, _)| class_name.as_str());

    for (class_name, module_name) in &entries {
        let _ = writeln!(
            content,
            "-define(BT_CLASS_MODULE_{class_name}, '{module_name}')."
        );
    }

    content.push_str("\n-endif. %% BEAMTALK_CLASSES_HRL\n");

    write_atomic_if_changed(&hrl_path, &content, ".beamtalk-classes.")
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to write {hrl_path}"))?;

    info!(
        path = %hrl_path,
        count = entries.len(),
        "Generated beamtalk_classes.hrl"
    );

    Ok(())
}

/// Scan native `.erl` files for hardcoded `bt@<pkg>@<class>` module references
/// and warn when they should use `?BT_CLASS_MODULE_*` macros instead.
///
/// This catches the footgun where native code directly references a compiled
/// Beamtalk module atom. If the class moves between packages (or the package
/// is renamed), the hardcoded atom becomes stale and causes silent runtime
/// failures.
///
/// Detects two categories:
/// 1. Any `'bt@<current_pkg>@...'` atom — these should always use macros.
/// 2. Any `'bt@<other_pkg>@...'` atom that matches a known class in the
///    `class_module_index` — catches stale references from a class move.
///
/// Only warns about references in code (not comments or doc strings).
pub(crate) fn validate_native_class_references(
    project_root: &Utf8Path,
    pkg_name: &str,
    class_module_index: &HashMap<String, String>,
) -> Result<()> {
    let native_dir = project_root.join("native");
    if !native_dir.exists() || !native_dir.is_dir() {
        return Ok(());
    }

    // Build a set of known module names for reverse-lookup.
    let known_modules: std::collections::HashSet<&str> =
        class_module_index.values().map(String::as_str).collect();

    // Build a reverse index: module_name -> class_name for reporting.
    let module_to_class: HashMap<&str, &str> = class_module_index
        .iter()
        .map(|(class, module)| (module.as_str(), class.as_str()))
        .collect();

    let erl_files = beamtalk_cli::path_util::erl_files_in(&native_dir)?;

    for erl_file in &erl_files {
        let Ok(source) = fs::read_to_string(erl_file) else {
            continue;
        };

        for (line_no, line) in source.lines().enumerate() {
            let trimmed = line.trim();
            // Skip comments and empty lines.
            if trimmed.starts_with('%') || trimmed.is_empty() {
                continue;
            }

            // Find all 'bt@...' atom references on this line.
            let mut search_from = 0;
            while let Some(offset) = line[search_from..].find("'bt@") {
                let pos = search_from + offset;
                let after_quote = &line[pos + 1..]; // skip leading quote
                if let Some(end) = after_quote.find('\'') {
                    let module_atom = &after_quote[..end];

                    // Category 1: current package reference — always warn
                    let is_current_pkg = module_atom.starts_with(&format!("bt@{pkg_name}@"));
                    // Category 2: known class from any package — warn about hardcoding
                    let is_known_module = known_modules.contains(module_atom);

                    if is_current_pkg || is_known_module {
                        let class_hint = module_to_class
                            .get(module_atom)
                            .map(|c| format!(" (class {c})"))
                            .unwrap_or_default();
                        errln!(
                            "warning: {}:{}:{}: hardcoded Beamtalk module reference \
                             '{module_atom}'{class_hint}; use ?BT_CLASS_MODULE_* macro \
                             from beamtalk_classes.hrl instead (BT-1730)",
                            erl_file,
                            line_no + 1,
                            pos + 1,
                        );
                    }

                    // Advance past this atom to find more on the same line.
                    search_from = pos + 1 + end + 1;
                } else {
                    break;
                }
            }
        }
    }

    Ok(())
}

/// Warn about class tuples of Beamtalk 0.9 in the package's `native/*.erl`: they
/// still compile, but match no class any more (BT-7096).
fn warn_about_old_class_tuples(project_root: &Utf8Path) -> Result<()> {
    let native_dir = project_root.join("native");
    if !native_dir.is_dir() {
        return Ok(());
    }
    for erl_file in beamtalk_cli::path_util::erl_files_in(&native_dir)? {
        let Ok(source) = fs::read_to_string(&erl_file) else {
            continue;
        };
        for found in beamtalk_package::erlang_lint::old_class_tuples(&erl_file, &source) {
            errln!(
                "warning: {}:{}:{}: {}",
                found.file,
                found.line,
                found.column,
                found.message
            );
        }
    }
    Ok(())
}

// ── Bundled rebar3 ────────────────────────────────────────────────

/// Locate the rebar3 escript for compiling hex dependencies.
///
/// Resolution order:
/// 1. **Bundled copy** — `runtime/tools/rebar3` relative to the runtime directory
///    (found via [`beamtalk_cli::repl_startup::find_runtime_dir`]). This is the
///    primary path and should always succeed in a standard Beamtalk installation.
/// 2. **System `rebar3`** — falls back to `rebar3` on `$PATH` if the bundled
///    copy is missing (e.g., when running from an unusual layout).
///
/// # Errors
///
/// Returns an error if neither the bundled copy nor a system `rebar3` is found.
///
/// # Version policy
///
/// The bundled rebar3 is pinned to 3.27.0. Update when:
/// - A new rebar3 release adds features we need or fixes bugs we hit
/// - OTP compatibility requires a newer version
/// - Security advisories are published
pub(crate) fn rebar3_path() -> Result<PathBuf> {
    // Try bundled copy relative to the runtime directory
    if let Ok(runtime_dir) = beamtalk_cli::repl_startup::find_runtime_dir() {
        let bundled = runtime_dir.join("tools").join("rebar3");
        if bundled.exists() {
            debug!(path = %bundled.display(), "Using bundled rebar3");
            return Ok(bundled);
        }
    }

    // Fall back to system rebar3 on $PATH
    let system_candidates = if cfg!(windows) {
        vec!["rebar3.cmd", "rebar3.exe", "rebar3"]
    } else {
        vec!["rebar3"]
    };

    for candidate in system_candidates {
        if let Ok(output) = std::process::Command::new(candidate)
            .arg("version")
            .output()
            && output.status.success()
        {
            info!(
                rebar3 = candidate,
                "Using system rebar3 (bundled copy not found)"
            );
            return Ok(PathBuf::from(candidate));
        }
    }

    Err(miette::miette!(
        "rebar3 not found.\n\
         Expected bundled copy at <runtime>/tools/rebar3.\n\
         Install rebar3 or run from the repository root."
    ))
}

/// The program and leading arguments that run the rebar3 at `path` on a
/// platform (`windows` selects the Windows rule; a parameter so the Windows
/// path is testable on Linux).
///
/// The bundled `runtime/tools/rebar3` is an escript with a `#!/usr/bin/env
/// escript` shebang. Unix executes that directly; Windows `CreateProcess`
/// ignores shebangs, so there it must be run as `escript <path>` (BT-5077).
/// A Windows system fallback (`rebar3.cmd` / `rebar3.exe`) is itself
/// launchable and is run directly.
pub(super) fn rebar3_program_and_prefix(path: &Path, windows: bool) -> (OsString, Vec<OsString>) {
    let launchable = path.extension().is_some_and(|ext| {
        ["cmd", "exe", "bat"]
            .iter()
            .any(|known| ext.eq_ignore_ascii_case(known))
    });
    if windows && !launchable {
        (OsString::from("escript"), vec![path.as_os_str().to_owned()])
    } else {
        (path.as_os_str().to_owned(), Vec::new())
    }
}

/// A [`std::process::Command`] that runs the rebar3 at `path`, with no
/// subcommand yet. See [`rebar3_program_and_prefix`].
fn rebar3_base_command(path: &Path) -> std::process::Command {
    let (program, prefix) = rebar3_program_and_prefix(path, cfg!(windows));
    let mut cmd = std::process::Command::new(program);
    cmd.args(prefix);
    cmd
}

// ── ADR 0072 Phase 2: rebar3 integration ──────────────────────────

/// Result of a rebar3 compilation step.
///
/// Contains the ebin paths that must be added to the BEAM code path
/// for subsequent `.bt` compilation and at runtime.
#[derive(Debug)]
pub(crate) struct Rebar3Result {
    /// Ebin directories produced by rebar3 (one per compiled hex dep,
    /// plus the package's own native modules if `native/` exists).
    /// Used by `run.rs` and `repl/mod.rs` via `collect_rebar3_ebin_paths`.
    pub ebin_paths: Vec<Utf8PathBuf>,
    /// Erlang module names compiled from native sources.
    /// Used for `.app.src` module list generation.
    pub module_names: Vec<String>,
}

/// Native dependencies and rebar3 overrides aggregated across the whole
/// Beamtalk dependency graph.
#[derive(Debug, Default)]
pub(crate) struct AggregatedNative {
    /// Every native dependency, first declaration wins.
    pub dependencies: NativeDependencyMap,
    /// Every rebar3 override, first declaration wins.
    pub overrides: NativeOverrideMap,
    /// One message per conflicting redeclaration that was dropped
    /// (ADR 0073 "Native dep version conflicts").
    pub warnings: Vec<String>,
}

/// Aggregate native dependencies and rebar3 overrides from the root package
/// and all resolved Beamtalk dependencies in the dependency graph.
///
/// ADR 0072 §5: Because BEAM has a flat module namespace, all native deps
/// across all packages must be resolved in a single rebar3 invocation.
/// The root package is consulted first, then dependencies in resolution
/// order; the first declaration of a name wins. ADR 0073: when a later
/// package declares the same name with a different source (another hex
/// constraint, or git vs hex), the later declaration is dropped and a
/// warning naming both packages is recorded.
pub(crate) fn aggregate_native_dependencies(
    root_native_deps: &NativeDependencyMap,
    root_overrides: &NativeOverrideMap,
    resolved_bt_deps: &[crate::commands::deps::path::ResolvedDependency],
) -> AggregatedNative {
    const ROOT: &str = "the root package";

    let mut aggregated = AggregatedNative {
        dependencies: root_native_deps.clone(),
        overrides: root_overrides.clone(),
        warnings: Vec::new(),
    };
    // Which package each kept entry came from, for conflict warnings.
    let mut dep_origin: HashMap<String, String> = root_native_deps
        .keys()
        .map(|name| (name.clone(), ROOT.to_string()))
        .collect();
    let mut override_origin: HashMap<String, String> = root_overrides
        .keys()
        .map(|name| (name.clone(), ROOT.to_string()))
        .collect();

    // Walk each resolved Beamtalk dependency and collect its [native] section
    for dep in resolved_bt_deps {
        let manifest_path = dep.root.join("beamtalk.toml");
        if !manifest_path.exists() {
            continue;
        }
        let Ok(parsed) = manifest::parse_dependency_manifest_full(&manifest_path) else {
            debug!(
                dep = %dep.name,
                "Failed to parse manifest for native dep aggregation — skipping"
            );
            continue;
        };
        let origin = format!("package '{}'", dep.name);

        for (name, native_dep) in &parsed.native_dependencies {
            match aggregated.dependencies.get(name) {
                None => {
                    debug!(
                        dep = %dep.name,
                        native_pkg = %name,
                        source = %native_dep.source,
                        "Aggregating native dependency from transitive package"
                    );
                    aggregated
                        .dependencies
                        .insert(name.clone(), native_dep.clone());
                    dep_origin.insert(name.clone(), origin.clone());
                }
                Some(kept) if kept.source != native_dep.source => {
                    aggregated.warnings.push(format!(
                        "native dependency '{name}' is declared as {} by {} but as {} by {origin} \
                         — using {}",
                        kept.source, dep_origin[name], native_dep.source, kept.source
                    ));
                }
                Some(_) => {}
            }
        }

        for (name, native_override) in &parsed.native_overrides {
            match aggregated.overrides.get(name) {
                None => {
                    aggregated
                        .overrides
                        .insert(name.clone(), native_override.clone());
                    override_origin.insert(name.clone(), origin.clone());
                }
                Some(kept) if kept != native_override => {
                    aggregated.warnings.push(format!(
                        "native override for '{name}' differs between {} and {origin} \
                         — using the one from {}",
                        override_origin[name], override_origin[name]
                    ));
                }
                Some(_) => {}
            }
        }
    }

    aggregated
}

/// Environment variables rebar3 (and the git, erlc and C toolchains it drives)
/// legitimately needs. Everything else — `AWS_*`, `DATABASE_URL`, tokens — is
/// withheld: native dependencies run arbitrary build code (`pre_hooks`,
/// port compilers), so a transitive dependency must not see the user's secrets
/// (BT-5068). Matches the clear-then-allowlist approach of the workspace node
/// (`startup_command`).
const REBAR3_ENV_ALLOWLIST: &[&str] = &[
    // Process basics and locale.
    "PATH",
    "HOME",
    "USER",
    "LOGNAME",
    "SHELL",
    "LANG",
    "LC_ALL",
    "LC_CTYPE",
    "TERM",
    "TMPDIR",
    "TMP",
    "TEMP",
    "TZ",
    // Windows equivalents needed to locate tools and caches.
    "SystemRoot",
    "SYSTEMROOT",
    "USERPROFILE",
    "APPDATA",
    "LOCALAPPDATA",
    "PATHEXT",
    "COMSPEC",
    "HOMEDRIVE",
    "HOMEPATH",
    // Network reach for hex.pm and git fetches.
    "HTTP_PROXY",
    "HTTPS_PROXY",
    "NO_PROXY",
    "ALL_PROXY",
    "http_proxy",
    "https_proxy",
    "no_proxy",
    "all_proxy",
    "SSL_CERT_FILE",
    "SSL_CERT_DIR",
    "CURL_CA_BUNDLE",
    "GIT_SSL_CAINFO",
    // ssh-based git dependencies authenticate through the agent.
    "SSH_AUTH_SOCK",
    // Non-secret git configuration (paths and commands), so private git
    // dependencies behave the same under rebar3 as under `beamtalk deps`.
    // `GIT_SSL_NO_VERIFY` is deliberately not forwarded.
    "GIT_SSH",
    "GIT_SSH_COMMAND",
    "GIT_ASKPASS",
    "SSH_ASKPASS",
    "GIT_CONFIG_GLOBAL",
    "GIT_CONFIG_SYSTEM",
    "GIT_CONFIG_NOSYSTEM",
    "GIT_EXEC_PATH",
    // rebar3, hex and Erlang configuration.
    "REBAR_CACHE_DIR",
    "REBAR_CONFIG",
    "REBAR_GLOBAL_CONFIG_DIR",
    "REBAR_COLOR",
    "REBAR_PROFILE",
    "HEX_HOME",
    "HEX_MIRROR",
    "HEX_CDN",
    "HEX_API_URL",
    "HEX_HTTP_TIMEOUT",
    "HEX_HTTP_CONCURRENCY",
    "ERL_LIBS",
    "ERL_FLAGS",
    "ERL_AFLAGS",
    "ERL_ZFLAGS",
    // C/C++ toolchain for NIF and port compilation.
    "CC",
    "CXX",
    "CFLAGS",
    "CXXFLAGS",
    "LDFLAGS",
    "CPPFLAGS",
    "AR",
    "MAKE",
    "PKG_CONFIG_PATH",
    // Rust toolchain locations for rustler-style NIFs (BT-5103). Locations,
    // flags and build outputs only; `CARGO_REGISTRIES_*_TOKEN` and
    // `CARGO_REGISTRY_TOKEN` are secrets and stay withheld.
    "CARGO_HOME",
    "RUSTUP_HOME",
    "RUSTUP_TOOLCHAIN",
    "CARGO_TARGET_DIR",
    "RUSTC",
    "RUSTFLAGS",
    // Go toolchain locations for Go-backed ports. `GOPROXY`/`GOPRIVATE` are
    // withheld: a proxy URL may embed credentials.
    "GOPATH",
    "GOROOT",
    "GOCACHE",
    "GOMODCACHE",
    "GOBIN",
    // XDG base directories: where rebar3 finds its cache and `hex.config`
    // (including credentials saved by `rebar3 hex auth`) when `HOME` alone
    // is not the layout.
    "XDG_CACHE_HOME",
    "XDG_CONFIG_HOME",
    "XDG_DATA_HOME",
];

/// Clear the inherited environment of a rebar3 command, then re-add only the
/// [`REBAR3_ENV_ALLOWLIST`] entries that are set. Returns the names passed
/// (never values), for the `-v` log and the failure hint (BT-5103).
fn apply_rebar3_env(cmd: &mut std::process::Command, env: &Env) -> Vec<&'static str> {
    apply_rebar3_env_from(cmd, |k| env.var_os(k).map(std::ffi::OsStr::to_os_string))
}

fn apply_rebar3_env_from(
    cmd: &mut std::process::Command,
    lookup: impl Fn(&str) -> Option<std::ffi::OsString>,
) -> Vec<&'static str> {
    cmd.env_clear();
    let mut passed = Vec::new();
    for var in REBAR3_ENV_ALLOWLIST {
        if let Some(value) = lookup(var) {
            cmd.env(var, value);
            passed.push(*var);
        }
    }
    // It writes colours to a pipe, too, and its output is shown in our messages.
    cmd.env("TERM", "dumb");
    passed
}

/// A rebar3 command for the call sites outside the native build path
/// (runtime compile in `repl`/`run`, the `erlfmt` bootstrap): the Windows
/// escript wrapper and the cleared, allowlisted environment, but without the
/// git/ssh group (`SSH_AUTH_SOCK`, `GIT_*`, `SSH_ASKPASS`) — these builds
/// fetch nothing over ssh, so the agent socket is not forwarded (BT-5134).
pub(crate) fn rebar3_tool_command(env: &Env) -> Result<std::process::Command> {
    let mut cmd = rebar3_base_command(&rebar3_path()?);
    apply_rebar3_env_from(&mut cmd, |k| {
        if k.starts_with("GIT_") || k.starts_with("SSH_") {
            None
        } else {
            env.var_os(k).map(std::ffi::OsStr::to_os_string)
        }
    });
    Ok(cmd)
}

/// Appended to a failed rebar3 run: the inner tool's error never mentions
/// that the environment was restricted (BT-5103).
pub(crate) fn rebar3_restricted_env_hint() -> &'static str {
    "\nNote: rebar3 ran with a restricted environment (only an allowlist of variables is \
     passed; secrets and unlisted toolchain settings are withheld). If a build tool \
     could not find its toolchain or credentials, run with `-v` to see the variable \
     names that were passed (names only), and see 'rebar3 environment' in \
     docs/beamtalk-packages.md for the list and how to configure private hex packages."
}

/// The one screen for a native git URL, whether from the manifest or from
/// `beamtalk.lock`: option/helper-transport rejection plus the plaintext rule.
fn screen_native_git_url(name: &str, url: &str) -> Result<()> {
    manifest::validate_git_url(name, url)?;
    git_exec::check_git_transport(
        &format!("Native dependency '{name}'"),
        url,
        git_exec::insecure_git_allowed(),
    )
}

/// The remedy for a transitive native git dependency on a refused URL: a
/// dependency the project declares itself takes precedence over one named in
/// another dependency's `rebar.config` (rebar3 resolves level by level and
/// keeps the first), so declaring it with an allowed URL replaces the bad one.
const TRANSITIVE_GIT_REMEDY: &str = "It is not in your [native.dependencies]: another native \
     dependency's rebar.config pulls it in. Declare it yourself in [native.dependencies] with \
     an https:// or ssh:// URL; a direct declaration takes precedence over a transitive one.";

/// Screen every git URL rebar3 resolved, transitive ones included.
///
/// A dependency's own `rebar.config` can name further git dependencies that
/// never pass through our manifest. Their transport is refused before any
/// fetch, by git itself ([`native_git_allowed_protocols`]). `compile_with_rebar3`
/// runs this screen for the rest of the rules (credentials, URL shape) after
/// `rebar3 get-deps` and before `rebar3 compile`, `beamtalk.lock` and the build
/// output; `prepare_rebar_lock` re-screens them on every later build (BT-5174,
/// BT-5185). `get-deps` does evaluate fetched dependencies' `rebar.config.script`
/// and install their plugins, so code from a dependency fetched over an allowed
/// transport can run before this screen: the same trust a dependency's compile
/// hooks already get. A refused transitive dependency's error names the fix
/// ([`TRANSITIVE_GIT_REMEDY`]).
fn screen_resolved_native_git_urls(
    packages: &[NativePackageLock],
    native_deps: &NativeDependencyMap,
    allow_insecure: bool,
) -> Result<()> {
    for pkg in packages {
        if let NativeLockSource::Git { url, .. } = &pkg.source {
            let screened = manifest::validate_git_url(&pkg.name, url).and_then(|()| {
                git_exec::check_git_transport(
                    &format!("Native dependency '{}' (resolved by rebar3)", pkg.name),
                    url,
                    allow_insecure,
                )
            });
            match screened {
                Err(err) if !native_deps.contains_key(&pkg.name) => {
                    miette::bail!("{err}\n\n  {TRANSITIVE_GIT_REMEDY}");
                }
                other => other?,
            }
        }
    }
    Ok(())
}

/// Environment variable git reads for the transports it may use at all.
const GIT_ALLOW_PROTOCOL_ENV: &str = "GIT_ALLOW_PROTOCOL";

/// The `GIT_ALLOW_PROTOCOL` value rebar3's git runs under (BT-5185).
///
/// Set, the variable makes git refuse every transport not listed, for every
/// clone and fetch rebar3 starts, transitive dependencies and submodules
/// included. So a dependency named only in another dependency's
/// `rebar.config` cannot use a plaintext or helper transport (`ext::` runs a
/// command) even though no URL of it passes through the manifest: git refuses
/// it before connecting, instead of the lock screen catching it after the
/// fetch. `https` and `ssh` (which scp-style `user@host:path` uses) are always
/// allowed; `http` and `git` only with the insecure opt-in; `file` only when a
/// declared dependency, or one `beamtalk.lock` pins (and the lock screen has
/// passed), uses a `file://` URL, since it also lets a URL that looks like an
/// option name a local repository.
fn native_git_allowed_protocols(
    native_deps: &NativeDependencyMap,
    locked: Option<&BTreeMap<String, NativePackageLock>>,
    allow_insecure: bool,
) -> String {
    let mut protocols = vec!["https", "ssh"];
    if allow_insecure {
        protocols.extend(["http", "git"]);
    }
    let declares_file = native_deps.values().any(|dep| {
        matches!(&dep.source, NativeSource::Git { url, .. } if url.starts_with("file://"))
    }) || locked.into_iter().flat_map(BTreeMap::values).any(|pkg| {
        matches!(&pkg.source, NativeLockSource::Git { url, .. } if url.starts_with("file://"))
    });
    if declares_file {
        protocols.push("file");
    }
    protocols.join(":")
}

/// Appended when `rebar3 get-deps` fails: git's own refusal of a transport is
/// swallowed by rebar3 ("Failed to fetch and copy dep"), so say what was
/// allowed and how to fix a dependency on anything else.
fn native_git_fetch_hint(allowed: &str) -> String {
    format!(
        "\nNote: git ran with {GIT_ALLOW_PROTOCOL_ENV}={allowed}, so if the failed dependency's URL \
         uses any other transport it was refused, including one pulled in by another \
         dependency's rebar.config. Declare it in [native.dependencies] with an https:// or ssh:// URL (a \
         direct declaration takes precedence over a transitive one), or set {}=1 to allow \
         http:// and git://.",
        manifest::ALLOW_INSECURE_GIT_ENV
    )
}

/// Run `rebar3 update` (`cmd`) before a re-resolve. rebar3 resolves a
/// constraint from its cached package index and only refreshes it on a miss,
/// so a re-resolve (`beamtalk deps update`, a changed constraint) would
/// otherwise keep landing on the version it cached at the previous build.
/// Best effort: with no network rebar3 still compiles from its cache.
fn refresh_package_index(mut cmd: std::process::Command) {
    match beamtalk_process::tether::output(&mut cmd) {
        Ok(out) if out.status.success() => debug!("Refreshed rebar3 package index"),
        Ok(out) => debug!(
            status = %out.status,
            "rebar3 update failed; resolving from the cached package index"
        ),
        Err(error) => debug!(%error, "rebar3 update could not run"),
    }
}

/// Run `rebar3 get-deps` (`cmd`): fetch every native dependency and write
/// `rebar.lock`, without `rebar3 compile` (BT-5185). A failed git fetch
/// carries the allowed-transport hint, since rebar3 hides git's own refusal.
fn fetch_native_deps(
    mut cmd: std::process::Command,
    rebar3: &Path,
    git_protocols: &str,
) -> Result<()> {
    let fetched = beamtalk_process::tether::output(&mut cmd)
        .into_diagnostic()
        .wrap_err_with(|| {
            format!(
                "Failed to run rebar3 get-deps (tried '{}').\nIs Erlang/OTP installed?",
                rebar3.display()
            )
        })?;
    if !fetched.status.success() {
        let combined = format!(
            "{}{}",
            String::from_utf8_lossy(&fetched.stdout),
            String::from_utf8_lossy(&fetched.stderr)
        );
        // rebar3's message for any failed dependency fetch; a git transport
        // refusal is one cause, so only then is the transport hint relevant.
        let hint = if combined.contains("Failed to fetch and copy dep: {git,") {
            native_git_fetch_hint(git_protocols)
        } else {
            String::new()
        };
        miette::bail!(
            "rebar3 could not fetch the native dependencies:\n{}\n{}{}",
            combined.trim_end(),
            hint,
            rebar3_restricted_env_hint()
        );
    }
    Ok(())
}

/// Render one `{deps, [...]}` entry for `rebar.config` from the manifest.
///
/// Pinning to locked versions and commits is done by the generated
/// `rebar.lock` (see [`prepare_rebar_lock`]), which rebar3 prefers over
/// `rebar.config`.
fn rebar_dep_entry(dep: &NativeDependency) -> Result<String> {
    use crate::beam_compiler::escape_erlang_string;

    let name = &dep.name;
    match &dep.source {
        NativeSource::Hex { constraint } => Ok(format!(
            "    {{{name}, \"{}\"}}",
            escape_erlang_string(constraint)
        )),
        NativeSource::Git { url, reference } => {
            screen_native_git_url(name, url)?;
            let (kind, value) = match reference {
                GitReference::Tag(tag) => ("tag", tag),
                GitReference::Branch(branch) => ("branch", branch),
                GitReference::Rev(rev) => ("ref", rev),
            };
            Ok(format!(
                "    {{{name}, {{git, \"{}\", {{{kind}, \"{}\"}}}}}}",
                escape_erlang_string(url),
                escape_erlang_string(value)
            ))
        }
    }
}

/// Whether a direct dependency's `beamtalk.lock` entry still satisfies the
/// manifest: a hex version within the constraint, or a git commit resolved
/// from the same URL and tag/branch/rev.
fn lock_entry_is_current(dep: &NativeDependency, lock: Option<&NativePackageLock>) -> bool {
    match (&dep.source, lock.map(|lock| &lock.source)) {
        (
            NativeSource::Hex { constraint },
            Some(NativeLockSource::Hex {
                package, version, ..
            }),
        ) => package == &dep.name && manifest::hex_constraint_matches(constraint, version),
        (
            NativeSource::Git { url, reference },
            Some(NativeLockSource::Git {
                url: locked_url,
                reference: Some(locked_reference),
                ..
            }),
        ) => url == locked_url && reference == locked_reference,
        _ => false,
    }
}

/// How `beamtalk.lock` relates to the manifest's native dependencies.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum NativeLockState {
    /// Every direct dependency's entry is current and no locked direct
    /// dependency has been removed: pin everything.
    Current,
    /// Some direct dependencies changed, were added or removed. Only the
    /// named direct dependencies are still current and stay pinned;
    /// everything else (including all transitive dependencies) re-resolves.
    Partial(Vec<String>),
}

/// Classify `beamtalk.lock`'s native entries against the manifest.
pub(crate) fn native_lock_state(
    native_deps: &NativeDependencyMap,
    locks: &std::collections::BTreeMap<String, NativePackageLock>,
) -> NativeLockState {
    let kept: Vec<String> = native_deps
        .values()
        .filter(|dep| lock_entry_is_current(dep, locks.get(&dep.name)))
        .map(|dep| dep.name.clone())
        .collect();
    let removed_direct = locks
        .values()
        .any(|lock| lock.level == Some(0) && !native_deps.contains_key(&lock.name));
    if kept.len() == native_deps.len() && !removed_direct {
        NativeLockState::Current
    } else {
        NativeLockState::Partial(kept)
    }
}

/// Make rebar3's own lock state match `beamtalk.lock` before `rebar3 compile`.
///
/// rebar3 never re-fetches an existing checkout because `rebar.config`
/// changed — only a `rebar.lock` entry moves one — and it keeps checkouts
/// and lock entries for dependencies nothing needs any more. So:
///
/// - **Current** ([`native_lock_state`]): write `rebar.lock` from all of
///   `beamtalk.lock`, pinning every locked package (direct and transitive),
///   including on a fresh checkout.
/// - **Partial** (a direct dependency's constraint or git source changed, or
///   one was added or removed): pin only the still-current direct
///   dependencies, and delete every other checkout so rebar3 resolves it
///   afresh from `rebar.config`. Transitive dependencies re-resolve too —
///   `beamtalk.lock` does not record which direct dependency needs them.
/// - **No lock / `force_resolve`** (`beamtalk deps update` clears the native
///   locks): the same with nothing pinned.
///
/// Returns whether the build re-resolves anything.
pub(crate) fn prepare_rebar_lock(
    layout: &BuildLayout,
    native_deps: &NativeDependencyMap,
    locks: Option<&std::collections::BTreeMap<String, NativePackageLock>>,
    force_resolve: bool,
) -> Result<bool> {
    use crate::commands::deps::lockfile::render_rebar_lock;

    let empty = std::collections::BTreeMap::new();
    let locks = locks.filter(|_| !force_resolve).unwrap_or(&empty);
    let rebar_lock = layout.native_dir().join("rebar.lock");
    let is_direct = |name: &str| native_deps.contains_key(name);

    // `beamtalk.lock` is committed, third-party-editable data: screen every
    // native git URL in it exactly like a manifest URL before it can reach
    // rebar3 (BT-5135).
    for lock in locks.values() {
        if let NativeLockSource::Git { url, .. } = &lock.source {
            screen_native_git_url(&lock.name, url)?;
        }
    }

    let kept = match native_lock_state(native_deps, locks) {
        NativeLockState::Current => {
            info!("Using pinned native package versions from beamtalk.lock");
            write_rebar_lock(&rebar_lock, &render_rebar_lock(locks.values(), &is_direct))?;
            return Ok(false);
        }
        NativeLockState::Partial(kept) => kept,
    };

    info!(
        pinned = ?kept,
        "Native dependencies changed or unlocked — re-resolving the rest via rebar3"
    );
    // Kept entries are direct dependencies: pin them at level 0.
    let pinned = kept
        .iter()
        .filter_map(|name| locks.get(name))
        .map(|lock| lock.clone().at_level(0));
    let pinned: Vec<NativePackageLock> = pinned.collect();
    write_rebar_lock(&rebar_lock, &render_rebar_lock(&pinned, &is_direct))?;

    // Delete every checkout that is not pinned, so rebar3 fetches it afresh
    // (or not at all, once nothing needs it).
    let lib_dir = layout.rebar_lib_dir();
    if lib_dir.exists() {
        let entries = fs::read_dir(&lib_dir)
            .into_diagnostic()
            .wrap_err_with(|| format!("Failed to read native deps directory '{lib_dir}'"))?;
        for entry in entries.flatten() {
            let keep = entry
                .file_name()
                .to_str()
                .is_some_and(|name| kept.iter().any(|k| k == name));
            if !keep {
                let path = entry.path();
                let removed = if path.is_dir() {
                    fs::remove_dir_all(&path)
                } else {
                    fs::remove_file(&path)
                };
                removed.into_diagnostic().wrap_err_with(|| {
                    format!("Failed to remove stale native dep '{}'", path.display())
                })?;
            }
        }
    }
    Ok(true)
}

fn write_rebar_lock(path: &Utf8Path, content: &str) -> Result<()> {
    fs::write(path, content)
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to write rebar.lock at '{path}'"))
}

/// Record which git reference each direct git dependency's lock entry was
/// resolved from — rebar.lock only knows the commit. Lets
/// [`native_lock_state`] spot a later branch/tag/rev change.
fn record_manifest_reference(pkg: &mut NativePackageLock, native_deps: &NativeDependencyMap) {
    if let (
        NativeLockSource::Git { url, reference, .. },
        Some(NativeSource::Git {
            url: manifest_url,
            reference: manifest_reference,
        }),
    ) = (
        &mut pkg.source,
        native_deps.get(&pkg.name).map(|dep| &dep.source),
    ) && url == manifest_url
    {
        *reference = Some(manifest_reference.clone());
    }
}

/// Test-only environment variable (BT-4582): base URL of a local hex
/// repository that replaces `repo.hex.pm` in the generated `rebar.config`.
/// The repository need not be signed; verification is disabled for it, so
/// only debug builds honour it.
const TEST_HEX_REPO_URL_ENV: &str = "BEAMTALK_TEST_HEX_REPO_URL";

/// Generate a `rebar.config` file for compiling native dependencies.
///
/// The generated file lives at `_build/dev/native/rebar.config` and is a
/// build artifact — it should not be checked in.
///
/// rebar3 reads `rebar.config` from its current working directory
/// (it has no `--config` flag). We run rebar3 from `_build/dev/native/`
/// so the config lives there.
///
/// The config carries the manifest's constraints and git references;
/// locked versions are pinned through `rebar.lock` instead
/// ([`prepare_rebar_lock`], ADR 0072 §5).
///
/// `overrides` (from `[native.overrides]`) are emitted as rebar3
/// `{overrides, [{override, Dep, Opts}]}`.
///
/// Note: rebar3 only handles native deps. Native `.erl` files from the
/// project and transitive BT dependencies are compiled separately via `erlc`
/// in [`compile_native_erlang_with_deps`].
pub(crate) fn generate_rebar_config(
    env: &Env,
    project_root: &Utf8Path,
    native_deps: &NativeDependencyMap,
    overrides: &NativeOverrideMap,
) -> Result<Utf8PathBuf> {
    let layout = BuildLayout::new(project_root);
    let rebar_dir = layout.native_dir();
    fs::create_dir_all(&rebar_dir)
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to create rebar3 build directory '{rebar_dir}'"))?;

    let config_path = rebar_dir.join("rebar.config");

    let mut config = String::new();
    config.push_str("%% Auto-generated by beamtalk build — do not edit\n");

    // Generate {deps, [...]} from the manifest.
    config.push_str("{deps, [\n");
    let dep_entries: Vec<String> = native_deps
        .values()
        .map(rebar_dep_entry)
        .collect::<Result<_>>()?;
    config.push_str(&dep_entries.join(",\n"));
    config.push_str("\n]}.\n");

    // rebar3 only handles native deps — native/*.erl files are compiled
    // separately via erlc after rebar3 finishes (see compile_native_erlang_with_deps).
    // This avoids rebar3 project discovery issues: rebar3 won't compile
    // src_dirs sources without a top-level .app.src, and generating one
    // creates conflicts with the package's own .app file.
    config.push_str("{erl_opts, [debug_info]}.\n");

    // [native.overrides] → {overrides, [{override, Dep, [{erl_opts, [...]}]}]}.
    // Names and erl_opts are validated as plain atoms by the manifest parser.
    let override_entries: Vec<String> = overrides
        .iter()
        .map(|(name, native_override)| {
            format!(
                "    {{override, {name}, [{{erl_opts, [{}]}}]}}",
                native_override.erl_opts.join(", ")
            )
        })
        .collect();
    if !override_entries.is_empty() {
        config.push_str("{overrides, [\n");
        config.push_str(&override_entries.join(",\n"));
        config.push_str("\n]}.\n");
    }

    // Test-only: point the default `hexpm` repo at a local, unsigned hex
    // repository so end-to-end tests run offline (BT-4582).
    // Debug builds only: the hook disables signature verification, so
    // shipped (release) binaries must not honour it.
    let test_repo_url = if cfg!(debug_assertions) {
        env.var(TEST_HEX_REPO_URL_ENV).map(str::to_string)
    } else {
        None
    };
    if let Some(url) = test_repo_url
        && !url.is_empty()
    {
        use crate::beam_compiler::escape_erlang_string;
        let _ = writeln!(
            config,
            "{{hex, [{{repos, [#{{name => <<\"hexpm\">>, repo_url => <<\"{}\">>, \
                 repo_verify => false, repo_verify_origin => false}}]}}]}}.",
            escape_erlang_string(&url)
        );
    }

    debug!(path = %config_path, "Writing rebar.config");
    fs::write(&config_path, &config)
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to write rebar.config at '{config_path}'"))?;

    Ok(config_path)
}

/// Invoke `rebar3 compile` to fetch and compile hex dependencies
/// (and optionally the package's own `native/*.erl` files).
///
/// ADR 0072 §4 Path B: rebar3 runs from `_build/dev/native/` where the
/// generated `rebar.config` lives. `REBAR_BASE_DIR` is set to the same
/// directory so all output stays in the build tree. `{src_dirs}` and
/// `{include_dirs}` use relative paths back to the project root.
///
/// ADR 0072 §5 (Phase 2): After rebar3 resolves and compiles, the resolved
/// versions from `rebar.lock` are captured in `beamtalk.lock` as
/// `[[native_package]]` entries. On subsequent builds, exact pinned
/// versions from the lockfile are used instead of constraints.
#[instrument(skip_all, fields(project_root = %project_root))]
fn compile_with_rebar3(
    env: &Env,
    project_root: &Utf8Path,
    native_deps: &NativeDependencyMap,
    overrides: &NativeOverrideMap,
    force_resolve: bool,
    resolved_bt_deps: &[crate::commands::deps::path::ResolvedDependency],
    sources: NativeSources,
) -> Result<Rebar3Result> {
    use crate::commands::deps::lockfile::{self, Lockfile};

    let rebar3 = rebar3_path()?;

    // Serialise native builds of this project: preparing the lock deletes
    // checkouts another build (CLI alongside the LSP, say) may be compiling.
    let _native_build_lock = crate::commands::dir_lock::lock_dir(
        env,
        &BuildLayout::new(project_root).native_dir(),
        "native build",
    )?;

    let existing_lock = Lockfile::read(project_root)?;

    // Generate the rebar.config in _build/dev/native/
    let config_path = generate_rebar_config(env, project_root, native_deps, overrides)?;

    let rebar_layout = BuildLayout::new(project_root);
    let rebar_base_dir = rebar_layout.native_dir();

    // Align rebar3's rebar.lock and checkouts with beamtalk.lock.
    let re_resolving = prepare_rebar_lock(
        &rebar_layout,
        native_deps,
        existing_lock.as_ref().map(|lock| &lock.native_packages),
        force_resolve,
    )?;

    info!(
        rebar3 = %rebar3.display(),
        config = %config_path,
        base_dir = %rebar_base_dir,
        deps = native_deps.len(),
        "Invoking rebar3 compile"
    );

    // REBAR_BASE_DIR must be absolute — rebar3 resolves it relative to cwd,
    // and cwd is already rebar_base_dir, so a relative path would nest.
    let abs_base_dir = beamtalk_core::paths::canonicalize(rebar_base_dir.as_std_path())
        .into_diagnostic()
        .wrap_err("Failed to canonicalize rebar base dir")?;
    let allow_insecure = git_exec::insecure_git_allowed();
    let locked = existing_lock.as_ref().map(|lock| &lock.native_packages);
    let git_protocols = native_git_allowed_protocols(native_deps, locked, allow_insecure);
    let rebar3_command = |subcommand: &str| {
        let mut cmd = rebar3_base_command(&rebar3);
        let passed = apply_rebar3_env(&mut cmd, env);
        debug!(subcommand, passed = ?passed, "rebar3 environment (names only)");
        cmd.env(GIT_ALLOW_PROTOCOL_ENV, &git_protocols);
        cmd.arg(subcommand);
        // rebar3 reads rebar.config from cwd — run from _build/dev/native/
        cmd.current_dir(rebar_base_dir.as_std_path());
        // Keep all rebar3 output in the same build directory.
        cmd.env("REBAR_BASE_DIR", &abs_base_dir);
        cmd
    };

    if re_resolving {
        refresh_package_index(rebar3_command("update"));
    }

    // Fetch first, without compiling, so every resolved git URL (transitive
    // ones included) is screened before `rebar3 compile` (BT-5185); git has
    // already refused any transport outside `git_protocols` during the fetch.
    // `get-deps` writes `rebar.lock`.
    fetch_native_deps(rebar3_command("get-deps"), &rebar3, &git_protocols)?;
    let resolved_native = lockfile::read_rebar_lock(&rebar_base_dir)?;
    screen_resolved_native_git_urls(&resolved_native, native_deps, allow_insecure)?;

    run_rebar3_compile(
        rebar3_command("compile"),
        &rebar3,
        &rebar_layout,
        &resolved_native,
    )?;

    // Collect all ebin directories produced by rebar3
    let ebin_paths = collect_rebar3_ebin_paths(&rebar_layout);

    info!(ebin_count = ebin_paths.len(), "rebar3 compilation complete");

    // ADR 0072 Phase 2: Extract resolved versions from rebar.lock and
    // write them to beamtalk.lock as [[native_package]] entries.
    // `compile` may not move the lock `get-deps` wrote, but read what it left
    // and screen it again rather than assume.
    let resolved_native = lockfile::read_rebar_lock(&rebar_base_dir)?;
    screen_resolved_native_git_urls(&resolved_native, native_deps, allow_insecure)?;
    crate::commands::build_cache::record_native_outputs(
        &rebar_base_dir,
        &native_apps(&rebar_layout, &resolved_native),
    );
    if !resolved_native.is_empty() {
        let mut lockfile = existing_lock.unwrap_or_default();
        // Replace all native entries with the freshly resolved set
        lockfile.clear_native_packages();
        for mut pkg in resolved_native {
            record_manifest_reference(&mut pkg, native_deps);
            info!(
                name = %pkg.name,
                source = ?pkg.source,
                "Locking native package"
            );
            lockfile.insert_native(pkg);
        }
        lockfile.write(project_root)?;
        debug!("Updated beamtalk.lock with native package entries");
    }

    // Discover native module names from the project's native/ directory.
    // Only root package modules go into `module_names`; dependency native
    // modules are tracked separately so the root `.app` doesn't claim
    // ownership of modules that belong to dependencies.
    let module_names = {
        use crate::beam_compiler::discover_native_modules;
        discover_native_modules(project_root)?
    };

    // Compile native/*.erl files via erlc (root package + transitive deps).
    // rebar3 only handles hex deps; native Erlang sources need separate
    // compilation because rebar3 won't compile src_dirs without a top-level
    // .app.src, and generating one conflicts with the package's own .app.
    let native_ebin = compile_native_erlang_with_deps(project_root, resolved_bt_deps, sources)?;
    let mut all_ebin_paths = ebin_paths;
    if let Some(ebin) = native_ebin {
        all_ebin_paths.push(ebin);
    }

    Ok(Rebar3Result {
        ebin_paths: all_ebin_paths,
        module_names,
    })
}

/// The root package's own `native/` directory, if it has one: where
/// [`compile_native_erlang_with_deps`] reads the package's `native/*.erl`.
pub(crate) fn own_native_dir(project_root: &Utf8Path) -> Option<Utf8PathBuf> {
    let dir = project_root.join("native");
    dir.is_dir().then_some(dir)
}

/// Whether [`compile_native_erlang_with_deps`] over `project_root` with no
/// dependencies writes `_build/`: it compiles the root's `native/*.erl` into
/// `_build/dev/native/ebin`, or, with no sources left, prunes that directory's
/// stale beams. Outside a package `check` takes the project build lock, and
/// runs the native step, exactly when this holds (BT-5815).
pub(crate) fn own_native_step_writes_build(project_root: &Utf8Path) -> bool {
    own_native_dir(project_root).is_some()
        || BuildLayout::new(project_root).native_ebin_dir().is_dir()
}

/// Compile native `.erl` files from the root package and transitive BT
/// dependencies via `erlc`, after rebar3 has compiled hex deps.
///
/// Include resolution:
/// - `ERL_LIBS` → rebar3 lib dir (for hex dep headers like cowboy, gun)
/// - `-I` → beamtalk runtime apps dir (for `beamtalk_runtime` headers)
///
/// Outputs `.beam` files to `_build/dev/native/ebin/`. A module whose inputs did not
/// change keeps its file, and a new one replaces the old by a rename (BT-6808).
/// Each package is one `erlc` run, dependencies first, so a failure names the
/// dependency it is in (BT-6888).
/// Returns the ebin path if there are any native sources.
pub(crate) fn compile_native_erlang_with_deps(
    project_root: &Utf8Path,
    resolved_bt_deps: &[crate::commands::deps::path::ResolvedDependency],
    sources: NativeSources,
) -> Result<Option<Utf8PathBuf>> {
    let mut include_dirs: Vec<Utf8PathBuf> = Vec::new();
    let mut native_files = |native_dir: &Utf8Path| -> Result<Vec<Utf8PathBuf>> {
        let include_dir = native_dir.join("include");
        if include_dir.is_dir() {
            include_dirs.push(include_dir);
        }
        // Sorted for a deterministic compilation order across platforms.
        beamtalk_cli::path_util::erl_files_in(native_dir)
    };

    let own_files = match own_native_dir(project_root) {
        Some(native_dir) => native_files(&native_dir)?,
        None => Vec::new(),
    };
    let mut packages: Vec<(Option<&str>, Vec<Utf8PathBuf>)> = Vec::new();
    for dep in resolved_bt_deps {
        let native_dir = dep.root.join("native");
        if native_dir.is_dir() {
            packages.push((Some(&dep.name), native_files(&native_dir)?));
        }
    }
    packages.push((None, own_files));

    let build_layout = BuildLayout::new(project_root);
    let ebin_dir = build_layout.native_ebin_dir();
    let mut header_dirs = include_dirs.clone();
    header_dirs.push(build_layout.native_include_dir());

    let mut count = 0;
    for (dependency, files) in &packages {
        if dependency.is_none() && sources == NativeSources::Dependencies {
            continue;
        }
        let mut invocation = beamtalk_cli::erlc::ErlcInvocation::new(&ebin_dir)
            .debug_info()
            .docs()
            .erl_libs(&build_layout.rebar_lib_dir())
            .runtime_include()
            // Generated include dir for beamtalk_classes.hrl
            .include_dir(build_layout.native_include_dir());
        for inc in &include_dirs {
            invocation = invocation.include_dir(inc);
        }
        let compiled = native_beams::compile_changed(
            &ebin_dir,
            files,
            &header_dirs,
            invocation,
            "Native Erlang compilation",
        );
        count += match dependency {
            Some(name) => {
                compiled.wrap_err_with(|| format!("Failed to compile dependency '{name}'"))?
            }
            None => compiled?,
        };
    }
    let erl_files: Vec<Utf8PathBuf> = packages.into_iter().flat_map(|(_, files)| files).collect();
    native_beams::remove_orphans(&ebin_dir, &erl_files)?;

    // User-visible output confirming native Erlang compilation.
    if count > 0 {
        let plural = if count == 1 { "" } else { "s" };
        errln!("Compiled {count} native Erlang file{plural}");
    }

    Ok((!erl_files.is_empty()).then_some(ebin_dir))
}

/// Run `rebar3 compile` (`cmd`), first removing any dependency output that
/// changed since the last build (BT-5730): rebar3 reuses an output whenever
/// it is newer than its source.
fn run_rebar3_compile(
    mut cmd: std::process::Command,
    rebar3: &Path,
    layout: &BuildLayout,
    locked: &[crate::commands::deps::lockfile::NativePackageLock],
) -> Result<()> {
    crate::commands::build_cache::discard_changed_native_outputs(
        &layout.native_dir(),
        &native_apps(layout, locked),
    )?;

    let output = beamtalk_process::tether::output(&mut cmd)
        .into_diagnostic()
        .wrap_err_with(|| {
            format!(
                "Failed to run rebar3 compile (tried '{}').\nIs Erlang/OTP installed?",
                rebar3.display()
            )
        })?;

    if !output.status.success() {
        let stderr = String::from_utf8_lossy(&output.stderr);
        let stdout = String::from_utf8_lossy(&output.stdout);
        let combined = format!("{stdout}{stderr}");
        // Surface rebar3 errors with context
        miette::bail!(
            "rebar3 compile failed:\n{}\n{}",
            combined.trim_end(),
            rebar3_restricted_env_hint()
        );
    }
    Ok(())
}

/// The rebar3 apps whose outputs a native build reuses (BT-5730), each with
/// the locked source it was fetched from.
fn native_apps(
    layout: &BuildLayout,
    locked: &[crate::commands::deps::lockfile::NativePackageLock],
) -> Vec<crate::commands::build_cache::NativeApp> {
    collect_rebar3_ebin_paths(layout)
        .into_iter()
        .filter_map(|ebin| {
            let dir = ebin.parent()?.to_path_buf();
            let name = dir.file_name()?;
            let source = locked
                .iter()
                .find(|pkg| pkg.name == name)
                .map(|pkg| format!("{:?}", pkg.source))
                .unwrap_or_default();
            Some(crate::commands::build_cache::NativeApp { dir, source })
        })
        .collect()
}

/// Collect ebin directories from rebar3's output tree.
///
/// rebar3 places compiled output at `_build/dev/native/default/lib/{app}/ebin/`.
/// This scans for all such directories and returns them.
///
/// Uses [`BuildLayout::rebar_lib_dir`] as the source of truth for the library
/// directory location.
pub(crate) fn collect_rebar3_ebin_paths(layout: &BuildLayout) -> Vec<Utf8PathBuf> {
    let lib_dir = layout.rebar_lib_dir();

    let mut paths = Vec::new();

    if !lib_dir.exists() {
        return paths;
    }

    let Ok(entries) = fs::read_dir(&lib_dir) else {
        return paths;
    };

    for entry in entries.flatten() {
        let path = entry.path();
        if !path.is_dir() {
            continue;
        }
        let ebin = path.join("ebin");
        if ebin.exists()
            && ebin.is_dir()
            && let Ok(utf8) = Utf8PathBuf::from_path_buf(ebin)
        {
            debug!(ebin = %utf8, "Found rebar3 ebin directory");
            paths.push(utf8);
        }
    }

    paths.sort();
    paths
}

/// Module names of the installed Erlang/OTP, taken from its own code path so
/// the list cannot drift from the OTP release in use. Empty (the check is then
/// skipped, with a debug log) if `erl` cannot be run.
fn otp_module_names(env: &Env) -> HashSet<String> {
    let output = beamtalk_process::erl::ErlCommand::probe(env)
        .args([
            "-noshell",
            "-eval",
            "lists:foreach(fun({M,_,_}) -> io:format(\"~ts~n\", [M]) end, \
             code:all_available()), halt().",
        ])
        .output();
    match output {
        Ok(out) if out.status.success() => String::from_utf8_lossy(&out.stdout)
            .lines()
            .map(str::to_string)
            .collect(),
        other => {
            warn!(
                ?other,
                "Could not list OTP modules; skipping the check that native modules do not \
                 shadow OTP modules"
            );
            HashSet::new()
        }
    }
}

/// Reject a package's native module names that would shadow an OTP module
/// (`native/lists.erl`) or sit in the `beamtalk_*` namespace the runtime owns.
fn check_native_module_names(
    package: &str,
    modules: &[String],
    otp_modules: &HashSet<String>,
) -> Result<()> {
    for module in modules {
        if otp_modules.contains(module) {
            miette::bail!(
                "Native module '{module}' in package '{package}' has the same name as an \
                 Erlang/OTP module and would replace it at runtime.\n\n  \
                 Rename it, prefixing with the package name (e.g. '{package}_{module}')."
            );
        }
        if module.starts_with("beamtalk_") {
            miette::bail!(
                "Native module '{module}' in package '{package}' is in the 'beamtalk_' \
                 namespace reserved for the Beamtalk runtime.\n\n  \
                 Rename it, prefixing with the package name (e.g. '{package}_{module}')."
            );
        }
    }
    Ok(())
}

/// Every package that defines each native Erlang module: module name (its
/// `native/<module>.erl` file stem, [`discover_native_modules`]) → the names
/// of the packages whose `native/` holds it — the root package
/// (`root_package_name` at `project_root`) first, then each of `deps`
/// (`(name, root)`) in order. More than one owner is a collision, which
/// [`check_native_module_collisions`] rejects before a build; `beamtalk
/// release` stages each beam into its single owner's app (BT-5784).
///
/// [`discover_native_modules`]: crate::beam_compiler::discover_native_modules
///
/// # Errors
///
/// Returns an error if a package's `native/` directory cannot be listed.
pub(crate) fn native_module_owners<'a>(
    project_root: &Utf8Path,
    root_package_name: &str,
    deps: impl IntoIterator<Item = (&'a str, &'a Utf8Path)>,
) -> Result<HashMap<String, Vec<String>>> {
    use crate::beam_compiler::discover_native_modules;

    let mut module_owners: HashMap<String, Vec<String>> = HashMap::new();
    for module in discover_native_modules(project_root)? {
        module_owners
            .entry(module)
            .or_default()
            .push(root_package_name.to_string());
    }
    for (name, root) in deps {
        for module in discover_native_modules(root)? {
            module_owners
                .entry(module)
                .or_default()
                .push(name.to_string());
        }
    }
    Ok(module_owners)
}

/// ADR 0072 Phase 1: Check for native Erlang module name collisions across
/// packages in the dependency graph.
///
/// BEAM has a flat module namespace — only one version of any module can be
/// loaded at runtime. If two packages define the same native module name
/// (e.g., both have `native/utils.erl`), the last one loaded silently wins,
/// causing subtle runtime breakage. This check runs before compilation to
/// fail fast with a clear error naming both packages and the conflicting module.
pub(crate) fn check_native_module_collisions(
    env: &Env,
    project_root: &Utf8Path,
    root_package_name: &str,
    resolved_deps: &[crate::commands::deps::path::ResolvedDependency],
) -> Result<()> {
    use crate::beam_compiler::discover_native_modules;

    // Collect native modules from root package
    let root_modules = discover_native_modules(project_root)?;
    let dep_native_modules = resolved_deps
        .iter()
        .map(|dep| Ok((dep.name.as_str(), discover_native_modules(&dep.root)?)))
        .collect::<Result<Vec<_>>>()?;
    if !root_modules.is_empty() || dep_native_modules.iter().any(|(_, m)| !m.is_empty()) {
        let otp = otp_module_names(env);
        check_native_module_names(root_package_name, &root_modules, &otp)?;
        for (dep_name, modules) in &dep_native_modules {
            check_native_module_names(dep_name, modules, &otp)?;
        }
    }

    let module_owners = native_module_owners(
        project_root,
        root_package_name,
        resolved_deps
            .iter()
            .map(|dep| (dep.name.as_str(), dep.root.as_path())),
    )?;

    // Find collisions: modules owned by more than one package
    let mut collisions: Vec<(String, Vec<String>)> = module_owners
        .into_iter()
        .filter(|(_, owners)| owners.len() > 1)
        .collect();
    collisions.sort_by(|(a, _), (b, _)| a.cmp(b));

    if collisions.is_empty() {
        return Ok(());
    }

    // Build a clear error message listing all collisions
    let mut msg = String::from(
        "Native Erlang module name collision detected.\n\
         BEAM has a flat module namespace — only one version of any module can be loaded.\n\n",
    );

    for (module, owners) in &collisions {
        let _ = writeln!(
            msg,
            "  Module '{}' is defined by: {}",
            module,
            owners.join(", ")
        );
    }

    msg.push_str(
        "\nRename the conflicting module(s) to avoid silent runtime breakage. \
         Convention: prefix native modules with the package name (e.g., 'mypackage_utils').",
    );

    miette::bail!("{msg}")
}

#[cfg(test)]
mod rebar3_env_tests {
    use super::*;
    use std::ffi::OsString;

    fn envs(cmd: &std::process::Command) -> Vec<(OsString, Option<OsString>)> {
        cmd.get_envs()
            .map(|(k, v)| (k.to_os_string(), v.map(std::ffi::OsStr::to_os_string)))
            .collect()
    }

    #[test]
    fn tool_command_env_withholds_ssh_and_git_variables() {
        let mut cmd = std::process::Command::new("rebar3");
        let passed = apply_rebar3_env_from(&mut cmd, |k| {
            (!(k.starts_with("GIT_") || k.starts_with("SSH_"))).then(|| "v".into())
        });
        assert!(passed.contains(&"HOME") && passed.contains(&"HTTPS_PROXY"));
        assert!(!passed.contains(&"SSH_AUTH_SOCK") && !passed.contains(&"GIT_SSH_COMMAND"));
    }

    #[test]
    fn rebar3_env_is_cleared_and_limited_to_the_allowlist() {
        let env = &beamtalk_cli::env::Env::from_process();
        let mut cmd = std::process::Command::new("rebar3");
        // A secret set on the command before the call must not survive.
        cmd.env("AWS_SECRET_ACCESS_KEY", "leak");
        apply_rebar3_env(&mut cmd, env);

        let vars = envs(&cmd);
        assert!(
            vars.iter().all(|(k, _)| REBAR3_ENV_ALLOWLIST
                .iter()
                .any(|a| k == std::ffi::OsStr::new(a))),
            "unexpected variables forwarded: {vars:?}"
        );
        assert!(
            !vars.iter().any(|(k, _)| k == "AWS_SECRET_ACCESS_KEY"),
            "{vars:?}"
        );
    }

    #[cfg(unix)]
    #[test]
    fn toolchain_location_variables_reach_the_build_step() {
        // A fake build step that prints what it sees (BT-5103).
        let mut cmd = std::process::Command::new("sh");
        cmd.args([
            "-c",
            "echo \"$CARGO_HOME|$GOPATH|$HEX_API_KEY|$AWS_X|$TERM\"",
        ]);
        let lookup = |k: &str| match k {
            "CARGO_HOME" => Some(OsString::from("/c")),
            "GOPATH" => Some(OsString::from("/g")),
            "HEX_API_KEY" | "AWS_X" => Some(OsString::from("secret")),
            "PATH" => Some(OsString::from("/usr/bin:/bin")),
            _ => None,
        };
        let passed = apply_rebar3_env_from(&mut cmd, lookup);
        let out = cmd.output().unwrap();
        assert_eq!(String::from_utf8_lossy(&out.stdout).trim(), "/c|/g|||dumb");
        assert!(passed.contains(&"CARGO_HOME") && !passed.contains(&"HEX_API_KEY"));
    }

    #[test]
    fn failure_hint_names_the_restriction_and_how_to_inspect_it() {
        let hint = rebar3_restricted_env_hint();
        assert!(hint.contains("restricted environment") && hint.contains("-v"));
    }

    #[test]
    fn allowlist_has_no_secret_looking_names() {
        for var in REBAR3_ENV_ALLOWLIST {
            let upper = var.to_ascii_uppercase();
            assert!(
                !["TOKEN", "SECRET", "PASSWORD", "KEY", "AWS", "DATABASE"]
                    .iter()
                    .any(|bad| upper.contains(bad)),
                "{var}"
            );
        }
    }
}

#[cfg(test)]
mod transitive_screen_tests {
    use super::*;
    use crate::commands::deps::lockfile::NativePackageLock;

    fn git_pkg(name: &str, url: &str) -> NativePackageLock {
        NativePackageLock {
            name: name.to_string(),
            level: Some(1),
            source: NativeLockSource::Git {
                url: url.to_string(),
                reference: None,
                sha: "0".repeat(40),
            },
        }
    }

    fn declared(name: &str, url: &str) -> NativeDependencyMap {
        NativeDependencyMap::from([(
            name.to_string(),
            NativeDependency {
                name: name.to_string(),
                source: NativeSource::Git {
                    url: url.to_string(),
                    reference: GitReference::Branch("main".to_string()),
                },
            },
        )])
    }

    #[test]
    fn transitive_plaintext_git_is_refused_unless_opted_in() {
        let none = NativeDependencyMap::new();
        let pkgs = [git_pkg("dep", "http://example.test/dep.git")];
        let err = screen_resolved_native_git_urls(&pkgs, &none, false).unwrap_err();
        let msg = crate::commands::test_support::flat_report(&err);
        assert!(msg.contains("plaintext git URL"), "{msg}");
        assert!(
            msg.contains("[native.dependencies]"),
            "names the remedy: {msg}"
        );
        assert!(screen_resolved_native_git_urls(&pkgs, &none, true).is_ok());
    }

    #[test]
    fn transitive_credentials_and_helper_transports_are_refused() {
        let none = NativeDependencyMap::new();
        for url in ["https://u:pw@example.test/d.git", "ext::sh -c id"] {
            let pkgs = [git_pkg("dep", url)];
            assert!(
                screen_resolved_native_git_urls(&pkgs, &none, true).is_err(),
                "{url}"
            );
        }
        let ok = [git_pkg("dep", "https://example.test/d.git")];
        assert!(screen_resolved_native_git_urls(&ok, &none, false).is_ok());
    }

    #[test]
    fn a_declared_dependency_gets_no_transitive_remedy() {
        let deps = declared("dep", "http://example.test/dep.git");
        let pkgs = [git_pkg("dep", "http://example.test/dep.git")];
        let msg = format!(
            "{:?}",
            screen_resolved_native_git_urls(&pkgs, &deps, false).unwrap_err()
        );
        assert!(!msg.contains("pulls it in"), "{msg}");
    }

    #[test]
    fn git_runs_with_only_the_allowed_transports() {
        let none = NativeDependencyMap::new();
        assert_eq!(
            native_git_allowed_protocols(&none, None, false),
            "https:ssh"
        );
        assert_eq!(
            native_git_allowed_protocols(&none, None, true),
            "https:ssh:http:git"
        );
        let file = declared("dep", "file:///repos/dep");
        assert_eq!(
            native_git_allowed_protocols(&file, None, false),
            "https:ssh:file"
        );
        let https = declared("dep", "https://example.test/dep.git");
        assert_eq!(
            native_git_allowed_protocols(&https, None, false),
            "https:ssh"
        );
        // A locked transitive file:// dependency keeps working.
        let locked = BTreeMap::from([("sub".to_string(), git_pkg("sub", "file:///repos/sub"))]);
        assert_eq!(
            native_git_allowed_protocols(&https, Some(&locked), false),
            "https:ssh:file"
        );
    }

    #[test]
    fn fetch_hint_names_the_allowed_transports_and_the_remedies() {
        let hint = native_git_fetch_hint("https:ssh");
        assert!(hint.contains("GIT_ALLOW_PROTOCOL=https:ssh"), "{hint}");
        assert!(hint.contains("[native.dependencies]"), "{hint}");
        assert!(hint.contains(manifest::ALLOW_INSECURE_GIT_ENV), "{hint}");
    }
}
