// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Single-file escript packaging (ADR 0099 §4).
//!
//! **DDD Context:** Build System — Packaging
//!
//! `beamtalk build --escript --entry "ClassName selector" -o <name>` produces a
//! self-contained executable escript: a shebang header + an embedded zip archive
//! containing the project's own application, every dependency's (path, git,
//! registry and native, transitive ones included), the `beamtalk_runtime` /
//! `beamtalk_stdlib` / `beamtalk_workspace` (+ deps) applications, and a
//! generated `main/1` bootstrap module.
//!
//! The application list is the one a release stages
//! ([`compute_app_closure`]), plus the locked native packages `beamtalk run`
//! starts. A native library in a package's `priv/` fails the build, and any
//! other file there is a warning: neither can be used from inside an archive.
//!
//! A start needs about a hundred of the runtime's Erlang modules. Finding and loading
//! them one by one is much of the time it takes, so the bootstrap reads those from the
//! archive in one go and loads them together. Which ones they are is found by starting
//! the runtime once while packing. They stay ordinary files of the archive, where
//! loading one of them again finds it.
//!
//! The bootstrap reuses ADR 0061's run-mode lifecycle: it starts the workspace
//! (`mode => run`, `node_owning => true` — a capability, BT-3634), registers the
//! classes of the dependencies and the project (topo-ordered), seeds the `program_name` app env
//! (ADR 0099 §§2-3), dispatches the
//! entry method, and maps the outcome to a POSIX exit status via the shared run
//! harness.

use beamtalk_cli::env::Env;
use beamtalk_process::{err, errln, outln};
use std::collections::{BTreeSet, HashSet};
use std::fmt::Write as _;
use std::path::{Path, PathBuf};
use std::process::Command;

use camino::{Utf8Path, Utf8PathBuf};
use miette::{IntoDiagnostic, Result, WrapErr, miette};
use tracing::{info, instrument};

use beamtalk_cli::repl_startup;

use beamtalk_cli::erlc::ErlcInvocation;

use beamtalk_codegen::core_erlang::escape_atom_chars;
use beamtalk_core::ast::Expression;
use beamtalk_core::ast_walker::{for_each_root_expr, walk_expression};
use beamtalk_core::build_layout::BuildLayout;
use beamtalk_core::source_analysis::{lex_with_eof, parse};
use beamtalk_package::manifest::{self, ParsedManifest, ReleaseConfig};

use crate::beam_compiler::escape_erlang_string;

use super::beam_environment::BeamEnvironment;
use super::priv_dir::{PrivBudget, resolve_priv_dir};
use super::release::assembly::{ebin_files, priv_dirs};
use super::release::closure::{
    AppClosure, StagedApp, compute_app_closure, is_runtime_app, stage_native_apps,
};
use super::util::to_forward_slash;

/// Build a single-file escript for the project at `project_root`.
///
/// - `entry`: `"ClassName selector"` (selector unary or a single arity-1 keyword).
/// - `output`: the output filename; if `None`, derived from the manifest package
///   name (lowercased).
#[instrument(skip_all)]
pub fn build_escript(
    env: &Env,
    project_root: &Utf8Path,
    entry: Option<&str>,
    output: Option<&str>,
    options: &beamtalk_core::CompilerOptions,
    force: bool,
) -> Result<()> {
    // Validate arguments before running the (expensive) build, same
    // validate-then-build ordering `run.rs`'s `run()` uses around
    // `validate_class_and_selector`/`prepare_eval_environment` — fail fast on
    // a bad `--entry`/`-o` instead of paying for a full compile first.
    let Some(parsed) = manifest::find_manifest_full(project_root)? else {
        miette::bail!(
            "No 'beamtalk.toml' found in '{project_root}'.\n\
             `beamtalk build --escript` requires a package manifest — run \
             `beamtalk new <name>` to create one."
        );
    };
    let package_name = parsed.package.name.as_str();
    let (class_name, selector, is_keyword, output_name) =
        resolve_entry_and_output(entry, output, package_name)?;

    // The archive is assembled from `_build/`; keep a concurrent build from
    // rewriting it meanwhile, as `beamtalk release` does. `build` re-enters it.
    let _project_lock = super::dir_lock::lock_project_build(env, project_root)?;

    // Compile the project (produces the project `bt@*.beam`).
    // Status output goes to stderr, matching `beamtalk run`.
    errln!("Building...");
    super::build::build(env, project_root.as_str(), options, force)?;

    // The escript boot module is named after the output basename, sanitised to a
    // valid Erlang atom; the bootstrap's `main/1` is its entry point.
    let boot_module = sanitize_module_name(&output_name);

    let build_layout = BuildLayout::new(project_root);
    let project_ebin = build_layout.ebin_dir();
    let otp_apps = BeamEnvironment::from_layout(&build_layout, project_root)?.otp_apps;
    let closure = escript_closure(&build_layout, &parsed, &otp_apps)?;
    check_priv_dirs(&closure.staged_apps, options)?;
    warn_about_started_programs(project_root, &parsed, options)?;

    let entries = archive_entries(&closure.staged_apps)?;
    let bootstrap = Bootstrap {
        class_modules: class_modules(&entries)?,
        dependency_apps: closure
            .staged_apps
            .iter()
            .filter(|app| !is_runtime_app(&app.name) && app.name != package_name)
            .map(|app| app.name.clone())
            .collect(),
        native_apps: otp_apps,
        root_package: package_name.to_string(),
    };
    if !entries
        .iter()
        .any(|e| e.source.starts_with(&project_ebin) && e.class_module().is_some())
    {
        miette::bail!(
            "No compiled project classes found in '{project_ebin}'. Did the build produce any?"
        );
    }

    // Generate + compile the bootstrap module into a temp dir under _build
    // (sibling of the `ebin/` output dir).
    let tmp_dir = project_ebin
        .parent()
        .map_or_else(|| project_ebin.join("escript"), |p| p.join("escript"));
    std::fs::create_dir_all(tmp_dir.as_std_path())
        .into_diagnostic()
        .wrap_err("Failed to create escript temp directory")?;

    let boot_src =
        generate_boot_module(&boot_module, &class_name, &selector, is_keyword, &bootstrap);
    let boot_erl = tmp_dir.join(format!("{boot_module}.erl"));
    std::fs::write(boot_erl.as_std_path(), boot_src)
        .into_diagnostic()
        .wrap_err("Failed to write escript bootstrap source")?;

    ErlcInvocation::new(tmp_dir.clone())
        .source_file(boot_erl.clone())
        .run("escript bootstrap module")?;
    let boot_beam = tmp_dir.join(format!("{boot_module}.beam"));

    // Assemble the escript archive (the file-collection + escript:create logic
    // lives in Erlang, where escript:create does).
    let output_path = Utf8PathBuf::from(&output_name);
    assemble_escript(&output_path, &boot_beam, &boot_module, &entries, &tmp_dir)?;

    set_executable(output_path.as_std_path())?;

    outln!(
        "Created escript '{output_path}' (entry: {class_name} {selector})\n  Run it: {} [args...]",
        run_command(&output_path)
    );
    info!(output = %output_path, "escript created");
    Ok(())
}

/// How to run the escript at `output` from a shell: a bare file name needs
/// `./`, any other path is used as given.
fn run_command(output: &Utf8Path) -> String {
    if output.components().count() == 1 {
        format!("./{output}")
    } else {
        output.to_string()
    }
}

/// Validate `--entry` and derive the escript output name, before any build
/// work happens. Returns `(class_name, selector, is_keyword, output_name)`.
///
/// `output` wins when given explicitly; otherwise the name is derived from
/// `pkg_name` (the manifest package name, lowercased). Pulled out of
/// [`build_escript`] as a pure seam so its argument-validation bail branches
/// are unit-testable without a real build.
fn resolve_entry_and_output(
    entry: Option<&str>,
    output: Option<&str>,
    pkg_name: &str,
) -> Result<(String, String, bool, String)> {
    let entry = entry.ok_or_else(|| {
        miette!(
            "`--escript` requires `--entry \"ClassName selector\"`.\n\
             Example: beamtalk build --escript --entry \"Greeter main:\" -o greeter"
        )
    })?;
    let (class_name, selector, is_keyword) = parse_entry(entry)?;

    // Output name: explicit, else the package name (lowercased).
    let output_name = output.map_or_else(|| pkg_name.to_lowercase(), str::to_string);

    Ok((class_name, selector, is_keyword, output_name))
}

/// Parse and validate `"ClassName selector"`. Returns `(class, selector, is_keyword)`.
fn parse_entry(entry: &str) -> Result<(String, String, bool)> {
    let mut parts = entry.split_whitespace();
    let class_name = parts.next().ok_or_else(|| {
        miette!("`--entry` is empty; expected \"ClassName selector\" (e.g. \"Greeter main:\")")
    })?;
    let selector = parts.next().ok_or_else(|| {
        miette!(
            "`--entry \"{entry}\"` is missing a selector; expected \"ClassName selector\" \
             (e.g. \"Greeter main:\")"
        )
    })?;
    if parts.next().is_some() {
        miette::bail!(
            "`--entry \"{entry}\"` has too many tokens; expected exactly \"ClassName selector\"."
        );
    }
    // Reuse the run-mode validator (unary or single arity-1 keyword; ADR 0099).
    let is_keyword = super::run::validate_class_and_selector(class_name, selector)?;
    Ok((class_name.to_string(), selector.to_string(), is_keyword))
}

/// Sanitise an output name into a valid lowercase Erlang atom for the boot module.
fn sanitize_module_name(name: &str) -> String {
    let basename = Utf8Path::new(name)
        .file_stem()
        .map_or(name, |s| s)
        .to_string();
    let mut out = String::new();
    for ch in basename.chars() {
        if ch.is_ascii_alphanumeric() || ch == '_' {
            out.push(ch.to_ascii_lowercase());
        } else {
            out.push('_');
        }
    }
    // Erlang atoms must start with a lowercase letter.
    if !out.chars().next().is_some_and(|c| c.is_ascii_lowercase()) {
        out.insert_str(0, "bt_");
    }
    format!("{out}_escript")
}

/// The applications the escript holds: the closure `beamtalk release` stages,
/// without the compiler, plus every native package `beamtalk run` starts
/// (`otp_apps`). The project must be built.
///
/// `[release]` settings do not apply: they describe the release artifact.
fn escript_closure(
    layout: &BuildLayout,
    parsed: &ParsedManifest,
    otp_apps: &[String],
) -> Result<AppClosure> {
    let mut closure = compute_app_closure(
        layout,
        &parsed.package,
        &parsed.dependencies,
        &ReleaseConfig::default(),
    )?;
    stage_native_apps(layout, &mut closure, otp_apps)?;
    Ok(closure)
}

/// Report the files in the applications' `priv/` directories, none of which
/// can be used from inside the archive.
///
/// A native library is an error: loading one from an archive always fails. Any
/// other file is a warning, because only the author knows whether the program
/// opens it (`certifi`, for one, compiles its `priv/cacerts.pem` into a
/// module). The files are listed, so the author can judge: by their path in
/// the package, with `/` on every platform, under the package's name.
fn check_priv_dirs(apps: &[StagedApp], options: &beamtalk_core::CompilerOptions) -> Result<()> {
    let mut libraries = String::new();
    let mut others = String::new();
    let mut budget = PrivBudget::new();
    for app in apps {
        let mut files = Vec::new();
        let mut seen = HashSet::new();
        for (dir, kind) in priv_dirs(app) {
            let (_, package) = resolve_priv_dir(&dir, kind)?;
            let mut found = Vec::new();
            collect_files(&dir, &package, &mut budget, &mut found, &mut seen)?;
            files.extend(found.iter().map(|file| path_in_package(&dir, file)));
        }
        files.sort();
        // Two `priv/` sources of one application can hold the same path.
        files.dedup();
        let (native, rest): (Vec<_>, Vec<_>) =
            files.into_iter().partition(|f| is_native_library(f));
        list_files(&mut libraries, &app.name, &native);
        list_files(&mut others, &app.name, &rest);
    }
    if !libraries.is_empty() {
        miette::bail!(
            "An escript cannot hold a native library, because Erlang cannot load one from inside \
             the archive. These packages have one in priv/:\n\
             {libraries}\n\
             Build a release instead (`beamtalk release`), or leave the package out."
        );
    }
    if others.is_empty() {
        return Ok(());
    }
    let message = format!(
        "these packages have files in priv/, which are not in the escript. The program cannot \
         read or run them: `code:priv_dir/1` answers a path inside the archive.\n{others}"
    );
    warn(&message, options)
}

/// Report `message`, as an error if the build treats warnings as errors.
fn warn(message: &str, options: &beamtalk_core::CompilerOptions) -> Result<()> {
    if options.warnings_as_errors {
        miette::bail!("{message}\nThe build treats warnings as errors.");
    }
    if !options.suppress_warnings {
        err!("warning: {message}");
    }
    Ok(())
}

/// The classes that start a program through the `beamtalk-exec` helper, which is not
/// in the archive. `OS run:` starts the shell without it.
const CLASSES_NEEDING_THE_HELPER: &[&str] = &["Subprocess", "ReactiveSubprocess"];

/// Warn when the project or a dependency uses one of [`CLASSES_NEEDING_THE_HELPER`],
/// and name the places (BT-6927). Only the author knows whether the escript will run
/// on machines without Beamtalk.
fn warn_about_started_programs(
    project_root: &Utf8Path,
    parsed: &ParsedManifest,
    options: &beamtalk_core::CompilerOptions,
) -> Result<()> {
    let graph = beamtalk_project::dependency_graph::discover_dependency_graph(
        project_root,
        parsed.dependencies.clone(),
    );
    let project = (parsed.package.name.as_str(), project_root);
    let dependencies = graph
        .found
        .iter()
        .map(|dep| (dep.name.as_str(), dep.root.as_path()));
    let mut places = String::new();
    for (name, root) in std::iter::once(project).chain(dependencies) {
        list_files(&mut places, name, &uses_of_the_helper(root)?);
    }
    if places.is_empty() {
        return Ok(());
    }
    warn(
        &format!(
            "these places use {}. Starting a program with it needs the helper `beamtalk-exec`, \
             which is not in the escript: it only works on a machine with Beamtalk on its PATH. `OS run:` works in an escript.\n\
             {places}",
            CLASSES_NEEDING_THE_HELPER.join(" or ")
        ),
        options,
    )
}

/// Where the sources of the package at `root` name one of
/// [`CLASSES_NEEDING_THE_HELPER`], as `src/file.bt:line`.
fn uses_of_the_helper(root: &Utf8Path) -> Result<Vec<Utf8PathBuf>> {
    let mut places = Vec::new();
    for file in beamtalk_core::file_walker::collect_project_source_files(root)? {
        let source = std::fs::read_to_string(&file)
            .into_diagnostic()
            .wrap_err_with(|| format!("Failed to read '{file}'"))?;
        let shown = to_forward_slash(file.strip_prefix(root).unwrap_or(&file).as_str());
        for line in lines_naming_the_helper_classes(&source) {
            places.push(format!("{shown}:{line}").into());
        }
    }
    Ok(places)
}

/// The lines, each once and in order, on which code in `source` names one of
/// [`CLASSES_NEEDING_THE_HELPER`].
fn lines_naming_the_helper_classes(source: &str) -> BTreeSet<u32> {
    let (module, _) = parse(lex_with_eof(source));
    let mut lines = BTreeSet::new();
    for_each_root_expr(&module, |root| {
        walk_expression(root, &mut |expr| {
            if let Expression::ClassReference { name, span, .. } = expr
                && CLASSES_NEEDING_THE_HELPER.contains(&name.name.as_str())
            {
                lines.insert(span.line_number(source));
            }
        });
    });
    lines
}

/// `file`, found under the `priv/` directory `dir`, as `priv/<path>` with `/`
/// separators.
fn path_in_package(dir: &Utf8Path, file: &Utf8Path) -> Utf8PathBuf {
    let relative = file.strip_prefix(dir).unwrap_or(file);
    to_forward_slash(Utf8Path::new("priv").join(relative).as_str()).into()
}

/// Whether `file` is a shared library by its name (`x.so`, `x.so.1`, `x.dll`,
/// `x.dylib`).
fn is_native_library(file: &Utf8Path) -> bool {
    let name = file.file_name().unwrap_or_default().to_ascii_lowercase();
    let versioned = name.rsplit_once(".so.").is_some_and(|(_, version)| {
        version
            .split('.')
            .all(|part| !part.is_empty() && part.bytes().all(|b| b.is_ascii_digit()))
    });
    versioned
        || matches!(
            Utf8Path::new(&name).extension(),
            Some("so" | "dll" | "dylib")
        )
}

/// Append `app` and the first of its `files` to `out` (nothing if none).
fn list_files(out: &mut String, app: &str, files: &[Utf8PathBuf]) {
    const LISTED: usize = 10;
    if files.is_empty() {
        return;
    }
    let _ = writeln!(out, "  {app}:");
    for file in files.iter().take(LISTED) {
        let _ = writeln!(out, "    {file}");
    }
    if files.len() > LISTED {
        let _ = writeln!(out, "    … and {} more", files.len() - LISTED);
    }
}

/// Add every file under `dir` to `files`, following links to directories of
/// the same `package` (a canonical path), as a release does when it copies
/// `priv/`. A link to a directory outside the package is an error, as there: it
/// can lead to any part of the disk, and may hide a native library. `seen`
/// holds the canonical directories already walked, so a link back to one ends
/// there. `budget` limits the walk, as the project's own `priv/` may be a link
/// to anywhere.
fn collect_files(
    dir: &Utf8Path,
    package: &Path,
    budget: &mut PrivBudget,
    files: &mut Vec<Utf8PathBuf>,
    seen: &mut HashSet<PathBuf>,
) -> Result<()> {
    let context = || format!("Failed to read '{dir}'");
    let canonical = std::fs::canonicalize(dir)
        .into_diagnostic()
        .wrap_err_with(context)?;
    if !canonical.starts_with(package) {
        miette::bail!(
            "'{dir}' is a symlink to '{}', outside its package '{}'. \
             Copy the files into priv/ instead.",
            canonical.display(),
            package.display()
        );
    }
    if !seen.insert(canonical) {
        return Ok(());
    }
    let entries = dir
        .read_dir_utf8()
        .into_diagnostic()
        .wrap_err_with(context)?;
    for entry in entries {
        let path = entry.into_diagnostic()?.into_path();
        budget.take(path.as_std_path(), 0)?;
        // `is_dir` follows links; a dangling one is listed as a file.
        if path.is_dir() {
            collect_files(&path, package, budget, files, seen)?;
        } else {
            files.push(path);
        }
    }
    Ok(())
}

/// One file of the archive.
#[derive(Debug, Clone, PartialEq, Eq)]
struct ArchiveEntry {
    /// `<app>/ebin/<file>`: the layout `escript` puts on the code path.
    archive_path: String,
    /// The file on disk.
    source: Utf8PathBuf,
}

impl ArchiveEntry {
    /// The module name if this is a compiled class of the project or of a
    /// dependency. The standard library registers its own classes.
    fn class_module(&self) -> Option<&str> {
        let (app, _) = self.archive_path.split_once('/')?;
        let module = self.source.file_name()?.strip_suffix(".beam")?;
        (module.starts_with("bt@") && !is_runtime_app(app)).then_some(module)
    }
}

/// The archive's files: each application's `ebin/`, as a release stages it.
fn archive_entries(apps: &[StagedApp]) -> Result<Vec<ArchiveEntry>> {
    let mut entries = Vec::new();
    for app in apps {
        for (source, file_name) in ebin_files(app)? {
            entries.push(ArchiveEntry {
                archive_path: format!("{}/ebin/{file_name}", app.name),
                source,
            });
        }
    }
    Ok(entries)
}

/// The class modules the bootstrap registers, sorted.
fn class_modules(entries: &[ArchiveEntry]) -> Result<Vec<String>> {
    let mut modules = Vec::new();
    for entry in entries {
        let Some(module) = entry.class_module() else {
            continue;
        };
        // Real compiler output is always a valid atom, but a stray/malformed
        // `.beam` would otherwise be embedded verbatim into the generated boot
        // module and surface as a cryptic `erlc` error. Bail with a readable
        // diagnostic instead.
        if !crate::beam_compiler::is_valid_module_name(module) {
            miette::bail!(
                "'{}' has an invalid module name '{module}'. Expected an Erlang atom \
                 (letters, digits, `_`, `@`). Clean the build directory and rebuild.",
                entry.source
            );
        }
        modules.push(module.to_string());
    }
    modules.sort();
    Ok(modules)
}

/// What the generated `main/1` sets up before it dispatches the entry method.
#[derive(Debug, Default)]
struct Bootstrap {
    /// The class modules of the project and its dependencies.
    class_modules: Vec<String>,
    /// Applications to load, so `Package` sees them, as `beamtalk run` does.
    dependency_apps: Vec<String>,
    /// Native applications to start, as `beamtalk run` does.
    native_apps: Vec<String>,
    /// The project's package name.
    root_package: String,
}

/// The archive's list of the modules to load together at the start.
const START_MODULES: &str = "start.modules";

/// Generate the escript bootstrap module source.
fn generate_boot_module(
    boot_module: &str,
    class_name: &str,
    selector: &str,
    is_keyword: bool,
    bootstrap: &Bootstrap,
) -> String {
    // BT-3651: record the root package (from the Rust-parsed manifest) so
    // `Program package` answers the same as under every other launcher.
    let root_package = repl_startup::root_package_fragment(Some(&bootstrap.root_package));
    let root_package_line = fragment_line(&root_package);
    let log_line = fragment_line(repl_startup::LOG_TO_STDERR_FRAGMENT);
    let native_apps_line = fragment_line(&repl_startup::hex_deps_start_fragment(
        &bootstrap.native_apps,
    ));
    let module_list = atom_list(&bootstrap.class_modules);
    let dependency_apps = atom_list(&bootstrap.dependency_apps);

    // A keyword entry receives argv as one List(String); a unary entry takes none.
    let (arg_binding, dispatch_args) = if is_keyword {
        (
            "    BinArgs = [beamtalk_native_text:argument(A) || A <- Args],\n",
            "[BinArgs]",
        )
    } else {
        ("    _ = Args,\n", "[]")
    };

    format!(
        "%% Generated by `beamtalk build --escript` — do not edit.\n\
         -module({boot_module}).\n\
         -export([main/1, start_runtime/0]).\n\
         \n\
         main(Args) ->\n\
         \x20   ok = load_start_modules(),\n\
         {log_line}\
         {native_apps_line}\
         \x20   lists:foreach(\n\
         \x20       fun(App) ->\n\
         \x20           case application:load(App) of\n\
         \x20               ok -> ok;\n\
         \x20               {{error, {{already_loaded, App}}}} -> ok\n\
         \x20           end\n\
         \x20       end,\n\
         \x20       [{dependency_apps}]),\n\
         \x20   {{ok, _}} = start_runtime(),\n\
         \x20   {{ok, ActivationErrors}} =\n\
         \x20       beamtalk_module_activation:activate_modules([{module_list}], #{{}}),\n\
         \x20   case ActivationErrors of\n\
         \x20       [] -> ok;\n\
         \x20       _ ->\n\
         \x20           beamtalk_script_harness:write_error(\n\
         \x20               \"warning: ~b class(es) failed to activate: ~tp~n\",\n\
         \x20               [length(ActivationErrors), ActivationErrors])\n\
         \x20   end,\n\
         {arg_binding}\
         \x20   case beamtalk_class_lookup:find(<<\"{class_name}\">>) of\n\
         \x20       {{ok, EntryClass}} ->\n\
         \x20           beamtalk_script_harness:dispatch(EntryClass, '{selector}', {dispatch_args});\n\
         \x20       _ ->\n\
         \x20           beamtalk_script_harness:write_error(\"Error: ~ts~n\",\n\
         \x20               [beamtalk_error:format(beamtalk_error:new(class_not_found, '{class_name}'))]),\n\
         \x20           halt(1)\n\
         \x20   end.\n\
         \n\
         %% Also called when the escript is packed, to see which modules it uses.\n\
         start_runtime() ->\n\
         \x20   {{ok, _}} = application:ensure_all_started(beamtalk_workspace),\n\
         {root_package_line}\
         \x20   application:set_env(beamtalk_runtime, program_name,\n\
         \x20       filename:basename(beamtalk_native_text:argument(escript:script_name()))),\n\
         \x20   beamtalk_workspace_sup:start_link(\n\
         \x20       #{{workspace_id => <<\"escript\">>, project_path => undefined,\n\
         \x20         mode => run, start_compiler => false,\n\
         \x20         node_owning => true}}).\n\
         \n\
         %% Under the file names that loading them one by one would give them.\n\
         %% Only saves time: unpacked, without its archive, the program loads them one by one.\n\
         load_start_modules() ->\n\
         \x20   Escript = filename:absname(escript:script_name()),\n\
         \x20   {{ok, Sections}} = escript:extract(Escript, []),\n\
         \x20   case lists:keyfind(archive, 1, Sections) of\n\
         \x20       {{archive, Archive}} -> load_start_modules(Escript, Archive);\n\
         \x20       false -> ok\n\
         \x20   end.\n\
         \n\
         load_start_modules(Escript, Archive) ->\n\
         \x20   Read = fun(Paths) ->\n\
         \x20       {{ok, Files}} = zip:extract(Archive, [memory, {{file_list, Paths}}]),\n\
         \x20       Files\n\
         \x20   end,\n\
         \x20   [{{_, StartModules}}] = Read([\"{START_MODULES}\"]),\n\
         \x20   code:atomic_load(\n\
         \x20       [{{list_to_atom(filename:basename(Path, \".beam\")), filename:join(Escript, Path), Beam}}\n\
         \x20        || {{Path, Beam}} <- Read(binary_to_term(StartModules))]).\n"
    )
}

/// One startup fragment as a line of the generated `main/1` (nothing if empty).
fn fragment_line(fragment: &str) -> String {
    match fragment.trim_end() {
        "" => String::new(),
        fragment => format!("    {fragment}\n"),
    }
}

/// The inside of an Erlang list of quoted atoms.
fn atom_list(names: &[String]) -> String {
    names
        .iter()
        .map(|name| format!("'{}'", escape_atom_chars(name)))
        .collect::<Vec<_>>()
        .join(", ")
}

/// Assemble the escript via an embedded Erlang `escript` builder script.
fn assemble_escript(
    output: &Utf8Path,
    boot_beam: &Utf8Path,
    boot_module: &str,
    entries: &[ArchiveEntry],
    tmp_dir: &Utf8Path,
) -> Result<()> {
    let list = tmp_dir.join("archive_files.terms");
    let mut terms = String::from("%% coding: utf-8\n");
    for entry in entries {
        let _ = writeln!(
            terms,
            "{{\"{}\", \"{}\"}}.",
            escape_erlang_string(&entry.archive_path),
            escape_erlang_string(entry.source.as_str())
        );
    }
    std::fs::write(list.as_std_path(), terms)
        .into_diagnostic()
        .wrap_err("Failed to write the escript file list")?;

    let builder = tmp_dir.join("bt_escript_builder.escript");
    std::fs::write(builder.as_std_path(), ESCRIPT_BUILDER)
        .into_diagnostic()
        .wrap_err("Failed to write escript builder")?;

    let output_abs = beamtalk_core::paths::canonicalize(".")
        .into_diagnostic()?
        .join(output.as_std_path());

    let status = Command::new("escript")
        .arg(builder.as_str())
        .arg(output_abs.to_string_lossy().as_ref())
        .arg(boot_beam.as_str())
        .arg(boot_module)
        .arg(list.as_str())
        .arg(beamtalk_process::erl::utf8_boot_flags())
        .arg(START_MODULES)
        // The builder starts the runtime, which must not read this command's input.
        .stdin(std::process::Stdio::null())
        .status()
        .into_diagnostic()
        .wrap_err("Failed to run the escript builder (is Erlang/OTP installed?)")?;

    if !status.success() {
        miette::bail!("escript assembly failed");
    }
    Ok(())
}

/// Set the Unix executable bit; on Windows, write a `.cmd` launcher (ADR 0027).
#[cfg(unix)]
fn set_executable(path: &Path) -> Result<()> {
    crate::commands::util::set_executable_bit(path)
}

/// On Windows, escripts are not directly executable; write a `.cmd` launcher
/// next to the archive that invokes `escript <name>` (ADR 0027).
#[cfg(not(unix))]
fn set_executable(path: &Path) -> Result<()> {
    let cmd_path = format!("{}.cmd", path.display());
    // `%~dp0` already expands to the launcher's own drive+directory (trailing
    // `\`), so the body must reference only the escript's file name — using the
    // full (possibly relative) path here would double-prefix the directory
    // (e.g. `-o dist/greeter` -> `C:\...\dist\dist/greeter`).
    let file_name = path.file_name().unwrap_or(path.as_os_str());
    let launcher = format!(
        "@echo off\r\nsetlocal\r\n{}\r\nescript \"%~dp0{}\" %*\r\n",
        beamtalk_process::erl::PROBE_STDIN_CMD.replace('\n', "\r\n"),
        Path::new(file_name).display()
    );
    std::fs::write(&cmd_path, launcher)
        .into_diagnostic()
        .wrap_err("Failed to write the Windows escript launcher")?;
    Ok(())
}

/// The embedded Erlang escript builder. Reads the listed files, checks that
/// every application they need is in the archive or part of Erlang/OTP, starts the
/// runtime to see which modules that takes, and emits a shebang escript with the
/// archive.
const ESCRIPT_BUILDER: &str = r#"%% Generated escript builder — packs the listed files into the archive.
%%! +fnu
main([OutFile, BootBeam, BootMod, ListFile, Utf8Flags, StartModules]) ->
    {ok, Entries} = file:consult(ListFile),
    check_applications([Source || {_, Source} <- Entries, filename:extension(Source) =:= ".app"]),
    Files = [{BootMod ++ ".beam", readf(BootBeam)},
             {StartModules, term_to_binary(start_modules(BootBeam, Entries))}
             | [{Path, readf(Source)} || {Path, Source} <- Entries]],
    EmuArgs = Utf8Flags ++ " -escript main " ++ BootMod,
    case escript:create(OutFile, [shebang, {emu_args, EmuArgs}, {archive, Files, []}]) of
        ok -> halt(0);
        {error, Reason} -> fail("escript:create failed: ~tp", [Reason])
    end;
main(_) ->
    io:format(standard_error, "usage: builder OutFile BootBeam BootMod ListFile Utf8Flags StartModules~n", []),
    halt(2).

%% The archive paths of the modules that a start of the runtime loads and that the
%% bootstrap calls. Erlang names those it cannot load together: the classes, which
%% have an `on_load`. A module that two applications have is left out as well, so that
%% Erlang picks one of them as it always does, and so is one that Erlang/OTP has loaded
%% from its own directories, which it never replaces.
start_modules(BootBeam, Entries) ->
    ok = code:add_pathsa(lists:usort([filename:dirname(Source) || {_, Source} <- Entries])),
    {module, Boot} = code:load_abs(filename:rootname(BootBeam)),
    ok = beamtalk_logging_config:log_to_stderr(),
    {ok, _} = Boot:start_runtime(),
    {ok, {Boot, [{imports, Calls}]}} = beam_lib:chunks(BootBeam, [imports]),
    _ = [code:ensure_loaded(M) || {M, _, _} <- Calls],
    Used = [{Module, Path, readf(Source)}
            || {Path, Source} <- Entries,
               filename:extension(Path) =:= ".beam",
               Module <- [list_to_atom(filename:basename(Path, ".beam"))],
               code:is_loaded(Module) =/= false],
    Names = [Module || {Module, _, _} <- Used],
    Twice = Names -- lists:usort(Names),
    Once = [Entry || {Module, _, _} = Entry <- Used,
                     not lists:member(Module, Twice), not code:is_sticky(Module)],
    Alone = case code:prepare_loading(Once) of
        {ok, _} -> [];
        {error, Errors} -> [Module || {Module, on_load_not_allowed} <- Errors]
    end,
    [Path || {Module, Path, _} <- Once, not lists:member(Module, Alone)].

%% An application that is neither bundled nor part of Erlang/OTP would only
%% show as a failed start when the escript runs.
check_applications(AppFiles) ->
    Specs = [spec(F) || F <- AppFiles],
    Bundled = [App || {App, _} <- Specs],
    Missing = [{App, Dep} || {App, Keys} <- Specs,
                             Dep <- proplists:get_value(applications, Keys, []) ++
                                    proplists:get_value(included_applications, Keys, []),
                             not lists:member(Dep, proplists:get_value(optional_applications, Keys, [])),
                             not lists:member(Dep, Bundled),
                             not is_otp_app(Dep)],
    case Missing of
        [] -> ok;
        _ ->
            fail("cannot bundle every dependency:~n~ts",
                 [[io_lib:format("  application '~ts' needs '~ts', which was not built and is "
                                 "not part of this Erlang/OTP~n", [App, Dep])
                   || {App, Dep} <- Missing]])
    end.

%% Looked up in Erlang/OTP's own lib directory, not on the code path: ERL_LIBS
%% can hold applications that are not on the machine the escript runs on, and
%% copies that hide Erlang/OTP's own.
is_otp_app(App) ->
    Name = atom_to_list(App),
    Pattern = filename:join([Name ++ "{,-*}", "ebin", Name ++ ".app"]),
    filelib:wildcard(Pattern, code:lib_dir()) =/= [].

spec(File) ->
    case file:consult(File) of
        {ok, [{application, App, Keys}]} -> {App, Keys};
        Other -> fail("cannot read ~ts: ~tp", [File, Other])
    end.

%% Without a module's debug information, documentation and source: they are more than half of
%% the archive, and only a program that reads its own abstract code would miss them.
readf(F) ->
    case {file:read_file(F), filename:extension(F)} of
        {{ok, Bin}, ".beam"} -> without_debug_information(F, Bin);
        {{ok, Bin}, _} -> Bin;
        {{error, Reason}, _} -> fail("cannot read ~ts: ~tp", [F, Reason])
    end.

without_debug_information(F, Bin) ->
    case beam_lib:all_chunks(Bin) of
        {ok, _, Chunks} ->
            {ok, Small} = beam_lib:build_module(
                [C || {Id, _} = C <- Chunks, not lists:member(Id, ["Dbgi", "Abst", "Docs", "BtSr"])]),
            Small;
        {error, beam_lib, Reason} -> fail("cannot read ~ts: ~tp", [F, Reason])
    end.

fail(Format, Args) ->
    io:format(standard_error, "error: " ++ Format ++ "~n", Args),
    halt(1).
"#;

#[cfg(test)]
mod tests {
    use super::*;

    /// The archive leaves out what `beam_compiler/source_chunk.rs` names.
    #[test]
    fn the_builder_drops_the_source_chunk() {
        let chunk = format!("\"{}\"", crate::beam_compiler::SOURCE_CHUNK);
        assert!(ESCRIPT_BUILDER.contains(&chunk));
    }

    #[test]
    fn run_command_keeps_a_path_as_given() {
        assert_eq!(run_command(Utf8Path::new("greeter")), "./greeter");
        assert_eq!(run_command(Utf8Path::new("/tmp/greeter")), "/tmp/greeter");
        assert_eq!(run_command(Utf8Path::new("out/greeter")), "out/greeter");
    }
    use crate::commands::test_support::ScratchDir;

    // -- resolve_entry_and_output ---------------------------------------

    /// Code counts, wherever it is; a comment, a string and `OS run:` do not.
    #[test]
    fn only_code_that_names_a_helper_class_is_a_use() {
        let source = "/// Subprocess in a comment\n\
            Object subclass: Tool\n\
            \n  \
              class a => \"Subprocess\"\n  \
              class b => OS run: \"ls\"\n  \
              class c => [Subprocess open: \"ls\" args: #()] value\n  \
              class d: sink => ReactiveSubprocess open: \"ls\" args: #() notify: sink\n";
        let lines = lines_naming_the_helper_classes(source);
        assert_eq!(lines.into_iter().collect::<Vec<_>>(), [6, 7]);
    }

    #[test]
    fn test_resolve_entry_and_output_missing_entry_bails() {
        let err = resolve_entry_and_output(None, Some("greeter"), "pkg").unwrap_err();
        assert!(
            err.to_string()
                .contains("`--escript` requires `--entry \"ClassName selector\"`"),
            "got: {err}"
        );
    }

    #[test]
    fn test_resolve_entry_and_output_invalid_entry_propagates_parse_entry_error() {
        // `parse_entry`'s own error (missing selector) must surface unchanged.
        let err = resolve_entry_and_output(Some("Greeter"), Some("greeter"), "pkg").unwrap_err();
        assert!(err.to_string().contains("is missing a selector"), "{err}");
    }

    #[test]
    fn test_resolve_entry_and_output_explicit_output_wins_over_package_name() {
        let (class, sel, kw, output) =
            resolve_entry_and_output(Some("Greeter main:"), Some("myapp"), "pkgname").unwrap();
        assert_eq!(class, "Greeter");
        assert_eq!(sel, "main:");
        assert!(kw);
        assert_eq!(output, "myapp");
    }

    #[test]
    fn test_resolve_entry_and_output_derives_from_lowercased_package_name() {
        let (_, _, _, output) =
            resolve_entry_and_output(Some("Main run"), None, "MyPackage").unwrap();
        assert_eq!(output, "mypackage");
    }

    #[test]
    fn test_parse_entry_keyword() {
        let (class, sel, kw) = parse_entry("Greeter main:").unwrap();
        assert_eq!(class, "Greeter");
        assert_eq!(sel, "main:");
        assert!(kw);
    }

    #[test]
    fn test_parse_entry_unary() {
        let (class, sel, kw) = parse_entry("Main run").unwrap();
        assert_eq!(class, "Main");
        assert_eq!(sel, "run");
        assert!(!kw);
    }

    #[test]
    fn test_parse_entry_rejects_missing_selector() {
        assert!(parse_entry("Greeter").is_err());
    }

    #[test]
    fn test_parse_entry_rejects_extra_tokens() {
        // The CLI does not reopen multi-keyword dispatch; `--entry` is exactly two tokens.
        assert!(parse_entry("Robot move: 3").is_err());
    }

    #[test]
    fn test_parse_entry_rejects_multi_keyword_selector() {
        assert!(parse_entry("Robot move:to:").is_err());
    }

    #[test]
    fn test_sanitize_module_name() {
        assert_eq!(sanitize_module_name("greeter"), "greeter_escript");
        // Strips a directory + extension and lowercases.
        assert_eq!(sanitize_module_name("dist/My-App.exe"), "my_app_escript");
        // A leading non-letter is prefixed so the result is a valid atom.
        assert_eq!(sanitize_module_name("9lives"), "bt_9lives_escript");
    }

    #[test]
    fn test_generate_boot_module_keyword_threads_argv_as_list() {
        let src = generate_boot_module(
            "greeter_escript",
            "Greeter",
            "main:",
            true,
            &Bootstrap {
                class_modules: vec!["bt@app@greeter".into(), "bt@dep@thing".into()],
                dependency_apps: vec!["dep".into(), "gun".into()],
                native_apps: vec!["gun".into()],
                root_package: "app".into(),
            },
        );
        assert!(
            src.contains("beamtalk_package:set_root_package(<<\"app\">>),"),
            "{src}"
        );
        assert!(src.contains("-module(greeter_escript)."));
        assert!(src.contains("node_owning => true"));
        assert!(!src.contains("set_env(beamtalk_runtime, node_owning"));
        assert!(src.contains("activate_modules(['bt@app@greeter', 'bt@dep@thing'], #{})"));
        // As `beamtalk run`: native applications are started, and every
        // dependency is loaded before its classes are registered.
        assert!(
            src.contains("{ok, _} = application:ensure_all_started(gun),"),
            "{src}"
        );
        assert!(src.contains("['dep', 'gun']),"), "{src}");
        assert!(src.contains("BinArgs = [beamtalk_native_text:argument(A) || A <- Args]"));
        assert!(src.contains("dispatch(EntryClass, 'main:', [BinArgs])"));
    }

    #[test]
    fn test_generate_boot_module_unary_passes_no_args() {
        let src = generate_boot_module(
            "app_escript",
            "Main",
            "run",
            false,
            &Bootstrap {
                class_modules: vec!["bt@app@main".into()],
                ..Bootstrap::default()
            },
        );
        assert!(src.contains("dispatch(EntryClass, 'run', [])"));
        assert!(!src.contains("BinArgs"));
    }

    #[test]
    fn test_generate_boot_module_starts_workspace_in_run_mode() {
        // ADR 0125 §1.4: the workspace supervisor takes `mode`, not the removed
        // `repl` boolean; an escript runs in run mode without a compiler.
        let src = generate_boot_module(
            "app_escript",
            "Main",
            "run",
            false,
            &Bootstrap {
                class_modules: vec!["bt@app@main".into()],
                ..Bootstrap::default()
            },
        );
        assert!(
            src.contains("mode => run, start_compiler => false"),
            "{src}"
        );
        assert!(!src.contains("repl =>"), "{src}");
    }

    // -- archive contents ---------------------------------------------------

    /// A staged app whose `ebin/` under `root` holds empty `files`.
    fn app_with(root: &Utf8Path, name: &str, files: &[&str]) -> StagedApp {
        let ebin = root.join(name).join("ebin");
        std::fs::create_dir_all(&ebin).expect("mkdir ebin");
        for file in files {
            std::fs::write(ebin.join(file), b"").expect("write stub");
        }
        StagedApp {
            name: name.to_string(),
            vsn: "0.1.0".to_string(),
            source_ebins: vec![ebin],
            declared_deps: Vec::new(),
            source_priv: None,
            native_beams: Vec::new(),
        }
    }

    #[test]
    fn test_class_modules_takes_every_package_and_not_the_stdlib() {
        let dir = ScratchDir::new("class-modules");
        let apps = [
            app_with(&dir.path, "beamtalk_stdlib", &["bt@stdlib@list.beam"]),
            app_with(&dir.path, "dep", &["bt@dep@thing.beam", "dep.app"]),
            app_with(
                &dir.path,
                "app",
                &[
                    "bt@app@zebra.beam",
                    "bt@app@ant.beam",
                    "bt@app@ant.core",
                    "app.app",
                ],
            ),
        ];
        let entries = archive_entries(&apps).expect("entries");
        assert_eq!(
            class_modules(&entries).expect("modules"),
            ["bt@app@ant", "bt@app@zebra", "bt@dep@thing"]
        );
        let mut paths: Vec<_> = entries.iter().map(|e| e.archive_path.as_str()).collect();
        paths.sort_unstable();
        assert_eq!(
            paths,
            [
                "app/ebin/app.app",
                "app/ebin/bt@app@ant.beam",
                "app/ebin/bt@app@zebra.beam",
                "beamtalk_stdlib/ebin/bt@stdlib@list.beam",
                "dep/ebin/bt@dep@thing.beam",
                "dep/ebin/dep.app",
            ]
        );
    }

    /// An installed toolchain names one directory as both source ebins of
    /// `beamtalk_stdlib`.
    #[test]
    fn test_archive_entries_lists_each_file_once() {
        let dir = ScratchDir::new("same-ebin-twice");
        let mut app = app_with(
            &dir.path,
            "beamtalk_stdlib",
            &["bt@stdlib@list.beam", "beamtalk_stdlib.app"],
        );
        app.source_ebins.push(app.source_ebins[0].clone());
        assert_eq!(archive_entries(&[app]).expect("entries").len(), 2);
    }

    #[test]
    fn test_class_modules_rejects_invalid_module_name() {
        // A `bt@` file whose stripped name is not a valid Erlang atom (space,
        // deliberately malformed as if a build produced a stray artifact).
        let dir = ScratchDir::new("invalid-name");
        let entries =
            archive_entries(&[app_with(&dir.path, "app", &["bt@bad name.beam"])]).expect("entries");
        let err = class_modules(&entries).unwrap_err();
        assert!(
            err.to_string().contains("invalid module name"),
            "got: {err}"
        );
    }

    #[test]
    fn test_archive_entries_missing_ebin_errors() {
        let dir = ScratchDir::new("missing-ebin");
        let mut app = app_with(&dir.path, "app", &[]);
        app.source_ebins = vec![dir.path.join("does-not-exist")];
        let err = archive_entries(&[app]).unwrap_err();
        assert!(
            err.to_string().contains("Failed to read source ebin"),
            "got: {err}"
        );
    }

    /// Check the `priv/` of one app holding `files`: the error, if any.
    fn priv_error(files: &[&str], options: &beamtalk_core::CompilerOptions) -> Option<String> {
        let dir = ScratchDir::new("priv");
        let app = app_with(&dir.path, "pkg", &[]);
        std::fs::create_dir_all(dir.path.join("pkg/priv/sub")).expect("mkdir priv");
        for file in files {
            std::fs::write(dir.path.join("pkg/priv").join(file), b"").expect("write priv file");
        }
        check_priv_dirs(&[app], options)
            .err()
            .map(|e| e.to_string())
    }

    #[test]
    fn test_priv_native_library_is_an_error_naming_package_and_files() {
        let options = beamtalk_core::CompilerOptions::default();
        for library in [
            "nif.so",
            "sub/libz.so.1",
            "libz.so.1.2.13",
            "nif.dll",
            "nif.dylib",
        ] {
            let err = priv_error(&["data.txt", library], &options).expect("an error");
            assert!(err.contains("  pkg:\n"), "got: {err}");
            let line = format!("\n    priv/{library}\n");
            assert!(err.contains(&line), "got: {err}");
            assert!(!err.contains("data.txt"), "got: {err}");
        }
    }

    #[cfg(unix)]
    #[test]
    fn test_priv_native_library_behind_a_directory_link_is_an_error() {
        use std::os::unix::fs::symlink;

        let dir = ScratchDir::new("priv-link");
        let app = app_with(&dir.path, "pkg", &[]);
        let (out, private) = (dir.path.join("pkg/out"), dir.path.join("pkg/priv"));
        std::fs::create_dir_all(&out).expect("mkdir out");
        std::fs::create_dir_all(&private).expect("mkdir priv");
        std::fs::write(out.join("nif.so"), b"").expect("write nif.so");
        symlink("../out", private.join("lib")).expect("link lib");
        // A cycle ends the walk instead of repeating it.
        symlink("../priv", out.join("back")).expect("link back");

        let options = beamtalk_core::CompilerOptions::default();
        let err = check_priv_dirs(&[app], &options).unwrap_err().to_string();
        assert!(err.contains("\n    priv/lib/nif.so\n"), "got: {err}");
    }

    /// A directory link that leaves the package is an error whatever it leads
    /// to, and nothing behind it is read: one inside `priv/`, and a
    /// dependency's `priv` itself.
    #[cfg(unix)]
    #[test]
    fn test_priv_directory_link_out_of_the_package_is_an_error() {
        use std::os::unix::fs::symlink;

        let dir = ScratchDir::new("priv-outside");
        std::fs::create_dir_all(dir.path.join("outside")).expect("mkdir outside");
        std::fs::write(dir.path.join("outside/nif.so"), b"").expect("write nif.so");
        let inner = app_with(&dir.path, "inner", &[]);
        std::fs::create_dir_all(dir.path.join("inner/priv")).expect("mkdir priv");
        symlink("../../outside", dir.path.join("inner/priv/data")).expect("link data");
        let whole = app_with(&dir.path, "whole", &[]);
        symlink("../outside", dir.path.join("whole/priv")).expect("link priv");

        let options = beamtalk_core::CompilerOptions::default();
        for (app, link) in [(inner, "inner/priv/data'"), (whole, "whole/priv'")] {
            let err = check_priv_dirs(&[app], &options).unwrap_err().to_string();
            assert!(err.contains(link), "got: {err}");
            assert!(err.contains("is a symlink to"), "got: {err}");
            assert!(!err.contains("nif.so"), "got: {err}");
        }
    }

    #[test]
    fn test_collect_files_stops_at_the_entry_limit() {
        let dir = ScratchDir::new("priv-limit");
        let private = dir.path.join("priv");
        std::fs::create_dir_all(&private).expect("mkdir priv");
        for file in ["a", "b", "c"] {
            std::fs::write(private.join(file), b"").expect("write priv file");
        }
        let package = std::fs::canonicalize(&dir.path).expect("canonical package");
        let walk = |entries| {
            let mut files = Vec::new();
            let mut budget = PrivBudget::with_limits(entries, 0);
            collect_files(
                &private,
                &package,
                &mut budget,
                &mut files,
                &mut HashSet::new(),
            )
            .map(|()| files.len())
        };
        assert_eq!(walk(3).expect("within the limit"), 3);
        let err = walk(2).unwrap_err().to_string();
        assert!(err.contains("reading priv/ stopped at"), "got: {err}");
    }

    #[test]
    fn test_priv_other_files_fail_only_with_warnings_as_errors() {
        let options = beamtalk_core::CompilerOptions::default();
        let strict = beamtalk_core::CompilerOptions {
            warnings_as_errors: true,
            ..options.clone()
        };
        let files = ["cacerts.pem", "sub/nif.c", "page.so.html"];
        assert_eq!(priv_error(&files, &options), None);
        let err = priv_error(&files, &strict).expect("an error");
        for file in files {
            let line = format!("\n    priv/{file}\n");
            assert!(err.contains(&line), "got: {err}");
        }
        assert_eq!(priv_error(&[], &strict), None, "an empty priv/");
    }

    #[test]
    fn test_list_files_stops_after_ten() {
        let files: Vec<Utf8PathBuf> = (0..12).map(|n| format!("{n:02}.pem").into()).collect();
        let mut out = String::new();
        list_files(&mut out, "pkg", &files);
        assert!(out.contains("09.pem\n    … and 2 more\n"), "{out}");
        assert!(!out.contains("10.pem"), "{out}");
    }

    // -- set_executable ------------------------------------------------------

    #[cfg(unix)]
    #[test]
    fn test_set_executable_sets_unix_mode_bits() {
        use std::os::unix::fs::PermissionsExt;

        let dir = ScratchDir::new("set-executable");
        let file = dir.path.join("my_escript");
        std::fs::write(file.as_std_path(), b"#!/usr/bin/env escript\n").expect("write escript");
        // Start from a non-executable mode to prove `set_executable` changes it.
        std::fs::set_permissions(file.as_std_path(), std::fs::Permissions::from_mode(0o644))
            .expect("set initial perms");

        set_executable(file.as_std_path()).expect("set_executable should succeed");

        let mode = std::fs::metadata(file.as_std_path())
            .expect("stat")
            .permissions()
            .mode();
        assert_eq!(mode & 0o777, 0o755);
    }

    #[cfg(unix)]
    #[test]
    fn test_set_executable_missing_file_errors() {
        let dir = ScratchDir::new("set-executable-missing");
        let missing = dir.path.join("does-not-exist");
        assert!(set_executable(missing.as_std_path()).is_err());
    }
}
