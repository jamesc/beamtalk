// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Shared builder for `erlc` command invocations.
//!
//! All native Erlang compilation goes through [`ErlcInvocation`] so that flag
//! assembly is consistent (e.g. `+debug_info`, `-I`, `-pa`, `ERL_LIBS`).

use camino::{Utf8Path, Utf8PathBuf};
use miette::Result;
use std::process::Command;

/// Builder for an `erlc` command invocation.
///
/// Accumulates flags, include paths, code paths, and source files, then
/// produces a [`std::process::Command`] via [`Self::build`].
#[derive(Debug)]
pub struct ErlcInvocation {
    output_dir: Utf8PathBuf,
    debug_info: bool,
    docs: bool,
    dependency_files: bool,
    erl_libs: Option<Utf8PathBuf>,
    include_dirs: Vec<Utf8PathBuf>,
    code_paths: Vec<Utf8PathBuf>,
    source_files: Vec<Utf8PathBuf>,
}

impl ErlcInvocation {
    /// Create a new invocation targeting `output_dir` for compiled `.beam` files.
    #[must_use]
    pub fn new(output_dir: impl Into<Utf8PathBuf>) -> Self {
        Self {
            output_dir: output_dir.into(),
            debug_info: false,
            docs: false,
            dependency_files: false,
            erl_libs: None,
            include_dirs: Vec::new(),
            code_paths: Vec::new(),
            source_files: Vec::new(),
        }
    }

    /// Enable `+debug_info` flag.
    #[must_use]
    pub fn debug_info(mut self) -> Self {
        self.debug_info = true;
        self
    }

    /// Enable EEP-48 documentation chunk generation.
    ///
    /// On OTP 27+, source files that use `-doc` / `-moduledoc` attributes
    /// automatically get a `Docs` chunk in the compiled `.beam`. This method
    /// adds `+warn_missing_doc` so that `erlc` emits warnings for exported
    /// functions and modules that lack `-doc` / `-moduledoc` attributes,
    /// encouraging developers to add documentation that will appear in
    /// `:help` output.
    #[must_use]
    pub fn docs(mut self) -> Self {
        self.docs = true;
        self
    }

    /// Write a Makefile rule next to each beam (`<module>.Pbeam`) that names every
    /// file the module was compiled from (`-MMD`).
    #[must_use]
    pub fn dependency_files(mut self) -> Self {
        self.dependency_files = true;
        self
    }

    /// Write the beams to `dir` instead.
    #[must_use]
    pub fn output_dir(mut self, dir: impl Into<Utf8PathBuf>) -> Self {
        self.output_dir = dir.into();
        self
    }

    /// Everything about this invocation that can change a beam, apart from the
    /// sources: the options and the search paths, spelled the same however the
    /// project root was given. The output directory is left out, since `erlc`
    /// does not store it.
    #[must_use]
    pub fn fingerprint(&self) -> String {
        let spelled = |dir: &Utf8PathBuf| {
            beamtalk_core::paths::canonicalize_utf8(dir).unwrap_or_else(|_| dir.clone())
        };
        let include_dirs: Vec<_> = self.include_dirs.iter().map(spelled).collect();
        let code_paths: Vec<_> = self.code_paths.iter().map(spelled).collect();
        let erl_libs = self.erl_libs.as_ref().map(spelled);
        let env = beamtalk_process::erl::Env::from_process();
        let options = env.var_os("ERL_COMPILER_OPTIONS");
        format!(
            "{} {} {include_dirs:?} {code_paths:?} {erl_libs:?} {options:?}",
            self.debug_info, self.docs
        )
    }

    /// Set `ERL_LIBS` environment variable (only applied if the directory exists).
    #[must_use]
    pub fn erl_libs(mut self, dir: &Utf8Path) -> Self {
        if dir.exists() {
            self.erl_libs = Some(dir.to_owned());
        }
        self
    }

    /// Add an include directory (`-I`), only if it exists on disk.
    #[must_use]
    pub fn include_dir(mut self, dir: impl Into<Utf8PathBuf>) -> Self {
        let dir = dir.into();
        if dir.exists() {
            self.include_dirs.push(dir);
        }
        self
    }

    /// Add the beamtalk runtime include path (`-I`), resolving dev vs installed layout.
    ///
    /// For dev builds this is `runtime/apps/`, for installed builds `PREFIX/lib/beamtalk/lib/`.
    #[must_use]
    pub fn runtime_include(self) -> Self {
        if let Ok((runtime_dir, layout)) = crate::repl_startup::find_runtime_dir_with_layout() {
            let include_parent = match layout {
                crate::repl_startup::RuntimeLayout::Dev => runtime_dir.join("apps"),
                crate::repl_startup::RuntimeLayout::Installed => runtime_dir.join("lib"),
            };
            if let Ok(utf8) = Utf8PathBuf::try_from(include_parent) {
                self.include_dir(utf8)
            } else {
                self
            }
        } else {
            self
        }
    }

    /// Add a code path (`-pa`).
    #[must_use]
    pub fn code_path(mut self, dir: impl Into<Utf8PathBuf>) -> Self {
        self.code_paths.push(dir.into());
        self
    }

    /// Add multiple code paths (`-pa`).
    #[must_use]
    pub fn code_paths(mut self, dirs: &[Utf8PathBuf]) -> Self {
        self.code_paths.extend(dirs.iter().cloned());
        self
    }

    /// Add a source `.erl` file.
    #[must_use]
    pub fn source_file(mut self, file: impl Into<Utf8PathBuf>) -> Self {
        self.source_files.push(file.into());
        self
    }

    /// Add multiple source `.erl` files.
    #[must_use]
    pub fn source_files(mut self, files: &[Utf8PathBuf]) -> Self {
        self.source_files.extend(files.iter().cloned());
        self
    }

    /// Build the [`std::process::Command`] with all accumulated flags.
    #[must_use]
    pub fn build(&self) -> Command {
        let mut cmd = Command::new("erlc");

        if self.debug_info {
            cmd.arg("+debug_info");
        }

        if self.docs {
            cmd.arg("+warn_missing_doc");
        }

        if self.dependency_files {
            cmd.arg("-MMD");
        }

        cmd.arg("-o").arg(self.output_dir.as_str());

        if let Some(ref erl_libs) = self.erl_libs {
            cmd.env("ERL_LIBS", erl_libs.as_str());
        }

        for dir in &self.include_dirs {
            cmd.arg("-I").arg(dir.as_str());
        }

        for path in &self.code_paths {
            cmd.arg("-pa").arg(path.as_str());
        }

        let cwd = std::env::current_dir()
            .ok()
            .and_then(|dir| Utf8PathBuf::from_path_buf(dir).ok());
        for file in &self.source_files {
            let respelled = cwd.as_deref().and_then(|cwd| sibling_spelling(file, cwd));
            cmd.arg(respelled.as_deref().unwrap_or(file).as_str());
        }

        cmd
    }

    /// Build the command, run it, and return an error if it fails.
    ///
    /// Uses `.output()` to capture stdout/stderr for error reporting.
    ///
    /// # Errors
    ///
    /// Returns an error if `erlc` cannot be spawned or exits with a non-zero
    /// status. The `context` string is included in the error message.
    pub fn run(&self, context: &str) -> Result<()> {
        let output = beamtalk_process::tether::output(&mut self.build())
            .map_err(|e| spawn_error(context, &e))?;

        if !output.status.success() {
            let stderr = String::from_utf8_lossy(&output.stderr);
            let stdout = String::from_utf8_lossy(&output.stdout);
            miette::bail!(
                "{context} failed:\n{}",
                format!("{stdout}{stderr}").trim_end()
            );
        }

        Ok(())
    }

    /// Build the command, run it via `.status()`, and return an error if it fails.
    ///
    /// Unlike [`Self::run`], this does not capture output — erlc writes directly
    /// to the terminal. Useful for simple single-file compilations.
    ///
    /// # Errors
    ///
    /// Returns an error if `erlc` cannot be spawned or exits with a non-zero
    /// status. The `context` string is included in the error message.
    pub fn run_status(&self, context: &str) -> Result<()> {
        let status = beamtalk_process::tether::status(&mut self.build())
            .map_err(|e| spawn_error(context, &e))?;

        if !status.success() {
            miette::bail!("{context} failed. Is Erlang/OTP installed?");
        }

        Ok(())
    }
}

/// The `../` spelling of an absolute `source` that `erlc`, run from `cwd`, cannot
/// find, or `None` when it can.
///
/// The compiler shortens a source path by dropping `cwd` from its front, without
/// checking that a separator follows (`compile:shorten_filename/1`): from `/x/app`
/// it reads `/x/app_dep/f.erl` as `_dep/f.erl` (BT-6828).
fn sibling_spelling(source: &Utf8Path, cwd: &Utf8Path) -> Option<Utf8PathBuf> {
    let (parent, name) = (cwd.parent()?, cwd.file_name()?);
    let from_parent = source.strip_prefix(parent).ok()?;
    let sibling = from_parent.components().next()?.as_str();
    (sibling != name && sibling.starts_with(name)).then(|| Utf8Path::new("..").join(from_parent))
}

/// The error for an `erlc` that could not be started: names `erlc` and the
/// `PATH` searched when it was not found (BT-6617).
fn spawn_error(context: &str, e: &std::io::Error) -> miette::Report {
    let env = beamtalk_process::erl::Env::from_process();
    miette::miette!(
        "Failed to run erlc for {context}\n{}",
        beamtalk_process::erl::spawn_failure(&env, "erlc", e)
    )
}

#[cfg(test)]
mod tests {
    #[test]
    fn missing_erlc_is_named_not_blamed_on_otp() {
        let e = spawn_error(
            "compile foo",
            &std::io::Error::from(std::io::ErrorKind::NotFound),
        );
        let m = e.to_string();
        assert!(m.contains("Failed to run erlc for compile foo"), "{m}");
        assert!(m.contains("`erlc` was not found on PATH"), "{m}");
        assert!(!m.contains("Is Erlang/OTP installed?"), "{m}");
    }

    use super::*;

    #[test]
    fn only_a_source_whose_path_continues_the_directory_name_is_respelled() {
        let spelling = |source: &str| sibling_spelling(source.into(), "/x/app".into());
        assert_eq!(
            spelling("/x/app_dep/native/f.erl"),
            Some(Utf8Path::new("..").join("app_dep/native/f.erl"))
        );
        for found in [
            "/x/app/native/f.erl",
            "/x/app/app_dep/f.erl",
            "/x/dep/native/f.erl",
            "/y/app_dep/native/f.erl",
            "/x/ap/f.erl",
            "native/f.erl",
            "../app_dep/native/f.erl",
        ] {
            assert_eq!(spelling(found), None, "{found}");
        }
        assert_eq!(sibling_spelling("/x/f.erl".into(), "/".into()), None);
    }

    #[test]
    fn test_basic_invocation() {
        let inv = ErlcInvocation::new("/fake/out").source_file(Utf8PathBuf::from("/fake/foo.erl"));
        let cmd = inv.build();
        let args: Vec<_> = cmd.get_args().map(|a| a.to_str().unwrap()).collect();
        assert_eq!(args, vec!["-o", "/fake/out", "/fake/foo.erl"]);
    }

    #[test]
    fn test_debug_info() {
        let inv = ErlcInvocation::new("/fake/out")
            .debug_info()
            .source_file(Utf8PathBuf::from("/fake/foo.erl"));
        let cmd = inv.build();
        let args: Vec<_> = cmd.get_args().map(|a| a.to_str().unwrap()).collect();
        assert_eq!(
            args,
            vec!["+debug_info", "-o", "/fake/out", "/fake/foo.erl"]
        );
    }

    #[test]
    fn test_docs() {
        let inv = ErlcInvocation::new("/fake/out")
            .debug_info()
            .docs()
            .source_file(Utf8PathBuf::from("/fake/foo.erl"));
        let cmd = inv.build();
        let args: Vec<_> = cmd.get_args().map(|a| a.to_str().unwrap()).collect();
        assert_eq!(
            args,
            vec![
                "+debug_info",
                "+warn_missing_doc",
                "-o",
                "/fake/out",
                "/fake/foo.erl"
            ]
        );
    }

    #[test]
    fn test_code_paths() {
        let inv = ErlcInvocation::new("/fake/out")
            .code_path("/fake/ebin1")
            .code_path("/fake/ebin2")
            .source_file(Utf8PathBuf::from("/fake/foo.erl"));
        let cmd = inv.build();
        let args: Vec<_> = cmd.get_args().map(|a| a.to_str().unwrap()).collect();
        assert_eq!(
            args,
            vec![
                "-o",
                "/fake/out",
                "-pa",
                "/fake/ebin1",
                "-pa",
                "/fake/ebin2",
                "/fake/foo.erl"
            ]
        );
    }
}
