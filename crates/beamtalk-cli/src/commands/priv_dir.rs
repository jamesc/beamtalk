// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Copying an application's `priv/`: one rule for which symbolic links are
//! followed, for a release, an escript's check and the copy of a dependency's
//! `priv/` that every build makes.

use camino::Utf8Path;
use miette::{Context, IntoDiagnostic, Result};

/// Upper bound on the files and directories one budget allows, over all its
/// `priv/` sources together (BT-5187): a directory symlink such as
/// `priv/big -> /` must fail fast, not walk a filesystem.
const MAX_PRIV_ENTRIES: u64 = 100_000;
/// Upper bound on the bytes one budget allows.
const MAX_PRIV_BYTES: u64 = 4 * 1024 * 1024 * 1024;

/// What is left of the [`MAX_PRIV_ENTRIES`]/[`MAX_PRIV_BYTES`] allowance
/// while `priv/` trees are copied, or checked for an escript.
pub struct PrivBudget {
    entries: u64,
    bytes: u64,
}

impl PrivBudget {
    pub fn new() -> Self {
        Self::with_limits(MAX_PRIV_ENTRIES, MAX_PRIV_BYTES)
    }

    pub fn with_limits(entries: u64, bytes: u64) -> Self {
        Self { entries, bytes }
    }

    pub fn take(&mut self, path: &std::path::Path, bytes: u64) -> Result<()> {
        if self.entries == 0 {
            miette::bail!(
                "reading priv/ stopped at '{}': more than {MAX_PRIV_ENTRIES} files and \
                 directories in total (a directory symlink to somewhere large?)",
                path.display()
            );
        }
        if bytes > self.bytes {
            miette::bail!(
                "reading priv/ stopped at '{}': more than {MAX_PRIV_BYTES} bytes in total \
                 (a symlink to somewhere large?)",
                path.display()
            );
        }
        self.entries -= 1;
        self.bytes -= bytes;
        Ok(())
    }
}

/// Who a `priv/` source belongs to, which decides where its own symlink (if
/// it is one) may point.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PrivSource {
    /// The project's own `<project_root>/priv/`: the user's, so it may be a
    /// link to any directory.
    Project,
    /// A staged app's sibling `priv/` (a dependency's, or the toolchain's):
    /// if a link, only to a directory itself named `priv`.
    Dependency,
}

/// The canonical directory of `priv_src`, and the package that owns it: the
/// directory holding it, which a link inside `priv/` may not leave.
///
/// # Errors
///
/// Returns an error if there is no such package: `priv_src` is a filesystem
/// root, or a dependency's link to a directory that is not itself named `priv`
/// (see [`PrivSource`]).
pub fn resolve_priv_dir(
    priv_src: &Utf8Path,
    kind: PrivSource,
) -> Result<(std::path::PathBuf, std::path::PathBuf)> {
    let canonical = std::fs::canonicalize(priv_src.as_std_path())
        .into_diagnostic()
        .wrap_err_with(|| format!("'{priv_src}' is a broken symlink or unreadable"))?;
    let is_link = priv_src
        .symlink_metadata()
        .is_ok_and(|m| m.file_type().is_symlink());
    if kind == PrivSource::Dependency
        && is_link
        && canonical.file_name().is_none_or(|n| n != "priv")
    {
        miette::bail!(
            "'{priv_src}' is a symlink to '{}', which is not a package's priv/ directory.",
            canonical.display()
        );
    }
    let Some(root) = canonical.parent().map(std::path::Path::to_path_buf) else {
        miette::bail!("'{priv_src}' resolves to a filesystem root.");
    };
    Ok((canonical, root))
}

/// Stage one `priv/` source directory into `dest` (BT-5134, BT-5187).
///
/// A release's `priv/` must be self-contained, so symlinks are *resolved*
/// (their target's content is copied), but only within the package that owns
/// the `priv/`: the canonical directory holding it. A link whose target
/// resolves outside that root (a dependency's `priv/cred -> ~/.ssh/id_rsa`)
/// is an error, as are dangling links, links back to an enclosing directory,
/// and special files (FIFOs, devices, sockets), which would block or stream
/// forever. A dependency's `priv/` directory itself may be a symlink (rebar3
/// links an app's `_build` `priv/` to its source tree) only to a directory
/// that is itself named `priv`; the project's own may point anywhere (see
/// [`PrivSource`]). Either way the package root is the canonical directory
/// holding the resolved `priv/`. All sources together share one
/// [`PrivBudget`].
///
/// When several `priv/` sources merge into one app, a same-named file with
/// different content is a collision error instead of a silent overwrite.
pub fn stage_priv_dir(
    priv_src: &Utf8Path,
    dest: &Utf8Path,
    kind: PrivSource,
    budget: &mut PrivBudget,
) -> Result<()> {
    let (canonical, root) = resolve_priv_dir(priv_src, kind)?;
    copy_priv_dir(
        &canonical,
        dest.as_std_path(),
        &root,
        budget,
        &mut vec![canonical.clone()],
    )
}

/// Copy a package's `priv/` into `dest` (BT-6932), by the rule of
/// [`stage_priv_dir`] but with a known package root: `priv/` itself, too, may
/// be a link to any directory in the package, and to nothing else.
///
/// # Errors
///
/// As [`stage_priv_dir`].
pub fn copy_package_priv_dir(package_root: &Utf8Path, dest: &Utf8Path) -> Result<()> {
    let priv_src = package_root.join("priv");
    let canonicalize = |path: &Utf8Path| {
        std::fs::canonicalize(path)
            .into_diagnostic()
            .wrap_err_with(|| format!("'{path}' is a broken symlink or unreadable"))
    };
    let root = canonicalize(package_root)?;
    let canonical = canonicalize(&priv_src)?;
    if !canonical.starts_with(&root) {
        return Err(outside_package(priv_src.as_std_path(), &canonical, &root));
    }
    if canonical == root {
        miette::bail!("'{priv_src}' is a symlink to the whole package '{package_root}'.");
    }
    if !canonical.is_dir() {
        miette::bail!("'{priv_src}' is not a directory.");
    }
    copy_priv_dir(
        &canonical,
        dest.as_std_path(),
        &root,
        &mut PrivBudget::new(),
        &mut vec![canonical.clone()],
    )
}

/// The error for a link in `priv/`, or `priv/` itself, that leaves its package.
fn outside_package(
    link: &std::path::Path,
    target: &std::path::Path,
    root: &std::path::Path,
) -> miette::Report {
    miette::miette!(
        "'{}' is a symlink to '{}', outside its package '{}' — refusing to copy it. \
         Copy the file into priv/ instead.",
        link.display(),
        target.display(),
        root.display()
    )
}

/// Copy the canonical directory `src` (the last entry of `stack`, the
/// canonical directories being walked) into `dest`.
fn copy_priv_dir(
    src: &std::path::Path,
    dest: &std::path::Path,
    root: &std::path::Path,
    budget: &mut PrivBudget,
    stack: &mut Vec<std::path::PathBuf>,
) -> Result<()> {
    if stack.len() > 32 {
        miette::bail!("'{}' is nested too deeply", src.display());
    }
    std::fs::create_dir_all(dest)
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to create '{}'", dest.display()))?;
    for entry in std::fs::read_dir(src)
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to read '{}'", src.display()))?
    {
        let entry = entry.into_diagnostic()?;
        let src_path = src.join(entry.file_name());
        let dest_path = dest.join(entry.file_name());
        let link_meta = std::fs::symlink_metadata(&src_path)
            .into_diagnostic()
            .wrap_err_with(|| format!("Failed to read '{}'", src_path.display()))?;
        // Resolve a symlink to its canonical target, which must stay inside
        // the package root.
        let (target, meta) = if link_meta.file_type().is_symlink() {
            let target = std::fs::canonicalize(&src_path)
                .into_diagnostic()
                .wrap_err_with(|| {
                    format!("'{}' is a broken symlink or unreadable", src_path.display())
                })?;
            if !target.starts_with(root) {
                return Err(outside_package(&src_path, &target, root));
            }
            let meta = std::fs::metadata(&target)
                .into_diagnostic()
                .wrap_err_with(|| format!("Failed to read '{}'", target.display()))?;
            (target, meta)
        } else {
            (src_path.clone(), link_meta)
        };
        if meta.is_dir() {
            if src.starts_with(&target) || stack.contains(&target) {
                miette::bail!(
                    "'{}' links back to '{}', a directory already being copied (a symlink loop)",
                    src_path.display(),
                    target.display()
                );
            }
            budget.take(&src_path, 0)?;
            stack.push(target.clone());
            let copied = copy_priv_dir(&target, &dest_path, root, budget, stack);
            stack.pop();
            copied?;
            continue;
        }
        if !meta.is_file() {
            miette::bail!(
                "'{}' is not a regular file or directory (a FIFO, device or socket) — \
                 refusing to copy it.",
                src_path.display()
            );
        }
        if dest_path.exists() {
            // Compared by streaming, charged against the budget like a copy.
            budget.take(&src_path, meta.len())?;
            let same = same_file_contents(&target, &dest_path)
                .into_diagnostic()
                .wrap_err_with(|| format!("Failed to compare '{}'", src_path.display()))?;
            if !same {
                miette::bail!(
                    "priv/ collision: '{}' would overwrite a different file already \
                     staged at '{}' from another priv/ source",
                    src_path.display(),
                    dest_path.display()
                );
            }
            continue;
        }
        budget.take(&src_path, meta.len())?;
        std::fs::copy(&target, &dest_path)
            .into_diagnostic()
            .wrap_err_with(|| {
                format!(
                    "Failed to copy '{}' to '{}'",
                    src_path.display(),
                    dest_path.display()
                )
            })?;
    }
    Ok(())
}

/// Whether two files hold the same bytes, compared in fixed-size chunks
/// (sizes first) rather than by reading either whole into memory.
fn same_file_contents(a: &std::path::Path, b: &std::path::Path) -> std::io::Result<bool> {
    use std::io::Read;
    if std::fs::metadata(a)?.len() != std::fs::metadata(b)?.len() {
        return Ok(false);
    }
    let mut a = std::io::BufReader::new(std::fs::File::open(a)?);
    let mut b = std::io::BufReader::new(std::fs::File::open(b)?);
    let mut buf_a = [0u8; 8192];
    let mut buf_b = [0u8; 8192];
    loop {
        let n = a.read(&mut buf_a)?;
        if n == 0 {
            return Ok(b.read(&mut buf_b)? == 0);
        }
        b.read_exact(&mut buf_b[..n])?;
        if buf_a[..n] != buf_b[..n] {
            return Ok(false);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use camino::Utf8PathBuf;
    use std::fs;
    use tempfile::TempDir;

    /// BT-5134: `priv/` symlinks are resolved, broken ones refused, and
    /// differing same-name files from two sources reported.
    #[test]
    #[cfg(unix)]
    fn copy_priv_dir_resolves_symlinks_and_reports_collisions() {
        let temp = tempfile::TempDir::new().unwrap();
        let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let a = root.join("a");
        let b = root.join("b");
        let out = root.join("out");
        fs::create_dir_all(a.join("sub").as_std_path()).unwrap();
        fs::create_dir_all(b.as_std_path()).unwrap();
        fs::write(a.join("real.txt").as_std_path(), "real").unwrap();
        std::os::unix::fs::symlink("real.txt", a.join("link.txt").as_std_path()).unwrap();
        std::os::unix::fs::symlink("sub", a.join("dirlink").as_std_path()).unwrap();
        fs::write(a.join("sub/x").as_std_path(), "x").unwrap();
        stage_priv_dir(&a, &out, PrivSource::Dependency, &mut PrivBudget::new()).unwrap();
        assert!(
            !out.join("link.txt")
                .symlink_metadata()
                .unwrap()
                .is_symlink()
        );
        assert_eq!(
            fs::read_to_string(out.join("link.txt").as_std_path()).unwrap(),
            "real"
        );
        assert!(out.join("dirlink/x").is_file());

        // Identical duplicate is fine; differing content is a collision.
        fs::write(b.join("real.txt").as_std_path(), "real").unwrap();
        stage_priv_dir(&b, &out, PrivSource::Dependency, &mut PrivBudget::new()).unwrap();
        fs::write(b.join("real.txt").as_std_path(), "other").unwrap();
        let err =
            stage_priv_dir(&b, &out, PrivSource::Dependency, &mut PrivBudget::new()).unwrap_err();
        assert!(err.to_string().contains("collision"), "{err}");

        // Dangling link.
        let c = root.join("c");
        fs::create_dir_all(c.as_std_path()).unwrap();
        std::os::unix::fs::symlink("missing", c.join("dangling").as_std_path()).unwrap();
        assert!(
            stage_priv_dir(
                &c,
                &root.join("out2"),
                PrivSource::Dependency,
                &mut PrivBudget::new()
            )
            .is_err()
        );
    }

    /// BT-5187 (review): the project's own `priv/` may be a link to a
    /// directory with any name (`priv -> assets`); its contents still may
    /// not link outside it.
    #[test]
    #[cfg(unix)]
    fn stage_priv_dir_lets_the_project_priv_link_anywhere() {
        let temp = TempDir::new().unwrap();
        let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        fs::create_dir_all(root.join("proj/assets").as_std_path()).unwrap();
        fs::write(root.join("proj/assets/logo.png").as_std_path(), "png").unwrap();
        let priv_dir = root.join("proj/priv");
        std::os::unix::fs::symlink("assets", priv_dir.as_std_path()).unwrap();
        stage_priv_dir(
            &priv_dir,
            &root.join("out"),
            PrivSource::Project,
            &mut PrivBudget::new(),
        )
        .unwrap();
        assert!(root.join("out/logo.png").is_file());
        assert!(
            stage_priv_dir(
                &priv_dir,
                &root.join("out2"),
                PrivSource::Dependency,
                &mut PrivBudget::new(),
            )
            .is_err()
        );
    }

    /// BT-5187: a symlinked `priv/` itself must point at a `priv/` directory
    /// (rebar3's layout), never at an arbitrary directory such as `~/.ssh`.
    #[test]
    #[cfg(unix)]
    fn stage_priv_dir_only_follows_a_priv_dir_symlink_to_a_priv_dir() {
        let temp = TempDir::new().unwrap();
        let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        fs::create_dir_all(root.join("src_app/priv").as_std_path()).unwrap();
        fs::write(root.join("src_app/priv/x").as_std_path(), "x").unwrap();
        fs::create_dir_all(root.join("dotssh").as_std_path()).unwrap();
        fs::write(root.join("dotssh/id_rsa").as_std_path(), "k").unwrap();
        fs::create_dir_all(root.join("build_app").as_std_path()).unwrap();
        let good = root.join("build_app/priv");
        std::os::unix::fs::symlink(root.join("src_app/priv").as_std_path(), good.as_std_path())
            .unwrap();
        stage_priv_dir(
            &good,
            &root.join("out"),
            PrivSource::Dependency,
            &mut PrivBudget::new(),
        )
        .unwrap();
        assert!(root.join("out/x").is_file());

        fs::create_dir_all(root.join("evil_app").as_std_path()).unwrap();
        let evil = root.join("evil_app/priv");
        std::os::unix::fs::symlink(root.join("dotssh").as_std_path(), evil.as_std_path()).unwrap();
        let err = stage_priv_dir(
            &evil,
            &root.join("out2"),
            PrivSource::Dependency,
            &mut PrivBudget::new(),
        )
        .unwrap_err();
        assert!(err.to_string().contains("not a package's priv/"), "{err}");
        assert!(!root.join("out2/id_rsa").exists());
    }

    /// BT-6932: a file name that is not UTF-8 is copied like any other.
    #[test]
    #[cfg(target_os = "linux")]
    fn copy_package_priv_dir_keeps_a_name_that_is_not_utf8() {
        use std::os::unix::ffi::OsStrExt as _;
        let temp = TempDir::new().unwrap();
        let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let name = std::ffi::OsStr::from_bytes(b"caf\xe9");
        fs::create_dir_all(root.join("lib/priv")).unwrap();
        fs::write(root.join("lib/priv").as_std_path().join(name), "x").unwrap();
        copy_package_priv_dir(&root.join("lib"), &root.join("out")).unwrap();
        assert!(root.join("out").as_std_path().join(name).is_file());
    }

    /// BT-5187: staging stops once the entry or byte budget is spent.
    #[test]
    fn stage_priv_dir_enforces_entry_and_byte_caps() {
        let temp = TempDir::new().unwrap();
        let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let priv_dir = root.join("app/priv");
        fs::create_dir_all(priv_dir.as_std_path()).unwrap();
        for i in 0..3 {
            fs::write(priv_dir.join(format!("f{i}")).as_std_path(), "0123456789").unwrap();
        }
        let err = stage_priv_dir(
            &priv_dir,
            &root.join("out1"),
            PrivSource::Dependency,
            &mut PrivBudget::with_limits(2, u64::MAX),
        )
        .unwrap_err();
        assert!(err.to_string().contains("files and"), "{err}");
        let err = stage_priv_dir(
            &priv_dir,
            &root.join("out2"),
            PrivSource::Dependency,
            &mut PrivBudget::with_limits(100, 25),
        )
        .unwrap_err();
        assert!(err.to_string().contains("bytes in total"), "{err}");
        stage_priv_dir(
            &priv_dir,
            &root.join("out3"),
            PrivSource::Dependency,
            &mut PrivBudget::with_limits(3, 30),
        )
        .unwrap();
    }
}
