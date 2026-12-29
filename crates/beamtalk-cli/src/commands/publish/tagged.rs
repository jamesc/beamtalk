// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! A release whose tag is on `origin` and whose version is not in the registry
//! (BT-7384): what is known about it, and `beamtalk publish --resume`, which
//! records it.
//!
//! **DDD Context:** Build System
//!
//! Such a tag comes from a `publish` that stopped before the entry was pushed,
//! or from something else, such as a workflow of the package's repository. The
//! cached clone of the registry tells the two apart where it can: only `publish`
//! leaves an entry there that the registry doesn't have.

use std::time::Duration;

use beamtalk_cli::env::Env;
use beamtalk_package::manifest::{self, ParsedManifest};
use beamtalk_process::outln;
use camino::{Utf8Path, Utf8PathBuf};
use miette::{IntoDiagnostic, Result, WrapErr};

use super::{
    Target, commit_and_push_index, commit_entry_commands, commit_of_tag_on_origin, is_local_tag,
    print_entry, push_index,
};
use crate::commands::deps::registry::{self, RegistryLocation, RegistryRelease};
use crate::commands::git_exec;

/// What a registry index has of one version of a package.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) enum InIndex {
    /// Nothing.
    Absent,
    /// It is in the registry.
    Published,
    /// `publish` wrote it into the clone and did not commit it: the release as the
    /// file has it.
    Uncommitted(RegistryRelease),
    /// It is committed in the clone, and the registry doesn't have the commit:
    /// the release as the commit has it, which is what a push sends. The file may
    /// have been edited since.
    Unpushed(RegistryRelease),
}

impl InIndex {
    /// How to take an entry that is left in a clone out of it.
    pub(super) fn how_to_remove(&self) -> &'static str {
        if matches!(self, Self::Unpushed(_)) {
            "It is committed there, so changing the file is not enough: take it out in a new \
             commit, or drop the commit with 'git reset'"
        } else {
            "Take it out of the file"
        }
    }
}

/// What the index at `index_root` has of `version` of the package `name`.
///
/// A local-directory registry isn't necessarily a git checkout (a CI fixture, a
/// hand-maintained directory), so what is in the file is published, as it is
/// for dependency resolution. In a clone, the file alone proves nothing: the
/// version has to be in what the registry's branch has.
///
/// # Errors
///
/// Returns an error if `git` cannot be run at all.
pub(super) fn in_index(
    index_root: &Utf8Path,
    location: &RegistryLocation,
    name: &str,
    version: &str,
) -> Result<InIndex> {
    let release_in = |content: &str| {
        let entry = registry::parse_index_entry(name, content).ok()?;
        entry.find_version(version).cloned()
    };
    let rel_path = format!("packages/{name}.toml");
    let in_file = std::fs::read_to_string(index_root.join(&rel_path))
        .ok()
        .and_then(|content| release_in(&content));
    if matches!(location, RegistryLocation::LocalDir(_)) {
        return Ok(if in_file.is_some() {
            InIndex::Published
        } else {
            InIndex::Absent
        });
    }

    let committed_at = |revision: &str| -> Result<Option<RegistryRelease>> {
        let shown = git(index_root, &["show", &format!("{revision}:{rel_path}")])?;
        Ok(shown.and_then(|content| release_in(&content)))
    };
    // In the middle of a rebase there is no upstream, and only the branch still
    // holds the unpushed commit.
    for received in ["@{upstream}", "refs/remotes/origin/HEAD"] {
        if committed_at(received)?.is_some() {
            return Ok(InIndex::Published);
        }
    }
    let branches = git(
        index_root,
        &["for-each-ref", "--format=%(refname)", "refs/heads"],
    )?
    .unwrap_or_default();
    for own in std::iter::once("HEAD").chain(branches.lines()) {
        if let Some(release) = committed_at(own)? {
            return Ok(InIndex::Unpushed(release));
        }
    }
    Ok(in_file.map_or(InIndex::Absent, InIndex::Uncommitted))
}

/// The newest clone set aside at `index.kept-N` beside the index that holds an
/// entry of this release which the registry didn't have.
fn kept_clone_with(target: &Target) -> Option<(Utf8PathBuf, InIndex)> {
    if matches!(target.location, RegistryLocation::LocalDir(_)) {
        return None;
    }
    let mut kept: Vec<(u32, Utf8PathBuf)> = target
        .index_root
        .parent()?
        .read_dir_utf8()
        .ok()?
        .filter_map(|entry| {
            let entry = entry.ok()?;
            let n = entry.file_name().strip_prefix("index.kept-")?.parse();
            Some((n.ok()?, entry.path().to_path_buf()))
        })
        .collect();
    kept.sort_unstable_by(|a, b| b.cmp(a));
    kept.into_iter()
        .filter(|(_, clone)| registry::is_own_repository(clone))
        .find_map(|(_, clone)| {
            let found = in_index(&clone, &target.location, target.name(), target.version()).ok()?;
            ensure_entry_is_of_this_release(target, &clone, &found).ok()?;
            matches!(found, InIndex::Uncommitted(_) | InIndex::Unpushed(_))
                .then_some((clone, found))
        })
}

/// Why `publish` stops at a tag that is on `origin`, names `commit`, and whose
/// version is not in the registry; and how to go on.
pub(super) fn explain(
    env: &Env,
    target: &Target,
    in_index: &InIndex,
    commit: &str,
) -> miette::Report {
    let (name, version, tag) = (target.name(), target.version(), &target.tag);
    let resumable = tagged_manifest(target, commit, git_exec::probe_timeout(env));
    let known = format!(
        "Tag '{tag}' already exists on 'origin', but version '{version}' of package '{name}' is \
         not in the registry ({}).",
        target.location
    );

    let left_behind = match in_index {
        InIndex::Uncommitted(_) | InIndex::Unpushed(_) => {
            Some((target.index_root.clone(), in_index.clone()))
        }
        InIndex::Absent | InIndex::Published => kept_clone_with(target),
    };
    if let Some((clone, state)) = left_behind {
        if let Err(other) = ensure_entry_is_of_this_release(target, &clone, &state) {
            return miette::miette!("{known}\n\n  {other}");
        }
        let (what, commit_step) = if matches!(state, InIndex::Uncommitted(_)) {
            let commands = commit_entry_commands(name, version);
            ("not committed", format!("\n    {commands}"))
        } else {
            ("committed but not pushed", String::new())
        };
        // A clone is set aside when it can't be fast-forwarded.
        let push = if clone == target.index_root {
            "git push"
        } else {
            "git pull --rebase && git push"
        };
        let (finish, by_hand) = if resumable.is_ok() {
            (
                "Finish it with:\n    beamtalk publish --resume\n\n  ",
                "Or by hand",
            )
        } else {
            ("", "Finish it by hand")
        };
        return miette::miette!(
            "{known}\n\n  \
             A previous 'beamtalk publish' pushed the tag and stopped before the registry had \
             the entry: a partial failure. The entry is {what}, in the clone of the registry at \
             '{clone}'. Do NOT bump the version: that would abandon the release you already \
             tagged.\n\n  \
             {finish}{by_hand}:\n    cd \"{clone}\"{commit_step}\n    {push}\n\n  \
             See docs/beamtalk-packages.md, \"If step 3 fails\", for details."
        );
    }

    let new_version = "beamtalk version bump patch\n        \
                       git commit -am \"new version\"\n        \
                       beamtalk publish";
    let how = match resumable {
        Ok(_) => format!(
            "There are two ways to go on:\n    \
             - Publish the commit that the tag names. This makes no tag, and with --dry-run it \
             only shows the entry:\n        \
             beamtalk publish --resume\n    \
             - Release what you have now as a new version:\n        {new_version}"
        ),
        Err(why) => format!(
            "'beamtalk publish --resume', which publishes the commit that a tag names, can't do \
             that here: {}.\n\n  \
             You can release what you have now as a new version:\n        {new_version}",
            chain(&why)
        ),
    };
    miette::miette!(
        "{known}\n\n  \
         Something else made the tag, or an earlier 'beamtalk publish' stopped before it wrote \
         the entry. The tag names commit {}; {}.\n\n  {how}",
        short(commit),
        head_from(&target.project_root, commit)
    )
}

/// Run `beamtalk publish --resume`: record a release whose tag is on `origin`
/// already. It makes and moves no tag. The entry says what `beamtalk.toml` says
/// in the tagged commit, since that is what consumers get.
///
/// # Errors
///
/// Returns an error if a preflight fails, if `origin` doesn't have the tag, if
/// the tagged commit is another version or another package, or if updating the
/// registry index fails.
pub fn resume(env: &Env, dry_run: bool) -> Result<()> {
    let target = Target::resolve(env)?;
    let (name, version, tag) = (target.name(), target.version(), &target.tag);

    let in_index = target.in_index()?;
    if in_index == InIndex::Published {
        outln!(
            "{name} v{version} is already in the registry ({}): nothing to do",
            target.location
        );
        return Ok(());
    }

    let timeout = git_exec::network_timeout(env);
    let Some(commit) = commit_of_tag_on_origin(&target.project_root, tag, timeout)? else {
        let how = if is_local_tag(&target.project_root, tag)? {
            format!("It exists only in this clone. Push it first: git push origin {tag}")
        } else {
            "To make it and publish the version, run 'beamtalk publish' without --resume."
                .to_string()
        };
        miette::bail!(
            "Tag '{tag}' is not on 'origin', so there is no release to resume.\n\n  {how}"
        );
    };
    let tagged = tagged_manifest(&target, &commit, timeout)
        .wrap_err_with(|| format!("Cannot publish the commit that tag '{tag}' names"))?;
    let git_identity = target.git_identity()?;
    target.warn(&tagged);

    if dry_run {
        outln!(
            "Tag {tag} is on origin ({}) and names commit {}: no tag would be made",
            target.origin_url,
            short(&commit)
        );
        outln!();
    }
    if in_index == InIndex::Absent {
        let content = target.render_entry(&tagged.package, target.existing_entry.as_ref())?;
        if dry_run {
            print_entry(&target, &content);
            return Ok(());
        }
        target.write_and_record_entry(env, &tagged.package, git_identity, &content)?;
    } else {
        ensure_entry_is_of_this_release(&target, &target.index_root, &in_index)?;
        if dry_run {
            let steps = if matches!(in_index, InIndex::Uncommitted(_)) {
                "commit and push"
            } else {
                "push"
            };
            outln!(
                "Would {steps} the registry index entry '{}'",
                target.entry_path()
            );
            return Ok(());
        }
        let _lock = registry::lock_index(env, &target.location, &target.project_root)?;
        if target.in_index()? != in_index {
            miette::bail!(
                "Another process changed the registry index at '{}' meanwhile. Run \
                 'beamtalk publish --resume' again.",
                target.index_root
            );
        }
        match git_identity {
            Some((author, email)) if matches!(in_index, InIndex::Uncommitted(_)) => {
                commit_and_push_index(env, &target.index_root, name, version, &author, &email)?;
            }
            _ => push_index(env, &target.index_root)?,
        }
    }

    outln!("Published {name} v{version}");
    Ok(())
}

/// Refuse an entry left in `clone` that is of another repository or tag, such as
/// one published from a fork. `state` is what [`in_index`] found there.
fn ensure_entry_is_of_this_release(
    target: &Target,
    clone: &Utf8Path,
    state: &InIndex,
) -> Result<()> {
    let (InIndex::Uncommitted(left) | InIndex::Unpushed(left)) = state else {
        return Ok(());
    };
    if left.git == target.origin_url && left.tag == target.tag {
        return Ok(());
    }
    miette::bail!(
        "The entry of version '{}' that is left in 'packages/{}.toml' in '{clone}' is of tag \
         '{}' in {}, not of tag '{}' in {}.\n\n  \
         {}. Then run 'beamtalk publish' again: it says what is left to do.",
        target.version(),
        target.name(),
        left.tag,
        left.git,
        target.tag,
        target.origin_url,
        state.how_to_remove()
    )
}

/// `beamtalk.toml` of the tagged `commit`, if that is the version and the
/// package of `target`. Gets the commit from `origin` if this clone doesn't have
/// it, and makes no local tag.
fn tagged_manifest(target: &Target, commit: &str, timeout: Duration) -> Result<ParsedManifest> {
    let root = &target.project_root;
    let object = format!("{commit}^{{commit}}");
    if git(root, &["cat-file", "-e", &object])?.is_none() {
        let tag_ref = format!("refs/tags/{}", target.tag);
        git_exec::run(
            &["fetch", "--quiet", "--no-tags", "origin", &tag_ref],
            root.as_std_path(),
            timeout,
        )
        .into_diagnostic()
        .wrap_err_with(|| format!("could not get commit {} from 'origin'", short(commit)))?;
    }
    let Some(content) = git(root, &["show", &format!("{commit}:./beamtalk.toml")])? else {
        miette::bail!("commit {} has no beamtalk.toml", short(commit));
    };
    let manifest = manifest::parse_manifest_text(&content, Utf8Path::new("beamtalk.toml"))
        .wrap_err_with(|| format!("beamtalk.toml of commit {} is not valid", short(commit)))?;
    let package = &manifest.package;
    if package.version != target.version() || package.name != target.name() {
        miette::bail!(
            "beamtalk.toml of commit {} is of {} {}, not of {} {}",
            short(commit),
            package.name,
            package.version,
            target.name(),
            target.version()
        );
    }
    Ok(manifest)
}

/// Where HEAD is, seen from `commit`.
fn head_from(project_root: &Utf8Path, commit: &str) -> String {
    let git = |args: &[&str]| git(project_root, args).ok().flatten();
    let Some(head) = git(&["rev-parse", "HEAD"]) else {
        return "HEAD can't be read".to_string();
    };
    let head = head.trim();
    if head == commit {
        return "HEAD is the same commit".to_string();
    }
    let commits = |n: &str| format!("{n} commit{}", if n == "1" { "" } else { "s" });
    let range = format!("{commit}...HEAD");
    let counts = git(&["rev-list", "--left-right", "--count", &range]);
    let distance = match counts.as_deref().and_then(|c| c.trim().split_once('\t')) {
        Some(("0", after)) => format!(", {} after it", commits(after)),
        Some((before, "0")) => format!(", {} before it", commits(before)),
        Some((theirs, ours)) => format!(
            ", on another branch ({} only there, {} only in the tag)",
            commits(ours),
            commits(theirs)
        ),
        None => String::new(),
    };
    format!("HEAD is {}{distance}", short(head))
}

/// What `git args` prints in `dir`, or `None` if it exits with an error.
fn git(dir: &Utf8Path, args: &[&str]) -> Result<Option<String>> {
    let out = git_exec::run_local_unchecked(args, dir.as_std_path())
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to run git in '{dir}'"))?;
    Ok(out.success.then_some(out.stdout))
}

fn short(commit: &str) -> &str {
    commit.get(..7).unwrap_or(commit)
}

fn chain(error: &miette::Report) -> String {
    let causes: Vec<String> = error.chain().map(ToString::to_string).collect();
    causes.join(": ")
}

#[cfg(test)]
mod tests {
    use super::super::run;
    use super::super::tests::{
        TestFixture, configure_git_identity, file_url, flat_err, git_stdout, setup,
    };
    use super::*;
    use crate::commands::test_support::{run_git, utf8};
    use beamtalk_workspace::test_cwd::with_cwd;
    use serial_test::serial;
    use tempfile::TempDir;

    fn publish(fixture: &TestFixture) -> Result<()> {
        with_cwd(utf8(&fixture.library), || run(&Env::from_process(), false))
    }

    fn resume_in(fixture: &TestFixture, dry_run: bool) -> Result<()> {
        with_cwd(utf8(&fixture.library), || {
            resume(&Env::from_process(), dry_run)
        })
    }

    /// What `publish` says of the fixture's tag.
    fn said(fixture: &TestFixture) -> String {
        flat_err(&publish(fixture).unwrap_err())
    }

    /// Tag HEAD and push the tag, as a workflow of the package would.
    fn tag_and_push(fixture: &TestFixture) {
        let library = fixture.library.path();
        run_git(library, &["tag", "-a", "v0.1.0", "-m", "Release 0.1.0"]);
        run_git(library, &["push", "origin", "v0.1.0"]);
    }

    /// Commit `text` as a change of the package.
    fn change(fixture: &TestFixture, file: &str, text: &str) {
        std::fs::write(fixture.library.path().join(file), text).unwrap();
        run_git(fixture.library.path(), &["add", "."]);
        run_git(fixture.library.path(), &["commit", "-m", "a change"]);
    }

    fn set_in_manifest(fixture: &TestFixture, from: &str, to: &str) {
        let manifest =
            std::fs::read_to_string(fixture.library.path().join("beamtalk.toml")).unwrap();
        assert!(manifest.contains(from), "{manifest}");
        change(fixture, "beamtalk.toml", &manifest.replace(from, to));
    }

    /// Write the entry that `publish` would, into the cached clone.
    fn write_entry(fixture: &TestFixture) -> Utf8PathBuf {
        let origin = git_stdout(fixture.library.path(), &["remote", "get-url", "origin"]);
        write_entry_from(fixture, &origin)
    }

    fn write_entry_from(fixture: &TestFixture, git: &str) -> Utf8PathBuf {
        let index = fixture.index_dir();
        let entry = format!(
            "name = \"yaml\"\n\n[[versions]]\nversion = \"0.1.0\"\ngit = \"{git}\"\n\
             tag = \"v0.1.0\"\n"
        );
        std::fs::write(index.join("packages/yaml.toml"), entry).unwrap();
        index
    }

    fn commit_entry(index: &Utf8Path) {
        configure_git_identity(index.as_std_path());
        run_git(index.as_std_path(), &["add", "."]);
        run_git(index.as_std_path(), &["commit", "-m", "Publish yaml"]);
    }

    /// Somebody else publishes to the registry.
    fn push_to_registry(fixture: &TestFixture, path: &str, text: &str) {
        let other = TempDir::new().unwrap();
        let url = file_url(fixture.index_bare.path());
        run_git(other.path(), &["clone", &url, "."]);
        configure_git_identity(other.path());
        std::fs::write(other.path().join(path), text).unwrap();
        run_git(other.path(), &["add", "."]);
        run_git(other.path(), &["commit", "-m", "from elsewhere"]);
        run_git(other.path(), &["push", "origin", "HEAD:main"]);
    }

    /// The entry of the package in the registry itself, not in a clone.
    fn in_registry(fixture: &TestFixture) -> Option<String> {
        let entry = ["--git-dir=.", "show", "main:packages/yaml.toml"];
        git(&utf8(&fixture.index_bare), &entry).unwrap()
    }

    /// All tags of the clone and of `origin`, with what they name.
    fn tags(fixture: &TestFixture) -> [String; 2] {
        let library = fixture.library.path();
        [
            git_stdout(library, &["for-each-ref", "refs/tags"]),
            git_stdout(library, &["ls-remote", "--tags", "origin"]),
        ]
    }

    /// Resume, and check that the registry got the entry and no tag changed.
    fn assert_resumes(fixture: &TestFixture) -> String {
        let before = tags(fixture);
        resume_in(fixture, true).unwrap();
        assert_eq!(in_registry(fixture), None, "--dry-run published");
        resume_in(fixture, false).unwrap();
        assert_eq!(tags(fixture), before);
        let entry = in_registry(fixture).expect("no entry in the registry");
        assert!(entry.contains("version = \"0.1.0\""), "{entry}");
        assert!(said(fixture).contains("already been published"));
        // Again is no error, and changes nothing.
        resume_in(fixture, false).unwrap();
        assert_eq!(in_registry(fixture).as_ref(), Some(&entry));
        entry
    }

    #[test]
    #[serial(cwd)]
    fn an_uncommitted_entry_is_a_partial_failure() {
        let fixture = setup("yaml", "0.1.0", None);
        tag_and_push(&fixture);
        let index = write_entry(&fixture);

        let msg = said(&fixture);
        assert!(msg.contains("partial failure"), "{msg}");
        assert!(msg.contains("Do NOT bump the version"), "{msg}");
        assert!(msg.contains("beamtalk publish --resume"), "{msg}");
        let by_hand = format!(
            "cd \"{index}\" git add packages/yaml.toml && \
             git commit -m \"Publish yaml v0.1.0\" git push See"
        );
        assert!(msg.contains(&by_hand), "{msg}");

        assert_resumes(&fixture);
    }

    /// The file of an earlier release is committed; the block of this one isn't.
    #[test]
    #[serial(cwd)]
    fn an_uncommitted_block_in_a_published_file_is_a_partial_failure() {
        let fixture = setup("yaml", "0.1.0", None);
        tag_and_push(&fixture);
        let old = "name = \"yaml\"\n\n[[versions]]\nversion = \"0.0.9\"\n\
                   git = \"https://example.test/yaml\"\n";
        push_to_registry(&fixture, "packages/yaml.toml", old);
        let msg = said(&fixture);
        assert!(!msg.contains("partial failure"), "{msg}");
        write_entry(&fixture);
        let msg = said(&fixture);
        assert!(msg.contains("The entry is not committed"), "{msg}");
    }

    #[test]
    #[serial(cwd)]
    fn an_unpushed_entry_only_needs_the_push() {
        let fixture = setup("yaml", "0.1.0", None);
        tag_and_push(&fixture);
        let index = write_entry(&fixture);
        commit_entry(&index);

        let msg = said(&fixture);
        assert!(msg.contains("partial failure"), "{msg}");
        assert!(msg.contains("committed but not pushed"), "{msg}");
        let by_hand = format!("cd \"{index}\" git push See");
        assert!(msg.contains(&by_hand), "{msg}");
        assert!(!msg.contains("git commit"), "{msg}");

        assert_resumes(&fixture);
    }

    /// The registry moved on, so the refresh sets the clone with the unpushed
    /// commit aside.
    #[test]
    #[serial(cwd)]
    fn an_entry_in_a_kept_clone_is_found_there() {
        let fixture = setup("yaml", "0.1.0", None);
        tag_and_push(&fixture);
        let index = write_entry(&fixture);
        commit_entry(&index);
        push_to_registry(&fixture, "packages/json.toml", "name = \"json\"\n");

        for _ in 0..2 {
            let msg = said(&fixture);
            assert!(msg.contains("partial failure"), "{msg}");
            let kept = index.with_file_name("index.kept-1");
            let by_hand = format!("cd \"{kept}\" git pull --rebase && git push See");
            assert!(msg.contains(&by_hand), "{msg}");
        }

        assert_resumes(&fixture);
    }

    /// BT-7384: a workflow made the tag, and nothing was ever published.
    #[test]
    #[serial(cwd)]
    fn a_tag_on_head_without_an_entry_gives_both_ways() {
        let fixture = setup("yaml", "0.1.0", Some("YAML parsing"));
        tag_and_push(&fixture);

        let msg = said(&fixture);
        for guess in ["partial failure", "Do NOT", "git push"] {
            assert!(!msg.contains(guess), "{guess}: {msg}");
        }
        assert!(msg.contains("HEAD is the same commit"), "{msg}");
        assert!(msg.contains("beamtalk publish --resume"), "{msg}");
        assert!(msg.contains("beamtalk version bump patch"), "{msg}");

        let entry = assert_resumes(&fixture);
        assert!(entry.contains("YAML parsing"), "{entry}");
    }

    /// The entry says what the tagged commit says, not what HEAD does.
    #[test]
    #[serial(cwd)]
    fn a_tag_on_an_older_commit_is_published_as_it_was() {
        let fixture = setup("yaml", "0.1.0", Some("As tagged"));
        tag_and_push(&fixture);
        let tagged = git_stdout(fixture.library.path(), &["rev-parse", "HEAD"]);
        set_in_manifest(&fixture, "As tagged", "As it is now");
        change(&fixture, "README.md", "more");
        let head = git_stdout(fixture.library.path(), &["rev-parse", "HEAD"]);

        let msg = said(&fixture);
        let position = format!(
            "The tag names commit {}; HEAD is {}, 2 commits after it.",
            short(&tagged),
            short(&head)
        );
        assert!(msg.contains(&position), "{msg}");

        let entry = assert_resumes(&fixture);
        assert!(entry.contains("As tagged"), "{entry}");
    }

    /// The tag was made elsewhere, on a commit that this clone doesn't have.
    #[test]
    #[serial(cwd)]
    fn a_tag_that_this_clone_does_not_have_is_fetched_but_not_made() {
        let fixture = setup("yaml", "0.1.0", None);
        let other = TempDir::new().unwrap();
        let origin = git_stdout(fixture.library.path(), &["remote", "get-url", "origin"]);
        run_git(other.path(), &["clone", "--branch", "main", &origin, "."]);
        configure_git_identity(other.path());
        run_git(
            other.path(),
            &["commit", "--allow-empty", "-m", "elsewhere"],
        );
        run_git(other.path(), &["tag", "v0.1.0"]);
        run_git(other.path(), &["push", "origin", "v0.1.0"]);

        let msg = said(&fixture);
        assert!(msg.contains("1 commit before it"), "{msg}");
        assert_resumes(&fixture);
        assert_eq!(tags(&fixture)[0], "");
    }

    #[test]
    #[serial(cwd)]
    fn a_tag_on_a_commit_of_another_version_is_refused() {
        let fixture = setup("yaml", "0.0.9", None);
        tag_and_push(&fixture);
        set_in_manifest(&fixture, "0.0.9", "0.1.0");

        let msg = said(&fixture);
        assert!(msg.contains("is of yaml 0.0.9, not of yaml 0.1.0"), "{msg}");
        assert!(msg.contains("beamtalk version bump patch"), "{msg}");

        for dry_run in [true, false] {
            let err = resume_in(&fixture, dry_run).unwrap_err();
            let msg = chain(&err);
            assert!(msg.contains("is of yaml 0.0.9, not of yaml 0.1.0"), "{msg}");
        }
        assert_eq!(in_registry(&fixture), None);
    }

    #[test]
    #[serial(cwd)]
    fn resume_without_a_tag_on_origin_is_refused() {
        let fixture = setup("yaml", "0.1.0", None);
        let msg = flat_err(&resume_in(&fixture, false).unwrap_err());
        assert!(msg.contains("no release to resume"), "{msg}");
        run_git(fixture.library.path(), &["tag", "v0.1.0"]);
        let before = tags(&fixture);
        let msg = flat_err(&resume_in(&fixture, false).unwrap_err());
        assert!(msg.contains("git push origin v0.1.0"), "{msg}");
        assert_eq!(tags(&fixture), before);
        assert_eq!(in_registry(&fixture), None);
    }

    /// An entry left in the shared clone from another repository isn't pushed,
    /// and nobody is told to push it.
    #[test]
    #[serial(cwd)]
    fn resume_does_not_push_an_entry_of_another_repository() {
        let fixture = setup("yaml", "0.1.0", None);
        tag_and_push(&fixture);
        let index = write_entry_from(&fixture, "https://example.test/fork");
        let msg = said(&fixture);
        assert!(msg.contains("https://example.test/fork"), "{msg}");
        assert!(!msg.contains("git push"), "{msg}");
        assert!(!msg.contains("partial failure"), "{msg}");
        let msg = flat_err(&resume_in(&fixture, false).unwrap_err());
        assert!(msg.contains("https://example.test/fork"), "{msg}");
        assert_eq!(in_registry(&fixture), None);

        // Committed, and then changed or taken out only in the file: a push would
        // still send the commit.
        commit_entry(&index);
        for corrected in [true, false] {
            if corrected {
                write_entry(&fixture);
            } else {
                std::fs::remove_file(index.join("packages/yaml.toml")).unwrap();
            }
            for msg in [
                said(&fixture),
                flat_err(&resume_in(&fixture, false).unwrap_err()),
            ] {
                assert!(msg.contains("https://example.test/fork"), "{msg}");
                assert!(msg.contains("git reset"), "{msg}");
                assert!(!msg.contains("git push"), "{msg}");
            }
            assert_eq!(in_registry(&fixture), None);
        }

        // The same in a clone that was set aside: it has nothing of this release.
        push_to_registry(&fixture, "packages/json.toml", "name = \"json\"\n");
        let msg = said(&fixture);
        assert!(index.with_file_name("index.kept-1").is_dir());
        assert!(msg.contains("There are two ways"), "{msg}");
    }

    /// Without a tag, an entry left in the clone is of no release.
    #[test]
    #[serial(cwd)]
    fn an_unpublished_entry_without_a_tag_stops_publish() {
        let fixture = setup("yaml", "0.1.0", None);
        let index = write_entry(&fixture);
        let msg = said(&fixture);
        assert!(msg.contains("never reached the registry"), "{msg}");
        assert!(msg.contains("out of the file"), "{msg}");
        commit_entry(&index);
        let msg = said(&fixture);
        assert!(msg.contains("changing the file is not enough"), "{msg}");
        assert_eq!(tags(&fixture), ["", ""]);
    }

    /// A plain directory as the registry: what is in the file is published.
    #[test]
    #[serial(cwd)]
    fn resume_writes_to_a_local_registry() {
        let fixture = setup("yaml", "0.1.0", None);
        let registry = TempDir::new().unwrap();
        std::fs::create_dir_all(registry.path().join("packages")).unwrap();
        let directory = utf8(&registry).as_str().replace('\\', "/");
        set_in_manifest(&fixture, &file_url(fixture.index_bare.path()), &directory);
        tag_and_push(&fixture);

        let msg = said(&fixture);
        assert!(!msg.contains("partial failure"), "{msg}");
        assert!(msg.contains("beamtalk publish --resume"), "{msg}");

        resume_in(&fixture, false).unwrap();
        let entry = std::fs::read_to_string(registry.path().join("packages/yaml.toml")).unwrap();
        assert!(entry.contains("version = \"0.1.0\""), "{entry}");
        assert!(said(&fixture).contains("already been published"));
    }
}
