# Versioning & Releases

## Single source of truth

`VERSION` at the repo root (e.g., `0.3.0`) is the only place a version is authored. Everything else derives from it at build time — **do not** hand-edit version strings in `.app.src` files, `build_stdlib.rs`, or `editors/liveview/mix.exs`.

How the version flows at build time:

- **Rust:** `build.rs` reads `VERSION` + git state → `BEAMTALK_VERSION` compile-time env var.
- **Erlang:** `.app.src` files use `{vsn, {cmd, "escript ../../../scripts/version.escript"}}`.
- **LiveView IDE (Elixir):** `editors/liveview/mix.exs` reads `VERSION` at compile time, so the `bt_attach` release/Docker tag tracks the toolchain version (BT-2514). It ships on its own release lane (BT-2512), not the core bundle.
- **Build identity (BT-4812):** the same `build.rs` also emits `BEAMTALK_BUILD_ID`, the display string behind `--version`, the REPL banner, and the LSP/MCP server info. A tagged release prints `0.4.0`; edge and nightly builds print `0.4.0-edge+<sha> (<date>)` / `0.4.0-nightly+<sha> (<date>)` (`edge.yml` and `nightly.yml` set `BEAMTALK_BUILD_CHANNEL`); a local checkout prints `0.4.0-dev+<sha> (<date>)`, with `.dirty` after the sha when tracked files have uncommitted changes; a build with no git metadata prints the plain version. `BEAMTALK_BUILD_COMMIT` supplies the commit when there is no `.git`. It is display-only: compare `BEAMTALK_VERSION`, never `BEAMTALK_BUILD_ID`.
- **Edge / nightly builds** (`BEAMTALK_BUILD_CHANNEL` set, tagged or not): version becomes `0.3.0-edge+<short sha>` / `0.3.0-nightly+<short sha>`, in both `BEAMTALK_VERSION` and the Erlang app `vsn`, so a release built by that toolchain reports the same string as `beamtalk --version` in its provenance, `Beamtalk releaseInfo`, `Beamtalk version` and `bin/<name> version` (BT-5378). `beamtalk_build::compose_version` is the rule; `version.escript` applies it too, and a test runs the escript to keep them equal.
- **Dev builds** (not on a git tag, no channel): version becomes `0.3.0-dev+<short sha>`.
- **Release builds** (on a git tag): version is the clean `0.3.0`.

The **Rust toolchain** is pinned in `rust-toolchain.toml`; update it there when upgrading Rust.

## Cutting a release

1. Set `VERSION` to the version being released. After a promoted release `main` already carries the next minor version (step 6), so for that next minor this is usually a no-op. Never move `main`'s `VERSION` back below its development version: a patch for an older minor (e.g. 0.7.1 while `main` is at 0.8.0) sets `VERSION` only on the commit it tags, not on `main`.
2. Update `Cargo.toml` workspace `version` to match (required by Cargo). Then refresh the committed lockfiles that pin the workspace crate versions: run `cargo update --workspace` in the repo root and `cargo update --workspace --manifest-path fuzz/Cargo.toml`, and commit `Cargo.lock` and `fuzz/Cargo.lock` (and `desktop/src-tauri/Cargo.lock` if it pins them). CI's `cargo tree --locked` checks fail on a stale lockfile (BT-5114).
3. Update `CHANGELOG.md`. Pull requests carry their entry in the description (`## Changelog`), and the daily documentation PR copies it into the file, so first bring in the entries of the PRs merged since the last one. Then add a new section following the existing format (Language, Standard Library, Runtime, Tooling, Internal subsections as needed). If the release has breaking changes, bring the [upgrade guide](../beamtalk-upgrading.md) up to date (each breaking entry is in it, or named there as not affecting source code) and link it from the first line of the new section: `Upgrading from <previous>? See the [upgrade guide](docs/beamtalk-upgrading.md).`
4. Update version references in docs: `README.md`, `docs/beamtalk-tooling.md`, `docs/beamtalk-language-features.md`, `docs/repl-protocol.md`, `docs/beamtalk-ddd-model.md`.
5. Before the tag, let a fresh session do a walk-through of the IDE and Willow (`/walk-through`, [`.claude/skills/walk-through/SKILL.md`](../../.claude/skills/walk-through/SKILL.md)), one that built nothing of this release. A finding marked "wrong or lost" is fixed first, or you decide that it can wait. Then run 5,000 new random programs on the release commit ([testing strategy](testing-strategy.md#random-programs-scriptsdevrandom-programs-bt-7135)); a wrong result blocks the tag. Then tag the commit and push the tag: `git tag v<version> && git push origin v<version>`. Do not create the GitHub release by hand: the tag push does it (see below).
6. **After the release is promoted, bump `main` to the next development version.** Open a PR that sets `VERSION` to the next minor version (e.g. `0.7.0` → `0.8.0`), sets the `Cargo.toml` workspace `version` to match, and refreshes the same lockfiles as step 2. Leave the user-facing doc references (step 4) alone: they describe the released version and move when that next version is released. Add an empty `## Unreleased` section at the top of `CHANGELOG.md` if the release did not leave one. When `main`'s upgrade guide is rewritten for the next version, point the links to it in the released version's changelog section to the file at that release's tag (`https://github.com/jamesc/beamtalk/blob/v<version>/docs/beamtalk-upgrading.md`), as the older sections do. In the same PR, move the pin of beamtalk-uat in `.github/workflows/uat-pr.yml` to the newest commit of its `main` (the same SHA in `uses:` and `uat_ref`) and add the label `ci:uat`, which runs the acceptance tests of that commit. An old pin expects old output, so the label is red on every pull request (BT-7451).

   Why: edge and nightly builds report `<VERSION>-edge+<sha>` / `<VERSION>-nightly+<sha>`, and in semver a pre-release sorts *before* its release, so while `VERSION` still names the released version every edge/nightly build sorts below that release (`0.7.0-nightly+<sha>` < `0.7.0`). Anything that orders versions then gets it wrong. beamtalk-uat's J8 upgrade journey picks "the previous release" by semver, so it picked v0.6.0 instead of v0.7.0 until `main` moved to 0.8.0 (BT-5667). `scripts/ci/ci_tool/version_ahead.py` (`bt-ci version-ahead`) enforces this step (BT-5767): it fails unless `VERSION` is strictly greater than the highest published release (pre-releases and drafts do not count). `nightly.yml`'s `publish-nightly` waits on its `version-ahead` job and `edge.yml` runs it before publishing, so a missed bump stops both rolling releases and the error names this step. Step 1 still passes it: until promotion the release is a pre-release, which the check does not count. The nightly LiveView IDE archives embed the same `<VERSION>-nightly+<sha>` as the core bundle (`liveview-release.yml`'s `channel` input).

## Release candidates: build-and-attach, then publish (ADR 0154 § 10)

A `v*` tag push runs `release.yml`, which **builds and attaches** but does not publish:

1. `prepare` creates the GitHub release for the tag as a **pre-release** (never `latest`). An existing pre-release is reused.
2. Every target is built from the tagged commit and attached to it: the five platform bundles and their `.sha256` files, `install.sh` and `install.sh.sha256` (the tagged commit's installer, staged by `scripts/ci/stage-installer.sh`, the same step `edge.yml` and `nightly.yml` use; beamtalk-uat J1 fetches it from the release under test), the `.vsix` (`release-vscode.yml`), the LiveView IDE archives (`liveview-release.yml`) and the desktop installers (`desktop-release.yml`).
3. The IDE image is pushed as `ghcr.io/jamesc/beamtalk-ide:rc-<full sha>` (`liveview-docker.yml`), after a check that `bt_attach version` in it is the version it was built as. Its digest is recorded in the job summary and sent as `ide_image`.
4. `notify-uat` (which waits for the `installer` job) dispatches the payload below to beamtalk-uat.
5. `release-complete` fails the run when any of these jobs failed or was skipped. GitHub shows a run whose jobs were all skipped as green, so without it a release that built nothing looks done. A new job in `release.yml` must be in its `needs`, and needs an `if:` with `!cancelled()` (`test_skipped_ancestors.py` checks both).

Each channel workflow has two entry points, as inputs:

| Workflow | Build-and-attach (tag flow) | Publish (promotion) |
|----------|-----------------------------|---------------------|
| `release-vscode.yml` | `attach_to_release` + `tag` | `publish` + `tag`: publishes the `.vsix` attached to the release to the Marketplace (only when `VSCODE_MARKETPLACE=on`), without rebuilding |
| `liveview-release.yml` | `attach` + `tag` | `publish` + `tag`: re-hashes the attached `beamtalk-ide-*` archives against their sidecars |
| `liveview-docker.yml` | `push_rc` (output `image`, pinned by digest) | `publish` + `image` + `version`: retags that digest as `<version>` and `latest`, without rebuilding |
| `desktop-release.yml` | `attach` + `tag` | `publish` + `tag`: re-hashes the attached `beamtalk-desktop-*` installers against their sidecars |

The archives and installers have no channel of their own: users get them when the release is marked latest.

**The IDE's agent files (BT-7277).** The IDE archives and the desktop app carry a compiled Beamtalk runtime for the coding agent (ADR 0169). Their runners have no Rust, so the Linux build makes these files (`just liveview-agent-files`) and hands them on as the artifact `liveview-agent-files`: in a release the `liveview-ide` and `desktop-app` jobs therefore wait for the `linux` job, and in a nightly they come from its `linux` job. If making them fails, only the IDE's jobs fail, as they find no artifact: the core bundle is published and uat still gets its dispatch. The `linux` job is green all the same, with a note on it, so "Re-run failed jobs" doesn't make the files: run the `linux` job again, which also runs the jobs after it. A run of `liveview-release.yml` or `desktop-release.yml` by hand has no such artifact and builds an IDE without an agent, which says so.

**Nightly IDE archives (BT-5325).** `nightly.yml` has a `liveview-ide` job that calls `liveview-release.yml`'s build-and-attach half with `tag: nightly`, `version: nightly` and `rolling: true`. It attaches `beamtalk-ide-nightly-<platform>.tar.gz` and its `.sha256` for linux-x86_64, linux-arm64, macos-arm64 and macos-x86_64 to the rolling `nightly` release (main only). The job:

- runs after `publish-nightly`, because that job's replace-in-place cleanup drops assets the core build does not ship;
- is not a dependency of `publish-nightly`, so an IDE build failure never holds back the core bundle. It shows as its own failed job, and `notify-uat` still dispatches, listing whichever IDE archives were attached;
- the `nightly` release has no promotion step, so attaching there is publishing: the build job runs `scripts/ci/publish-guard.sh ... rolling` before it builds or uploads. `rolling` lets `nightly.yml` on `main` through as well as `promote.yml` (still only while `RELEASE_PUBLISH_MODE` is `promote`); any other caller is refused.

The previous night's IDE archives are removed when `publish-nightly` replaces the release, so for the minutes until `liveview-ide` finishes (or for good, if it fails) the release has none. A failed leg leaves a partial set, which the payload shows by its missing `beamtalk-ide-nightly-*` names.

**Nightly `.vsix` and IDE image (BT-7006).** `nightly.yml` also calls the build-and-attach halves of `release-vscode.yml` (job `vscode-extension`: the `.vsix` on the `nightly` release, under the extension's own version) and `liveview-docker.yml` (job `ide-image`), so uat tests both every night and not only for a release candidate. The same rules hold as for the IDE archives: main only, after `publish-nightly`, never holding it back, refused by `publish-guard.sh ... rolling` for any other caller. A failed job is red on its own, and the payload then lacks the `.vsix` or `ide_image`. Neither job publishes to the Marketplace or moves `latest` or a version tag.

- The image is `ghcr.io/jamesc/beamtalk-ide:nightly-<full sha>`, for linux/amd64 like the candidate's. `promote.yml` looks up only `rc-<sha>`, so a nightly image can't be promoted. It reports `<VERSION>-nightly+<short sha>`, checked before the push like the candidate's.
- After each push `bt-ci prune-nightly-images` keeps the newest 14 nightly images and deletes the older ones. It deletes only a version whose every tag starts with `nightly-`. If it fails, the step shows a warning and the images stay until the next night.

**Replacing a rolling release's assets (BT-6849).** GitHub can neither replace an asset in place nor rename one over an existing name, and `gh release upload --clobber` deletes the old asset before it uploads the new one, so a name used to answer 404 for the length of an upload. `scripts/ci/publish-rolling-release.sh` therefore uploads every new asset as `incoming-<name>`, then swaps each archive together with its `.sha256` by renaming: the old pair to `outgoing-<name>`, the new pair to its own names. The checksum goes first and comes back last, so an archive never sits next to another build's checksum. The names are missing for four API calls, and the job log says how long that was (`swapped <names> in <N> ms`); `install.sh`'s retries cover it. `outgoing-*` files are deleted at the end. A publish that fails can leave `incoming-*` or `outgoing-*` files on the release; the next publish removes them. If a rename fails, the pair being swapped gets its old files back.

**Merge no workflow change while a nightly runs (BT-5742).** While a run of `nightly.yml` on `main` is going and its `publish-nightly` is not done (about two hours, scheduled or started by hand), don't merge a pull request that changes `.github/workflows/` to `main`: that night's build could not be published. Look at the runs, not at the clock: the cron time is 06:00 UTC, but GitHub often starts it hours later (between 11:37 and 14:30 UTC on 17-23 December 2026). `gh api "repos/jamesc/beamtalk/actions/workflows/nightly.yml/runs?branch=main&per_page=3" --jq '.workflow_runs[] | "\(.status) \(.created_at)"'` lists them. GitHub does not let a workflow's `GITHUB_TOKEN` move the `nightly` or `edge` tag to a commit whose changed workflow files are on no branch any more, and no `permissions:` key allows it. Its rule, documented for the OAuth scope [`workflow`](https://docs.github.com/en/apps/oauth-apps/building-oauth-apps/scopes-for-oauth-apps): a changed workflow file needs no extra permission while the same file (path and contents) exists on another branch. A run on `main`'s newest commit is fine; one whose `nightly.yml` was changed again on `main` in the meantime is refused with `Resource not accessible by integration` (edge run 51502662120, which left `edge` with new files under the old tag). That our token follows this rule is read from our own runs (178 publishes, one refusal), not from the docs.

`bt-ci tag-can-move` therefore asks before any file of the release is touched. If the tag cannot move, the release stays as it was, complete. For `nightly` the run is red: start `nightly.yml` on `main` again. For `edge` it is a notice, since `main` has a newer commit whose own run publishes.

**The branches `rolling-nightly` and `rolling-edge`** keep the workflow files of the build that is being published on a branch, so that a change on `main` in the meantime should no longer matter. `bt-ci hold-workflow-files` moves them: `nightly.yml` in its first job, `edge.yml` right before it publishes. They belong to the workflows; don't delete them, build on them or protect them. Keep to the rule above all the same until a nightly has published although `main`'s workflows changed while it ran: that GitHub counts a branch moved by `GITHUB_TOKEN` is not proven yet. Tests: `test_tag_can_move.py` and `test_hold_workflow_files.py` in `scripts/ci/ci_tool/tests/`, `scripts/ci/test-publish-rolling-release.sh`.

Edge carries no IDE archives.

**Who may publish.** Every publish half first runs `scripts/ci/publish-guard.sh`, which allows only the `promote.yml` workflow on `main` (and, for the `nightly` IDE archives, `.vsix` and IDE image, `nightly.yml` on `main`). `promote.yml` runs the publish halves and marks the release latest after uat passes (see [Promotion](#promotion-adr-0154--10-step-4)). `release.yml` has no publish path: a tag push only builds and attaches to a pre-release.

The repository variable `RELEASE_PUBLISH_MODE` is the owner's kill switch. `scripts/ci/publish-mode.sh` parses it for the guard and for `promote.yml`'s `publish-mode` job; no workflow compares the variable itself. The only accepted value is exactly `promote`, which is set today.

**`legacy` mode was removed** (BT-5394). It was an explicit opt-in under which `release.yml`'s `interim-*` jobs published every channel and marked the release latest on the tag push, without the uat gate. Those jobs (and their `packages: write` grant for the ghcr retag) were deleted once v0.7.0 had been promoted through `promote.yml` end to end (2026-12-04). Setting `RELEASE_PUBLISH_MODE=legacy` now refuses every publish, with an error saying `legacy` was removed. There is no ungated publish path left; to promote without a passing uat gate, use `promote.yml`'s waiver (below), which still goes through the Environment approval.

**The mode fails closed** (BT-5714). Unset, empty, or any other value (`legacy`, `Promote`, `promote ` with a trailing space) is an error that names the accepted value: `promote.yml` fails before `verify`, and every publish half (including the `nightly` IDE archives, `.vsix` and IDE image) is refused. The candidate is still built and attached to its pre-release, and uat is still dispatched, but nothing is published until the owner sets the variable back to `promote`. The comparison is exact and case-sensitive. Check the live value with `gh variable get RELEASE_PUBLISH_MODE --repo jamesc/beamtalk`. To recover a release stopped this way, set the variable and then re-run the failed jobs of the `Promote` run uat's `uat-gate` dispatch started (or wait for that dispatch if uat has not answered yet). A failed Promote `publish-mode` on a `uat-gate` dispatch also files a Linear Bug. Tests: `scripts/ci/test-publish-guard.sh`, which also fails if a workflow compares `vars.RELEASE_PUBLISH_MODE` anywhere but in a step's `env`, if `release.yml` regains an `interim-*` job, a `publish: true` call or a step that marks a release latest, or if any job outside the rc push, the nightly push, the dry-run `discard`, the promote retag and `dev-image.yml` ([the image of the tools](dev-image.md), no part of a release) grants `packages: write`.

**Dry run.** `release.yml`'s `workflow_dispatch` takes a test `tag` (refused if it starts with `v`, so a dry run never touches a real candidate) and runs the tag flow for that tag's commit, but never publishes, never moves `latest` and never dispatches uat; it still builds the uat payload and shows it in the job summary. The image is pushed as `dryrun-<sha>`, never `rc-<sha>`. To test the workflow, dispatch it on your branch with a new test tag that does not start with `v`, e.g. `0.0.0-test.1`: the tag does not need to exist (it is created at the dispatched commit, and a tag not starting with `v` never starts the real flow). With `discard: true`, it afterwards records the pre-release's assets in the summary, then deletes the pre-release, the tag and the `dryrun-<sha>` image (best effort: it needs admin on the package).

### Linux on ARM (`linux-arm64`)

`nightly.yml` and `release.yml` each have a `linux-arm64` job (BT-7443). It builds the package on GitHub's ARM runner, `ubuntu-24.04-arm`, and then runs `scripts/ci/smoke-package.sh`, which installs the package with `install.sh` and uses it: a new project, build, test, start and stop a workspace, make a release and start it. Edge has no package for this platform, and there is no desktop app for it. beamtalk-uat hashes the files but runs no tests on them.

A failure of this job is red but holds nothing back for the other platforms:

- **Nightly:** `publish-nightly` waits for the job. Without its package the nightly is published for the other platforms, and `install.sh --nightly` finds nothing for linux-arm64 until the next good nightly.
- **Release:** `notify-uat` waits for the job, so that a package that was built is in the payload. Without it the release goes on to the gate, and `release-complete` is red. To add the package, use "Re-run failed jobs" **before the promotion**: GitHub then runs `notify-uat` again too. It has to, as `promote.yml` refuses a release with a file that the gate has not seen. After the promotion, don't re-run it: the job would add files that the gate has not seen to the published release. The package then comes with the next release.

When the job has been green in the nightly for a week, it has to pass for a release: add `needs.linux-arm64.result == 'success'` to the condition of `notify-uat` in `release.yml`, and raise the count in `liveview-release.yml`'s publish check from 3 to 4.

## Promotion (ADR 0154 § 10 step 4)

The whole flow (`RELEASE_PUBLISH_MODE` is `promote`):

1. **Pre-release.** A `v*` tag push builds every target and attaches it to a pre-release (above). Nothing is published, and the release is not `latest`.
2. **uat.** `notify-uat` sends `beamtalk-artifact` to beamtalk-uat. uat's Gate run tests the exact attached bytes. When the run completes, uat's `handshake.yml` sends `repository_dispatch: uat-gate` back with `{tag, sha, version, assets, ide_image, result, run_id}`. `result` is `success`, `failure` (also when the private security tests did not run for the candidate, BT-7006; see below) or `inconclusive` (infra-classed reds, where uat re-runs the failed jobs once and sends a fresh dispatch; or a `blocking` perf test with no ratio to the previous release, ADR 0154 amendment of 2026-12-26, which a re-run may not fix). A cancelled Gate run sends nothing.

   **No security results:** if the Gate run itself failed and names "security run not started", mend the cause it gives and re-run it. If not, the private run was started: look at it in beamtalk-uat-security, wait for it, and re-run it if it ended without results. Its results still count for this candidate, and uat then sends a fresh dispatch, so don't cut a new tag for this.
3. **Promote.** `promote.yml` runs on `uat-gate`. It ignores commit statuses (uat's `uat/release/<version>` status is display only) and never uses `GITHUB_SHA`. `bt-ci promote-verify` (`scripts/ci/ci_tool/promote_verify.py`) checks every claim in the payload and refuses unless **all** of these hold:
   - `result` is `success`;
   - the tag still resolves to `sha`, and its release is still a published pre-release;
   - `run_id` is a completed, successful run of uat's `gate.yml` on uat's `main`, started by a `repository_dispatch`, titled `Gate · release · <version>` (so it gated this version), and started after the pre-release was created;
   - that run's **own record of what it tested** matches (BT-5713). uat's `resolve` job downloads every asset once, hashes it and writes a `manifest.json` (beamtalk-uat `lib/resolve.ts`, `schemas/manifest.ts`). It uploads it twice: alone, as `beamtalk-manifest-<run_id>-<attempt>` (a few KB, since beamtalk-uat #109), and inside the `beamtalk-artifact-<run_id>-<attempt>` bundle with every asset (~500 MB). The verifier picks the newest attempt no later than the run's latest one for which resolve uploaded either (a re-run of failed jobs keeps resolve's artifacts; a full re-run makes new ones). For that attempt it downloads `beamtalk-manifest-…`; it reads the bundle only when the manifest artifact does not exist at all (a Gate run from before #109; BT-5759, after GitHub's artifact egress limit refused the 508 MB bundle download for v0.7.0 with HTTP 503). A manifest artifact that exists but is expired, fails to download or does not parse refuses the promotion; the bundle is never a fallback for it. The verifier requires its `tag`, `version`, `sha`, `ide_image` and `{name: sha256}` map to equal the payload's exactly, `source: payload`, `channel: release` and no `unverified` assets. The payload is only a pointer to the run: a `uat-gate` whose hashes differ from what the run tested, for example after assets were replaced with `--clobber` and a new dispatch sent, is refused. The artifact is kept 7 days; after that a candidate needs a fresh Gate run. It is read with the repository secret `UAT_ACTIONS_READ_TOKEN` (a fine-grained token with **Actions: Read** on jamesc/beamtalk-uat) when that is set, else with `github.token`, which may not be allowed to download another repository's artifacts; a refused download refuses the promotion. Any failed `gh api` read is recorded as a refusal reason naming what was being read and the HTTP status (BT-5759): a 401 or 403 on uat's run or artifacts says `UAT_ACTIONS_READ_TOKEN` is bad or lacks permission (or is unset), a 404 from uat says the run or artifact is missing or the token cannot see it, and a 5xx says to re-run the failed jobs later. The job summary shows the passing attempt and the artifact read, and lists the tag, sha and every asset hash the `release-promotion` approval is for;
   - `rc-<sha>` on ghcr resolves to `ide_image` (skipped when `ide_image` is `null`; the image is then not published either);
   - every pre-release asset except the `.sha256` sidecars, re-downloaded and re-hashed, matches the tested hashes, and the set of names is the same: nothing added, nothing missing.

   A refusal fails the run and files a priority-2 Linear **Bug** in team BT, or comments on the open one for that tag. A non-`success` result is refused like the rest. uat triages its own reds, so that Bug is the record that the candidate did not go out.
4. **Publish.** Once verified:
   - `liveview-release.yml` and `desktop-release.yml` re-check the IDE archives and installers against their sidecars.
   - Three jobs then wait for one approval of the `release-promotion` Environment:
     - `release-vscode.yml` publishes the attached `.vsix` to the Marketplace, refusing if its sha256 is not the tested one. Skipped, with a notice, unless `VSCODE_MARKETPLACE=on`.
     - `liveview-docker.yml` retags the tested image digest as `<version>` and `latest`.
     - `make-latest` re-checks every asset's digest against the payload, records the promotion in the release notes and marks the release latest (no longer a pre-release).

     A Marketplace or ghcr failure does not hold back `make-latest`. Recover with **Re-run failed jobs**: `verify` keeps its outputs and is not re-run. A full re-run, or a new dispatch, is refused, because the release is no longer a pre-release.
5. **Post-promotion smoke.** Once the release is latest and the Marketplace and image publishes have succeeded (the image may be skipped), `notify-uat` sends `repository_dispatch: beamtalk-promoted` with `{tag, version, sha}` to beamtalk-uat, using `UAT_DISPATCH_TOKEN`. uat's `post-promotion.yml` runs unflagged J1 on every target.

**A red pre-release is public.** The pre-release and its assets are visible to anyone, and `install.sh --version v<version>` (or a direct download) installs it. Only `latest` and the unflagged install skip it. A red candidate also uses up its version number: never move or re-push the tag (promotion refuses a moved tag), and fix forward with the next patch version. To withdraw a red candidate, delete its release by hand. Leave the tag, so the version stays used.

**Waiver.** To promote a candidate uat did not pass, for example a known infra red or a blocking test that is itself wrong, run **Promote** by hand from `main` (Actions → Promote → Run workflow, or `gh workflow run promote.yml --ref main -f tag=v<version> -f sha=<full sha> -f reason='<why>'`). The waiver:

- skips only the `result` and `run_id` checks. The tag must still resolve to `sha`, and every asset is re-hashed against GitHub's recorded digest. The `rc-<sha>` image is published if it exists.
- needs the same `release-promotion` approval;
- appends the reason, who ran it and the run link to the release notes. Every promotion appends a line there; a uat-gated one links the Gate run instead.

A refused waiver files no Bug: the person who started it is watching the run.

### The Marketplace switch (`VSCODE_MARKETPLACE`)

The project has no Marketplace token yet and does not publish to the VS Code Marketplace (BT-5740). The repository variable `VSCODE_MARKETPLACE` is the owner's switch, read only by `scripts/ci/vscode-marketplace.sh` (exact, lower case):

| Value | Effect |
|---|---|
| `off`, or unset | The Marketplace publish job is skipped, with `::notice::Marketplace publish is off (VSCODE_MARKETPLACE=off); the .vsix is attached to the release`. No `VSCE_PAT` is needed and the `release-promotion` approval is not asked for it. |
| `on` | The publish runs. A missing `VSCE_PAT` fails the run loudly. |
| anything else (`On`, `true`, `off `) | The switch job fails, with an error that names `on` and `off`, and the Marketplace publish does not run. The rest of the run is unaffected: in `promote.yml` the other publish jobs still proceed, and the red `publish-vscode` job (and so no `notify-uat`) is the signal. |

**Unset means `off`**, because publishing to an external store should be opt-in, and the cost of a wrong default is asymmetric: an unset variable that publishes would push a release to a public store, while one that skips only delays it. (`RELEASE_PUBLISH_MODE` fails closed on unset because it chooses which workflow may publish at all; here the safe action is simply not to publish.)

Set it as a **repository** variable (not an Environment variable: the switch job has no Environment, so an Environment-scoped value is not seen and reads as unset). The `.vsix` is built and attached to every GitHub release whatever the switch says. The switch applies to `promote.yml`'s `publish-vscode`, the one publish path, through the job in `release-vscode.yml`. With the switch off, `publish-vscode` is skipped and `notify-uat` still runs. Tests: `scripts/ci/test-vscode-marketplace.sh` (`just test-vscode-marketplace`), which also fails if a workflow compares `vars.VSCODE_MARKETPLACE` anywhere but in a step's `env`.

### Owner setup: the `release-promotion` Environment

These steps need repository admin. They were done before v0.7.0, the first release promoted end to end (2026-12-04); they are kept here to rebuild the setup.

1. **Create the Environment.** Settings → Environments → New environment → `release-promotion`. Or:
   ```bash
   uid="$(gh api users/jamesc --jq .id)"
   jq -n --argjson uid "${uid}" '{reviewers: [{type: "User", id: $uid}],
     deployment_branch_policy: {protected_branches: false, custom_branch_policies: true}}' \
     | gh api -X PUT repos/jamesc/beamtalk/environments/release-promotion --input -
   gh api -X POST repos/jamesc/beamtalk/environments/release-promotion/deployment-branch-policies -f name=main -f type=branch
   ```
2. **Deployment branches:** "Selected branches and tags" with exactly one rule, the branch `main`. No tag rules. Only `promote.yml` references the Environment, and `scripts/ci/publish-guard.sh` refuses any other caller.
3. **Required reviewers:** yourself. Leave "Prevent self-review" off so you can approve your own release. Keep the reviewer for the first three promotions. After that, removing it is your call; the Environment's branch rule and secrets stay either way.
4. **Move the Marketplace token (only when the Marketplace is on):** skip this while `VSCODE_MARKETPLACE` is off or unset, as it is today: there is no token to move. When you start publishing, add `VSCE_PAT` as an Environment secret (`gh secret set VSCE_PAT --env release-promotion --repo jamesc/beamtalk`), then delete the repository secret (`gh secret delete VSCE_PAT --repo jamesc/beamtalk`). The publish job in `release-vscode.yml` reads it from the Environment when promote.yml passes `environment: release-promotion`. An LSP-only Marketplace publish (`release-vscode.yml` by hand) is refused anyway. Then turn the switch on (step 9).
5. **ghcr:** there is no ghcr secret to move. The `<version>`/`latest` retag uses `GITHUB_TOKEN` with `packages: write`, which cannot live in an Environment, so the retag job runs inside `release-promotion`. That gives it the approval and the `main` rule.

   **Residual risk:** this is not credential isolation. `release.yml` keeps `packages: write` on the same `beamtalk-ide` package for the `rc-<sha>` push and the dry-run cleanup, so a run with that grant could technically move `:latest` without the Environment. Those two jobs are the only `packages: write` grants left in `release.yml` (the interim retag job's grant went with the `interim-*` jobs, BT-5394). Full isolation needs a separate rc package, read-only Actions access on `beamtalk-ide`, and a retag PAT held only in the Environment. That is an owner decision, tracked as BT-5393.
6. **Keep as repository secrets:** `UAT_DISPATCH_TOKEN` (`release.yml` sends `beamtalk-artifact` with it, `promote.yml` sends `beamtalk-promoted`) and `LINEAR_API_KEY` (the refusal Bug, while `.github/issue-tracker.json` says `linear`). The Apple signing secrets also stay: they are build secrets, not publish ones.
7. **Gate artifacts:** create a fine-grained token with **Actions: Read** on jamesc/beamtalk-uat only, and save it as the repository secret `UAT_ACTIONS_READ_TOKEN` (`gh secret set UAT_ACTIONS_READ_TOKEN --repo jamesc/beamtalk`). `promote.yml` reads the Gate run and its resolve manifest with it (BT-5713).
8. **uat side:** beamtalk-uat's `BEAMTALK_STATUS_TOKEN` must have Contents: Read and write on jamesc/beamtalk, which `POST /dispatches` needs to send `uat-gate`.
9. **When you start publishing to the Marketplace:** add `VSCE_PAT` as a `release-promotion` Environment secret (step 4) and set `gh variable set VSCODE_MARKETPLACE --body on --repo jamesc/beamtalk`. Until then nothing is needed: unset is `off`.
10. **Switch over last:** `gh variable set RELEASE_PUBLISH_MODE --body promote --repo jamesc/beamtalk` (a variable, not a secret). From then on only `promote.yml` publishes. Unset, or any value but `promote`, publishes nothing (see **The mode fails closed** above).

To check before a real release: push a tag and watch for the `uat-gate` dispatch and the Promote run. The first three promotions stop for your approval, so nothing publishes unreviewed.

## uat dispatch payload (ADR 0154 § 3)

`edge.yml`, `nightly.yml` and `release.yml` each send a `repository_dispatch` to
`jamesc/beamtalk-uat` with `event-type: beamtalk-artifact`, authenticated with the
`UAT_DISPATCH_TOKEN` secret. The payload is built by
`scripts/ci/uat-dispatch-payload.sh` from the assets attached to the GitHub release:

```json
{ "channel": "edge|nightly|release", "version": "0.6.0-edge+c6b28b3",
  "tag": "edge|nightly|v0.6.0", "sha": "<commit>",
  "otp": { "min-major": 28, "max-major": 29 },
  "assets": { "beamtalk-…-linux-x86_64.tar.gz": "<sha256>", "…": "…" },
  "ide_image": "ghcr.io/jamesc/beamtalk-ide@sha256:<digest>" }
```

| Field | Source |
|-------|--------|
| `channel` | the workflow: `edge`, `nightly` or `release` |
| `version` | `<VERSION>-edge+<short sha>` / `<VERSION>-nightly+<short sha>`; for a release the tag without `v` |
| `tag` | `edge`, `nightly`, or the release tag |
| `sha` | the commit the artifacts were built from (`GITHUB_SHA`; for a release, the tagged commit `prepare` resolves) |
| `otp` | `min-major` / `max-major` read from `otp-support.toml` |
| `assets` | asset name → sha256 for every asset on the release except `.sha256` sidecars; `install.sh` is in the map on every channel; for a tag this includes the LiveView IDE archives, the desktop installers and the `.vsix`, for `nightly` the IDE archives and the `.vsix` |
| `ide_image` | the IDE image pinned by digest (`IDE_IMAGE`): `rc-<sha>` for a tag, `nightly-<sha>` for `nightly`; absent for `edge`, or if that image was not pushed |

- **Timing.** `edge` and `nightly` dispatch after the rolling release is updated, and only from `main`. `release` dispatches from `notify-uat` on the tag push (not on `release: published`), after the VS Code, LiveView IDE, IDE image and desktop lanes, so the asset map is complete. It is gated on the platform builds other than linux-arm64 (see [Linux on ARM](#linux-on-arm-linux-arm64)) and the `installer` job (`install.sh` is an asset J1 needs): a failed IDE, desktop or `.vsix` lane contributes no assets but does not stop the dispatch, a failed `installer` does. Each dispatch is its own job (`notify-uat`) so it can be re-run without rebuilding.
- **Runner images.** `release.yml`, `edge.yml`, `nightly.yml`, `liveview-release.yml`, `desktop-release.yml`, `release-vscode.yml` and `liveview-docker.yml` pin `ubuntu-24.04` and `macos-15` (not `*-latest`), because uat tests each target on the image that built it. Bumping an image is a reviewed change on both sides.
- **Legacy event.** `release.yml` no longer sends `beamtalk-release`, and beamtalk-uat's `gate.yml` now accepts only `beamtalk-artifact`: BT-5335 (beamtalk-uat#34) removed the legacy path. The release result comes back as the `uat-gate` dispatch from uat's `handshake.yml` once the Gate run concludes (see [Promotion](#promotion-adr-0154--10-step-4)).
- The payload is tested by `scripts/ci/test-uat-dispatch-payload.sh`, the publish mode, the publish guard and asset check by `scripts/ci/test-publish-guard.sh`, and the Marketplace switch by `scripts/ci/test-vscode-marketplace.sh`, and promotion's verifier by `scripts/ci/ci_tool/tests/test_promote_verify.py` (`just test-promote-verify`).
