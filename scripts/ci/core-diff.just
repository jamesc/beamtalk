# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# The corpus `.core` diff harness, imported by the Justfile (recipes run in the repository
# root as if they stood there). See docs/development/testing-strategy.md § Corpus `.core`
# diff harness. `[gate.core_diff_modes]` of scripts/ci/ci-table.toml names this file.

# BT-6272: the binaries `core-diff-snapshot` runs (`cargo run --bin beamtalk`, which needs
# the compiler port and exec binaries beside it), and nothing else. `build-rust` builds every
# test target as well, which was the largest part of each core-diff job. Not `build-bins`: that
# copies target/debug to target/plain/debug, and `core-diff-relocated` builds into another
# checkout's CARGO_TARGET_DIR.
build-snapshot-bins:
    @echo "🔨 Building the beamtalk binaries..."
    @cargo build --bins --quiet
    @echo "✅ Binaries build complete"

# BT-3509 (ADR 0122 Phase 0): corpus `.core` diff harness. Compiles
# stdlib/src/*.bt, stdlib/test/*.bt + stdlib/test/fixtures/*.bt (via the
# `test` command's own fixture pre-pass), and stdlib/bootstrap-test/*.btscript
# with `.core` retained into OUT_DIR, then normalises away the absolute
# source paths codegen embeds for BEAM stacktraces.
#
# `build-stdlib`/`test`/`test-stdlib` normally treat `.core` as a throwaway
# intermediate on the way to `.beam` and compile it into a tempdir that's
# deleted on exit; `BEAMTALK_CORE_SNAPSHOT_DIR` (read by the shared
# `commands::util::core_output_dir` resolver, so all three call sites share
# one "check the env var, else make a tempdir" implementation) points them
# at OUT_DIR instead, and — for `build-stdlib` only — also bypasses its
# incremental up-to-date skip, since this recipe's whole job is comparing a
# FRESH compile's output.
#
# Every source file's absolute path is embedded into its own `.core` — the
# `'file'` module attribute and a `{'file', Path}` annotation on nearly
# every statement (`CoreErlangGenerator::annotate_with_line`), both there so
# BEAM stacktraces point at the real `.bt` file. That's real behaviour this
# recipe must not change (out of scope per the ADR), so it normalises the
# *snapshot's copy* afterwards instead: every corpus file lives under some
# checkout's `stdlib/`, so collapsing `"<anything>/stdlib/` down to
# `"stdlib/` inside `.core` string literals makes two snapshots of the same
# source, taken from checkouts at different absolute paths, byte-identical.
#
# Every class's `__beamtalk_meta` also bakes in a `beamtalk_version`
# provenance binary derived from `git describe` (ADR 0098 Phase 3) — real
# and desirable in a shipped `.beam`, but exactly the kind of per-build
# noise this harness must not compare on, since the whole point is
# comparing two different commits. Blanked out alongside `otp_release`
# (stable on one machine, but not guaranteed across two CI runners). If
# `__beamtalk_meta` ever grows another provenance field like these two
# (`class_meta.rs`'s `meta_provenance_entries`), add a normalisation rule
# for it here too — nothing catches that automatically.
#
# OUT_DIR may be relative (resolved against the repo root) or absolute.
#
# MODE (BT-3887) is `snapshot-only` (default) or `full`. This harness only
# ever reads the `.core` files, so `snapshot-only` sets
# `BEAMTALK_CORE_SNAPSHOT_ONLY=1` (read by the same `core_output_dir`
# resolver) and each of the three commands returns as soon as its last
# `.core` is written — no `.beam`, no `.app`/generated-source output, no
# test execution (those are `test-beam`'s job). `full` runs the commands to
# completion exactly as before and exists to re-verify the invariant the
# early returns rely on: both modes must leave an identical set of `.core`
# files. `just core-diff-modes` enforces it (CI job `core-diff-modes`).
#
# Linux only, like `test-beam` above: `build-erlang`/`test`/`test-stdlib`
# need the Erlang/OTP toolchain this recipe's dependency chain builds, and
# the normalisation step below uses GNU `sed -i`'s syntax (BSD/macOS sed's
# `-i` takes a mandatory backup-suffix argument, so `-i -E` means something
# different there — this would silently misbehave rather than fail loudly).
[linux]
core-diff-snapshot OUT_DIR MODE="snapshot-only": build-snapshot-bins build-erlang
    #!/usr/bin/env bash
    set -euo pipefail
    case "{{MODE}}" in
        snapshot-only) export BEAMTALK_CORE_SNAPSHOT_ONLY=1 ;;
        full) ;;
        *)
            echo "❌ MODE must be 'snapshot-only' (default) or 'full', got '{{MODE}}'" >&2
            exit 1
            ;;
    esac
    mkdir -p "{{OUT_DIR}}"
    OUT="$(cd "{{OUT_DIR}}" && pwd)"
    REPO_ROOT="$(git rev-parse --show-toplevel)"
    # OUT_DIR gets wiped below (`rm -rf "$OUT"/*`) — refuse anything that
    # isn't clearly a scratch directory of its own, so a careless OUT_DIR
    # (the repo root, `$HOME`, or a parent of either) can't take real files
    # with it.
    if [[ "$OUT" == "$REPO_ROOT" || "$REPO_ROOT" == "$OUT"/* || "$OUT" == "$HOME" || "$HOME" == "$OUT"/* || "$OUT" == "/" ]]; then
        echo "❌ Refusing to use '$OUT' as OUT_DIR — it (or its contents) would be wiped by this recipe, and it looks like the repo root, \$HOME, or an ancestor of either. Pass a scratch directory (e.g. target/core-diff/head)." >&2
        exit 1
    fi
    rm -rf "${OUT:?}"/*
    mkdir -p "$OUT/src" "$OUT/test" "$OUT/bootstrap-test"

    echo "📦 Snapshotting stdlib/src/*.bt ({{MODE}}) ..."
    # A stale ebin/ would make build-stdlib's incremental check moot for
    # nothing (it's already bypassed above) but also mixes this run's
    # .beam files with a previous one's — start clean. Snapshot-only mode
    # writes no .beam and leaves ebin/ untouched, so only `full` needs this.
    if [[ "{{MODE}}" == full ]]; then
        rm -rf runtime/apps/beamtalk_stdlib/ebin
    fi
    BEAMTALK_CORE_SNAPSHOT_DIR="$OUT/src" \
        cargo run --bin beamtalk --quiet -- build-stdlib --quiet --warnings-as-errors

    echo "📦 Snapshotting stdlib/bootstrap-test/*.btscript ..."
    (cd stdlib && BEAMTALK_CORE_SNAPSHOT_DIR="$OUT/bootstrap-test" \
        cargo run --bin beamtalk --quiet -- test-stdlib --warnings-as-errors --quiet)

    echo "📦 Snapshotting stdlib/test/*.bt + stdlib/test/fixtures/*.bt ..."
    (cd stdlib && BEAMTALK_CORE_SNAPSHOT_DIR="$OUT/test" \
        cargo run --bin beamtalk --quiet -- test --warnings-as-errors --quiet)

    echo "🧹 Removing non-.core artifacts (.erl wrappers, .beam) ..."
    find "$OUT" -type f ! -name '*.core' -delete

    echo "🧹 Normalising embedded absolute source paths and build provenance ..."
    find "$OUT" -name '*.core' -print0 \
        | xargs -0 sed -i -E \
            -e 's#"(/[^"]*/)?stdlib/#"stdlib/#g' \
            -e "s/'beamtalk_version' => #\{[^}]*\}#/'beamtalk_version' => <<>>/g" \
            -e "s/'otp_release' => #\{[^}]*\}#/'otp_release' => <<>>/g"
    # BT-4939: `'__beamtalk_method_lines'/0` (and the test fixtures' source
    # paths) embed the absolute path as a binary literal, one
    # `#<N>(8,1,'integer',...)` segment per byte, which the `sed` above cannot
    # match. The script decodes those and rewrites them to the same
    # `stdlib/...` form, and fails if the checkout root still appears anywhere
    # (plain or encoded), so a new checkout-dependent encoding cannot slip in.
    python3 scripts/ci/core_diff_normalise.py --root "$REPO_ROOT" "$OUT"

    count=$(find "$OUT" -name '*.core' | wc -l | tr -d ' ')
    echo "✅ Snapshot written to $OUT ($count .core files)"

# BT-3887: the base side of `core-diff`, on its own so CI can run it only
# on a cache miss. Checks BASE_REF out into a throwaway git worktree and
# runs *that checkout's* `core-diff-snapshot` into OUT_DIR, so the result
# is a pure function of BASE_REF (its sources, compiler and recipe) and
# never of the current checkout — which is what makes it safe to cache by
# SHA. OUT_DIR may be relative (resolved against the repo root) or absolute.
#
# Linux only — see `core-diff-snapshot`'s own tag; this recipe calls it.
[linux]
core-diff-base-snapshot BASE_REF OUT_DIR:
    #!/usr/bin/env bash
    set -euo pipefail
    mkdir -p "{{OUT_DIR}}"
    OUT="$(cd "{{OUT_DIR}}" && pwd)"
    BASE_WORKTREE="$(pwd)/target/core-diff/_base-worktree"

    echo "🔎 Snapshotting {{BASE_REF}} ..."
    # A prior run killed before its own `trap` fired (Ctrl-C, OOM) leaves
    # $BASE_WORKTREE registered in .git/worktrees/ even after its directory
    # is gone — `git worktree add` then refuses the path as already in use.
    # `remove --force`/`prune` clear that registration; both are no-ops on
    # a clean run.
    git worktree remove --force "$BASE_WORKTREE" >/dev/null 2>&1 || true
    git worktree prune
    rm -rf "$BASE_WORKTREE"
    git worktree add --detach --quiet "$BASE_WORKTREE" "{{BASE_REF}}"
    trap 'git worktree remove --force "$BASE_WORKTREE" >/dev/null 2>&1 || true' EXIT
    # $OUT is absolute, so it lands outside the worktree; the base's own
    # `core-diff-snapshot` default MODE applies (full for commits that
    # predate BT-3887, snapshot-only after — identical `.core` either way).
    # BT-4959: mise refuses a `mise.toml` it has not been told to trust, and
    # this worktree is a new path, so `build-erlang` fails there in a fresh
    # session. Trust exactly this worktree, for these commands only, via the
    # environment (nothing is written to the global mise trust store). Safe
    # because the worktree is a checkout of this repository's own BASE_REF,
    # created above by `git worktree add`; nothing else is trusted.
    (cd "$BASE_WORKTREE" && MISE_TRUSTED_CONFIG_PATHS="${MISE_TRUSTED_CONFIG_PATHS:+$MISE_TRUSTED_CONFIG_PATHS:}$BASE_WORKTREE" just core-diff-snapshot "$OUT")

# BT-3509: diffs a fresh corpus `.core` snapshot of the current checkout
# against the same snapshot taken from BASE_REF (default `origin/main`),
# built in its own git worktree so the comparison never mutates either
# checkout. Non-zero exit on any difference. See
# docs/development/testing-strategy.md § Corpus `.core` diff harness.
#
# BASE_REF must itself carry this recipe (`core-diff-snapshot`) — true for
# any commit once this harness has landed on `main`, which is why BT-3509
# is Phase 0 and blocks every other issue in its epic. Comparing a branch
# against a pre-BT-3509 `main` doesn't work for that one bootstrapping PR;
# every use after it does.
#
# BASE_SNAPSHOT (BT-3887), when given, is a directory already holding
# BASE_REF's snapshot (as written by `core-diff-base-snapshot`): the base
# worktree build is skipped and that directory is diffed against HEAD as
# is. CI passes `target/core-diff/base` here after restoring it from an
# `actions/cache` entry keyed on the PR's base SHA (see the `core-diff` job
# in .github/workflows/core-diff.yml) — the base snapshot is a pure function of
# that SHA, so one build per base commit is enough. It is opt-in rather
# than "reuse whatever is lying around" so a local `just core-diff` can
# never silently compare against a stale base from an earlier run.
#
# Linux only — see `core-diff-snapshot`'s own tag; this recipe calls it.
[linux]
core-diff BASE_REF="origin/main" BASE_SNAPSHOT="":
    #!/usr/bin/env bash
    set -euo pipefail
    ROOT="$(pwd)"
    OUT_DIR="$ROOT/target/core-diff"
    HEAD_DIR="$OUT_DIR/head"
    BASE_DIR="$OUT_DIR/base"

    echo "🔎 Snapshotting current checkout (HEAD) ..."
    just core-diff-snapshot "$HEAD_DIR"

    if [[ -n "{{BASE_SNAPSHOT}}" ]]; then
        if ! BASE_DIR="$(cd "{{BASE_SNAPSHOT}}" 2>/dev/null && pwd)"; then
            echo "❌ core-diff: BASE_SNAPSHOT '{{BASE_SNAPSHOT}}' is not a directory" >&2
            exit 1
        fi
        count=$(find "$BASE_DIR" -name '*.core' | wc -l | tr -d ' ')
        if [[ "$count" -eq 0 ]]; then
            echo "❌ core-diff: BASE_SNAPSHOT '$BASE_DIR' holds no .core files — not a snapshot" >&2
            exit 1
        fi
        echo "♻️  Reusing {{BASE_REF}} snapshot at $BASE_DIR ($count .core files); skipping its worktree build"
    else
        just core-diff-base-snapshot "{{BASE_REF}}" "$BASE_DIR"
    fi

    # BT-4939: a base snapshot built by an older `core-diff-snapshot` (or
    # restored from the CI cache) may still carry its own checkout path in the
    # byte-literal source paths. Normalising is idempotent, so re-apply it to
    # both sides: the comparison then never depends on where either was built.
    python3 scripts/ci/core_diff_normalise.py "$BASE_DIR"
    python3 scripts/ci/core_diff_normalise.py "$HEAD_DIR"

    echo "🔬 Diffing {{BASE_REF}} (base) against HEAD ..."
    if diff -ru "$BASE_DIR" "$HEAD_DIR"; then
        echo "✅ core-diff: generated Core Erlang is byte-identical to {{BASE_REF}}"
    else
        echo "❌ core-diff: generated Core Erlang differs from {{BASE_REF}} (see diff above)"
        exit 1
    fi

# BT-3934: enforce the invariant `core-diff-snapshot`'s snapshot-only mode
# relies on — a snapshot-only run leaves exactly the same `.core` files as a
# full run. Snapshots this checkout once in each mode and fails if `diff -r`
# of the two output directories is non-empty (or either is empty). CI's
# `core-diff-modes` job makes the same comparison (`core-diff-compare-ci`), only
# when the three commands' pipelines or these recipes change. A full run
# compiles `.beam`s and executes the tests.
#
# Linux only — see `core-diff-snapshot`'s own tag; this recipe calls it.
[linux]
core-diff-modes OUT_DIR="target/core-diff-modes":
    #!/usr/bin/env bash
    set -euo pipefail
    mkdir -p "{{OUT_DIR}}"
    OUT="$(cd "{{OUT_DIR}}" && pwd)"
    just core-diff-snapshot "$OUT/snapshot-only" snapshot-only
    just core-diff-snapshot "$OUT/full" full
    just core-diff-modes-compare "$OUT/snapshot-only" "$OUT/full"

# BT-6272: the comparison half of `core-diff-modes`, on two snapshots already written
# (`core-diff-snapshot` in each mode).
[linux]
core-diff-modes-compare SNAPSHOT_ONLY FULL:
    @just core-diff-compare core-diff-modes "{{SNAPSHOT_ONLY}}" "{{FULL}}" "snapshot-only and full leave identical .core files" "snapshot-only and full .core outputs differ (see diff above) — a .core write likely moved after a snapshot-only early return"

# BT-6272: shared by the two comparisons. Fails when either side holds no `.core` file (an
# empty pair would diff clean) or `diff -r` of the two directories is non-empty.
[linux]
core-diff-compare LABEL A B OK FAIL:
    #!/usr/bin/env bash
    set -euo pipefail
    for d in "{{A}}" "{{B}}"; do
        # `-print -quit`, not `| grep -q .`: under pipefail, grep exiting on
        # the first match SIGPIPEs find and fails the pipeline.
        if [[ -z "$(find "$d" -name '*.core' -print -quit)" ]]; then
            echo "❌ {{LABEL}}: $(basename "$d") snapshot holds no .core files" >&2
            exit 1
        fi
    done
    if diff -r "{{A}}" "{{B}}"; then
        echo "✅ {{LABEL}}: {{OK}}"
    else
        echo "❌ {{LABEL}}: {{FAIL}}" >&2
        exit 1
    fi

# BT-6272: CI's comparison. DIR holds the three snapshots its `core-diff-modes` job wrote
# (`core-diff-snapshot-only`, `core-diff-full`, `core-diff-relocated`), so that the
# snapshot-only one, which both comparisons need, is taken once; runs both and fails if either does.
[linux]
core-diff-compare-ci DIR="target/core-diff-snapshots":
    #!/usr/bin/env bash
    set -uo pipefail
    rc=0
    just core-diff-modes-compare "{{DIR}}/core-diff-snapshot-only" "{{DIR}}/core-diff-full" || rc=1
    just core-diff-relocation-compare "{{DIR}}/core-diff-snapshot-only" "{{DIR}}/core-diff-relocated" || rc=1
    exit "$rc"

# BT-4939: the self-check behind `core-diff:enforce`. Snapshots this checkout,
# then snapshots a git worktree of the same commit at a different path, and
# fails if the two differ — i.e. if any generated Core Erlang still depends on
# the checkout directory. (`core-diff` compares a PR head against a base built
# in `target/core-diff/_base-worktree`, so this is exactly its situation.)
# Uncommitted changes are not in the worktree, so run it on a clean tree. The
# worktree shares this checkout's cargo target dir, so only the workspace
# crates rebuild. CI makes the same comparison in its `core-diff-modes` job.
#
# Linux only — see `core-diff-snapshot`'s own tag; this recipe calls it.
[linux]
core-diff-relocation OUT_DIR="target/core-diff-relocation":
    #!/usr/bin/env bash
    set -euo pipefail
    mkdir -p "{{OUT_DIR}}"
    OUT="$(cd "{{OUT_DIR}}" && pwd)"
    just core-diff-snapshot "$OUT/here" snapshot-only
    just core-diff-relocated "$OUT/relocated"
    just core-diff-relocation-compare "$OUT/here" "$OUT/relocated"

# BT-6272: the relocated half of `core-diff-relocation`: a snapshot-only snapshot, written
# to OUT_DIR, of a git worktree of HEAD at a different path. The worktree shares this
# checkout's cargo target dir, so only the workspace crates rebuild. It overwrites the
# binaries there: run it after the other snapshots.
# Uncommitted changes are not in the worktree, so run it on a clean tree.
[linux]
core-diff-relocated OUT_DIR="target/core-diff-relocation/relocated":
    #!/usr/bin/env bash
    set -euo pipefail
    ROOT="$(pwd)"
    mkdir -p "{{OUT_DIR}}"
    OUT="$(cd "{{OUT_DIR}}" && pwd)"
    WT_BASE="$ROOT/target/core-diff-relocation/_relocated-worktree"
    WT="$WT_BASE/a/deliberately/different/checkout"
    git worktree remove --force "$WT" >/dev/null 2>&1 || true
    git worktree prune
    rm -rf "$WT_BASE"
    mkdir -p "$(dirname "$WT")"
    git worktree add --detach --quiet "$WT" HEAD
    trap 'git worktree remove --force "$WT" >/dev/null 2>&1 || true' EXIT
    # BT-4959: trust only this worktree's `mise.toml`, for this command only
    # (see `core-diff-base-snapshot`); it is a checkout of this repository's
    # own HEAD, and the global mise trust store is not touched.
    (cd "$WT" && CARGO_TARGET_DIR="$ROOT/target" MISE_TRUSTED_CONFIG_PATHS="${MISE_TRUSTED_CONFIG_PATHS:+$MISE_TRUSTED_CONFIG_PATHS:}$WT" just core-diff-snapshot "$OUT" snapshot-only)

# BT-6272: the comparison half of `core-diff-relocation`: HERE (snapshot-only, this
# checkout) against RELOCATED (`core-diff-relocated`).
[linux]
core-diff-relocation-compare HERE RELOCATED:
    @just core-diff-compare core-diff-relocation "{{HERE}}" "{{RELOCATED}}" "snapshots of one commit from two directories are identical" "snapshots differ by checkout directory (see diff above) — extend scripts/ci/core_diff_normalise.py"
