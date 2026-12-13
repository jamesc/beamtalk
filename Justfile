# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

# Beamtalk build tasks
# Run `just` to see all available recipes
# Run `just <recipe>` to execute a specific task

# Use bash on Unix and PowerShell on Windows for all commands
set shell := ["bash", "-uc"]
set windows-shell := ["powershell.exe", "-NoLogo", "-NoProfile", "-Command"]

# BT-3235: pin epmd's bind address for every recipe that shells out to
# rebar3/mix/erl (build-erlang, test-runtime, perf, dialyzer, ...). epmd is a
# per-user singleton daemon: whichever process starts it first wins its bind
# posture for the rest of the session, and epmd's own default (no -address)
# is *all* interfaces (ADR 0091 Decision 5, finding F1) — the same gap
# `beamtalk-workspace`'s `resolve_epmd_address` and `startup_command.rs`
# already close for workspace-node launches. On a shared dev box running
# concurrent toolchain invocations (several agent worktrees building/testing
# at once), an unpinned `rebar3 eunit`/`compile` can auto-start a genuinely
# promiscuous epmd before this pin ever gets a chance to apply — closing the
# gap here removes this project's own tooling as a source of that. Respects
# an operator-set ERL_EPMD_ADDRESS (e.g. a trusted private-network address)
# rather than clobbering it, matching `resolve_epmd_address`'s own fallback.
export ERL_EPMD_ADDRESS := env_var_or_default("ERL_EPMD_ADDRESS", "127.0.0.1")

# BT-5729: the EUnit recipes give the two-node tests a private epmd, never the
# host's shared one on 4369 (`erl` maps ERL_EPMD_PORT to `-epmd_port`, and the
# harness starts its `epmd -daemon` on that port; see
# beamtalk_dist_test_helper:ensure_distribution/0, which refuses 4369). An
# ERL_EPMD_PORT already set wins; BEAMTALK_TEST_EPMD_PORT picks another default.
test_epmd_port := env_var_or_default("BEAMTALK_TEST_EPMD_PORT", "4373")

# Default recipe (list all tasks)
default:
    @just --list

# Diagnose the dev environment (toolchain, cloud egress proxy, hex-bridge,
# BEAM package-fetch reachability). Fast, safe to run anytime; the decisive
# check is whether Erlang can actually fetch packages through the bridge —
# `curl` working does NOT mean rebar3/mix will. See scripts/cloud-doctor.sh.
[unix]
doctor:
    @bash scripts/cloud-doctor.sh

# ═══════════════════════════════════════════════════════════════════════════
# Quick Commands (CI equivalents)
# ═══════════════════════════════════════════════════════════════════════════

# The slow tier of the Rust tests as a nextest filterset (see `test-rust` and
# `test-corpus`): in the three compiler packages only, the lib/unit tests whose
# module path says agreement or corpus, and the integration binaries that are
# nothing but such proofs. Scoped by package so that a same-named test in another
# crate (beamtalk-examples' class_corpus)
# stays in the fast tier, where its own crate's changes run it; the gate that
# decides when this tier runs (scripts/ci/corpus-gate.sh) watches these three
# crates plus the stdlib/ and examples/ sources the corpora compile and the
# runtime's shared conformance fixtures the `*_matches_shared_corpus` tests read.
corpus_tests := "package(/^beamtalk-(core|codegen|repl)$/) & (test(/agreement|_corpus|^repl_local_producer::/))"

# The cheap part of the corpus tier (BT-5033): the tests that read the runtime's
# shared cross-language fixtures (`runtime/apps/*/test/fixtures/*.json`), found
# by the naming convention the `*_matches_shared_corpus` and
# `*_match_the_corpus` tests follow. (`_conformance` also selects a reader, but
# only one that is corpus-tier already; fast-tier `*_conformance` readers run
# in test-rust anyway.) A few seconds once the test binaries are built, against
# ~33 runner-minutes for the whole tier, so ci.yml's `test-rust` job runs it on
# a PR that touches a fixture or the Rust crates that read them, with no
# `ci:corpus` label needed. `test-corpus` still runs these (they are a subset
# of `corpus_tests`).
fixture_reader_tests := "(" + corpus_tests + ") & test(/shared_corpus|match_the_corpus|_conformance/)"

# Run local CI checks: everything ci.yml runs, except the recipes listed CI-only
# (with a reason) in scripts/ci/ci-recipes.toml, which also maps each CI job to its
# recipes; `just check-ci-recipes` (part of `lint`) fails when ci.yml calls a recipe
# that is neither reachable from `ci` nor on that list (BT-6047).
#
# After one shared `build`, the independent groups below run concurrently, each
# logging to target/ci-logs/<group>.log, and the failed groups' logs are printed
# at the end. Within a group the recipes run one after another, so the groups are
# drawn around what must not overlap: ci-group-erlang owns runtime/_build (rebar3),
# ci-group-workspace boots workspaces, ci-group-cluster starts its own nodes. The
# groups that start BEAM nodes get their own epmd (ERL_EPMD_PORT) so one group's
# `epmd -kill` or node-name check never sees another's. `just ci-serial` runs the
# same groups one after another, for bisecting a failure that only shows in parallel.
[unix]
ci: build
    #!/usr/bin/env bash
    set -uo pipefail
    mkdir -p target/ci-logs
    rm -f target/ci-logs/*.log target/ci-logs/*.status
    pids=()
    names=()
    ci_group() {
        local group="$1" epmd_port="$2"
        names+=("$group")
        (
            start=$SECONDS
            # The two CPU-bound Rust groups yield to the groups that start BEAM nodes,
            # whose tests have timeouts (a compiler-port call, a node boot) that a
            # starved process misses.
            case "$group" in ci-group-rust|ci-group-release|ci-group-relocation) prio="nice -n 10" ;; *) prio="" ;; esac
            if ERL_EPMD_PORT="$epmd_port" $prio just "$group" > "target/ci-logs/$group.log" 2>&1; then rc=0; else rc=$?; fi
            echo "$rc $((SECONDS - start))" > "target/ci-logs/$group.status"
            exit "$rc"
        ) &
        pids+=("$!")
        echo "▶ started $group (epmd port $epmd_port, log target/ci-logs/$group.log)"
    }
    ci_group ci-group-rust 4380
    ci_group ci-group-release 4385
    ci_group ci-group-static 4381
    ci_group ci-group-lang 4382
    ci_group ci-group-erlang {{ test_epmd_port }}
    ci_group ci-group-workspace 4383
    ci_group ci-group-cluster 4384
    failed=0
    for i in "${!pids[@]}"; do
        wait "${pids[$i]}" || true
    done
    # core-diff-relocation builds a relocated worktree into this checkout's target/
    # dir, overwriting the debug binaries and test executables every other group is
    # using, so it runs alone, once they are done.
    ci_group ci-group-relocation 4386
    wait "${pids[-1]}" || true
    echo
    for group in "${names[@]}"; do
        read -r rc secs < "target/ci-logs/$group.status" || { rc=1; secs=0; }
        if [ "$rc" -eq 0 ]; then
            echo "✅ $group (${secs}s)"
        else
            echo "❌ $group (${secs}s)"
            failed=1
        fi
    done
    if [ "$failed" -ne 0 ]; then
        for group in "${names[@]}"; do
            read -r rc secs < "target/ci-logs/$group.status" || rc=1
            if [ "$rc" -ne 0 ]; then
                echo; echo "════ $group (last 200 lines of target/ci-logs/$group.log) ════"
                tail -n 200 "target/ci-logs/$group.log"
            fi
        done
        exit 1
    fi
    echo "✅ just ci: every group passed"

# The same groups as `ci`, one after another (BT-6047): `just ci-serial` is what
# `just ci` used to be, for telling a real failure from one that needs the overlap.
[unix]
ci-serial: build
    #!/usr/bin/env bash
    set -euo pipefail
    ci_group() { ERL_EPMD_PORT="$2" just "$1"; }
    ci_group ci-group-rust 4380
    ci_group ci-group-release 4385
    ci_group ci-group-static 4381
    ci_group ci-group-lang 4382
    ci_group ci-group-erlang {{ test_epmd_port }}
    ci_group ci-group-workspace 4383
    ci_group ci-group-cluster 4384
    ci_group ci-group-relocation 4386

# ci group (BT-6047): the Rust test tiers. No BEAM node at test time. Every group runs
# one `just` per recipe: several recipes take *ARGS, which would swallow the names
# after them.
[unix]
ci-group-rust:
    just test-rust
    just --no-deps test-corpus
    just --no-deps test-hermetic-home

# ci group (BT-6047): the release-build and Core Erlang snapshot checks, each of which
# builds in its own target dir or worktree.
[unix]
ci-group-release:
    just --no-deps check-release-build
    just --no-deps core-diff-modes

# ci group (BT-6047): `core-diff-relocation` alone. It points CARGO_TARGET_DIR at this
# checkout's target/ while building a worktree at another path, which rewrites the
# binaries and test executables in it, so `ci` runs it after every other group.
[unix]
ci-group-relocation:
    just --no-deps core-diff-relocation

# ci group (BT-6047): the checks that read generated files or sources, and the
# editor-extension tests. `build` already ran, hence verify-generated-builtins
# (the diff) rather than check-generated-builtins (build, then the diff).
[unix]
ci-group-static:
    just check-cli-reference
    just --no-deps verify-generated-builtins
    just --no-deps check-codegen-boundary
    just --no-deps check-surface-drift
    just --no-deps test-grammar
    just --no-deps test-github-extension
    just --no-deps test-vscode

# ci group (BT-6047): the Beamtalk-language suites (`beamtalk test` and friends),
# the examples and the learning guide.
[unix]
ci-group-lang:
    just --no-deps test-stdlib
    just --no-deps test-bunit
    just --no-deps test-metamorphic
    just --no-deps test-examples
    just --no-deps build-examples
    just --no-deps test-learn
    just --no-deps verify-threaded-ir

# ci group (BT-6047): everything that uses runtime/_build (rebar3), serially. `lint`
# is here because it runs Dialyzer (lint-erlang), as do EUnit and the install smoke
# test; two rebar3 runs in one _build collide. test-install runs without its
# dependencies, which would rewrite the stdlib beams and runtime build the other
# groups are using: only the release binaries it needs are built (into target/release).
[unix]
ci-group-erlang:
    just lint
    just --no-deps test-runtime
    just build-rust-release
    just --no-deps test-install

# ci group (BT-6047): the suites that boot a workspace.
[unix]
ci-group-workspace:
    just --no-deps test-integration
    just --no-deps test-mcp
    just --no-deps test-parity
    just --no-deps test-repl-protocol

# ci group (BT-6047): the same-host cluster e2e, which starts and stops its own epmd.
[unix]
ci-group-cluster:
    just --no-deps test-cluster

[windows]
ci: build clippy fmt-check-rust test test-corpus verify-threaded-ir test-integration test-mcp test-parity test-repl-protocol check-surface-drift

# Run local CI checks, skipping the slow suites when the diff (vs origin/main,
# plus uncommitted changes) doesn't touch paths that could affect them. Names every
# recipe `ci` reaches (`just check-ci-recipes` fails otherwise), runs the cheap ones
# always and the rest by path. GitHub Actions runs the same recipes as their own
# jobs regardless — skipping them here trades a same-machine safety net for faster
# local iteration, not a coverage gap. Force `just ci` instead when in doubt.
[unix]
ci-changed:
    #!/usr/bin/env bash
    set -euo pipefail
    just build
    just lint
    # BT-3149: `verify-threaded-ir`'s prerequisites (test-stdlib, test-bunit)
    # are already run here as part of `test`'s own dependency graph, in the
    # dev profile (debug_assertions on) — any ThreadedIr (ADR 0111) `verify()`
    # violation across the codegen paths this changed set touches already
    # hard-panics right here. No separate `just verify-threaded-ir` call
    # follows: same "would just recompile the same corpus for zero new
    # detection" reasoning `verify-threaded-ir`'s own doc comment gives for
    # why ci.yml's `test-beam` job doesn't add one either — it applies
    # doubly here, since (unlike that job) `test` isn't even scoped by the
    # changed-files check below.
    just test
    just check-cli-reference
    just check-generated-builtins
    just check-codegen-boundary
    just check-surface-drift
    just test-examples
    just build-examples
    just test-learn

    merge_base="$(git merge-base HEAD origin/main 2>/dev/null || true)"
    if [[ -n "$merge_base" ]]; then
      changed_files="$(git diff --name-only "$merge_base"...HEAD; git status --porcelain | awk '{print $2}')"
    else
      changed_files="$(git status --porcelain | awk '{print $2}')"
    fi

    matches_any() {
      local file
      while IFS= read -r file; do
        [[ -z "$file" ]] && continue
        for pattern in "$@"; do
          # shellcheck disable=SC2053
          [[ "$file" == $pattern ]] && return 0
        done
      done <<< "$changed_files"
      return 1
    }

    # Scoped to the actual workspace/REPL server surface, not all of runtime/
    # or stdlib/ — those are already covered by `just test` (test-runtime,
    # test-stdlib, test-bunit) above, which run regardless.
    WORKSPACE_PATTERNS=(
      'runtime/apps/beamtalk_workspace/*'
      'crates/beamtalk-cli/src/commands/workspace/*'
      'crates/beamtalk-cli/src/repl_startup.rs'
      'crates/beamtalk-cli/tests/repl_protocol.rs'
      'crates/beamtalk-mcp/*' 'tests/repl-protocol/*'
    )
    PARITY_PATTERNS=(
      'crates/beamtalk-parity-tests/*' 'crates/beamtalk-lsp/*'
      'crates/beamtalk-mcp/*' 'runtime/apps/beamtalk_workspace/*'
      'crates/beamtalk-cli/src/commands/workspace/*'
    )
    CLUSTER_PATTERNS=(
      'examples/cluster/*' 'runtime/*' 'crates/beamtalk-cli/src/commands/workspace/*'
    )
    ERLANG_PATTERNS=( 'runtime/*' 'stdlib/*' 'scripts/validate_specs.escript' )
    RUST_PATTERNS=( 'crates/*' 'Cargo.toml' 'Cargo.lock' 'Justfile' '.github/workflows/*' 'scripts/ci/*' )
    INSTALL_PATTERNS=( 'scripts/install*' 'scripts/ci/package-release.sh' 'crates/beamtalk-cli/*' 'runtime/*' 'Justfile' )

    if matches_any "${WORKSPACE_PATTERNS[@]}"; then
      just test-integration
      just test-mcp
      just test-repl-protocol
    else
      echo "⏭️  workspace/MCP/REPL-protocol paths untouched — skipping test-integration/test-mcp/test-repl-protocol (CI's test-integration-a/-b jobs still run them)"
    fi

    if matches_any "${PARITY_PATTERNS[@]}"; then
      just test-parity
    else
      echo "⏭️  REPL/MCP/CLI/LSP paths untouched — skipping test-parity (CI's test-integration-b job still runs it)"
    fi

    if matches_any "${CLUSTER_PATTERNS[@]}"; then
      just test-cluster
    else
      echo "⏭️  cluster/runtime paths untouched — skipping test-cluster (CI's test-cluster job still runs it)"
    fi

    if matches_any "${ERLANG_PATTERNS[@]}"; then
      just dialyzer
      just dialyzer-specs
    else
      echo "⏭️  runtime/stdlib paths untouched — skipping dialyzer/dialyzer-specs (CI's test-dialyzer job still runs them)"
    fi

    if matches_any "${RUST_PATTERNS[@]}"; then
      just test-hermetic-home
      just check-release-build
      just core-diff-modes
      just core-diff-relocation
    else
      echo "⏭️  Rust/Cargo/recipe paths untouched — skipping test-hermetic-home/check-release-build/core-diff-* (CI runs them on the same gate)"
    fi

    if matches_any "${INSTALL_PATTERNS[@]}"; then
      just test-install
    else
      echo "⏭️  install/launcher paths untouched — skipping test-install (CI's test-install job still runs it)"
    fi

    just test-grammar
    just test-github-extension
    just test-vscode

    # The Rust corpus tier (`test-corpus`, ~10 min on 4 cores) runs only when
    # scripts/ci/corpus-gate.sh says the changed paths can affect it; ci.yml's
    # `changes` job calls the same script, so the path list has one home.
    if printf '%s\n' "$changed_files" | scripts/ci/corpus-gate.sh; then
      just test-corpus
    else
      echo "⏭️  compiler crates, stdlib/, examples/ and runtime fixtures untouched — skipping the Rust corpus tier (just test-corpus; CI's test-corpus job runs the same gate)"
    fi

# Windows: path-based skip logic below is unix-only for now — run the full suite.
[windows]
ci-changed: ci

# Clean all build artifacts (Rust, Erlang, VS Code, caches, examples)
[unix]
clean: clean-rust clean-erlang clean-vscode
    @rm -rf runtime/_build 2>/dev/null || true
    @rm -rf target/llvm-cov 2>/dev/null || true
    @rm -rf examples/build 2>/dev/null || true
    @echo "✅ All build artifacts cleaned"

# Clean all build artifacts (Rust, Erlang, VS Code, caches, examples)
[windows]
clean: clean-rust clean-erlang clean-vscode
    if (Test-Path runtime\_build) { Remove-Item -Recurse -Force runtime\_build }
    if (Test-Path target\llvm-cov) { Remove-Item -Recurse -Force target\llvm-cov }
    if (Test-Path examples\build) { Remove-Item -Recurse -Force examples\build }
    @echo "✅ All build artifacts cleaned"

# ═══════════════════════════════════════════════════════════════════════════
# Build Tasks
# ═══════════════════════════════════════════════════════════════════════════

# Build all targets (Rust + Erlang + stdlib + the MCP example corpus)
build: build-stdlib build-corpus

# Build Rust workspace
build-rust:
    @echo "🔨 Building Rust workspace..."
    @cargo build --all-targets --quiet
    @echo "✅ Rust build complete"

# Build in release mode (Rust + Erlang)
build-release: build-rust-release build-erlang

# Build Rust in release mode
#
# BT-4749: deliberately NOT `--all-targets`. That flag builds the test targets,
# which activates dev-dependencies, and a dev-dependency's `features = ["test"]`
# (e.g. beamtalk-repl -> beamtalk-codegen) is then unified into the *library*
# that the shipped binaries link — compiling the fault registry and test probes
# into the release `beamtalk`. `just check-release-build` rejects `--all-targets`
# on any release build command (this recipe, release.yml, nightly.yml) and checks
# the resolved release graph and binaries for leaked test features.
build-rust-release:
    @echo "🔨 Building Rust workspace (release)..."
    @cargo build --release --quiet
    @echo "✅ Rust release build complete"

# BT-4749: the release workspace build must be warning-free AND must not carry
# test-only code. Builds into its own target dir (RUSTFLAGS differ from a normal
# build, so sharing target/release would force a full rebuild of it) and fails
# if a release build command passes --all-targets, any workspace crate's `test`
# feature is enabled in the release graph, or a fault-injection/probe symbol is
# linked into the shipped binaries.
# Unix-only (needs `nm`); Linux CI runs it.
[unix]
check-release-build:
    #!/usr/bin/env bash
    set -euo pipefail
    # 0. The commands that actually produce the shipped binaries must not
    #    build the test targets (--all-targets, --tests, --benches, --examples):
    #    that activates dev-dependencies and unifies their `test` features into
    #    the libraries. This recipe builds its own way, so scan the real release
    #    build commands. Best-effort and line-based (a `\`-continued command
    #    is not seen); steps 1-2 below check this recipe's own build. `[ ]`
    #    keeps this line from matching itself; grep exit 1 is "no match", but
    #    any other non-zero is a failed scan and must not read as "no leak".
    dev_flags='--(all-targets|tests?|benches|bench|examples?)'
    rc=0
    grep -nE "cargo[ ]build[^#]*(${dev_flags}[^#]*--release|--release[^#]*${dev_flags})" Justfile .github/workflows/*.yml scripts/ci/*.sh || rc=$?
    case $rc in
        0) echo "❌ a release build builds test targets (see above); that unifies dev-dependency 'test' features into the shipped binaries"; exit 1 ;;
        1) ;;
        *) echo "❌ could not scan the release build commands (grep exit $rc)"; exit 1 ;;
    esac
    echo "🔍 Checking the release workspace build (warnings denied)..."
    dir=target/release-check
    RUSTFLAGS="-D warnings" cargo build --release --workspace --locked --quiet --target-dir "$dir"
    # 1. Resolved features (linker-independent, covers every crate and every
    #    gated module): in the graph a release build resolves (normal + build
    #    edges, no dev), no workspace crate may have a `test*` feature on. A
    #    dev-dependency's `features = ["test"]` only shows up here if something
    #    (e.g. `--all-targets`) activated it. Capture first so a `cargo tree`
    #    failure cannot read as "no leak".
    tree="$(cargo tree --workspace --locked -e normal,build,features --prefix none)"
    [ -n "$tree" ] || { echo "❌ cargo tree printed nothing; cannot check resolved features"; exit 1; }
    if grep -E '^beamtalk[a-z-]* feature "test' <<<"$tree" | sort -u; then
        echo "❌ a workspace crate's 'test' feature is enabled in the release graph (see above)"
        exit 1
    fi
    # 2. Second line of defence on the binaries themselves. The linker drops
    #    unreferenced code, so this only sees test code production code calls:
    #    the codegen fault registry and the dropped-assignment probe (called
    #    from cfg-gated blocks in production modules), not e.g. core's
    #    test_helpers. Without nm it would inspect nothing and still pass.
    command -v nm >/dev/null || { echo "❌ nm not found; cannot inspect the release binaries"; exit 1; }
    leak_re='beamtalk_codegen::core_erlang::(fault::registry|dropped_assignment_probe)::'
    # Scan every binary the release packages, read from the one list that
    # package-release.sh ships so the two cannot drift apart.
    bins="$(sed -n 's/^BINARIES=(\(.*\))$/\1/p' scripts/ci/package-release.sh)"
    [ -n "$bins" ] || { echo "❌ could not read BINARIES from scripts/ci/package-release.sh"; exit 1; }
    leaked=0
    for name in $bins; do
        bin="$dir/release/$name"
        [ -f "$bin" ] || { echo "❌ $bin not built"; exit 1; }
        syms="$(nm -C "$bin")"
        if grep -E "$leak_re" <<<"$syms"; then
            echo "❌ $bin links test-only code (a crate's 'test' feature leaked into the release build)"
            leaked=1
        fi
    done
    [ "$leaked" = 0 ] || exit 1
    echo "✅ Release build is warning-free and carries no test-only code"

# Build the LSP server
build-lsp:
    @echo "🔨 Building LSP server..."
    @cargo build -p beamtalk-lsp --quiet
    @echo "✅ LSP server built: target/debug/beamtalk-lsp"

# Unix-only: uses chmod, du for atomic binary staging
# Build VS Code extension for local development (debug LSP, no .vsix packaging)
[unix]
build-vscode: build-lsp
    #!/usr/bin/env bash
    set -euo pipefail
    echo "🔨 Building VS Code extension for local development..."
    if ! command -v npm >/dev/null 2>&1; then
        echo "❌ npm not found (needed for VS Code extension)"
        exit 1
    fi
    if [ ! -f target/debug/beamtalk-lsp ]; then
        echo "❌ Debug LSP binary not found at target/debug/beamtalk-lsp"
        echo "   Build first: just build-lsp"
        exit 1
    fi
    mkdir -p editors/vscode/bin
    TMP_BIN="editors/vscode/bin/.beamtalk-lsp.tmp.$$"
    cp target/debug/beamtalk-lsp "${TMP_BIN}"
    chmod +x "${TMP_BIN}"
    mv -f "${TMP_BIN}" editors/vscode/bin/beamtalk-lsp
    echo "   Bundled debug beamtalk-lsp ($(du -h editors/vscode/bin/beamtalk-lsp | cut -f1))"
    cd editors/vscode
    npm ci --quiet
    npm run compile
    echo "✅ VS Code extension built for local install from editors/vscode"

# Build VS Code extension for local development (debug LSP, no .vsix packaging)
[windows]
build-vscode: build-lsp
    @echo "🔨 Building VS Code extension for local development..."
    if (!(Get-Command npm -ErrorAction SilentlyContinue)) { Write-Error "npm not found"; exit 1 }
    if (!(Test-Path target\debug\beamtalk-lsp.exe)) { Write-Error "Debug LSP binary not found — run: just build-lsp"; exit 1 }
    New-Item -ItemType Directory -Force -Path editors\vscode\bin | Out-Null
    Copy-Item target\debug\beamtalk-lsp.exe editors\vscode\bin\beamtalk-lsp.exe
    @echo "   Bundled debug beamtalk-lsp.exe"
    Push-Location editors\vscode; try { npm install --quiet; if ($LASTEXITCODE -ne 0) { throw "npm install failed" }; npm run compile; if ($LASTEXITCODE -ne 0) { throw "npm run compile failed" } } finally { Pop-Location }
    @echo "✅ VS Code extension built for local install from editors/vscode"

# Build and deploy VS Code extension to the locally-installed extension directory.
# Finds the first matching beamtalk.beamtalk-* dir under ~/.vscode-server*/extensions/.
# Copies JS output and LSP binary so the extension host picks up changes on next reload.
[linux]
dev-deploy-vscode: build-vscode
    #!/usr/bin/env bash
    set -euo pipefail
    EXT_DIR=$(ls -d ~/.vscode-server*/extensions/beamtalk.beamtalk-* 2>/dev/null | head -1)
    if [ -z "${EXT_DIR}" ]; then
        echo "❌ No installed beamtalk extension found under ~/.vscode-server*/extensions/"
        echo "   Install the extension first, then re-run."
        exit 1
    fi
    echo "📦 Deploying to ${EXT_DIR}"
    cp editors/vscode/out/*.js "${EXT_DIR}/out/"
    cp target/debug/beamtalk-lsp "${EXT_DIR}/bin/beamtalk-lsp"
    echo "✅ Deployed JS + LSP to ${EXT_DIR}"
    echo "   Reload the VS Code extension host (Ctrl+Shift+P → 'Restart Extension Host') to pick up changes."

# ═══════════════════════════════════════════════════════════════════════════
# LiveView IDE (editors/liveview — Attach topology, BT-2401)
# ═══════════════════════════════════════════════════════════════════════════

# Fetch the LiveView app's Mix deps (routes through the hex bridge in cloud
# sessions, where HEX_MIRROR points at the local proxy). Run once after clone.
[unix]
[working-directory: 'editors/liveview']
web-setup:
    @echo "📦 Fetching LiveView (editors/liveview) deps..."
    ELIXIR_ERL_OPTIONS="${ELIXIR_ERL_OPTIONS:-+fnu}" mix deps.get
    @echo "✅ Deps fetched. Run 'cd editors/liveview && mix assets.setup' once to"
    @echo "   install the esbuild + tailwind binaries (downloaded on first use)."

# Run the LiveView IDE against a running workspace (Attach topology).
# Discovers the workspace's node name + cookie file via the CLI, exports
# BT_WORKSPACE_NODE / BT_WORKSPACE_COOKIE_FILE (a path, never the cookie:
# BT-5730), then starts Phoenix on :4000.
#   just web <workspace-name>
[unix]
web name:
    #!/usr/bin/env bash
    set -euo pipefail
    # `|| true` so a missing/stopped workspace (non-zero exit) falls through to
    # the friendly message below instead of aborting under `set -e`/pipefail.
    node=$(cargo run --bin beamtalk --quiet -- workspace status "{{name}}" 2>/dev/null | awk '/^Node:/ {print $2}' || true)
    if [ -z "${node:-}" ]; then
      echo "❌ Workspace '{{name}}' is not running." >&2
      echo "   Start it first: beamtalk workspace create {{name}} --background --persistent" >&2
      exit 1
    fi
    # The cookie lives at ~/.beamtalk/workspaces/<id>/cookie, where <id> is the
    # node short name minus the beamtalk_workspace_ prefix.
    id="${node#beamtalk_workspace_}"; id="${id%@*}"
    cookie_file="${HOME}/.beamtalk/workspaces/${id}/cookie"
    if [ ! -f "${cookie_file}" ]; then
      echo "❌ Workspace cookie not found at ${cookie_file}" >&2
      exit 1
    fi
    export BT_WORKSPACE_NODE="${node}"
    export BT_WORKSPACE_COOKIE_FILE="${cookie_file}"
    unset BT_WORKSPACE_COOKIE
    export ELIXIR_ERL_OPTIONS="${ELIXIR_ERL_OPTIONS:-+fnu}"
    echo "🌐 LiveView IDE → ${node}  (http://localhost:4000)"
    cd editors/liveview
    exec mix phx.server

# Run the LiveView IDE as a NON-LOCALHOST authenticated front (ADR 0091).
# Like `web`, but starts the server in prod mode behind OIDC + HTTPS, with the
# dist cookie provisioned to Phoenix as an INFRASTRUCTURE SECRET (a file), never
# exposed to a browser. Distribution stays internal (co-located/loopback by
# default; see docs/deployment/remote-liveview-ide.md for the private-interface
# option). Prereqs (fail fast if missing):
#   SECRET_KEY_BASE  — `mix phx.gen.secret` (signs the session cookie)
#   PHX_HOST         — the IDE's public hostname (behind your TLS terminator)
#   OIDC config      — ~/.beamtalk/ide.toml or BT_OIDC_* env (else boot fails closed)
#   just web-remote <workspace-name>
[unix]
web-remote name:
    #!/usr/bin/env bash
    set -euo pipefail
    : "${SECRET_KEY_BASE:?set SECRET_KEY_BASE — generate with: mix phx.gen.secret}"
    : "${PHX_HOST:?set PHX_HOST to the IDE's public hostname (TLS-terminated)}"
    node=$(cargo run --bin beamtalk --quiet -- workspace status "{{name}}" 2>/dev/null | awk '/^Node:/ {print $2}' || true)
    if [ -z "${node:-}" ]; then
      echo "❌ Workspace '{{name}}' is not running." >&2
      echo "   Start it first: beamtalk workspace create {{name}} --background --persistent" >&2
      exit 1
    fi
    id="${node#beamtalk_workspace_}"; id="${id%@*}"
    cookie_file="${HOME}/.beamtalk/workspaces/${id}/cookie"
    if [ ! -f "${cookie_file}" ]; then
      echo "❌ Workspace cookie not found at ${cookie_file}" >&2
      exit 1
    fi
    # The cookie is an infra secret shared between the two trusted hosts — the
    # server reads it from the file (never from its env, which its children
    # would inherit) and uses it ONLY for the Phoenix↔workspace dist link;
    # it is never placed in a page, assign, or URL (browser ↔ Phoenix is HTTPS).
    export BT_WORKSPACE_NODE="${node}"
    export BT_WORKSPACE_COOKIE_FILE="${cookie_file}"
    unset BT_WORKSPACE_COOKIE
    export ELIXIR_ERL_OPTIONS="${ELIXIR_ERL_OPTIONS:-+fnu}"
    export PHX_SERVER=true
    export MIX_ENV=prod
    export PORT="${PORT:-8443}"
    # Remote recipe: listen beyond loopback. Boot refuses this without OIDC (BT-5065).
    export BT_ATTACH_BIND_IP="${BT_ATTACH_BIND_IP:-::}"
    echo "🔒 Remote LiveView IDE → ${node}  (https://${PHX_HOST}:${PORT}, OIDC)"
    echo "   Dist link is internal infrastructure; keep it off untrusted networks (ADR 0091)."
    cd editors/liveview
    mix deps.get --only prod
    mix assets.deploy
    exec mix phx.server

# Build a self-contained, ERTS-embedded release of the LiveView IDE (BT-2513).
# Bundles JS+CSS (minified, digested) and produces a runnable release in
# dist-liveview/ at the repo root — no Elixir/Mix needed on the host. This is
# the artifact the packaging lane ships (BT-2515 archive, BT-2516 Docker),
# separate from the core `just dist` bundle (BT-2512), which is why it does
# not share the dist/ directory (`just dist` wipes it).
#   just dist-liveview
[unix]
[working-directory: 'editors/liveview']
dist-liveview:
    #!/usr/bin/env bash
    set -euo pipefail
    export ELIXIR_ERL_OPTIONS="${ELIXIR_ERL_OPTIONS:-+fnu}"
    export MIX_ENV=prod
    echo "📦 Building LiveView IDE release (bt_attach)..."
    mix deps.get --only prod
    mix assets.setup
    mix assets.deploy
    rm -rf ../../dist-liveview
    mix release --overwrite --path ../../dist-liveview
    # phx.digest (part of assets.deploy) writes digested copies and
    # cache_manifest.json into priv/static/ alongside the tracked originals.
    # The release embeds its own copies, so restore the source tree.
    mix phx.digest.clean --all
    echo "✅ LiveView IDE release ready in dist-liveview/"
    echo "   Run: dist-liveview/bin/server <workspace-id>   (resolves node+cookie like 'just web')"
    echo "   Or:  PHX_SERVER=true SECRET_KEY_BASE=... dist-liveview/bin/bt_attach start"

# Windows counterpart of dist-liveview above (BT-2988) — same build, via
# PowerShell (a shebang recipe, like the bash version above, so each step
# shares one process/cwd — `just`'s non-shebang Windows recipes start a fresh
# shell per line, which would silently drop MIX_ENV between steps here).
#
# No `ELIXIR_ERL_OPTIONS=+fnu`: that flag tells Erlang to interpret filenames
# as UTF-8 on filesystems that don't tag an encoding (Linux); Windows
# filenames are always native UTF-16, so the flag is a Unix-only concern —
# not verified against a real Windows `mix release` boot (no Windows sandbox
# was available to develop this against), flagged per BT-2988's "document
# Windows-specific gaps" acceptance criterion rather than guessed at silently.
[windows]
[working-directory: 'editors/liveview']
dist-liveview:
    #!powershell.exe
    $ErrorActionPreference = "Stop"
    $env:MIX_ENV = "prod"
    Write-Output "📦 Building LiveView IDE release (bt_attach)..."
    mix deps.get --only prod
    if ($LASTEXITCODE -ne 0) { exit $LASTEXITCODE }
    mix assets.setup
    if ($LASTEXITCODE -ne 0) { exit $LASTEXITCODE }
    mix assets.deploy
    if ($LASTEXITCODE -ne 0) { exit $LASTEXITCODE }
    if (Test-Path ../../dist-liveview) { Remove-Item -Recurse -Force ../../dist-liveview }
    mix release --overwrite --path ../../dist-liveview
    if ($LASTEXITCODE -ne 0) { exit $LASTEXITCODE }
    # phx.digest (part of assets.deploy) writes digested copies and
    # cache_manifest.json into priv/static/ alongside the tracked originals.
    # The release embeds its own copies, so restore the source tree.
    mix phx.digest.clean --all
    if ($LASTEXITCODE -ne 0) { exit $LASTEXITCODE }
    Write-Output "✅ LiveView IDE release ready in dist-liveview/"
    Write-Output "   Run: PORT=... BT_ATTACH_BIND_IP=... BT_ATTACH_NODE_SUFFIX=... BT_WORKSPACE_NODE=... BT_WORKSPACE_COOKIE_FILE=... SECRET_KEY_BASE=... PHX_SERVER=true dist-liveview\bin\bt_attach.bat start"
    Write-Output "   (no bin\server equivalent — beamtalk-desktop-broker's Windows spawn path sets these directly, BT-2988)"

# Usage: just dist-desktop-platform appimage,deb
# Build the desktop app (Tauri shell, ADR 0097) bundle(s) for specific Tauri
# bundle targets (BT-2987). Needs the Tauri toolchain — `cargo install
# tauri-cli --version "^2.0.0"` plus, on Linux, the webkit2gtk-4.1/glib/gtk3
# dev packages listed in desktop/README.md. Bundles a freshly-built
# dist-liveview/ release as a Tauri resource, so run `just dist-liveview`
# first (or after any editors/liveview change). Same recipe
# .github/workflows/desktop-release.yml runs in CI, per platform.
#
# The app version is overridden from the repo's VERSION file via `--config`
# (a merge patch, not an in-place edit of tauri.conf.json — its own committed
# "0.1.0" is just a fallback for `cargo tauri dev`) so shipped .deb/.dmg/.app
# metadata never drifts from the version every other release artifact uses.
[unix]
dist-desktop-platform bundles:
    #!/usr/bin/env bash
    set -euo pipefail
    if [ ! -x dist-liveview/bin/server ]; then
        echo "❌ dist-liveview/bin/server not found. Run 'just dist-liveview' first."
        exit 1
    fi
    if ! command -v cargo-tauri >/dev/null 2>&1; then
        echo "❌ cargo-tauri not found. Install: cargo install tauri-cli --version \"^2.0.0\""
        exit 1
    fi
    VERSION="$(tr -d '[:space:]' < VERSION)"
    echo "📦 Building desktop app v${VERSION} ({{bundles}})..."
    cd desktop
    cargo tauri build --bundles "{{bundles}}" --config "{\"version\":\"${VERSION}\"}"
    echo "✅ Desktop app bundle(s) in desktop/src-tauri/target/release/bundle/"

# Usage: just dist-desktop-platform msi,nsis
# Windows counterpart of dist-desktop-platform above (BT-2988) — same recipe,
# via PowerShell. Tauri's Windows bundle targets are `msi` (WiX) and `nsis`
# (NSIS installer .exe); see desktop-release.yml's Windows leg for which of
# these actually ship. Checks for `dist-liveview\bin\bt_attach.bat` (the
# Windows entry point — no `bin\server`, BT-2988) rather than `bin/server`.
#
# Passes `--config` a temp *file path*, not an inline JSON string
# (adversarial-review follow-up): Windows PowerShell 5.1 (what
# `powershell.exe` is — not PowerShell 7's `pwsh`) does not re-escape
# embedded double quotes when building a native command's argv
# (`PSNativeCommandArgumentPassing` didn't exist before 7.2), so the
# bash sibling recipe's inline-JSON trick
# (`--config "{\"version\":\"$VERSION\"}"`) reaches `cargo-tauri.exe` here
# as literal `{version:0.4.0}` — invalid JSON, breaking the whole Windows
# build with a confusing serde error. Writing the JSON to a file with a
# PowerShell cmdlet (`Set-Content`, not a native exe) sidesteps that argv
# escaping entirely; `--config <path>` is Tauri CLI's documented alternate
# form for exactly this.
[windows]
dist-desktop-platform bundles:
    #!powershell.exe
    $ErrorActionPreference = "Stop"
    if (!(Test-Path dist-liveview/bin/bt_attach.bat)) {
        Write-Output "❌ dist-liveview/bin/bt_attach.bat not found. Run 'just dist-liveview' first."
        exit 1
    }
    if (!(Get-Command cargo-tauri -ErrorAction SilentlyContinue)) {
        Write-Output '❌ cargo-tauri not found. Install: cargo install tauri-cli --version "^2.0.0"'
        exit 1
    }
    $version = (Get-Content VERSION -Raw).Trim()
    Write-Output "📦 Building desktop app v$version ({{bundles}})..."
    Set-Location desktop
    $configPath = Join-Path $env:TEMP "beamtalk-tauri-config-$PID.json"
    Set-Content -Path $configPath -Value "{`"version`":`"$version`"}" -NoNewline
    try {
        cargo tauri build --bundles "{{bundles}}" --config $configPath
        if ($LASTEXITCODE -ne 0) { exit $LASTEXITCODE }
    } finally {
        Remove-Item -Path $configPath -ErrorAction SilentlyContinue
    }
    Write-Output "✅ Desktop app bundle(s) in desktop/src-tauri/target/release/bundle/"

# Build the desktop app bundle for the host platform (BT-2987), auto-picking
# the bundle targets Tauri supports there (.AppImage/.deb on Linux, .app/.dmg
# on macOS — Windows is BT-2988).
[unix]
dist-desktop:
    #!/usr/bin/env bash
    set -euo pipefail
    case "$(uname -s)" in
        Linux)  just dist-desktop-platform appimage,deb ;;
        Darwin) just dist-desktop-platform app,dmg ;;
        *)      echo "❌ Unsupported platform: $(uname -s)"; exit 1 ;;
    esac

# Build the desktop app bundle for Windows (BT-2988), auto-picking Tauri's
# Windows bundle targets (msi + nsis — see dist-desktop-platform above).
[windows]
dist-desktop:
    just dist-desktop-platform msi,nsis

# Run beamtalk-desktop's (desktop/src-tauri, the Tauri app crate) own
# `#[cfg(test)]` unit tests (BT-3061). NOT part of `just test`/`just ci` —
# this crate is deliberately excluded from the root Cargo workspace (see
# root Cargo.toml's `exclude` and desktop/README.md) because it needs the
# Tauri toolchain (webkit2gtk-4.1/glib/gtk3 dev packages on Linux; WebView2
# on Windows and WKWebView on macOS need no extra packages) that the rest
# of the workspace doesn't require. A dedicated CI job in ci.yml installs
# that toolchain per-platform and calls this recipe directly; run it by
# hand once you have the same Tauri prerequisites `cargo tauri dev` needs
# (desktop/README.md).
#
# tauri-build's config validation (invoked from this crate's build.rs)
# checks that tauri.conf.json's `bundle.resources` source path
# (`../../dist-liveview`) exists on disk, but `cargo test` never invokes
# the actual bundler — an empty placeholder directory satisfies the check
# without a full `just dist-liveview` release build (Erlang/Elixir/Node),
# which would make this recipe as slow as `just dist-desktop-platform` for
# no test-coverage benefit. Verified locally: an empty dist-liveview/ is
# sufficient for `cargo test` to build and run this crate's unit tests.
[unix]
test-desktop:
    #!/usr/bin/env bash
    set -euo pipefail
    mkdir -p dist-liveview
    cd desktop/src-tauri
    # desktop/src-tauri is outside the workspace, so `just clippy` skips it (BT-5087).
    cargo clippy --locked --all-targets -- -D warnings
    cargo test --locked
    # The picker frontend's IPC bridge (BT-5194); node expands the glob itself.
    node --test '../ui/test/*.test.mjs'

[windows]
test-desktop:
    #!powershell.exe
    $ErrorActionPreference = "Stop"
    New-Item -ItemType Directory -Force -Path dist-liveview | Out-Null
    Set-Location desktop/src-tauri
    cargo clippy --locked --all-targets -- -D warnings
    if ($LASTEXITCODE -ne 0) { exit $LASTEXITCODE }
    cargo test --locked
    if ($LASTEXITCODE -ne 0) { exit $LASTEXITCODE }
    node --test '../ui/test/*.test.mjs'
    if ($LASTEXITCODE -ne 0) { exit $LASTEXITCODE }

# Ensure the loopback hex-bridge proxy is up before any rebar3/mix dep fetch.
# Cloud containers only (gated on CLAUDE_CODE_REMOTE): a session can outlive the
# SessionStart launch, and a dead bridge makes `rebar3 compile` fail to fetch
# Hex packages. No-op on local/dev machines. See scripts/hex-bridge-proxy.py.
[unix]
_ensure-hex-bridge:
    #!/usr/bin/env bash
    set -euo pipefail
    [[ "${CLAUDE_CODE_REMOTE:-}" == "true" ]] || exit 0
    port="${HEX_BRIDGE_PORT:-18081}"
    script="scripts/hex-bridge-proxy.py"
    [[ -f "${script}" ]] || exit 0
    (exec 3<>"/dev/tcp/127.0.0.1/${port}") 2>/dev/null && exit 0
    command -v python3 >/dev/null 2>&1 || { echo "⚠ python3 not found — hex-bridge proxy cannot start" >&2; exit 0; }
    echo "↻ hex-bridge proxy down — starting on :${port}"
    setsid python3 "${script}" >/dev/null 2>&1 </dev/null &
    disown 2>/dev/null || true
    for _ in {1..20}; do
      (exec 3<>"/dev/tcp/127.0.0.1/${port}") 2>/dev/null && exit 0
      sleep 0.1
    done
    # Deliberately fall through to exit 0: let `rebar3 compile` fail with its own
    # connection error (more actionable) rather than aborting the build here.
    echo "⚠ hex-bridge proxy did not come up on :${port}" >&2

# Windows has no cloud-sandbox hex bridge; the dependency must still resolve so
# `build-erlang` parses. No-op.
[windows]
_ensure-hex-bridge:

# Build Erlang runtime. Lock-guarded on Linux (BT-2471): a fresh remote
# session's SessionStart hook may be running `rebar3 compile` against this
# same `runtime/_build/` in the background at the same moment — rebar3,
# unlike Cargo's locked `target/`, has no built-in guard against two
# concurrent writers to one output tree. `flock` (blocking, not `-n`) makes
# this recipe wait for that background warmer rather than race it. The
# background warmer only ever runs on `CLAUDE_CODE_REMOTE=true` Linux
# sandboxes (see `.claude/hooks/worktree-init.sh`), so macOS and Windows
# have no concurrent writer to guard against — and no preinstalled `flock`
# binary either (it's Linux-only; the macOS CI runner doesn't have it), so
# both skip the lock.
[linux]
[working-directory: 'runtime']
build-erlang: _ensure-hex-bridge
    @echo "🔨 Building Erlang runtime..."
    @flock .rebar3-compile.lock rebar3 compile
    @echo "✅ Erlang build complete"

[macos]
[working-directory: 'runtime']
build-erlang: _ensure-hex-bridge
    @echo "🔨 Building Erlang runtime..."
    @rebar3 compile
    @echo "✅ Erlang build complete"

[windows]
[working-directory: 'runtime']
build-erlang: _ensure-hex-bridge
    @echo "🔨 Building Erlang runtime..."
    @rebar3 compile
    @echo "✅ Erlang build complete"

# Build standard library (stdlib/src/*.bt → BEAM, incremental — skips if up to date)
build-stdlib: build-rust build-erlang
    @echo "🔨 Building standard library..."
    @cargo run --bin beamtalk --quiet -- build-stdlib --quiet --warnings-as-errors
    @echo "✅ Stdlib build complete"

# Lean pre-build for the coverage jobs and `dialyzer-specs`.
# Unlike `build-stdlib` this skips `build-rust` (`cargo build --all-targets`):
# nothing coverage-related executes dev-profile test/bench/example targets —
# the Rust suites run instrumented under `cargo llvm-cov` (own target dir),
# and the Erlang suites drive `cargo run --bin beamtalk`, which builds just
# the binary and its deps on demand. Saves minutes on cold caches, where the
# full workspace build was the coverage job's second-biggest cost.
#
# `--bins` (not just `--bin beamtalk`) is load-bearing: BEAM-side port code
# resolves helper binaries from `target/debug/` — `beamtalk-compiler-port`
# (beamtalk_compiler_port.erl) and `beamtalk-exec` (beamtalk_exec_port.erl) —
# and `resolve_sibling_binary` falls back there too. Building only the
# `beamtalk` binary breaks every suite that boots a BEAM node (e2e, eunit
# git tests) with "Compiler not available" / missing-binary errors. The
# existence check below enforces that (BT-4379): a regression to
# `--bin beamtalk` fails here, in every job that runs this recipe (lint and
# test-dialyzer via dialyzer-specs, both coverage legs), not deep inside a
# BEAM suite. The `.exe` suffix covers a Unix-flavoured shell on Windows
# (MSYS/Cygwin), the only way this `[unix]` recipe meets one.
[unix]
coverage-build: build-erlang
    #!/usr/bin/env bash
    set -euo pipefail
    echo "🔨 Building coverage prerequisites (Erlang runtime + binaries + stdlib)..."
    cargo build --bins --quiet
    exe=""
    case "$(uname -s)" in MINGW*|MSYS*|CYGWIN*) exe=".exe" ;; esac
    target_dir="${CARGO_TARGET_DIR:-target}"
    for bin in beamtalk-compiler-port beamtalk-exec; do
        if [ ! -x "$target_dir/debug/$bin$exe" ]; then
            echo "❌ coverage-build: $target_dir/debug/$bin$exe missing — the BEAM port code needs it; build with --bins, not --bin beamtalk" >&2
            exit 1
        fi
    done
    cargo run --bin beamtalk --quiet -- build-stdlib --quiet --warnings-as-errors
    echo "✅ Coverage prerequisites complete"

# Build all example programs (examples/**/*.bt → BEAM)
# Unix-only (bash loop); not available on Windows — use `beamtalk build examples/<pkg>` per package there.
[unix]
build-examples: build-stdlib
    #!/usr/bin/env bash
    set -euo pipefail
    echo "🔨 Building examples..."
    # Each example is its own package: build per package so cross-file class
    # lookups resolve (a manifest-less `build examples/` has no class index; BT-4747).
    for dir in examples/*/; do
        if [ -f "${dir}beamtalk.toml" ]; then
            echo "  Building $(basename "$dir")..."
            cargo run --bin beamtalk --quiet -- build "${dir%/}"
        fi
    done
    echo "✅ Examples build complete"

# Run tests for every example package that has a test/ directory
[unix]
test-examples: build-stdlib
    #!/usr/bin/env bash
    set -euo pipefail
    echo "🧪 Testing examples..."
    failed=0
    passed=0
    for dir in examples/*/; do
        name=$(basename "$dir")
        if [ ! -d "${dir}test" ]; then
            continue
        fi
        echo "  Testing ${name}..."
        if (cd "${dir}" && cargo run --bin beamtalk --quiet -- test --warnings-as-errors 2>&1); then
            passed=$((passed + 1))
        else
            echo "❌ ${name} tests failed"
            failed=$((failed + 1))
        fi
    done
    if [ "$failed" -gt 0 ]; then
        echo "❌ ${failed} example(s) failed, ${passed} passed"
        exit 1
    fi
    echo "✅ All example tests passed (${passed} packages)"

# Multi-node end-to-end run of examples/cluster (BT-5143): starts three release
# nodes on this host, runs the scenario, asserts it, removes the nodes.
# Same-host only (loopback distribution); see examples/cluster/README.md.
[unix]
test-cluster: build-stdlib
    BEAMTALK="cargo run --bin beamtalk --quiet --" examples/cluster/scripts/e2e.sh

# Generate the example corpus for the MCP search tool (ADR 0062) into
# target/share/beamtalk/corpus.json, where dev binaries find it and `install`
# copies it from. A build output, not a checked-in file (BT-4614).
build-corpus: build-rust
    @echo "📚 Building example corpus..."
    @cargo run --bin build-corpus --quiet
    @echo "✅ Corpus build complete"

# Check that the checked-in generated artifacts (generated_builtins.rs,
# beamtalk_generated_builtins.hrl, beamtalk_sentinel_tags.hrl,
# beamtalk_supervisor_config.hrl and the generated beamtalk_stdlib.app.src) are up to date (BT-3085 CI freshness check). All are regenerated by
# build-stdlib, which `just build` (this
# recipe's transitive dependency, already run earlier in `ci`/`ci-changed`)
# has already run — so this only needs to diff, not regenerate.
[unix]
check-generated-builtins: build verify-generated-builtins

# The diff half of check-generated-builtins, without the `build` dependency, for
# a CI job that has already run `just build` (BT-5032: ci.yml's test-integration-a/-b).
[unix]
verify-generated-builtins:
    #!/usr/bin/env bash
    set -euo pipefail
    if ! git diff --exit-code \
        crates/beamtalk-core/src/semantic_analysis/class_hierarchy/generated_builtins.rs \
        runtime/apps/beamtalk_runtime/include/beamtalk_generated_builtins.hrl \
        runtime/apps/beamtalk_runtime/include/beamtalk_sentinel_tags.hrl \
        runtime/apps/beamtalk_runtime/include/beamtalk_supervisor_config.hrl \
        runtime/apps/beamtalk_stdlib/src/beamtalk_stdlib.app.src \
        > /dev/null 2>&1; then
        echo "❌ generated build-stdlib artifacts (builtins, sentinel tags, supervisor config, stdlib app.src) are out of date — run 'just build-stdlib' and commit"
        exit 1
    fi
    echo "✅ generated build-stdlib artifacts (builtins, sentinel tags, supervisor config, stdlib app.src) are up to date"

# Guard the BT-3362 crate split's build-time win: beamtalk-lsp and beamtalk-lint
# analyze code but never generate it, so neither should depend on beamtalk-codegen
# (~90k lines) directly or transitively. `cargo tree -p <pkg> -i beamtalk-codegen`
# exits non-zero with "did not match any packages" when no such edge exists, and
# exits 0 and prints the dependency path when one does — so success here means a
# regression. beamtalk-mcp is deliberately NOT checked: it depends on beamtalk-cli
# for manifest/build-layout reuse (BT-2823), and beamtalk-cli genuinely drives
# codegen, so beamtalk-mcp compiling beamtalk-codegen transitively is expected,
# pre-existing coupling, not a regression (docs/development/architecture-principles.md §1).
[unix]
check-codegen-boundary:
    #!/usr/bin/env bash
    set -uo pipefail
    fail=0
    if ! cargo tree -p beamtalk-codegen >/dev/null 2>&1; then
        echo "❌ package 'beamtalk-codegen' no longer resolves — update check-codegen-boundary's target package"
        exit 1
    fi
    for pkg in beamtalk-lsp beamtalk-lint; do
        if ! cargo tree -p "$pkg" >/dev/null 2>&1; then
            echo "❌ package '$pkg' no longer resolves — update check-codegen-boundary's package list"
            fail=1
            continue
        fi
        output="$(cargo tree -p "$pkg" -i beamtalk-codegen 2>&1)"
        status=$?
        if [[ $status -eq 0 ]]; then
            echo "❌ $pkg depends on beamtalk-codegen — this regresses the BT-3362 crate split:"
            echo "$output"
            fail=1
        elif [[ "$output" != *"did not match any packages"* ]]; then
            echo "❌ unexpected error checking whether $pkg depends on beamtalk-codegen:"
            echo "$output"
            fail=1
        fi
    done
    if [[ $fail -ne 0 ]]; then
        exit 1
    fi
    echo "✅ beamtalk-lsp/beamtalk-lint do not depend on beamtalk-codegen"

# Check that REPL ops × CLI × MCP × LSP coverage matches docs/development/surface-parity.md (BT-2082).
# Fails if a new REPL op landed without a parity-doc row, or a binding listed
# in the doc has no corresponding code artifact (MCP tool / REPL meta-cmd / LSP capability).
check-surface-drift:
    @echo "🔎 Checking surface parity drift..."
    @cargo run -p beamtalk-surface-drift --quiet

# Print the declared OTP support window (ADR 0125 §3.1, otp-support.toml)
# as a JSON array of majors, e.g. ["28","29"]. Consumed by ci.yml's
# matrix.otp so the workflow never hardcodes the window itself; a drift
# test (crates/beamtalk-cli/tests/cli/cli_otp_matrix.rs) asserts this output
# equals the declared window.
otp-matrix:
    @cargo run --bin beamtalk --quiet -- otp-matrix

# Evaluate search quality from structured MCP server logs (ADR 0062)
# Usage: just search-eval /path/to/mcp-server.log
[unix]
search-eval logfile:
    #!/usr/bin/env bash
    set -euo pipefail
    if [ ! -f "{{logfile}}" ]; then
        echo "❌ Log file not found: {{logfile}}"
        exit 1
    fi

    echo "═══ Search Examples Eval Report ═══"
    echo ""

    # Extract search_examples log lines (structured tracing format)
    total=$(grep -c 'search_examples' "{{logfile}}" 2>/dev/null || true)
    echo "Total searches: $total"

    if [ "$total" -eq 0 ]; then
        echo "No search_examples calls found in log."
        exit 0
    fi

    # Zero-result queries
    zero=$(grep 'search_examples' "{{logfile}}" | grep -c 'result_count=0' 2>/dev/null || true)
    echo "Zero-result queries: $zero ($((zero * 100 / total))%)"
    echo ""

    if [ "$zero" -gt 0 ]; then
        echo "── Zero-result query hashes ──"
        grep 'search_examples' "{{logfile}}" | grep 'result_count=0' | sed -n 's/.*query_hash=\([a-f0-9]*\).*/\1/p' | sort | uniq -c | sort -rn | head -20
        echo ""
    fi

    # Low-score queries (top_score < 5)
    echo "── Low-score queries (top_score < 5) ──"
    grep 'search_examples' "{{logfile}}" | sed -n 's/.*top_score=\([0-9]*\).*/\1/p' | awk '$1 > 0 && $1 < 5' | wc -l | xargs -I{} echo "Count: {}"
    echo ""

    # Score distribution
    echo "── Score distribution ──"
    grep 'search_examples' "{{logfile}}" | sed -n 's/.*top_score=\([0-9]*\).*/\1/p' | sort -n | uniq -c | sort -rn | head -20
    echo ""

    # Query frequency (by hash)
    echo "── Top query hashes (by frequency) ──"
    grep 'search_examples' "{{logfile}}" | sed -n 's/.*query_hash=\([a-f0-9]*\).*/\1/p' | sort | uniq -c | sort -rn | head -20
    echo ""

    # Duration stats
    echo "── Duration (μs) ──"
    grep 'search_examples' "{{logfile}}" | sed -n 's/.*duration_us=\([0-9]*\).*/\1/p' | awk '{sum+=$1; count++; if($1>max)max=$1; if(min==""||$1<min)min=$1} END {if(count==0){print "min=n/a avg=n/a max=n/a count=0"; exit 0} printf "min=%d avg=%d max=%d count=%d\n", min, sum/count, max, count}'

# ═══════════════════════════════════════════════════════════════════════════
# Benchmarks
# ═══════════════════════════════════════════════════════════════════════════

# Run criterion benchmarks for the compiler pipeline
bench:
    @echo "📊 Running criterion benchmarks..."
    @cargo bench -p beamtalk-core
    @echo "✅ Benchmarks complete (see target/criterion for HTML reports)"

# Beamtalk vs Elixir microbenchmarks in one BEAM node (benchmarks/vs-elixir).
# MODE is `bench` (markdown table) or `profile` (per-row call counts); ROWS is
# an optional comma-separated list of row ids. Needs Elixir (.tool-versions).
[unix]
bench-vs-elixir MODE="bench" ROUNDS="7" ROWS="":
    @benchmarks/vs-elixir/run.sh {{MODE}} {{ROUNDS}} {{ROWS}}

# Per-call dispatch overhead micro-benchmark (BT-4983, benchmarks/dispatch-overhead).
# MODE is `count` (calls per operation, deterministic), `time` (ns and reductions per
# operation), `cost` (isolated cost of each leaf mechanism), `report` (time x count x
# cost, share per mechanism) or `keys` (what each persistent_term read fetches).
# ARGS are the rounds (time, report) and/or row ids. No Elixir needed.
[unix]
bench-dispatch MODE="count" *ARGS="":
    @benchmarks/dispatch-overhead/run.sh {{MODE}} {{ARGS}}

# Benchee port of the concurrent actor rows 16a-16d (BT-4935), same node setup as
# bench-vs-elixir. Knobs: BENCHEE_PARALLEL, BENCHEE_TIME, BENCHEE_ROWS, BENCHEE_SAVE,
# BENCHEE_LOAD, BENCHEE_OVERHEAD=1; ERL_FLAGS="+S 1:1" picks the scheduler count.
bench-vs-elixir-benchee:
    @benchmarks/vs-elixir/benchee.sh

# ═══════════════════════════════════════════════════════════════════════════
# Lint and Format
# ═══════════════════════════════════════════════════════════════════════════

# Lint Elixir: format check. On success the stamp scripts/lint-stamp.sh keeps
# for the pre-push hook is written, so `git push` does not run it again.
[unix]
lint-elixir: fmt-check-elixir
    @scripts/lint-stamp.sh write elixir

[windows]
lint-elixir: fmt-check-elixir

# Run all linting and formatting checks
lint: lint-rust lint-erlang lint-js lint-elixir lint-beamtalk lint-repo lint-docs-refs lint-env-docs

# The repo-wide lint-* recipes and script tests that need only the toolchain CI's
# lint job has. `lint` runs this group and ci.yml's lint job runs it by name, so
# the two cannot diverge (BT-5032). Add a new lint here, not to either list.
# One dependency per line, sorted, so two PRs adding a lint do not conflict on one
# long line (BT-5086); keep it that way.
lint-repo: \
    check-lint-parity \
    check-ci-recipes \
    check-pins \
    check-dependabot \
    lint-banned-patterns \
    lint-beamtalk-stdlib \
    lint-binary-literal-encoding \
    lint-cluster-gate \
    lint-compiler-made-names \
    lint-coverage-skips \
    lint-duplicate-erlang-modules \
    lint-eunit-timeouts \
    lint-test-hygiene \
    lint-nlr-tuple-matches \
    lint-old-style-catch \
    lint-removed-facade-names \
    lint-workaround-comments \
    test-cache-keys \
    test-check-ci-recipes \
    test-check-stdlib-class-beams \
    test-ci-ok \
    test-core-diff-normalise \
    test-determine-version \
    test-install-script \
    test-lint-eunit-timeouts \
    test-lint-stamp \
    test-liveview-workspace-files \
    test-promote-verify \
    test-publish-guard \
    test-publish-rolling-release \
    test-refresh-edge \
    test-setup-cloud \
    test-sign-macos-nested-binaries \
    test-threading-mode-histogram \
    test-uat-dispatch-payload \
    test-version-ahead \
    test-vs-elixir-nightly \
    test-vscode-marketplace \
    test-workflow-paths

# Lint (BT-5089): every `just <recipe>` and repo path named in the contributor docs
# (AGENTS.md, CONTRIBUTING.md, docs/agents, docs/development, four ADRs' paths)
# exists. Intended historical references live in scripts/ci/docs-refs-allowlist.txt.
lint-docs-refs:
    @python3 scripts/ci/check_docs_refs.py

# Lint (BT-5089): every environment variable the code reads has a row in
# docs/development/environment-variables.md, and every row is still read.
lint-env-docs:
    @python3 scripts/ci/check_env_docs.py

# Regenerate docs/cli-workspace.md from `beamtalk workspace --help` (BT-5089).
gen-cli-reference: build-rust
    @python3 scripts/gen_cli_reference.py

# Fail when docs/cli-workspace.md differs from the CLI's own help (BT-5089).
check-cli-reference: build-rust
    @python3 scripts/gen_cli_reference.py --check

# Lint (BT-6047): every recipe ci.yml's jobs call is reachable from `just ci` or on the
# [ci_only] list (with a reason) in scripts/ci/ci-recipes.toml, and that table's job
# rows match ci.yml.
check-ci-recipes:
    @python3 scripts/ci/check_ci_recipes.py

test-check-ci-recipes:
    @cd scripts/ci && python3 -m unittest -q test_check_ci_recipes

# Test (BT-5032): every repo path literal in a workflow's `paths:` filter or the
# ci.yml `changes` job's `matches` gate names something that exists, so a renamed
# file or directory cannot silently turn a gate off.
test-workflow-paths:
    @python3 scripts/ci/check_workflow_paths.py
    @cd scripts/ci && python3 -m unittest -q test_check_workflow_paths

# Test (BT-5086): every cache `restore-keys` entry in .github/ is a prefix of its
# step's `key`; one that is not can never match, so a key miss always starts cold.
test-cache-keys:
    @python3 scripts/ci/check_cache_keys.py
    @cd scripts/ci && python3 -m unittest -q test_check_cache_keys

# Test (BT-5086): ci.yml's `ci-ok` aggregate job runs always() and needs every
# other job, every job is gated on a `changes` output (so a docs-only PR runs only
# `changes` and `ci-ok`), and the `code` filter equals the former pull_request
# `paths:` list. A job added to ci.yml cannot be left out of the one required check.
# test_merge_queue (BT-5247): ci.yml and claude-review-queue.yml report the required
# checks on the merge queue's `merge_group` commit, and every other PR workflow is
# listed as one that cannot be required.
# test_dependabot_auto (BT-5254): dependabot-auto.yml runs no PR code with its write token
# and only approves and auto-merges patch/minor dependabot PRs.
# test_ci_platforms (BT-5771): ci-platforms.yml's macOS platform-check shards are
# nextest partitions 1..N that together run every test exactly once.
test-ci-ok:
    @python3 scripts/ci/ci_ok.py check
    @cd scripts/ci && python3 -m unittest -q test_ci_ok test_ci_code_filter test_merge_queue test_dependabot_auto test_release_installer test_ci_platforms test_otp_window_green test_nextest_slowest

# Test (BT-3926): scripts/lint-stamp.sh writes the same js stamp from the repo
# root and from `editors/vscode` (where `lint-js` writes it), with and without
# the GIT_DIR/GIT_WORK_TREE/GIT_PREFIX a git hook exports, so the pre-push
# hook's skip check and the recipes' stamps agree. Restores the existing stamp.
# Unix-only like the stamps themselves; Linux CI covers it.
[unix]
test-lint-stamp:
    @bash scripts/ci/test-lint-stamp.sh

[windows]
test-lint-stamp:
    @echo "test-lint-stamp: skipped on Windows (covered by Linux CI)"

# Test (BT-5838): liveview-e2e.yml's non-browser `:workspace` step runs every
# LiveView test file with a `:workspace` tag (scripts/ci/liveview-workspace-
# test-files.sh), not a hand-kept list. Needs only bash and grep.
[unix]
test-liveview-workspace-files:
    @bash scripts/ci/test-liveview-workspace-test-files.sh

[windows]
test-liveview-workspace-files:
    @echo "test-liveview-workspace-files: skipped on Windows (covered by Linux CI)"

# Test (BT-4813): scripts/refresh-edge.sh reinstalls only when the published
# edge checksum differs from the install marker, and never fails the session.
[unix]
test-refresh-edge:
    @bash scripts/ci/test-refresh-edge.sh

[windows]
test-refresh-edge:
    @echo "test-refresh-edge: skipped on Windows (covered by Linux CI)"

# Test (BT-5094): determine-version.sh ignores rolling tags and rejects
# non-version tags.
[unix]
test-determine-version:
    @bash scripts/ci/test-determine-version.sh

[windows]
test-determine-version:
    @echo "test-determine-version: skipped on Windows (covered by Linux CI)"

# Test (BT-5094): publish-rolling-release.sh updates the release in place and
# never deletes it first.
[unix]
test-publish-rolling-release:
    @bash scripts/ci/test-publish-rolling-release.sh

[windows]
test-publish-rolling-release:
    @echo "test-publish-rolling-release: skipped on Windows (covered by Linux CI)"

# Test (BT-5313): publish-guard.sh lets only the allowed caller publish a channel,
# and verify-release-assets.sh checks attached assets against their sidecars.
[unix]
test-publish-guard:
    @bash scripts/ci/test-publish-guard.sh

[windows]
test-publish-guard:
    @echo "test-publish-guard: skipped on Windows (covered by Linux CI)"

# Test (BT-5740): vscode-marketplace.sh parses the VSCODE_MARKETPLACE owner switch
# exactly, and the workflows honour `off` on the legacy and promote paths.
[unix]
test-vscode-marketplace:
    @bash scripts/ci/test-vscode-marketplace.sh

[windows]
test-vscode-marketplace:
    @echo "test-vscode-marketplace: skipped on Windows (covered by Linux CI)"

# Test (BT-5315): promote_verify.py refuses a uat-gate dispatch whose assets,
# tag, rc image or uat run do not match what uat tested, or whose result is not
# success, against a fake GitHub.
test-promote-verify:
    @cd scripts/ci && python3 -m unittest -q test_promote_verify

# Test (BT-5767): check_version_ahead.py fails when VERSION is not strictly
# greater than the latest published release (the missed post-release bump,
# releasing.md step 6) and passes for the next minor, a release-prep VERSION and
# a patch for an older minor. nightly.yml runs the check before it publishes.
test-version-ahead:
    @cd scripts/ci && python3 -m unittest -q test_check_version_ahead

# Test (BT-5306): uat-dispatch-payload.sh builds the beamtalk-artifact payload.
[unix]
test-uat-dispatch-payload:
    @bash scripts/ci/test-uat-dispatch-payload.sh

[windows]
test-uat-dispatch-payload:
    @echo "test-uat-dispatch-payload: skipped on Windows (covered by Linux CI)"

# Test (BT-5087): scripts/install.sh needs a verified checksum unless
# --insecure-skip-checksum, replaces rather than overlays, and --uninstall works.
# On Windows (Git Bash, named explicitly so a WSL `bash.exe` on PATH is never
# picked, BT-5549) only the unwritable-prefix cases run: the fixture-release
# cases need a tar.gz target.
[unix]
test-install-script:
    @bash scripts/ci/test-install.sh

[windows]
test-install-script:
    $git = Get-Command git -ErrorAction SilentlyContinue; $bash = if ($git) { Join-Path (Split-Path (Split-Path $git.Source)) 'bin\bash.exe' } else { '' }; if (-not $bash -or -not (Test-Path $bash)) { $bash = Join-Path $env:ProgramFiles 'Git\bin\bash.exe' }; if (-not (Test-Path $bash)) { Write-Error "test-install-script: Git Bash not found (looked beside git.exe and in $env:ProgramFiles\Git)"; exit 1 }; & $bash scripts/ci/test-install.sh; if ($LASTEXITCODE -ne 0) { exit 1 }

# Test (BT-5194): sign-macos-nested-binaries.sh gives the BEAM entitlements to
# beam*.smp only (stubbed `file`/`codesign`, so it runs on Linux).
[unix]
test-sign-macos-nested-binaries:
    @bash scripts/ci/test-sign-macos-nested-binaries.sh

[windows]
test-sign-macos-nested-binaries:
    @echo "test-sign-macos-nested-binaries: skipped on Windows (covered by Linux CI)"

# Test (BT-4925): the `test-install` class-beam guard passes on a populated
# ebin dir every time (no `find | grep -q` SIGPIPE under pipefail) and fails
# with a diagnostic on an empty one.
[unix]
test-check-stdlib-class-beams:
    @bash scripts/ci/test-check-stdlib-class-beams.sh

[windows]
test-check-stdlib-class-beams:
    @echo "test-check-stdlib-class-beams: skipped on Windows (covered by Linux CI)"

# Test (BT-5341): scripts/setup-cloud.sh installs/verifies only the tools the
# resolved .tool-versions pins (a satellite checkout pinning only erlang+rebar
# must not require elixir). Hermetic: stub PATH, SKIP_ERLANG=1, no installs.
[unix]
test-setup-cloud:
    @bash scripts/test-setup-cloud.sh

[windows]
test-setup-cloud:
    @echo "test-setup-cloud: skipped on Windows (covered by Linux CI)"

# Test (BT-4939): the checkout-path normaliser behind `core-diff` snapshots,
# including that a different relative path still shows as a difference.
test-core-diff-normalise:
    @cd scripts/ci && python3 -m unittest -q test_core_diff_normalise

# Test (BT-6010): the per-method-kind table `just verify-threaded-ir` prints
# (scripts/ci/threading-mode-histogram.py) against a fixture census file.
test-threading-mode-histogram:
    @cd scripts/ci && python3 -m unittest -q test_threading_mode_histogram

# Test (BT-4844): the parser and the 25% time gate of the nightly vs-elixir
# subset (scripts/ci/vs_elixir_nightly.py).
test-vs-elixir-nightly:
    @cd scripts/ci && python3 -m unittest -q test_vs_elixir_nightly

# Lint: reject non-ASCII inside Erlang binary literals that lack /utf8 (BT-3026).
# Binary literals are bytes, so `<<"—">>` truncates U+2014 to 0x14 (a DC4 control
# character) with no compiler warning, and the mangled text reaches the user.
#
# To clear a failure: rewrite the literal in ASCII (use `;` where an em-dash
# joined two clauses), or append `/utf8` when the character is genuinely needed.
# Unix-only (the escript shells out to `git ls-files`); Linux CI covers it, so
# the Windows variant is a no-op, consistent with the other lint splits.
[unix]
lint-binary-literal-encoding:
    @escript scripts/ci/lint-binary-literal-encoding.escript

[windows]
lint-binary-literal-encoding:
    @echo "lint-binary-literal-encoding: skipped on Windows (covered by Linux CI)"

# Guard (BT-3646, ADR 0129 Phase 5): the pre-ADR-0129 injected-singleton names
# (the retired names listed in scripts/ci/lint-removed-facade-names.sh) must not
# reappear in tracked files outside ADRs, the changelog and the generated corpora.
# To clear a failure: use the class-side facades (`Beamtalk`, `Workspace bindings`,
# `SystemNavigation`) instead. Unix-only (shells out to bash); Linux CI covers it,
# so the Windows variant is a no-op.
[unix]
lint-removed-facade-names:
    @bash scripts/ci/lint-removed-facade-names.sh

[windows]
lint-removed-facade-names:
    @echo "lint-removed-facade-names: skipped on Windows (covered by Linux CI)"

# Guard (BT-4408): every `--skip` name in `coverage_rust_skip` must still match
# a Rust function, so renaming a live-only `#[ignore]` test cannot silently
# re-enable it in coverage-rust (libtest's `--skip` is a substring filter that
# never complains). To clear a failure: update the name in `coverage_rust_skip`.
# The self-test first proves a stale name is reported. Unix-only (bash); Linux
# CI covers it.
[unix]
lint-coverage-skips:
    @bash scripts/ci/lint-coverage-skips.sh --self-test
    @bash scripts/ci/lint-coverage-skips.sh

[windows]
lint-coverage-skips:
    @echo "lint-coverage-skips: skipped on Windows (covered by Linux CI)"

# Guard (BT-3758): runtime/stdlib Erlang sources must recognise `^` non-local
# returns with the `?IS_NLR(T)` guard from beamtalk.hrl, never a hand-rolled
# `{'$bt_nlr', ...}` pattern, so a future NLR shape change cannot miss a site.
# To clear a failure: use `throw:Nlr:Stack when ?IS_NLR(Nlr)`; a file that must
# construct/destructure the tuple goes on the script's ALLOWLIST with a reason.
# Unix-only (shells out to bash); Linux CI covers it, so the Windows variant is
# a no-op.
[unix]
lint-nlr-tuple-matches:
    @bash scripts/ci/lint-nlr-tuple-matches.sh

[windows]
lint-nlr-tuple-matches:
    @echo "lint-nlr-tuple-matches: skipped on Windows (covered by Linux CI)"

# Guard (BT-4822, ADR 0139 decision 8): user-facing output (non-codegen snapshots,
# `// =>` expectations in tests, prose message strings in the runtime and the
# user-facing Rust crates) must not contain a compiler-made name: `bt@`, a
# `class_`-prefixed function name, `dispatch/4`, `safe_dispatch`, `-fun-N-`.
# The pattern list is scripts/ci/compiler-made-name-patterns.txt (also read by
# `has_raw_mfa/1` in beamtalk_test_case_tests.erl); raw-mode fixtures are
# exempt via scripts/ci/compiler-made-names-allowlist.txt, one reason each.
# To clear a failure: reword to the display name (`Class>>sel`, `Class class>>sel`).
# Unix-only (bash); Linux CI covers it.
[unix]
lint-compiler-made-names:
    @bash scripts/ci/lint-compiler-made-names.sh --self-test
    @bash scripts/ci/lint-compiler-made-names.sh

[windows]
lint-compiler-made-names:
    @echo "lint-compiler-made-names: skipped on Windows (covered by Linux CI)"

# Guard (BT-5009): ten known-bad patterns that each have a shared replacement
# (runtime_send_call, RequestBuilder, ?assertBtError, beamtalk_test_unique,
# BuildLayout, beamtalk_test_fs:with_tmp_home, beamtalk_test_boot:compiler,
# Expression::is_self, is_subclass_of, beamtalk_test_proc:stop) stay at zero,
# and every test `timer:sleep` carries a `%% sleep: <why>` note. Prints
# file:line and the replacement. Exceptions: scripts/ci/banned-patterns-allowlist.txt
# (an entry that matches nothing fails). --self-test proves each pattern fires.
# Unix-only (bash); Linux CI covers it.
[unix]
lint-banned-patterns:
    @bash scripts/ci/lint-banned-patterns.sh --self-test
    @bash scripts/ci/lint-banned-patterns.sh

[windows]
lint-banned-patterns:
    @echo "lint-banned-patterns: skipped on Windows (covered by Linux CI)"

# Guard (BT-5729): ci.yml's `cluster` path filter (which gates the three-node
# test-cluster job) matches every runtime module the distribution tests call
# (runtime/apps/*/test/beamtalk_dist_*_tests.erl, examples/cluster) and every
# module in scripts/ci/cluster-gate-modules.txt (those reached only indirectly).
# Unix-only (bash); Linux CI covers it.
[unix]
lint-cluster-gate:
    @bash scripts/ci/check-cluster-gate.sh

[windows]
lint-cluster-gate:
    @echo "lint-cluster-gate: skipped on Windows (covered by Linux CI)"

# Guard (BT-4671): every Erlang module name under runtime/apps/*/{src,test} is
# unique — the BEAM loads one module per name, so a second copy's tests silently
# never run. Unix-only (shells out to bash); Linux CI covers it, so the Windows
# variant is a no-op.
[unix]
lint-duplicate-erlang-modules:
    @bash scripts/ci/lint-duplicate-erlang-modules.sh

[windows]
lint-duplicate-erlang-modules:
    @echo "lint-duplicate-erlang-modules: skipped on Windows (covered by Linux CI)"

# Guard (BT-6052): Erlang tests (a) never hand-write a "start the named server if it
# is not running" block (use beamtalk_test_boot:ensure_server/1,2,3), and (b) do not
# add `sys:replace_state` or `ets:insert/delete` on a runtime-owned table (existing
# sites are counted in scripts/ci/test-hygiene-allowlist.txt, which only shrinks).
# Unix-only; Linux CI covers it.
[unix]
lint-test-hygiene:
    @escript scripts/ci/lint-test-hygiene.escript

[windows]
lint-test-hygiene:
    @echo "lint-test-hygiene: skipped on Windows (covered by Linux CI)"

# Guard (BT-6079, ADR 0159 decision 4): every raised EUnit `{timeout, N, Fun}` in
# runtime/apps/*/test/*.erl is on scripts/ci/eunit-timeout-allowlist.txt with a reason, and
# an entry whose raise is gone fails. Unix-only; Linux CI covers it.
[unix]
lint-eunit-timeouts:
    @escript scripts/ci/lint-eunit-timeouts.escript

[windows]
lint-eunit-timeouts:
    @echo "lint-eunit-timeouts: skipped on Windows (covered by Linux CI)"

# Test (BT-6079): lint-eunit-timeouts fails on an unlisted raise and on a stale entry.
[unix]
test-lint-eunit-timeouts:
    @bash scripts/ci/test-lint-eunit-timeouts.sh

[windows]
test-lint-eunit-timeouts:
    @echo "test-lint-eunit-timeouts: skipped on Windows (covered by Linux CI)"

# Guard (BT-4616): no old-style `catch Expr` in runtime/perf/benchmark Erlang
# (deprecated in OTP 29); use `try ... catch ... end`. Unix-only; Linux CI covers it.
[unix]
lint-old-style-catch:
    @escript scripts/ci/lint-old-style-catch.escript

[windows]
lint-old-style-catch:
    @echo "lint-old-style-catch: skipped on Windows (covered by Linux CI)"

# Ratchet lint: flag workaround/limitation comments lacking a BT-NNNN tracking
# reference (BT-2347). Ships with an allowlist snapshot of pre-existing offenders
# (scripts/ci/workaround-comments-allowlist.txt) so CI is green on introduction;
# only NEW unreferenced workaround comments fail.
#
# To clear a failure: file/find a tracking issue and add its `BT-NNNN` reference
# to the offending comment line (or an adjacent line). To regenerate the
# allowlist (e.g. for a genuine false positive), run with `--update`:
#   scripts/ci/lint-workaround-comments.sh --update
# Unix-only (shells out to bash); Linux CI covers it, so the Windows variant
# is a no-op, consistent with the `[windows] ci`/`fmt-check` splits.
[unix]
lint-workaround-comments:
    @bash scripts/ci/lint-workaround-comments.sh

[windows]
lint-workaround-comments:
    @echo "lint-workaround-comments: skipped on Windows (covered by Linux CI)"

# Lint Beamtalk: formatting check (stamped for the pre-push hook, see lint-elixir)
[unix]
lint-beamtalk: fmt-check-beamtalk
    @scripts/lint-stamp.sh write beamtalk

[windows]
lint-beamtalk: fmt-check-beamtalk

# `beamtalk lint` on the stdlib sources and tests (BT-4955). Both must stay clean:
# stdlib/test is read as example Beamtalk code. Its deliberately non-idiomatic
# codegen inputs are exempted by stdlib/test/.beamtalk-lint-exempt; anything else
# gets a commented per-site `@expect lint "reason"`.
lint-beamtalk-stdlib:
    @echo "📋 Linting stdlib/src and stdlib/test..."
    @cargo run --bin beamtalk --quiet -- lint stdlib/src
    @cargo run --bin beamtalk --quiet -- lint stdlib/test
    @echo "✅ Beamtalk stdlib lint passed"

# Lint Rust: clippy + formatting check (stamped for the pre-push hook, see lint-elixir)
[unix]
lint-rust: clippy fmt-check-rust
    @scripts/lint-stamp.sh write rust

[windows]
lint-rust: clippy fmt-check-rust

# Lint Erlang: Dialyzer type checking + format check + generated spec validation
# (stamped for the pre-push hook, see lint-elixir)
[unix]
lint-erlang: dialyzer dialyzer-specs fmt-check-erlang
    @scripts/lint-stamp.sh write erlang

[windows]
lint-erlang: dialyzer dialyzer-specs fmt-check-erlang

# Lint JS/TS: Biome lint + format check (stamped for the pre-push hook, see lint-elixir)
[unix]
[working-directory: 'editors/vscode']
lint-js: fmt-check-js
    @echo "🔍 Running Biome lint..."
    npm run lint
    @echo "✅ Biome lint passed"
    @../../scripts/lint-stamp.sh write js

[windows]
[working-directory: 'editors/vscode']
lint-js: fmt-check-js
    @echo "🔍 Running Biome lint..."
    npm run lint
    @echo "✅ Biome lint passed"

# BT-3261: TextMate section-divider grammar vs. parse_divider_name conformance.
# Runs the comment.line.double-slash.section-divider.beamtalk regex (parsed
# straight out of beamtalk.tmLanguage.json, never a hand-copied duplicate)
# through the real Oniguruma engine (vscode-oniguruma) against the shared
# fixture crates/beamtalk-core/tests/fixtures/section_divider_grammar_cases.json
# — the same fixture crates/beamtalk-core/tests/section_divider_grammar_conformance.rs
# checks against parse_divider_name directly, so the two recognizers can't
# silently drift apart again. Also runs the pipeline-operator `|>` scope test
# (BT-4517, pipelineGrammar.test.ts) over the same grammar file.
[unix]
[working-directory: 'editors/vscode']
test-grammar:
    @echo "🔍 Running TextMate grammar tests (section divider, pipeline operator)..."
    npm ci --quiet
    npm run test:grammar
    @echo "✅ TextMate grammar tests passed"

[windows]
test-grammar:
    @echo "test-grammar: skipped on Windows (covered by Linux CI)"

# BT-5033: the whole VS Code extension check CI runs: type-check (`tsc`), Biome
# lint and the vitest suite. `npm test` is every file under src/__tests__,
# including workspaceClient.test.ts (which pins WORKSPACE_PROTOCOL_VERSION to the
# runtime's ?PROTOCOL_VERSION) and opPayloads.test.ts (the TypeScript reader of
# the per-op wire payload fixture, below). `test-grammar` stays a separate,
# cheaper recipe for the lint job: it is a subset of this one.
[unix]
[working-directory: 'editors/vscode']
test-vscode:
    @echo "🔍 Type-checking, linting and testing the VS Code extension..."
    npm ci --quiet
    npm run compile
    npm run lint
    npm test
    @echo "✅ VS Code extension checks passed"

[windows]
test-vscode:
    @echo "test-vscode: skipped on Windows (covered by Linux CI)"

# BT-5049: the per-op wire payload fixture, checked from all three sides.
# `runtime/apps/beamtalk_workspace/test/fixtures/repl_op_payloads.json` holds one
# example reply per REPL op; each side below decodes or re-encodes it:
#   Erlang      beamtalk_repl_op_table_tests (encoders vs the fixture, op coverage,
#               handler param scan) plus the live-handler row-shape checks in
#               beamtalk_repl_ops_dev_tests / beamtalk_repl_ops_browse_tests
#   Rust        crates/beamtalk-repl-protocol/tests/op_payloads.rs
#   TypeScript  editors/vscode/src/__tests__/opPayloads.test.ts
# Each side also runs in its own suite (`just test-runtime`, `just test-rust`,
# `npm test` in editors/vscode), and those are what CI runs (BT-5033): the
# fixture is on the VS Code job's path gate, and test-rust and test-runtime run
# on every PR, so a change to it reaches all three without a fourth job that
# would rebuild the stdlib to rerun them. This recipe runs just the three entry
# points, for a quick local check.
# Run the per-op wire payload fixture checks (Rust, Erlang and TypeScript)
[unix]
test-wire-payloads: build-stdlib
    #!/usr/bin/env bash
    set -eo pipefail
    echo "🔍 Rust: op payloads decode into the client types..."
    cargo test -p beamtalk-repl-protocol --test op_payloads
    echo "🔍 Erlang: encoders and handlers match the payload fixture..."
    (cd runtime && BEAMTALK_NO_FILE_LOG=1 BEAMTALK_NO_FOREGROUND_PRUNE=1 \
        rebar3 eunit --cover=false \
        --module=beamtalk_repl_op_table_tests,beamtalk_repl_ops_dev_tests,beamtalk_repl_ops_browse_tests)
    echo "🔍 TypeScript: WorkspaceClient reads the payloads..."
    (cd editors/vscode && npm ci --quiet && npx vitest run src/__tests__/opPayloads.test.ts)
    echo "✅ Wire payload fixture checks passed"

[windows]
test-wire-payloads:
    @echo "test-wire-payloads: skipped on Windows (covered by Linux CI)"

# Build the "Beamtalk for GitHub" Chrome extension (load editors/github-chrome/dist unpacked)
[working-directory: 'editors/github-chrome']
build-github-extension:
    npm ci --quiet
    npm run build

# Tokenizer tests for the Chrome extension, run against the VS Code grammar
[unix]
[working-directory: 'editors/github-chrome']
test-github-extension:
    @echo "🔍 Running GitHub Chrome extension tokenizer tests..."
    npm ci --quiet
    npm test
    @echo "✅ GitHub Chrome extension tokenizer tests passed"

[windows]
test-github-extension:
    @echo "test-github-extension: skipped on Windows (covered by Linux CI)"

# Run clippy (Rust linter) - warnings are errors
clippy:
    @echo "🔍 Running clippy..."
    @cargo clippy --all-targets --quiet -- -D warnings
    @# fuzz/ is not a workspace member (BT-5087); it carries a copy of the lint levels.
    @cargo clippy --manifest-path fuzz/Cargo.toml --all-targets --quiet -- -D warnings
    @echo "✅ Clippy passed"

# Fail if a downloaded build tool is floating, or a pin repeated across CI / setup disagrees (BT-5087)
check-pins:
    @python3 scripts/ci/check-pins.py

# Fail if a directory holding a composite `action.yml` is missing from dependabot.yml's
# github-actions directories (BT-5137): the central action pins live in those files.
check-dependabot:
    @python3 scripts/ci/check_dependabot.py

# Fail if fuzz/ or desktop/src-tauri/ drift from the root [workspace.lints] (BT-5087)
check-lint-parity:
    @python3 scripts/ci/check-lint-parity.py

# Check Rust code formatting
fmt-check-rust:
    @echo "📋 Checking Rust formatting..."
    cargo fmt --all -- --check

# Check Elixir code formatting (LiveView IDE)
# `mix format` needs fetched deps (import_deps: [:phoenix] + HTML formatter
# plugin), so fetch them first — mirrors `fmt-elixir` and `fmt-check-js`'s
# `npm ci`, keeping `just lint-elixir` / the pre-push hook fresh-checkout-safe.
[working-directory: 'editors/liveview']
fmt-check-elixir:
    @echo "📋 Checking Elixir formatting..."
    mix deps.get --quiet
    mix format --check-formatted
    @echo "✅ Elixir formatting check passed"

# Check all code formatting
# Elixir formatting is enforced by the dedicated `liveview` CI job (which runs
# `mix deps.get` first, required by `import_deps: [:phoenix]`). The cross-platform
# `check` job has no Elixir deps fetched, so `fmt-check-elixir` is excluded here
# and run via `just lint-elixir` / `just fmt-check-elixir` locally instead.
[unix]
fmt-check: fmt-check-rust fmt-check-erlang fmt-check-js fmt-check-beamtalk

# Windows: skip Erlang, JS, and Elixir format checks (platform-agnostic, covered by Linux CI)
[windows]
fmt-check: fmt-check-rust fmt-check-beamtalk

# Format all Rust code
fmt-rust:
    @echo "✨ Formatting Rust code..."
    cargo fmt --all

# Format Elixir code (LiveView IDE)
# `.formatter.exs` declares `import_deps: [:phoenix]` and the LiveView HTML
# formatter plugin, both of which need fetched deps — so a fresh checkout must
# `mix deps.get` before `mix format` can run.
[working-directory: 'editors/liveview']
fmt-elixir:
    @echo "✨ Formatting Elixir code..."
    mix deps.get --quiet
    mix format
    @echo "✅ Elixir formatting complete"

# Format all code (Rust + Erlang + JS + Elixir + Beamtalk stdlib/test sources)
fmt: fmt-rust fmt-erlang fmt-js fmt-elixir fmt-beamtalk

# Check JS/TS formatting (Biome)
[working-directory: 'editors/vscode']
fmt-check-js:
    @echo "📋 Checking JS/TS formatting..."
    npm ci --quiet
    npm run format:check
    @echo "✅ JS/TS formatting check passed"

# Format all JS/TS code (Biome)
[working-directory: 'editors/vscode']
fmt-js:
    @echo "✨ Formatting JS/TS code..."
    npm ci --quiet
    npm run format
    @echo "✅ JS/TS code formatted"

# Check Erlang code formatting
[working-directory: 'runtime']
fmt-check-erlang:
    @echo "📋 Checking Erlang formatting..."
    rebar3 fmt --check
    @echo "✅ Erlang formatting check passed"

# Format all Erlang code
[working-directory: 'runtime']
fmt-erlang:
    @echo "✨ Formatting Erlang code..."
    rebar3 fmt -w
    @echo "✅ Erlang code formatted"

# Format all Beamtalk source files
# stdlib/bootstrap-test/ uses identity formatting for .btscript files —
# only parse errors are reported; file content is never rewritten (BT-1016).
# tests/repl-protocol/cases/ is excluded: those .btscript files contain REPL commands
# (e.g. :clear, :bindings) that are not valid Beamtalk syntax.
fmt-beamtalk:
    @echo "✨ Formatting Beamtalk source files..."
    @cargo run --bin beamtalk --quiet -- fmt stdlib/src/ stdlib/test/ stdlib/bootstrap-test/ tests/repl-protocol/fixtures/ examples/
    @echo "✅ Beamtalk source files formatted"

# Check Beamtalk source file formatting
fmt-check-beamtalk:
    @echo "📋 Checking Beamtalk source formatting..."
    @cargo run --bin beamtalk --quiet -- fmt-check stdlib/src/ stdlib/test/ stdlib/bootstrap-test/ tests/repl-protocol/fixtures/ examples/
    @echo "✅ Beamtalk formatting check passed"

# Run Dialyzer on Erlang runtime
[working-directory: 'runtime']
dialyzer:
    @echo "🔬 Running Dialyzer type checking..."
    rebar3 dialyzer

# Validate Dialyzer -spec attributes generated from Beamtalk type annotations.
# Compiles stdlib .bt sources to Core Erlang, extracts spec attributes, builds
# BEAM stubs with those specs embedded, and runs Dialyzer to verify well-formedness.
[unix]
dialyzer-specs: coverage-build
    #!/usr/bin/env bash
    set -euo pipefail
    echo "🔬 Validating generated -spec attributes..."
    # Compile stdlib to Core Erlang (preserves .core files)
    CORE_DIR=$(mktemp -d)
    trap 'rm -rf "$CORE_DIR"' EXIT
    # Copy .bt sources and build in temp dir to get .core files.
    # Flattened on purpose: stdlib module names come from the file stem, so any
    # stdlib/src/ subdirectories are irrelevant here (and unique stems are
    # enforced by build-stdlib's duplicate-stem check).
    find stdlib/src -type f -name '*.bt' -exec cp {} "$CORE_DIR/" \;
    cargo run --bin beamtalk --quiet -- build --stdlib-mode "$CORE_DIR/"
    # Run spec validation on the generated .core files
    escript scripts/validate_specs.escript "$CORE_DIR/build/"
    echo "✅ All generated specs are valid"

# Dialyzer spec validation (no-op on Windows — escript / bash not available)
[windows]
dialyzer-specs:
    @echo "⏭️  Skipping spec validation on Windows"

# ═══════════════════════════════════════════════════════════════════════════
# Testing
# ═══════════════════════════════════════════════════════════════════════════

# Run fast tests (Rust unit/integration + stdlib + BUnit + Erlang runtime + metamorphic, skip slow E2E)
# Typical time: ~4:35 (test-rust ~45s, test-stdlib ~20s, test-bunit ~97s, test-runtime ~1:40, test-metamorphic ~5s)
test: test-rust test-stdlib test-bunit test-runtime test-metamorphic

# Run Rust tests (unit + integration, skip slow E2E)
# cargo-nextest schedules every binary's tests through one runner, so the
# serial erlc-bound binaries (beamtalk-repl's assembler corpora, the CLI
# integration tests) overlap the CPU-bound beamtalk-codegen corpus instead of
# queuing behind it (`cargo test` runs binaries one at a time). nextest does not
# run doctests, so they run through `cargo test --doc` afterwards. Falls back to
# `cargo test` when cargo-nextest is absent (scripts/setup-cloud.sh and the
# devcontainer install it; CI installs it from get.nexte.st).
# `test-rust` and `test-rust-platform` take no parameters on purpose: CI chains
# them with other recipes (`just build clippy fmt-check test-rust lint-...`),
# and a variadic recipe would swallow every following recipe name as a test
# filter (nextest then runs 0 tests and the later recipes never run). The
# package selection and the skipped packages are parameters of the hidden
# `_test-rust`.
# Output: failures + the summary line only.
#
# Two tiers. `test-rust` is the fast tier: everything except `corpus_tests`.
# `test-corpus` is the slow tier: the ADR 0111/0131 state-threading agreement
# and corpus proofs (`local_producer_agreement*`, `*_corpus`,
# `repl_local_producer`, ...), about 230 tests that
# enumerate frames x constructs x statements and compile every cell, split per
# frame family so no test runs over a minute (BT-3888): roughly 10 of the
# suite's 18 minutes on a 4-core runner. They only prove things
# about the compiler crates they call in-process, so `ci-changed` and CI's
# Linux `test-corpus` job runs them only when those crates change; `just ci` always
# runs both tiers. The set is one nextest filterset, defined once here.
test-rust: (_test-rust "")

# The fast tier of one crate, for the edit loop (`just test-rust-crate
# beamtalk-codegen`): the skills run this after each change and leave the
# whole workspace to `just ci-changed`, the one full local run of a PR.
# NOTE (BT-4331): `beamtalk-cli`'s `cli_run` e2e tests need the `just build`
# artifacts (`runtime/apps/beamtalk_stdlib/ebin/*.beam`); without a preceding
# `just build` they fail fast naming that prerequisite instead of passing.
# A bin-only crate (no `lib` target, e.g. `beamtalk-compiler-port`) runs its
# bin/test/example targets only: cargo rejects `--lib` and `--doc` for it
# (BT-4419), so `_test-rust` drops both after asking `cargo metadata`.
test-rust-crate CRATE: (_test-rust CRATE)

# PARTITION is an optional nextest `--partition` spec (e.g. `count:1/2`) so CI can
# shard the tier across jobs; empty runs the whole tier.
# The slow tier (see `test-rust`). Linux-only in CI; no platform subset.
[unix]
test-corpus PARTITION="":
    #!/usr/bin/env bash
    set -o pipefail
    echo "🧬 Running the Rust corpus tier (state-threading agreement and corpus proofs)..."
    if command -v cargo-nextest >/dev/null 2>&1; then
        cargo nextest run --lib --bins --tests --examples --no-fail-fast --status-level fail --final-status-level fail -E '{{ corpus_tests }}' {{ if PARTITION == "" { "" } else { "--partition " + PARTITION } }} || exit $?
    else
        echo "⏭️  cargo-nextest not found: the corpus tier already ran inside test-rust's cargo test fallback (no tiering without nextest)"
    fi
    echo "✅ Rust corpus tier complete"

[windows]
test-corpus PARTITION="":
    @echo "🧬 Running the Rust corpus tier (state-threading agreement and corpus proofs)..."
    @if (Get-Command cargo-nextest -ErrorAction SilentlyContinue) { cargo nextest run --lib --bins --tests --examples --no-fail-fast --status-level fail --final-status-level fail -E '{{ corpus_tests }}' {{ if PARTITION == "" { "" } else { "--partition " + PARTITION } }}; if ($LASTEXITCODE -ne 0) { exit $LASTEXITCODE } } else { Write-Output "cargo-nextest not found: the corpus tier already ran inside test-rust's cargo test fallback (no tiering without nextest)" }
    @echo "✅ Rust corpus tier complete"

# The corpus-tier tests that read the runtime's shared fixtures (see
# `fixture_reader_tests`). Run after `test-rust` in CI when a fixture or one of
# its Rust readers changed; needs nextest, like `test-corpus`.
[unix]
test-fixture-readers:
    #!/usr/bin/env bash
    set -o pipefail
    echo "🧬 Running the corpus-tier tests that read the shared runtime fixtures..."
    if command -v cargo-nextest >/dev/null 2>&1; then
        cargo nextest run --lib --bins --tests --examples --no-fail-fast --status-level fail --final-status-level fail -E '{{ fixture_reader_tests }}' || exit $?
    else
        echo "⏭️  cargo-nextest not found: these tests already ran inside test-rust's cargo test fallback"
    fi
    echo "✅ Shared-fixture reader tests complete"

[windows]
test-fixture-readers:
    @echo "test-fixture-readers: skipped on Windows (covered by Linux CI)"

# The platform-sensitive subset of the Rust tests: every crate except the pure
# compiler crates whose tests are platform-independent and dominate the run
# (beamtalk-codegen's corpus agreement tests, beamtalk-repl's erlc-backed
# assembler corpora: ~15 of `test-rust`'s ~21 minutes on a 4-core runner).
# CI runs this on macOS and Windows and the full `test-rust` on Linux; nothing
# about those two crates' tests depends on the OS, so running them three times
# bought nothing. New crates are included here by default.
#
# The two crates' tests are left out by a nextest filterset over the whole
# workspace, not by `cargo --exclude` (BT-3879): `--exclude beamtalk-repl` drops
# the `test` feature its dev-dependency turns on in beamtalk-codegen, so cargo
# rebuilt beamtalk-codegen and every crate above it instead of reusing
# `just build`'s artifacts (~4.5 min of the Windows CI leg, plus ~1.5 min more
# for the doctests). Their doctests still run (seconds). The cargo-test
# fallback (no nextest) has no filterset, so it uses `--exclude`.
platform_independent_crates := "beamtalk-codegen beamtalk-repl"
platform_skip_filterset := replace(replace_regex(platform_independent_crates, '(\S+)', 'package(=${1})'), " ", " | ")
platform_skip_cargo_args := "--workspace " + replace_regex(platform_independent_crates, '(\S+)', '--exclude ${1}')
# The nextest filtersets `test-rust` and `test-rust-platform` run, shared with
# `check-rust-platform-partition` so the shard check lists the same tests.
fast_filterset := "not (" + corpus_tests + ")"
platform_filterset := fast_filterset + " & not (" + platform_skip_filterset + ")"

test-rust-platform: (_test-rust "" platform_filterset platform_skip_cargo_args)

# The lint set ci-platforms.yml's platform-check runs on macOS and Windows after
# `just build` (BT-5771 moved it here from the workflow so the unsharded Windows
# leg and the macOS lint shard run one list).
# On Windows, fmt-check skips Erlang/JS checks (platform-agnostic, Linux covers them).
# lint-workaround-comments (BT-2347 ratchet) is a no-op on Windows and enforces
# the same allowlist gate here that `just ci` enforces locally (BT-2841).
# lint-binary-literal-encoding (BT-3026) likewise no-ops on Windows; it rejects
# non-ASCII in Erlang binary literals lacking /utf8, which the compiler silently
# truncates to a control character.
# test-grammar (BT-3261) also no-ops on Windows (JS-only, Linux covers it): keeps
# the TextMate section-divider grammar and parse_divider_name from silently
# drifting apart, via a shared fixture run through the real Oniguruma engine.
# lint-removed-facade-names (BT-3646, ADR 0129) also no-ops on Windows; it keeps the
# retired injected-singleton names (see scripts/ci/lint-removed-facade-names.sh) out.
# lint-nlr-tuple-matches (BT-3758) also no-ops on Windows; it rejects hand-rolled
# `{'$bt_nlr', ...}` patterns in runtime sources (use the ?IS_NLR guard instead).
# test-lint-stamp (BT-3926) also no-ops on Windows; the pre-push hook's lint
# stamps must not depend on the cwd or the GIT_* variables a hook inherits.
# test-install-script runs scripts/ci/test-install.sh; on Windows only its
# unwritable-prefix cases run, through Git Bash as the documented install does (BT-5549).
platform-lint: clippy fmt-check lint-workaround-comments lint-binary-literal-encoding lint-removed-facade-names lint-nlr-tuple-matches test-grammar test-lint-stamp test-install-script

# One shard of `test-rust-platform` (BT-5771): the macOS platform-check leg runs
# the subset across jobs so it stays inside its step limit. PARTITION is a nextest
# `--partition` spec such as `count:1/2`; nextest's partitions of one filterset
# are disjoint and together cover it, and `check-rust-platform-partition` proves
# that for this filterset. The doctests, which nextest cannot partition, run in
# shard 1 only, so every test still runs exactly once. Run it on its own (not
# chained after other recipes): its parameter would swallow the next recipe name.
test-rust-platform-shard PARTITION: (_test-rust "" platform_filterset platform_skip_cargo_args PARTITION)

# The number of Linux `test-rust` shards (ADR 0159 decision 5): the one place it
# is set. ci.yml's `test-rust` matrix lists shards 1..N and
# scripts/ci/test_ci_platforms.py fails if it does not. The shard table of ADR
# 0159 decision 8 (BT-6086) takes this number over.
linux_rust_shards := "4"

# Shard SHARD (1..`linux_rust_shards`) of `test-rust`: nextest's `slice:i/N` deals
# the tests round-robin over the whole filtered list, so slow tests spread across
# shards (`count:` buckets per binary). The doctests, which nextest cannot
# partition, run in shard 1 only (see `_test-rust`), so every test runs exactly
# once; `check-rust-linux-partition` proves it. Run it on its own: its parameter
# would swallow the next recipe name.
test-rust-shard SHARD: (_test-rust "" fast_filterset "" "slice:" + SHARD + "/" + linux_rust_shards)

# Fail unless the N shards of one nextest filterset together list exactly the
# tests the unsharded run lists, each in one shard only (BT-5771, generalised to
# any filterset and partition mode by BT-6076). MODE is the nextest partition
# mode (`count` or `slice`); the shards are `MODE:i/N`. Needs nextest; lists (and
# so builds) the test binaries but runs no test.
[unix]
check-rust-partition FILTERSET MODE N:
    #!/usr/bin/env bash
    set -euo pipefail
    filter='{{ FILTERSET }}'
    # stdout is the JSON listing; build errors and warnings stay on stderr.
    list() { cargo nextest list --lib --bins --tests --examples --message-format json -E "$filter" "$@"; }
    tmp="$(mktemp -d)"
    trap 'rm -rf "$tmp"' EXIT
    list > "$tmp/full.json"
    shards=()
    for i in $(seq 1 {{ N }}); do list --partition "{{ MODE }}:$i/{{ N }}" > "$tmp/shard-$i.json"; shards+=("$tmp/shard-$i.json"); done
    python3 -I "{{ justfile_directory() }}/scripts/ci/check_nextest_partition.py" "$tmp/full.json" "${shards[@]}"

[windows]
check-rust-partition FILTERSET MODE N:
    @echo "check-rust-partition: Unix-only (the Linux and macOS legs run it)"

# The macOS legs' proof: the N `count:i/N` shards of `test-rust-platform` cover it.
check-rust-platform-partition N: (check-rust-partition platform_filterset "count" N)

# The Linux proof: the `slice:i/N` shards of `test-rust` (N = `linux_rust_shards`)
# cover the fast tier exactly once. ci.yml's `test-rust` job runs it in shard 2.
check-rust-linux-partition: (check-rust-partition fast_filterset "slice" linux_rust_shards)

# The cargo target kinds `--lib` and `--doc` select (a `[lib]` with a
# `crate-type` list reports those types instead of `lib`).
lib_target_kinds := "^(lib|rlib|dylib|cdylib|staticlib|proc-macro)$"

# CRATE is one package to test (`-p <crate>`), or empty for the workspace. A
# crate without a `lib` target gets neither `--lib` nor the `--doc` pass, which
# cargo rejects for it (BT-4419). FILTERSET is the nextest filterset of tests to
# run, and SKIP_CARGO_ARGS the packages it leaves out as cargo-test arguments for
# the no-nextest fallback (see `test-rust-platform`). PARTITION is an optional
# nextest `--partition` spec (see `test-rust-platform-shard`).
# `cargo test --doc` runs the doctests nextest does not. The criterion bench
# smoke is not here: see `test-benches-smoke` (nightly only, BT-3886).
[unix]
_test-rust CRATE FILTERSET=fast_filterset SKIP_CARGO_ARGS="" PARTITION="":
    #!/usr/bin/env bash
    set -o pipefail
    echo "🧪 Running Rust tests (fast{{ if PARTITION == "" { "" } else { ", shard " + PARTITION } }})..."
    pkg=() lib=(--lib) doc=(--doc) part=() lib_kinds='{{ lib_target_kinds }}'
    if [ -n "{{ PARTITION }}" ]; then
        command -v cargo-nextest >/dev/null 2>&1 || { echo "❌ a test partition ({{ PARTITION }}) needs cargo-nextest"; exit 1; }
        part=(--partition "{{ PARTITION }}")
        # nextest cannot partition the doctests: shard 1 runs them all.
        [[ "{{ PARTITION }}" =~ ^[a-z]+:1/ ]] || doc=()
    fi
    if [ -n "{{ CRATE }}" ]; then
        pkg=(-p "{{ CRATE }}")
        command -v jq >/dev/null 2>&1 || { echo "❌ jq is required to inspect {{ CRATE }}'s targets"; exit 1; }
        kinds=$(cargo metadata --no-deps --format-version 1 | jq -r --arg n "{{ CRATE }}" '.packages[] | select(.name == $n) | .targets[].kind[]') || exit $?
        [ -n "$kinds" ] || { echo "❌ no workspace package named {{ CRATE }}"; exit 1; }
        grep -qxE "$lib_kinds" <<<"$kinds" || { lib=(); doc=(); }
    fi
    if command -v cargo-nextest >/dev/null 2>&1; then
        cargo nextest run "${lib[@]}" --bins --tests --examples --no-fail-fast --status-level fail --final-status-level fail -E '{{ FILTERSET }}' "${part[@]}" "${pkg[@]}" || exit $?
        rest=()
    else
        echo "⚠️  cargo-nextest not found; falling back to cargo test (serial per binary, slower; runs the corpus tier and the bench smoke too)"
        rest=("--all-targets {{ SKIP_CARGO_ARGS }}")
    fi
    for targets in "${rest[@]}" "${doc[@]}"; do
        output=$(cargo test $targets --quiet "${pkg[@]}" 2>&1) && rc=0 || rc=$?
        echo "$output" | grep -E '^test result:|FAILED|^error' || true
        if [ $rc -ne 0 ]; then echo "$output"; exit $rc; fi
    done
    echo "✅ Rust tests complete"

[windows]
_test-rust CRATE FILTERSET=fast_filterset SKIP_CARGO_ARGS="" PARTITION="":
    @echo "🧪 Running Rust tests (fast{{ if PARTITION == "" { "" } else { ", shard " + PARTITION } }})..."
    @$pkg = @(); $lib = @('--lib'); $doc = $true; $part = @(); if ('{{ PARTITION }}' -ne '') { if (-not (Get-Command cargo-nextest -ErrorAction SilentlyContinue)) { Write-Output "a test partition ({{ PARTITION }}) needs cargo-nextest"; exit 1 }; $part = @('--partition', '{{ PARTITION }}'); if ('{{ PARTITION }}' -notmatch '^[a-z]+:1/') { $doc = $false } }; if ('{{ CRATE }}' -ne '') { $pkg = @('-p', '{{ CRATE }}'); $meta = cargo metadata --no-deps --format-version 1 | Out-String; if ($LASTEXITCODE -ne 0) { exit $LASTEXITCODE }; $p = ($meta | ConvertFrom-Json).packages | Where-Object { $_.name -eq '{{ CRATE }}' }; if (-not $p) { Write-Output "no workspace package named {{ CRATE }}"; exit 1 }; if (-not ($p.targets | Where-Object { $_.kind -match '{{ lib_target_kinds }}' })) { $lib = @(); $doc = $false } }; \
    if (Get-Command cargo-nextest -ErrorAction SilentlyContinue) { cargo nextest run @lib --bins --tests --examples --no-fail-fast --status-level fail --final-status-level fail -E '{{ FILTERSET }}' @part @pkg; if ($LASTEXITCODE -ne 0) { exit $LASTEXITCODE } } else { Write-Output "cargo-nextest not found; falling back to cargo test (serial per binary, slower)"; $output = cargo test --all-targets --quiet @pkg {{ SKIP_CARGO_ARGS }} 2>&1 | Out-String; $exitCode = $LASTEXITCODE; $output -split "`n" | Select-String -Pattern "^test result:|FAILED|^error"; if ($exitCode -ne 0) { Write-Output $output; exit $exitCode } }; \
    if ($doc) { $output = cargo test --doc --quiet @pkg 2>&1 | Out-String; $exitCode = $LASTEXITCODE; $output -split "`n" | Select-String -Pattern "^test result:|FAILED|^error"; if ($exitCode -ne 0) { Write-Output $output; exit $exitCode } }
    @echo "✅ Rust tests complete"

# Bench smoke (BT-3886): every criterion bench binary once, in test mode
# (`cargo test --bench '*'` runs each benchmark function a single time, as the
# old `cargo test --all-targets` did). It is what caught BT-3868's Windows
# main-thread stack overflow, so nightly.yml runs it on its macOS/Windows
# matrix; it is ~1-2 minutes of serial wall time (`benches/build_bench.rs`
# cold-builds the stdlib), which is why it is not part of `test-rust`.
# `--bench '*'`, not `--benches`: `--benches` selects every target with
# `bench = true`, which a lib target is by default, so it re-ran every crate's
# unit tests serially, corpus tier included (~21 of the step's ~22 minutes).
# nextest cannot run these: it lists a `harness = false` binary with
# `--list`, and build_bench builds the stdlib before it parses arguments.
test-benches-smoke:
    @echo "🧪 Running criterion benches in test mode (bench smoke)..."
    cargo test --bench '*' --quiet
    @echo "✅ Bench smoke complete"

# Perf-script smoke (BT-5059): the parameterised scripts in runtime/perf, run once
# with tiny iteration counts so they stay runnable. They are not part of `ci`, and
# the numbers they print mean nothing at this size; a pass says only that the script
# starts and finishes. `bench_adr0137_gates.escript` hand-lowers the Core Erlang the
# compiler generates for `runtime/perf/self_send_bench` by regex edits with asserted
# match counts, so it aborts when codegen changes the shape (the `_Val4` ->
# `_Val@4` temp rename in BT-4140 broke it for three weeks unnoticed). The
# argument-free scripts run for 10-90 s each at fixed sizes and are not covered.
# Nightly only (nightly.yml, macOS job), like `test-benches-smoke`.
[unix]
test-perf-smoke: build-stdlib
    #!/usr/bin/env bash
    set -euo pipefail
    root="{{justfile_directory()}}"
    tmp="$(mktemp -d)"
    trap 'rm -rf "$tmp"' EXIT
    echo "🧪 Perf-script smoke (tiny iteration counts)..."
    cp -R "$root/runtime/perf/self_send_bench" "$tmp/bench"
    (cd "$tmp/bench" && "$root/target/debug/beamtalk" build >/dev/null)
    export ERL_FLAGS="+S 1 -pa $root/runtime/_build/default/lib/beamtalk_runtime/ebin -pa $root/runtime/apps/beamtalk_stdlib/ebin"
    TMPDIR="$tmp" escript "$root/runtime/perf/bench_adr0137_gates.escript" "$tmp/bench" 3 200 >/dev/null
    escript "$root/runtime/perf/bench_telemetry_facade.escript" 3 2000 >/dev/null
    escript "$root/runtime/perf/bench_actor_state_home.escript" "$root/runtime/_build/default/lib/beamtalk_runtime/ebin" 2 200 >/dev/null
    erlc -I "$root/runtime/apps" -o "$tmp" "$root/runtime/perf/bench_block_threading.erl"
    escript "$root/runtime/perf/bench_loop_modes.escript" "$tmp" 1 >/dev/null
    echo "✅ Perf-script smoke complete"

[windows]
test-perf-smoke:
    @echo "test-perf-smoke: skipped on Windows (escript + generated-Core hand-lowering; covered by the unix nightly jobs)"

# Run REPL protocol tests (slow - full pipeline, ~50s)
test-repl-protocol: build-stdlib
    @echo "🧪 Running REPL protocol tests (slow - ~50s)..."
    cargo test --test repl_protocol -- --ignored

# Deprecated alias for test-repl-protocol — kept for one release cycle (BT-2085).
# Will be removed after the deprecation window.
test-e2e:
    @echo "⚠️  'just test-e2e' is deprecated; use 'just test-repl-protocol' instead."
    @just test-repl-protocol

# Run cross-surface parity tests (BT-2077, BT-2078, BT-2081)
# Drives the same input through REPL / MCP / CLI / LSP and asserts agreement.
# Single-threaded (--test-threads=1) because cases share one workspace.
# `parity` is the value/load/lint/test corpus; its `diagnostic_parity` module is
# the diagnostic-shape corpus added in BT-2078 and its `lsp_parity` module the LSP
# capability suite (hover/completion/definition/workspace symbol) added in
# BT-2081. BT-6047: all three are one test binary, so this links once and boots
# the pooled workspace (`pool::shared_repl`, one per process) once.
test-parity: build
    @echo "🧪 Running parity tests (REPL / MCP / CLI / LSP)..."
    cargo test -p beamtalk-parity-tests --test parity -- --ignored --test-threads=1
    @echo "✅ Parity tests complete"

# Run workspace integration tests (requires Erlang/OTP runtime, ~10s)
# Output: summary only on success, full output on failure
[unix]
test-integration: build-stdlib
    #!/usr/bin/env bash
    set -o pipefail
    echo "🧪 Running workspace integration tests..."
    output=$(cargo test --bin beamtalk -- --ignored --test-threads=1 2>&1) && rc=0 || rc=$?
    echo "$output" | grep -E '^test result:|FAILED|^error' || true
    if [ $rc -ne 0 ]; then echo "$output"; exit $rc; fi
    echo "✅ Integration tests complete"

[windows]
test-integration: build-stdlib
    @echo "🧪 Running workspace integration tests..."
    @$output = cargo test --bin beamtalk -- --ignored --test-threads=1 2>&1 | Out-String; $exitCode = $LASTEXITCODE; $output -split "`n" | Select-String -Pattern "^test result:|FAILED|^error"; if ($exitCode -ne 0) { Write-Output $output; exit $exitCode }
    @echo "✅ Integration tests complete"

# Run MCP server integration tests (auto-starts REPL via test fixture, ~15s)
# Output: summary only on success, full output on failure
[unix]
test-mcp: build
    #!/usr/bin/env bash
    set -o pipefail
    echo "🧪 Running MCP server integration tests..."
    output=$(cargo test -p beamtalk-mcp -- --ignored --test-threads=1 2>&1) && rc=0 || rc=$?
    echo "$output" | grep -E '^test result:|FAILED|^error' || true
    if [ $rc -ne 0 ]; then echo "$output"; exit $rc; fi
    echo "✅ MCP integration tests complete"

[windows]
test-mcp: build
    @echo "🧪 Running MCP server integration tests..."
    @$output = cargo test -p beamtalk-mcp -- --ignored --test-threads=1 2>&1 | Out-String; $exitCode = $LASTEXITCODE; $output -split "`n" | Select-String -Pattern "^test result:|FAILED|^error"; if ($exitCode -ne 0) { Write-Output $output; exit $exitCode }
    @echo "✅ MCP integration tests complete"

# Run ALL tests (unit + integration + REPL protocol + Erlang runtime)
test-all: test-rust test-stdlib test-bunit test-integration test-mcp test-repl-protocol test-runtime

# Smoke test installed layout (install to temp dir, verify binary + compiler work)
[unix]
test-install: build-release build-stdlib build-corpus
    #!/usr/bin/env bash
    set -euo pipefail
    echo "🧪 Smoke-testing installed layout..."
    TMPDIR=$(mktemp -d)
    cleanup() { rm -rf "$TMPDIR"; }
    trap cleanup EXIT

    # BT-6047: `install`'s own dependencies (build-release build-stdlib build-corpus)
    # are this recipe's, so they have already run; `just ci` runs this recipe with
    # --no-deps after its own `build`, and a second pass would rebuild the Erlang
    # runtime and stdlib beams the other ci groups are using.
    just --no-deps install "$TMPDIR"

    # 1. Verify binary runs
    "$TMPDIR/bin/beamtalk" --version
    echo "✅ beamtalk --version OK"

    # 2. Verify stdlib BEAM files are present
    STDLIB_DIR="$TMPDIR/lib/beamtalk/lib/beamtalk_stdlib/ebin"
    RUNTIME_DIR="$TMPDIR/lib/beamtalk/lib/beamtalk_runtime/ebin"
    test -d "$STDLIB_DIR"
    test -d "$RUNTIME_DIR"
    echo "✅ Stdlib and runtime directories present"

    # 2a. The MCP example corpus is a build output (BT-4614), not embedded in
    # the binary: the installed beamtalk-mcp reads it from
    # share/beamtalk/corpus.json (beamtalk_examples::BUNDLED_CORPUS_RELPATH).
    test -s "$TMPDIR/share/beamtalk/corpus.json"
    echo "✅ MCP example corpus installed"
    # Stdlib sources the LSP navigates into (BT-5077: same install logic as the
    # Windows archives, scripts/install-share.sh).
    test -s "$TMPDIR/share/beamtalk/stdlib/src/integer.bt"
    echo "✅ Stdlib sources installed"

    # 2b. Verify the installed stdlib class beams (bt@*.beam) are exactly the
    # modules the installed beamtalk_stdlib.app activates. Both come from
    # `build-stdlib`'s output dir, not rebar3's _build
    # (scripts/install-otp-apps.sh, BT-4119/BT-4384): a class beam missing
    # from the `classes`/`protocol_modules` env is never activated, an env
    # entry with no beam fails activation at startup, and the `modules` list
    # must match the installed beams. A count of 0 means the stdlib build no
    # longer writes where install-otp-apps.sh reads.
    # (BT-4925: the guard is a script, not `find | grep -q`, which SIGPIPEs
    # find under pipefail and read a populated dir as empty.)
    scripts/ci/check-stdlib-class-beams.sh runtime/apps/beamtalk_stdlib/ebin
    erl -noshell -eval '
        [Ebin] = init:get_plain_arguments(),
        {ok, [{application, beamtalk_stdlib, Props}]} =
            file:consult(filename:join(Ebin, "beamtalk_stdlib.app")),
        Env = proplists:get_value(env, Props),
        Activated = lists:usort(
            [maps:get(module, C) || C <- proplists:get_value(classes, Env)] ++
                proplists:get_value(protocol_modules, Env)),
        Listed = lists:usort(proplists:get_value(modules, Props)),
        Beams = lists:usort([list_to_atom(filename:basename(F, ".beam"))
                             || F <- filelib:wildcard("*.beam", Ebin)]),
        ClassBeams = [M || M <- Beams, lists:prefix("bt@", atom_to_list(M))],
        Checks = [{"class beams missing from the classes/protocol_modules env", ClassBeams -- Activated},
                  {"classes/protocol_modules env entries with no installed beam", Activated -- ClassBeams},
                  {"installed beams missing from the modules list", Beams -- Listed},
                  {"modules list entries with no installed beam", Listed -- Beams}],
        Failed = [{What, Mods} || {What, Mods} <- Checks, Mods =/= []],
        [io:format("installed beamtalk_stdlib.app mismatch: ~s: ~p~n", [What, Mods])
         || {What, Mods} <- Failed],
        io:format("~b~n", [length(ClassBeams)]),
        halt(case Failed of [] -> 0; _ -> 1 end).
    ' -extra "$STDLIB_DIR" > "$TMPDIR/stdlib-app-check.out" || {
        cat "$TMPDIR/stdlib-app-check.out"
        echo "❌ Installed stdlib class beams and beamtalk_stdlib.app disagree"
        exit 1
    }
    echo "✅ All $(tail -n 1 "$TMPDIR/stdlib-app-check.out") installed stdlib class beams match beamtalk_stdlib.app"

    # 3. Verify runtime include headers are present
    test -f "$TMPDIR/lib/beamtalk/lib/beamtalk_runtime/include/beamtalk.hrl"
    echo "✅ Runtime include headers present"

    # 4. Scaffold a project, add a class, and run it end-to-end
    (cd "$TMPDIR" && "$TMPDIR/bin/beamtalk" new smoke_project)
    echo "✅ beamtalk new smoke_project OK"
    # Dictionary, List (inject:into:) and Console are stdlib classes, loaded
    # only from the installed bt@stdlib@* beams — not just `21 + 21`, which
    # a stdlib-less install also runs.
    printf '%s\n' \
        'Object subclass: SmokeTest' \
        '  class run =>' \
        '    d := (Dictionary new at: #a put: 20) at: #b put: 22' \
        '    Console printLine: "smoke=" ++ (d values inject: 0 into: [:acc :x | acc + x]) printString' \
        > "$TMPDIR/smoke_project/src/SmokeTest.bt"
    SMOKE_OUT=$(cd "$TMPDIR/smoke_project" && "$TMPDIR/bin/beamtalk" run SmokeTest run)
    if ! grep -qx 'smoke=42' <<<"$SMOKE_OUT"; then
        echo "❌ beamtalk run SmokeTest>>run printed '$SMOKE_OUT', expected 'smoke=42'"
        exit 1
    fi
    echo "✅ beamtalk run SmokeTest>>run OK (stdlib classes load)"

    # 5. Verify native Erlang with -include_lib compiles in installed layout
    mkdir -p "$TMPDIR/smoke_project/native"
    cat > "$TMPDIR/smoke_project/native/smoke_native.erl" <<'ERLEOF'
    -module(smoke_native).
    -include_lib("beamtalk_runtime/include/beamtalk.hrl").
    -export([ok/0]).
    ok() -> ok.
    ERLEOF
    (cd "$TMPDIR/smoke_project" && "$TMPDIR/bin/beamtalk" build)
    echo "✅ Native Erlang with -include_lib compiles in installed layout"

    echo "✅ All smoke tests passed"

# Run .btscript expression tests (ADR 0014 Phase 1, ~20s) (also available as `beamtalk test-script`)
# Accepts optional path to run a single file: just test-stdlib bootstrap-test/arithmetic.btscript
# Output: summary only (--quiet suppresses per-file lines)
[working-directory: 'stdlib']
test-stdlib *ARGS: build-stdlib
    @echo "🧪 Running stdlib tests..."
    @cargo run --bin beamtalk --quiet -- test-stdlib --warnings-as-errors --quiet {{ ARGS }}
    @echo "✅ Stdlib tests complete"

# Run BUnit TestCase tests (ADR 0014 Phase 2)
# Accepts optional path: just test-bunit test/dictionary_test.bt
# Output: summary only (--quiet suppresses per-class lines)
[working-directory: 'stdlib']
test-bunit *ARGS: build-stdlib
    @echo "🧪 Running BUnit tests..."
    @cargo run --bin beamtalk --quiet -- test --warnings-as-errors --quiet {{ ARGS }}
    @echo "✅ BUnit tests complete"

# Hermeticity check (BT-5035): run the beamtalk-cli unit tests with HOME pointing
# at an empty directory and fail if anything was written under it. A CLI test that
# touches the real `~/.beamtalk` instead of a `BeamtalkPaths` rooted in a temp
# directory (`test_support::TestHome`) leaves a `.beamtalk` behind and fails here.
test-hermetic-home:
    #!/usr/bin/env bash
    set -euo pipefail
    erl_bin="$(dirname "$(mise which erl 2>/dev/null || command -v erl)")"
    cargo_home="${CARGO_HOME:-$HOME/.cargo}"
    rustup_home="${RUSTUP_HOME:-$HOME/.rustup}"
    fake_home="$(mktemp -d)"
    trap 'rm -rf "$fake_home"' EXIT
    HOME="$fake_home" PATH="$erl_bin:$PATH" CARGO_HOME="$cargo_home" RUSTUP_HOME="$rustup_home" \
        cargo test --locked -p beamtalk-cli --lib --bins
    leftover="$(find "$fake_home" -mindepth 1 -maxdepth 1 \( -name '.beamtalk' -o -name '.config' \))"
    if [ -n "$leftover" ]; then
        echo "❌ tests wrote under the fake HOME:" >&2
        find "$fake_home" -mindepth 1 | head -20 >&2
        exit 1
    fi
    echo "✅ no test touched HOME"

# Verify ThreadedIr::verify() (ADR 0111) invariants hold across the full
# stdlib/test/*.bt + stdlib/bootstrap-test/*.btscript corpus (BT-3136
# close-out; BT-3424/ADR 0118 close-out corrected this comment's corpus
# claim below). Compiling that corpus via `test-stdlib`/`test-bunit`
# already runs every state-threading codegen path where
# `report_threaded_ir_verify_errors` (control_flow/mod.rs) checks each
# `threaded_ir::verify()` invariant via `debug_assert!` — live here because
# `cargo run` builds in the dev profile (debug_assertions on), so any
# violation hard-panics the build instead of only degrading to a
# diagnostic, as it would in a release build. This is a thin alias over
# those existing corpus-compiling recipes — a named, explicit CI gate for
# the verifier itself, not a new test harness.
#
# `stdlib/bootstrap-test/*.btscript` (exercised by `test-stdlib`) is
# bootstrap-primitive-only — arithmetic, booleans, equality, strings — and
# contains no Actor code, so it never reaches the actor-state-threading
# invariants (gen_server routing, self-send
# sequencing) this verifier spends most of its checks on. Those are
# exercised by `stdlib/test/*.bt` (via `test-bunit`): specifically
# `actor_self_send_position_matrix_test.bt`, `value_type_mutation_matrix_test.bt`,
# and `metamorphic_threading_test.bt`, plus every other Actor-bearing BUnit
# suite. `test-stdlib` stays a dependency because it's cheap and still
# covers the value-type/loop/conditional state-threading invariants that
# don't need an Actor.
#
# This recipe does not assert anything beyond what `test-stdlib`/`test-bunit`
# already assert when run directly — `debug_assert!` already fires during
# any dev-profile compile of this corpus, which is exactly what those two
# recipes do. Checked whether a cheap addition (e.g. a
# `BEAMTALK_THREADED_IR_STRICT` env var making `report_threaded_ir_verify_errors`
# hard-fail even in a release-profile compile, where `debug_assert!` is
# compiled out) could make this recipe assert something new: no such env
# var exists today, and adding the strict-release path would need a second,
# separate release build of the whole corpus just for this recipe — not
# cheap, and no CI job currently compiles this corpus in release mode for
# it to guard. Left as a thin alias; revisit if a release-mode compile of
# this corpus is ever added to CI.
#
# `just` dedupes shared dependencies within ONE invocation, so `just ci`
# (which lists `verify-threaded-ir` alongside `test`) doesn't recompile the
# corpus twice. That dedup does NOT apply across separate CI steps: ci.yml's
# `test-beam` job deliberately does not add a standalone "run
# verify-threaded-ir" step after its own `test-stdlib`/`test-bunit` steps,
# since those already exercise this exact corpus under debug_assertions —
# a third invocation there would recompile it for zero new detection.
verify-threaded-ir: test-stdlib test-bunit
    #!/usr/bin/env bash
    set -euo pipefail
    echo "✅ ThreadedIr verifier: no invariant violations across stdlib + bootstrap-test corpus"
    # BT-5947 (ADR 0156 C3): ThreadingMode histogram. A compile-only pass over
    # the same corpus (`BEAMTALK_CORE_SNAPSHOT_ONLY` stops each command once
    # its `.core` is written: no .beam, no test run) with the codegen census
    # on, so the loop-mode counts are reproducible rather than a local probe.
    CENSUS="$(pwd)/target/threading-mode-census.txt"
    mkdir -p target
    rm -f "$CENSUS"
    SNAP="$(mktemp -d)"
    trap 'rm -rf "$SNAP"' EXIT
    export BEAMTALK_THREADING_MODE_CENSUS="$CENSUS" BEAMTALK_CORE_SNAPSHOT_ONLY=1
    BEAMTALK_CORE_SNAPSHOT_DIR="$SNAP" \
        cargo run --bin beamtalk --quiet -- build-stdlib --quiet
    (cd stdlib && BEAMTALK_CORE_SNAPSHOT_DIR="$SNAP" \
        cargo run --bin beamtalk --quiet -- test-stdlib --quiet)
    (cd stdlib && BEAMTALK_CORE_SNAPSHOT_DIR="$SNAP" \
        cargo run --bin beamtalk --quiet -- test --quiet)
    python3 scripts/ci/threading-mode-histogram.py "$CENSUS"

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
core-diff-snapshot OUT_DIR MODE="snapshot-only": build-rust build-erlang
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
# in .github/workflows/ci.yml) — the base snapshot is a pure function of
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
# of the two output directories is non-empty (or either is empty). CI runs it
# (the `core-diff-modes` job) only when the three commands' pipelines or the
# `core-diff*` recipes change. ~3 min extra: a full run compiles `.beam`s and
# executes the tests.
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
    for d in snapshot-only full; do
        # `-print -quit`, not `| grep -q .`: under pipefail, grep exiting on
        # the first match SIGPIPEs find and fails the pipeline.
        if [[ -z "$(find "$OUT/$d" -name '*.core' -print -quit)" ]]; then
            echo "❌ core-diff-modes: $d snapshot holds no .core files" >&2
            exit 1
        fi
    done
    if diff -r "$OUT/snapshot-only" "$OUT/full"; then
        echo "✅ core-diff-modes: snapshot-only and full leave identical .core files"
    else
        echo "❌ core-diff-modes: snapshot-only and full .core outputs differ (see diff above) — a .core write likely moved after a snapshot-only early return" >&2
        exit 1
    fi

# BT-4939: the self-check behind `core-diff:enforce`. Snapshots this checkout,
# then snapshots a git worktree of the same commit at a different path, and
# fails if the two differ — i.e. if any generated Core Erlang still depends on
# the checkout directory. (`core-diff` compares a PR head against a base built
# in `target/core-diff/_base-worktree`, so this is exactly its situation.)
# Uncommitted changes are not in the worktree, so run it on a clean tree. The
# worktree shares this checkout's cargo target dir, so only the workspace
# crates rebuild. CI runs it in the `core-diff-modes` job.
#
# Linux only — see `core-diff-snapshot`'s own tag; this recipe calls it.
[linux]
core-diff-relocation OUT_DIR="target/core-diff-relocation":
    #!/usr/bin/env bash
    set -euo pipefail
    ROOT="$(pwd)"
    mkdir -p "{{OUT_DIR}}"
    OUT="$(cd "{{OUT_DIR}}" && pwd)"
    WT="$OUT/_relocated-worktree/a/deliberately/different/checkout"
    git worktree remove --force "$WT" >/dev/null 2>&1 || true
    git worktree prune
    rm -rf "$OUT/_relocated-worktree"
    mkdir -p "$(dirname "$WT")"
    git worktree add --detach --quiet "$WT" HEAD
    trap 'git worktree remove --force "$WT" >/dev/null 2>&1 || true' EXIT
    just core-diff-snapshot "$OUT/here" snapshot-only
    # BT-4959: trust only this worktree's `mise.toml`, for this command only
    # (see `core-diff-base-snapshot`); it is a checkout of this repository's
    # own HEAD, and the global mise trust store is not touched.
    (cd "$WT" && CARGO_TARGET_DIR="$ROOT/target" MISE_TRUSTED_CONFIG_PATHS="${MISE_TRUSTED_CONFIG_PATHS:+$MISE_TRUSTED_CONFIG_PATHS:}$WT" just core-diff-snapshot "$OUT/relocated" snapshot-only)
    for d in here relocated; do
        if [[ -z "$(find "$OUT/$d" -name '*.core' -print -quit)" ]]; then
            echo "❌ core-diff-relocation: $d snapshot holds no .core files" >&2
            exit 1
        fi
    done
    if diff -r "$OUT/here" "$OUT/relocated"; then
        echo "✅ core-diff-relocation: snapshots of one commit from two directories are identical"
    else
        echo "❌ core-diff-relocation: snapshots differ by checkout directory (see diff above) — extend scripts/ci/core_diff_normalise.py" >&2
        exit 1
    fi

# Run learning guide doctests (docs/learning/ — separate from stdlib tests)
# Extracts ```beamtalk blocks from Markdown chapters and runs them via test-docs
test-learn: build-stdlib
    @echo "📚 Running learning guide doctests..."
    @cargo run --bin beamtalk --quiet -- test-docs --warnings-as-errors --quiet docs/learning/
    @echo "✅ Learning guide tests complete"

# Run the metamorphic testing harness (BT-3117): apply semantics-preserving
# AST transforms (block-wrap, rename-locals, redundant-temp) to every
# bootstrap-test `// =>` expression and assert the transformed variant still
# evaluates to the same expected result. ~5s over the full corpus.
# Accepts optional path: just test-metamorphic bootstrap-test/blocks.btscript
[working-directory: 'stdlib']
test-metamorphic *ARGS: build-stdlib
    @echo "🧬 Running metamorphic tests..."
    @cargo run --bin beamtalk --quiet -- test-metamorphic --warnings-as-errors --quiet {{ ARGS }}
    @echo "✅ Metamorphic tests complete"

# ADR 0131 oracle (BT-3841; the check retired in BT-3913): compile every probe
# cell, run it on a BEAM and compare with the checked-in measured table
# (`semantic_analysis/tests/adr0131_statement_measured.tsv`,
# `adr0131_operand_measured.tsv`), asserting zero silent drops (no cell
# answers `wrong`). `ADR0131_MEASURE_BLESS=1 just
# measure-adr0131-statements` rewrites the tables.
measure-adr0131-statements: build-stdlib
    @echo "📐 Measuring the ADR 0131 probe cells on a BEAM..."
    cargo build --workspace
    cargo test -p beamtalk-cli --test cli adr0131_ -- --ignored --nocapture --test-threads=1

# Regenerate the shared REPL op-table fixture (BT-4673) from the Erlang op table
# (`beamtalk_repl_op_table`). The Rust RequestBuilder conformance test,
# `beamtalk-surface-drift` and the repl-protocol.md check read this file.
[unix]
gen-op-table-fixture: build-erlang
    escript scripts/gen_op_table_fixture.escript runtime/_build/default/lib/beamtalk_runtime/ebin runtime/apps/beamtalk_workspace/test/fixtures/repl_op_table.json
    @echo "✅ Wrote runtime/apps/beamtalk_workspace/test/fixtures/repl_op_table.json"

# Bare `rebar3 eunit` (no --app/--module) runs the `eunit_tests` set that
# runtime/rebar.config.script generates: every app's source modules + their
# `_tests` companions, plus every standalone test-dir suite (BT-3896). Never
# pass --app here: it silently skips test-dir suites with no src/ counterpart.
# Run Erlang runtime unit tests
# Output: summary only on success, full output on failure followed by a
# stderr summary naming every failed/cancelled test (scripts/ci/eunit-failure-summary.sh)
[unix]
[working-directory: 'runtime']
test-runtime: build-stdlib
    #!/usr/bin/env bash
    set -eo pipefail
    export ERL_EPMD_PORT="${ERL_EPMD_PORT:-{{test_epmd_port}}}"
    echo "🧪 Running Erlang runtime unit tests..."
    if OUTPUT=$(BEAMTALK_NO_FILE_LOG=1 BEAMTALK_NO_FOREGROUND_PRUNE=1 rebar3 eunit --cover=false 2>&1); then
        echo "$OUTPUT" | tail -2
    else
        echo "$OUTPUT"
        echo "$OUTPUT" | ../scripts/ci/eunit-failure-summary.sh "EUnit runtime+workspace+compiler"
        exit 1
    fi
    if OUTPUT=$(BEAMTALK_NO_FILE_LOG=1 BEAMTALK_NO_FOREGROUND_PRUNE=1 rebar3 eunit --cover=false --dir=apps/beamtalk_stdlib/test 2>&1); then
        echo "$OUTPUT" | tail -2
    else
        echo "$OUTPUT"
        echo "$OUTPUT" | ../scripts/ci/eunit-failure-summary.sh "EUnit stdlib"
        exit 1
    fi
    echo "✅ Runtime tests complete"

# `"$_"` turns each stderr line (a PowerShell ErrorRecord under `2>&1`) back
# into its plain text, so rebar3's compiler warnings print as themselves rather
# than as NativeCommandError blocks (BT-4775). Each line is printed as it
# arrives (`Write-Host`) and kept for the failure summary: capturing the whole
# run first left a job cancelled at its timeout with no output at all, and
# `BEAMTALK_EUNIT_PROGRESS` (beamtalk_eunit_progress) prints each module and,
# past a minute, the stuck test, so a hang names itself (BT-5865).
[windows]
[working-directory: 'runtime']
test-runtime: build-stdlib
    @echo "🧪 Running Erlang runtime unit tests..."
    @if (-not $env:ERL_EPMD_PORT) { $env:ERL_EPMD_PORT = "{{test_epmd_port}}" }; $ErrorActionPreference = 'Continue'; $env:BEAMTALK_NO_FILE_LOG = "1"; $env:BEAMTALK_NO_FOREGROUND_PRUNE = "1"; $env:BEAMTALK_EUNIT_PROGRESS = "1"; $lines = [System.Collections.Generic.List[string]]::new(); rebar3 eunit '--cover=false' 2>&1 | ForEach-Object { $l = "$_"; $lines.Add($l); Write-Host $l }; $exitCode = $LASTEXITCODE; if ($exitCode -ne 0) { ($lines -join "`n") | bash ../scripts/ci/eunit-failure-summary.sh "EUnit runtime+workspace+compiler"; exit $exitCode }
    @$ErrorActionPreference = 'Continue'; $env:BEAMTALK_NO_FILE_LOG = "1"; $env:BEAMTALK_NO_FOREGROUND_PRUNE = "1"; $env:BEAMTALK_EUNIT_PROGRESS = "1"; $lines = [System.Collections.Generic.List[string]]::new(); rebar3 eunit '--cover=false' '--dir=apps/beamtalk_stdlib/test' 2>&1 | ForEach-Object { $l = "$_"; $lines.Add($l); Write-Host $l }; $exitCode = $LASTEXITCODE; if ($exitCode -ne 0) { ($lines -join "`n") | bash ../scripts/ci/eunit-failure-summary.sh "EUnit stdlib"; exit $exitCode }
    @echo "✅ Runtime tests complete"

# The EUnit modules for path confinement and git ops on the project root
# (BT-5727): canonical paths, case folding, symlinks and line endings are
# platform-specific, so `ci-platforms.yml`'s platform-check runs these on macOS
# and Windows, where the full `test-runtime` runs only nightly (BT-5746).
# Run the path-confinement and git EUnit modules
[unix]
[working-directory: 'runtime']
test-runtime-paths: build-stdlib
    BEAMTALK_NO_FILE_LOG=1 BEAMTALK_NO_FOREGROUND_PRUNE=1 rebar3 eunit --cover=false \
        --module=beamtalk_workspace_file_tests,beamtalk_repl_paths_tests,beamtalk_workspace_staging_tests,beamtalk_git_tests,beamtalk_repl_ops_git_tests,beamtalk_test_runner_paths_tests

[windows]
[working-directory: 'runtime']
test-runtime-paths: build-stdlib
    @$env:BEAMTALK_NO_FILE_LOG = "1"; $env:BEAMTALK_NO_FOREGROUND_PRUNE = "1"; rebar3 eunit '--cover=false' '--module=beamtalk_workspace_file_tests,beamtalk_repl_paths_tests,beamtalk_workspace_staging_tests,beamtalk_git_tests,beamtalk_repl_ops_git_tests,beamtalk_test_runner_paths_tests'; exit $LASTEXITCODE

# EUnit test-isolation check (BT-4934): catches test modules that rely on state
# another module left behind. MODE is one of:
#   alone    each module in its own fresh node, JOBS nodes at a time (default 4)
#   reverse  the whole suite in reverse module order
#   random   the whole suite in a shuffled order; the seed is printed and
#            `--seed S` (in ARGS) reproduces it
#   forward  the whole suite in sorted order (control for the other modes)
#   groups   the whole suite as N fresh nodes at once (N = cores; ARGS:
#            --groups N, --group I to rerun one group, --check-cases DIR);
#            shadow only, `test-runtime` still runs `rebar3 eunit` (BT-6078)
# Prints a table (module, tests, failures, time); exits non-zero if any module
# fails. Uses `test-runtime`'s environment (BEAMTALK_NO_FILE_LOG=1,
# BEAMTALK_NO_FOREGROUND_PRUNE=1, cover off). ARGS: --jobs N, --seed S,
# --only M1,M2 (e.g. `just test-isolation alone --only beamtalk_wire_tests`).
# Details: scripts/ci/eunit-isolation.escript. Run nightly (nightly.yml).
[unix]
[working-directory: 'runtime']
test-isolation MODE="alone" *ARGS: build-stdlib
    ERL_EPMD_PORT="${ERL_EPMD_PORT:-{{test_epmd_port}}}" escript ../scripts/ci/eunit-isolation.escript {{MODE}} {{ARGS}}

# Shadow run of the EUnit node-group runner (BT-6078): the `rebar3 eunit` run
# `test-runtime` does, with a surefire XML per module, then the same suite as node
# groups (`test-isolation groups`), then a check that both ran the same test cases
# (same count, same names). Times of both land in
# `_build/isolation/groups-summary.md` for the CI job summary. Exits non-zero if
# either run fails or the case check does. Nightly (nightly.yml); not a PR check.
[unix]
[working-directory: 'runtime']
test-isolation-groups-shadow *ARGS: build-stdlib
    #!/usr/bin/env bash
    set -uo pipefail
    export ERL_EPMD_PORT="${ERL_EPMD_PORT:-{{test_epmd_port}}}"
    export BEAMTALK_NO_FILE_LOG=1 BEAMTALK_NO_FOREGROUND_PRUNE=1
    ref="$PWD/_build/isolation/reference"
    rm -rf "$ref" && mkdir -p "$ref"
    echo "== rebar3 eunit, one node (the reference run) =="
    start=$SECONDS
    BEAMTALK_EUNIT_SUREFIRE_DIR="$ref" rebar3 eunit --cover=false; rc_main=$?
    BEAMTALK_EUNIT_SUREFIRE_DIR="$ref" rebar3 eunit --cover=false --dir=apps/beamtalk_stdlib/test; rc_stdlib=$?
    serial=$((SECONDS - start))
    echo "rebar3 eunit (runtime+workspace+compiler+test_support, then stdlib): ${serial}s, exit $rc_main/$rc_stdlib"
    echo "== node groups =="
    escript ../scripts/ci/eunit-isolation.escript groups --check-cases "$ref" {{ARGS}}; rc_groups=$?
    printf '\nOne-node `rebar3 eunit` on the same runner: **%ss** (exit %s/%s). Reference XML: `runtime/_build/isolation/reference`.\n' \
        "$serial" "$rc_main" "$rc_stdlib" >> _build/isolation/groups-summary.md
    [ "$rc_main" -eq 0 ] && [ "$rc_stdlib" -eq 0 ] && [ "$rc_groups" -eq 0 ]

# Every isolation mode in turn (alone, reverse, random); exits non-zero if any fails.
[unix]
[working-directory: 'runtime']
test-isolation-all *ARGS: build-stdlib
    #!/usr/bin/env bash
    set -uo pipefail
    export ERL_EPMD_PORT="${ERL_EPMD_PORT:-{{test_epmd_port}}}"
    rc=0
    for mode in alone reverse random; do
        escript ../scripts/ci/eunit-isolation.escript "$mode" {{ARGS}} || rc=1
    done
    exit $rc

# Run performance benchmarks (separate from unit tests, ~30s)
[working-directory: 'runtime']
perf: build-stdlib
    @echo "⏱️  Running performance benchmarks..."
    @rebar3 eunit --dir=perf
    @echo "✅ Performance benchmarks complete"

# Run a specific Rust test by name
test-one TEST:
    @echo "🧪 Running test: {{TEST}}"
    cargo test --all-targets {{TEST}}

# Run fuzz testing for a configurable duration per target (default: 60 seconds each).
# Runs both targets: parse_arbitrary (lexer + parser crash safety) and
# compile_pipeline (full lex/parse/analyse/codegen pipeline + Core Erlang
# structural validity, BT-3124).
fuzz DURATION="60":
    @echo "🔀 Fuzzing parser for {{DURATION}} seconds..."
    @echo "   Corpus: fuzz/corpus/parse_arbitrary/ (39 seed files)"
    @echo "   Target: parse_arbitrary (lexer + parser crash safety)"
    cargo +nightly fuzz run parse_arbitrary -- -rss_limit_mb=4096 -max_total_time={{DURATION}}
    @echo "✅ parse_arbitrary completed without crashes!"
    @echo "🔀 Fuzzing compile pipeline for {{DURATION}} seconds..."
    @echo "   Seeds: stdlib/test/*.bt + tests/repl-protocol/cases/*.btscript (referenced live, not copied)"
    @echo "   Corpus: fuzz/corpus/compile_pipeline/ (fuzzer-grown findings only)"
    @echo "   Target: compile_pipeline (lex → parse → analyse → codegen, structural validity)"
    @mkdir -p fuzz/corpus/compile_pipeline
    cargo +nightly fuzz run compile_pipeline fuzz/corpus/compile_pipeline stdlib/test tests/repl-protocol/cases -- -rss_limit_mb=4096 -max_total_time={{DURATION}}
    @echo "✅ compile_pipeline completed without crashes!"

# Corpus-through-BEAM lint (BT-3124): generate .core text for every corpus
# file (stdlib/test + tests/repl-protocol/cases by default -- the same
# live-referenced dirs compile_pipeline fuzzes from, not a copied snapshot
# -- or override CORPUS_DIRS with a space-separated list to also cover a
# fuzzer-grown corpus dir) and batch-compile with erlc + core_lint -- the
# check that catches "beamtalk's own codegen thinks this is valid, but
# erlc/core_lint rejects it" without needing a full libFuzzer run.
fuzz-corpus-lint CORPUS_DIRS="stdlib/test tests/repl-protocol/cases":
    @echo "🔬 Generating .core corpus from: {{CORPUS_DIRS}}"
    cargo run --release --example compile_pipeline_corpus -p beamtalk-core -- \
        target/compile-pipeline-corpus {{CORPUS_DIRS}}
    @echo "🔬 Batch-compiling with erlc + core_lint..."
    escript scripts/compile-pipeline-corpus-lint.escript target/compile-pipeline-corpus

# ═══════════════════════════════════════════════════════════════════════════
# Coverage
# ═══════════════════════════════════════════════════════════════════════════

# Coverage of the REPL compile path (BT-6009): `just test-repl-protocol` under
# `cargo llvm-cov` with `beamtalk-compiler-port` instrumented. Writes
# target/coverage-repl/repl.json; classify with scripts/coverage-fn-classify.py.
# Needs a built stdlib (`just build-stdlib`). Not part of `just ci`.
[unix]
coverage-repl: build-stdlib
    scripts/coverage-repl.sh

# Research tool (BT-6068), not part of `just ci` or any workflow: per-test
# footprints and mutation results for a slice of the runtime, to find tests that
# cover the same behaviour at more than one layer. Steps: prepare, footprints,
# layers, mutate, report, all. See scripts/test-overlap/README.md.
# Cross-layer test overlap report for a slice of the runtime
[unix]
test-overlap +STEPS="all": build-stdlib
    ERL_EPMD_PORT="${ERL_EPMD_PORT:-{{test_epmd_port}}}" scripts/test-overlap/run.sh {{ STEPS }}

# Unix-only: depends on coverage-runtime (Unix-only)
# Generate coverage reports for both Rust and Erlang runtime
[unix]
coverage: coverage-rust coverage-runtime
    @echo "✅ Coverage reports generated"
    @echo "  Rust:    target/llvm-cov/html/index.html"
    @echo "  Runtime: runtime/_build/test/cover/index.html"

# Files excluded from Rust coverage: test harnesses and build-time tooling
# that cannot be meaningfully unit-tested, so counting them only deflates the
# product-code coverage number.
#   - beamtalk-parity-tests : cross-surface test harness (publish = false)
#   - beamtalk-build        : build-script helpers, run during build.rs
#   - build-corpus/main.rs  : one-shot corpus-generation tool (its sibling
#                             beamtalk-examples lib stays measured, ~99%)
llvm_cov_ignore := '(beamtalk-parity-tests/|beamtalk-build/|build-corpus/src/main\.rs)'

# Tests that are `--ignored` for reasons unrelated to coverage measurement:
# environment prerequisites the coverage job doesn't (and shouldn't) set up.
#   - valid_specs_pass_dialyzer_validation / negative_test_invalid_spec_detected_by_dialyzer:
#     both need a Dialyzer PLT, already covered by the separate `just dialyzer`
#     CI lint step. Unlike that job, the coverage job doesn't cache the PLT
#     (`ensure_plt()` self-heals by building one from scratch), so skipping
#     only the first and not the second would still eat a full from-scratch
#     PLT build into the coverage job's time budget for no reason.
#   - live_front's suite: needs a real `dist-liveview` release + a running
#     workspace, built only by manual setup (see the module doc comment in
#     crates/beamtalk-desktop-broker/tests/live_front.rs) — never CI.
#   - adr0131_measure_*: the ADR 0131 oracle harness runs on a BEAM; it is run
#     by `just measure-adr0131-statements` (BT-3841, BT-3913).
coverage_rust_skip := "--skip valid_specs_pass_dialyzer_validation \
    --skip negative_test_invalid_spec_detected_by_dialyzer \
    --skip adr0131_measure_ \
    --skip predict_node_name_matches_a_live_epmd_registration \
    --skip resolve_registered_node_name_matches_a_live_epmd_registration \
    --skip bad_cookie_readiness_resolves_within_the_default_budget \
    --skip concurrent_launches_each_report_their_own_port \
    --skip detach_kills_the_front_and_it_exits_cleanly \
    --skip dead_workspace_readiness_resolves_to_dead_workspace_not_a_hang"

# `--lib --bins --tests` rather than `--all-targets`: the `--include-ignored`/
# `--skip`/`--test-threads` args below are libtest flags, but this
# workspace's `[[bench]]` targets (build_bench, compiler_pipeline) use
# `harness = false` (Criterion), which rejects unrecognized args outright
# rather than ignoring them. Excluding benches from what's
# coverage-instrumented here is fine — they exercise the same product code
# paths regular tests already cover.
#
# Explicit `clean` + `--no-report` on every run, rather than the default
# clean-before-run behavior: we need three separate test-running
# invocations (force-build the e2e binaries below, then two more passes)
# to all accumulate into the SAME profile pool, with only the first one
# resetting it. `--no-report`/`--no-clean` can't be combined (cargo-llvm-cov
# rejects it outright), so a single explicit `clean --workspace` up front
# is what makes accumulation across the rest possible.
#
# Two test passes sharing that one profile pool, not one `--include-ignored`
# run: the ignored suites (beamtalk-mcp's client.rs, beamtalk-cli's own
# integration tests, and the beamtalk-parity-tests e2e drivers) each spawn
# a real REPL/BEAM node per test. `just test-mcp`/`test-parity`/
# `test-integration` already run them with `--test-threads=1` for exactly
# this reason — running them at cargo's default parallelism alongside
# everything else starves them of CPU/RAM and produces spurious
# "Evaluation crashed: killed" failures. Forcing the *entire* workspace
# (beamtalk-core's ~5,300 tests included) single-threaded to accommodate
# them would blow past the coverage job's time budget for no reason, so
# the fast suites keep default parallelism in pass 1 and only the
# REPL-spawning ignored tests are serialized in pass 2.
#
# Pass 1 additionally excludes the `corpus_tests` slow tier (the same
# filterset `test-rust`/`test-corpus` share, defined once at the top of this
# file): the state-threading agreement and corpus proofs that dominate
# pass 1's wall-clock (beamtalk-codegen's lib suite alone was ~17 min
# instrumented on a 4-core runner, pushing the coverage job past its
# 45-minute timeout). Correctness of that tier is already proven on every
# push to main by the `test-corpus` CI job (sharded in two); re-running it
# here bought only marginal line coverage — the same codegen paths are
# exercised by the fast tier's thousands of unit tests — at the cost of the
# whole job. This runs through `cargo llvm-cov nextest` (not plain
# `cargo llvm-cov`, i.e. cargo test) because only nextest understands the
# `-E` filterset; the coverage CI job installs cargo-nextest for exactly
# this reason. Without nextest, pass 1 falls back to unfiltered cargo test
# (slow but complete).
#
# The e2e-binary force-build happens between the clean and the two test
# passes, not before: beamtalk-parity-tests' CLI/LSP/MCP e2e drivers spawn
# beamtalk/-lsp/-mcp/-compiler-port as subprocesses, locating them next to
# their own test binary (see beamtalk_binary() in
# crates/beamtalk-parity-tests/src/pool.rs). Neither `cargo test` nor
# `cargo llvm-cov` build a package's plain `[[bin]]` artifact unless
# something forces it (an in-crate integration test referencing
# CARGO_BIN_EXE_*, or an explicit `cargo build`) — normal `just test-parity`
# never notices because `test-parity: build` always runs a full build
# first, but `cargo llvm-cov` builds into its own separate target dir and
# has no such prerequisite. Without this, the parity suite's ignored e2e
# tests spawn nothing usable and contribute zero coverage for
# beamtalk-cli/-lsp/-mcp — silently, since the drivers report a normal
# "compiler/LSP/MCP not available" test failure, not a missing-binary error.
[private]
_coverage-rust-run-tests:
    #!/usr/bin/env bash
    set -euo pipefail
    cargo llvm-cov clean --workspace
    cargo llvm-cov run --no-report -p beamtalk-lsp --bin beamtalk-lsp -- --help > /dev/null 2>&1 || true
    cargo llvm-cov run --no-report -p beamtalk-mcp --bin beamtalk-mcp -- --help > /dev/null 2>&1 || true
    cargo llvm-cov run --no-report -p beamtalk-compiler-port --bin beamtalk-compiler-port -- --help > /dev/null 2>&1 || true
    # The parity e2e drivers spawn the plain `beamtalk` binary next to their
    # own test binary (see beamtalk_binary() in
    # crates/beamtalk-parity-tests/src/pool.rs); force-build it instrumented
    # too, so pass 2 never depends on which binaries pass 1 happened to
    # materialize in the llvm-cov target dir.
    cargo llvm-cov run --no-report -p beamtalk-cli --bin beamtalk -- --help > /dev/null 2>&1 || true
    if command -v cargo-nextest >/dev/null 2>&1; then
        cargo llvm-cov --no-report nextest --lib --bins --tests --workspace --no-fail-fast --status-level fail --final-status-level fail -E 'not ({{ corpus_tests }})'
    else
        echo "⚠️  cargo-nextest not found; coverage pass 1 falls back to cargo test (runs the slow corpus tier too)"
        cargo llvm-cov --no-report --lib --bins --tests --workspace
    fi
    # Pass 2 collects Rust coverage for the ignored suites only; it deliberately
    # does NOT set E2E_COVER=1. The Erlang E2E coverdata is collected by the
    # coverage-erlang CI leg (`just coverage-all` → `coverage-e2e`) on its own
    # runner — handing the files across legs via artifacts would serialize the
    # legs (download-artifact has no wait/retry) and defeat the split.
    cargo llvm-cov --no-report --lib --bins --tests --workspace -- --ignored --test-threads=1 {{coverage_rust_skip}}

# Generate Rust coverage (requires cargo-llvm-cov)
coverage-rust: _coverage-rust-run-tests
    @echo "📊 Generating Rust coverage..."
    cargo llvm-cov report --ignore-filename-regex '{{llvm_cov_ignore}}' --html
    @echo "  📁 HTML report: target/llvm-cov/html/index.html"

# Generate Rust coverage as Cobertura XML for the CI coverage badge.
coverage-rust-cobertura: _coverage-rust-run-tests
    @echo "📊 Generating Rust coverage (Cobertura)..."
    cargo llvm-cov report --ignore-filename-regex '{{llvm_cov_ignore}}' --cobertura --output-path coverage.cobertura.xml

# Unix-only: uses bash process substitution and piping
# Two-pass EUnit strategy: Run 1 is a bare `rebar3 eunit`, which runs the generated
# `eunit_tests` set from runtime/rebar.config.script (beamtalk_runtime, _workspace and
# _compiler plus every standalone test-dir suite, BT-3896; beamtalk_stdlib is not an
# EUnit app there, so bt@*.beam files in apps/beamtalk_stdlib/ebin/ stay on the code
# path). Run 2 covers beamtalk_stdlib Erlang modules via --dir. Both coverdata files are merged into eunit.coverdata before reporting.
# Generate Erlang runtime coverage
[unix]
coverage-runtime: coverage-build
    #!/usr/bin/env bash
    set -euo pipefail
    cd runtime
    export ERL_EPMD_PORT="${ERL_EPMD_PORT:-{{test_epmd_port}}}"
    echo "📊 Generating Erlang runtime coverage..."
    # Run 1: runtime + workspace + compiler tests (the generated `eunit_tests` set).
    # bt@*.beam files are findable via apps/beamtalk_stdlib/ebin/ (project app ebin
    # stays on the code path since beamtalk_stdlib is not an EUnit app in that set).
    if ! OUTPUT=$(rebar3 eunit --cover 2>&1); then
        echo "$OUTPUT"
        echo "❌ EUnit tests (runtime+workspace+compiler) failed"
        echo "$OUTPUT" | ../scripts/ci/eunit-failure-summary.sh "EUnit runtime+workspace+compiler"
        exit 1
    fi
    echo "$OUTPUT" | grep -E "Finished in|[0-9]+ tests," || true
    # Save before Run 2 overwrites eunit.coverdata.
    cp _build/test/cover/eunit.coverdata _build/test/cover/eunit_runtime.coverdata
    # Run 2: stdlib Erlang module tests (using --dir, not --app, to avoid rebar3
    # treating bt@*.beam files in the ebin as test modules).
    if ! OUTPUT=$(rebar3 eunit --dir=apps/beamtalk_stdlib/test --cover 2>&1); then
        echo "$OUTPUT"
        echo "❌ EUnit tests (stdlib) failed"
        echo "$OUTPUT" | ../scripts/ci/eunit-failure-summary.sh "EUnit stdlib"
        exit 1
    fi
    echo "$OUTPUT" | grep -E "Finished in|[0-9]+ tests," || true
    # Save stdlib coverdata before the merge overwrites eunit.coverdata.
    cp _build/test/cover/eunit.coverdata _build/test/cover/eunit_stdlib.coverdata
    # Merge both coverdata files so the final report includes all modules.
    erl -noshell -eval '
        cover:start(),
        lists:foreach(fun(F) ->
            cover:import(F)
        end, filelib:wildcard("_build/test/cover/eunit_*.coverdata")),
        ok = cover:export("_build/test/cover/eunit.coverdata"),
        cover:stop(),
        init:stop().
    '
    # Remove phase files so coverage-all's wildcard does not re-import them
    # (which would double-count the EUnit data on top of the merged eunit.coverdata).
    rm -f _build/test/cover/eunit_runtime.coverdata _build/test/cover/eunit_stdlib.coverdata
    rebar3 cover --verbose
    rebar3 covertool generate
    # Clean up covertool XML: remove empty phantom packages, shorten path-based names
    python3 ../scripts/clean-covertool-xml.py
    echo "  📁 HTML report: runtime/_build/test/cover/index.html"
    echo "  📁 XML reports: runtime/_build/test/covertool/*.covertool.xml"

# Unix-only: uses bash constructs (wc, file size checks)
# Collect E2E test coverage (runs E2E tests with Erlang cover instrumentation)
[unix]
coverage-e2e: coverage-build
    #!/usr/bin/env bash
    set -euo pipefail
    echo "📊 Running E2E tests with Erlang cover instrumentation..."
    echo "   (This is slower than normal E2E due to cover overhead)"
    # Allow test failures — coverdata is exported before BEAM shuts down
    E2E_COVER=1 cargo test --test repl_protocol -- --ignored || true
    if [ -f runtime/_build/test/cover/e2e.coverdata ]; then
        SIZE=$(wc -c < runtime/_build/test/cover/e2e.coverdata)
        echo "  📁 Coverdata: runtime/_build/test/cover/e2e.coverdata (${SIZE} bytes)"
    else
        echo "⚠️  No E2E coverdata produced"
        exit 1
    fi

# Unix-only: uses bash constructs (wc, file size checks)
# Collect stdlib test coverage (runs stdlib tests with Erlang cover instrumentation)
# [working-directory: 'stdlib'] ensures @load fixture paths (e.g. test/fixtures/counter.bt)
# resolve correctly, matching the test-stdlib recipe.
[unix]
[working-directory: 'stdlib']
coverage-stdlib: coverage-build
    #!/usr/bin/env bash
    set -euo pipefail
    echo "📊 Running stdlib tests with Erlang cover instrumentation..."
    echo "   (This is slower than normal stdlib tests due to cover overhead)"
    STDLIB_COVER=1 cargo run --bin beamtalk --quiet -- test-stdlib --warnings-as-errors bootstrap-test || true
    if [ -f ../runtime/_build/test/cover/stdlib.coverdata ]; then
        SIZE=$(wc -c < ../runtime/_build/test/cover/stdlib.coverdata)
        echo "  📁 Coverdata: runtime/_build/test/cover/stdlib.coverdata (${SIZE} bytes)"
    else
        echo "⚠️  No stdlib coverdata produced"
        exit 1
    fi

# Collect BUnit test coverage (runs the .bt TestCase suite with Erlang cover
# instrumentation). The BUnit suite drives beamtalk_test_case, beamtalk_test_runner,
# and the full dispatch/object/class machinery via real TestCase classes — code that
# eunit/E2E/bootstrap barely touch. [working-directory: 'stdlib'] so `beamtalk test`
# discovers the default `test/` dir (matching the test-bunit recipe).
[unix]
[working-directory: 'stdlib']
coverage-bunit: coverage-build
    #!/usr/bin/env bash
    set -euo pipefail
    echo "📊 Running BUnit tests with Erlang cover instrumentation..."
    echo "   (This is slower than normal BUnit tests due to cover overhead)"
    BUNIT_COVER=1 cargo run --bin beamtalk --quiet -- test --warnings-as-errors || true
    if [ -f ../runtime/_build/test/cover/bunit.coverdata ]; then
        SIZE=$(wc -c < ../runtime/_build/test/cover/bunit.coverdata)
        echo "  📁 Coverdata: runtime/_build/test/cover/bunit.coverdata (${SIZE} bytes)"
    else
        echo "⚠️  No BUnit coverdata produced"
        exit 1
    fi

# Unix-only: depends on Unix-only coverage recipes
# Runs eunit with --cover, then E2E with cover, then stdlib + BUnit with cover, then merges all into one report.
# Generate combined Erlang coverage (eunit + E2E + stdlib + BUnit)
[unix]
coverage-all: coverage-runtime coverage-e2e coverage-stdlib coverage-bunit
    #!/usr/bin/env bash
    set -euo pipefail
    cd runtime
    echo "📊 Merging eunit + E2E + stdlib coverage data..."
    # Merge all .coverdata files into eunit.coverdata so rebar3 covertool sees them
    # (covertool only imports eunit.coverdata, not e2e/stdlib coverdata)
    # A truncated or corrupt file (for example from a force-killed E2E BEAM, BT-3785)
    # makes cover:import/1 crash the cover server, losing everything imported so far.
    # So probe each file in its own throwaway VM first and merge only the readable
    # ones, with a visible warning for each file skipped.
    GOOD=()
    TOTAL=0
    for f in _build/test/cover/*.coverdata; do
        TOTAL=$((TOTAL + 1))
        if erl -noshell -eval '
            cover:start(),
            [F] = init:get_plain_arguments(),
            case catch cover:import(F) of ok -> halt(0); _ -> halt(1) end.
        ' -extra "$f" >/dev/null 2>&1; then
            GOOD+=("$f")
        else
            echo "  ⚠️  Skipping unreadable coverdata (truncated or corrupt): $f"
            # rebar3 cover imports every *.coverdata in this dir, so move it aside.
            mv "$f" "$f.unreadable"
        fi
    done
    if [ "${#GOOD[@]}" -eq 0 ]; then
        echo "❌ No readable coverdata files in _build/test/cover"
        exit 1
    fi
    erl -noshell -eval '
        cover:start(),
        Files = init:get_plain_arguments(),
        lists:foreach(fun(F) ->
            io:format("  Importing: ~s~n", [F]),
            ok = cover:import(F)
        end, Files),
        ok = cover:export("_build/test/cover/eunit.coverdata"),
        cover:stop(),
        init:stop().
    ' -extra "${GOOD[@]}"
    echo "  Merged ${#GOOD[@]} of ${TOTAL} coverdata files"
    rebar3 cover --verbose
    rebar3 covertool generate
    python3 ../scripts/clean-covertool-xml.py
    echo "✅ Combined coverage report generated"
    echo "  📁 HTML report: runtime/_build/test/cover/index.html"
    echo "  📁 XML reports: runtime/_build/test/covertool/*.covertool.xml"

# Unix-only: uses bash constructs (ls glob, sed)
# Show Erlang coverage report from existing coverdata (no re-run)
[unix]
coverage-report:
    #!/usr/bin/env bash
    set -euo pipefail
    cd runtime
    if ! ls _build/test/cover/*.coverdata >/dev/null 2>&1; then
        echo "❌ No coverdata found. Run 'just coverage-runtime' or 'just coverage-e2e' first."
        exit 1
    fi
    echo "📊 Coverage report from existing data:"
    ls _build/test/cover/*.coverdata | sed 's|^|  📁 |'
    echo ""
    rebar3 cover --verbose

# Unix-only: uses xdg-open/open
# Open Rust coverage report in browser
[unix]
coverage-open:
    #!/usr/bin/env bash
    echo "🌐 Opening Rust coverage report..."
    if [ -n "${BROWSER-}" ]; then
        "$BROWSER" target/llvm-cov/html/index.html
    elif command -v xdg-open >/dev/null 2>&1; then
        xdg-open target/llvm-cov/html/index.html
    elif command -v open >/dev/null 2>&1; then
        open target/llvm-cov/html/index.html
    else
        echo "❌ No browser found. Set BROWSER env var or install xdg-open/open"
        echo "   Report: target/llvm-cov/html/index.html"
    fi

# Unix-only: uses xdg-open/open
# Open Erlang runtime coverage report in browser
[unix]
coverage-runtime-open:
    #!/usr/bin/env bash
    echo "🌐 Opening Erlang coverage report..."
    if [ -n "${BROWSER-}" ]; then
        "$BROWSER" runtime/_build/test/cover/index.html
    elif command -v xdg-open >/dev/null 2>&1; then
        xdg-open runtime/_build/test/cover/index.html
    elif command -v open >/dev/null 2>&1; then
        open runtime/_build/test/cover/index.html
    else
        echo "❌ No browser found. Set BROWSER env var or install xdg-open/open"
        echo "   Report: runtime/_build/test/cover/index.html"
    fi

# Generate LiveView IDE (editors/liveview) coverage via Elixir's built-in
# `mix test --cover` (OTP :cover — same tool family as coverage-runtime's
# rebar3 cover). Threshold/ignore_modules are configured in mix.exs (BT-3288).
# `mix deps.get` first mirrors fmt-check-elixir/fmt-elixir's fresh-checkout-safe pattern.
[working-directory: 'editors/liveview']
coverage-liveview:
    @echo "📊 Generating LiveView IDE (Elixir) coverage..."
    mix deps.get --quiet
    mix test --cover
    @echo "  📁 HTML report: editors/liveview/cover/index.html"

# ═══════════════════════════════════════════════════════════════════════════
# Clean Tasks
# ═══════════════════════════════════════════════════════════════════════════

# Clean Rust build artifacts
[unix]
clean-rust:
    @echo "🧹 Cleaning Rust artifacts..."
    # Devcontainers mount target as a volume cache; avoid deleting the mount point.
    @if command -v mountpoint >/dev/null 2>&1 && mountpoint -q target; then rm -rf target/* 2>/dev/null || true; else cargo clean --quiet; fi
    @echo "  ✅ Cleaned target/"

# Clean Rust build artifacts
[windows]
clean-rust:
    @echo "🧹 Cleaning Rust artifacts..."
    @cargo clean --quiet
    @echo "  ✅ Cleaned target/"

# Clean Erlang build artifacts
[working-directory: 'runtime']
clean-erlang:
    @echo "🧹 Cleaning Erlang artifacts..."
    rebar3 clean
    @echo "  ✅ Cleaned runtime/_build/"

# Clean VS Code extension build artifacts
[unix]
clean-vscode:
    @echo "🧹 Cleaning VS Code extension artifacts..."
    @rm -rf editors/vscode/out 2>/dev/null || true
    @rm -rf editors/vscode/node_modules 2>/dev/null || true
    @echo "  ✅ Cleaned editors/vscode/{out,node_modules}/"

# Clean VS Code extension build artifacts
[windows]
clean-vscode:
    @echo "🧹 Cleaning VS Code extension artifacts..."
    if (Test-Path editors/vscode/out) { Remove-Item -Recurse -Force editors/vscode/out }
    if (Test-Path editors/vscode/node_modules) { Remove-Item -Recurse -Force editors/vscode/node_modules }
    @echo "  ✅ Cleaned editors/vscode/{out,node_modules}/"

# Purge global Cargo cache (affects all Rust projects!)
[unix]
purge-cargo-cache:
    @echo "⚠️  This will delete ~/.cargo/registry/cache (affects all Rust projects)"
    @echo "Press Enter to continue or Ctrl+C to cancel..."
    @read _
    @rm -rf ~/.cargo/registry/cache 2>/dev/null || true
    @echo "  ✅ Cargo cache purged"

# Purge global Cargo cache (affects all Rust projects!)
[windows]
purge-cargo-cache:
    @echo "⚠️  This will delete $env:USERPROFILE\.cargo\registry\cache (affects all Rust projects)"
    $null = Read-Host "Press Enter to continue or Ctrl+C to cancel"
    $cachePath = "$env:USERPROFILE\.cargo\registry\cache"; if (Test-Path $cachePath) { Remove-Item -Recurse -Force $cachePath }
    @echo "  ✅ Cargo cache purged"

# ═══════════════════════════════════════════════════════════════════════════
# Development
# ═══════════════════════════════════════════════════════════════════════════

# Start the REPL (builds Rust first if needed)
repl: build-stdlib
    @echo "🚀 Starting Beamtalk REPL..."
    cargo run --bin beamtalk -- repl

# Run a Beamtalk file
run FILE: build-rust
    @echo "🚀 Running {{FILE}}..."
    cargo run --bin beamtalk -- run {{FILE}}

# Build a Beamtalk file (compile to .core and .beam)
compile FILE: build-rust
    @echo "🔨 Compiling {{FILE}}..."
    cargo run --bin beamtalk -- build {{FILE}}

# Watch for changes and run tests (requires cargo-watch)
watch:
    cargo watch -x 'test --all-targets'

# ═══════════════════════════════════════════════════════════════════════════
# Dependencies
# ═══════════════════════════════════════════════════════════════════════════

# Unix-only: uses command -v (bash built-in)
# Install development tools
[unix]
install-tools:
    @echo "📦 Installing development tools..."
    @command -v cargo-llvm-cov >/dev/null 2>&1 || cargo install cargo-llvm-cov
    @command -v cargo-watch >/dev/null 2>&1 || cargo install cargo-watch
    @command -v just >/dev/null 2>&1 || cargo install just
    @echo "✅ Tools installed"

# Unix-only: uses command -v (bash built-in)
# Check for required tools
[unix]
check-tools:
    @echo "🔍 Checking for required tools..."
    @command -v cargo >/dev/null 2>&1 || (echo "❌ cargo not found" && exit 1)
    @command -v rustc >/dev/null 2>&1 || (echo "❌ rustc not found" && exit 1)
    @command -v erl >/dev/null 2>&1 || (echo "❌ erl not found" && exit 1)
    @command -v rebar3 >/dev/null 2>&1 || (echo "❌ rebar3 not found" && exit 1)
    @command -v node >/dev/null 2>&1 || (echo "❌ node not found (needed for VS Code extension)" && exit 1)
    @command -v npm >/dev/null 2>&1 || (echo "❌ npm not found (needed for VS Code extension)" && exit 1)
    @command -v npx >/dev/null 2>&1 || (echo "❌ npx not found (needed for VS Code extension)" && exit 1)
    @echo "✅ All required tools found"

# ═══════════════════════════════════════════════════════════════════════════
# Release & Installation
# ═══════════════════════════════════════════════════════════════════════════

# Unix-only: uses Unix install command with -d/-m flags
# Install beamtalk to PREFIX (default: /usr/local)
[unix]
install PREFIX="/usr/local": build-release build-stdlib build-corpus
    #!/usr/bin/env bash
    set -euo pipefail
    PREFIX="{{PREFIX}}"
    echo "📦 Installing beamtalk to ${PREFIX}..."

    # Validate build artifacts exist
    if [ ! -f target/release/beamtalk ]; then
        echo "❌ Release binary not found. Run 'just build-release' first."
        exit 1
    fi
    if [ ! -f target/release/beamtalk-compiler-port ]; then
        echo "❌ Compiler port binary not found. Run 'just build-release' first."
        exit 1
    fi
    if [ ! -f target/release/beamtalk-lsp ]; then
        echo "❌ LSP server binary not found. Run 'just build-release' first."
        exit 1
    fi
    if [ ! -f target/release/beamtalk-mcp ]; then
        echo "❌ MCP server binary not found. Run 'just build-release' first."
        exit 1
    fi
    if [ ! -f target/release/beamtalk-exec ]; then
        echo "❌ beamtalk-exec binary not found. Run 'just build-release' first."
        exit 1
    fi

    # Binaries
    install -d "${PREFIX}/bin"
    install -m 755 target/release/beamtalk "${PREFIX}/bin/beamtalk"
    install -m 755 target/release/beamtalk-compiler-port "${PREFIX}/bin/beamtalk-compiler-port"
    install -m 755 target/release/beamtalk-lsp "${PREFIX}/bin/beamtalk-lsp"
    install -m 755 target/release/beamtalk-mcp "${PREFIX}/bin/beamtalk-mcp"
    install -m 755 target/release/beamtalk-exec "${PREFIX}/bin/beamtalk-exec"

    # OTP application directories (rebar3 build output, plus the stdlib class
    # beams from `build-stdlib`'s own output dir — see the script's header)
    scripts/install-otp-apps.sh "${PREFIX}/lib/beamtalk/lib"

    # OTP application include directories (for native Erlang compilation)
    for app in beamtalk_runtime; do
        INC_SRC="runtime/apps/${app}/include"
        if [ ! -d "${INC_SRC}" ] || ! ls "${INC_SRC}"/*.hrl 1>/dev/null 2>&1; then
            echo "❌ No .hrl headers found in ${INC_SRC}. Run 'just build-erlang' first."
            exit 1
        fi
        install -d "${PREFIX}/lib/beamtalk/lib/${app}/include"
        install -m 644 "${INC_SRC}"/*.hrl "${PREFIX}/lib/beamtalk/lib/${app}/include/"
    done

    # Bundled rebar3 escript (ADR 0072 — needed for `beamtalk build` hex deps)
    if [ ! -f "runtime/tools/rebar3" ]; then
        echo "❌ Bundled rebar3 not found at runtime/tools/rebar3."
        exit 1
    fi
    install -d "${PREFIX}/lib/beamtalk/tools"
    install -m 755 "runtime/tools/rebar3" "${PREFIX}/lib/beamtalk/tools/rebar3"

    # share/ data: stdlib sources (LSP navigation), curated FFI stubs
    # (ADR 0075 layer 3) and the generated MCP example corpus (BT-4614) —
    # scripts/install-share.sh, the one shared copy of that rule (BT-5077).
    scripts/install-share.sh "${PREFIX}/share"

    echo "✅ Installed beamtalk to ${PREFIX}"
    echo "   Binary:  ${PREFIX}/bin/beamtalk"
    echo "   LSP:     ${PREFIX}/bin/beamtalk-lsp"
    echo "   MCP:     ${PREFIX}/bin/beamtalk-mcp"
    echo "   Runtime: ${PREFIX}/lib/beamtalk/lib/"
    echo "   Sources: ${PREFIX}/share/beamtalk/stdlib/src/"

# Unix-only: uses rm -f/-rf
# Uninstall beamtalk from PREFIX (default: /usr/local)
[unix]
uninstall PREFIX="/usr/local":
    #!/usr/bin/env bash
    set -euo pipefail
    PREFIX="{{PREFIX}}"
    echo "🗑️  Uninstalling beamtalk from ${PREFIX}..."
    rm -f "${PREFIX}/bin/beamtalk" "${PREFIX}/bin/beamtalk-compiler-port" "${PREFIX}/bin/beamtalk-lsp" "${PREFIX}/bin/beamtalk-mcp" "${PREFIX}/bin/beamtalk-exec"
    rm -rf "${PREFIX}/lib/beamtalk"
    rm -rf "${PREFIX}/share/beamtalk"
    echo "✅ Uninstalled beamtalk from ${PREFIX}"

# Unix-only: uses uname for platform detection
# Build VS Code extension (.vsix)
[unix]
dist-vscode:
    #!/usr/bin/env bash
    set -euo pipefail
    # Auto-detect host platform for vsce --target
    ARCH="$(uname -m)"
    OS="$(uname -s)"
    case "${OS}-${ARCH}" in
        Linux-x86_64)   TARGET="linux-x64" ;;
        Linux-aarch64)  TARGET="linux-arm64" ;;
        Darwin-x86_64)  TARGET="darwin-x64" ;;
        Darwin-arm64)   TARGET="darwin-arm64" ;;
        *)              echo "❌ Unsupported platform: ${OS}-${ARCH}"; exit 1 ;;
    esac
    just dist-vscode-platform "${TARGET}"

# Build VS Code extension (.vsix)
[windows]
dist-vscode:
    just dist-vscode-platform win32-x64

# Usage: just dist-vscode-platform linux-x64
# Build VS Code extension for a specific platform target
[unix]
dist-vscode-platform target:
    #!/usr/bin/env bash
    set -euo pipefail
    echo "📦 Building VS Code extension for {{target}}..."
    if ! command -v npm >/dev/null 2>&1; then
        echo "❌ npm not found (needed for VS Code extension)"
        exit 1
    fi
    cd editors/vscode
    npm ci --quiet
    npx --no-install vsce package --target "{{target}}" --out "../../beamtalk-{{target}}.vsix"
    echo "✅ VS Code extension: beamtalk-{{target}}.vsix"

# Usage: just dist-vscode-platform win32-x64
# Build VS Code extension for a specific platform target
[windows]
dist-vscode-platform target:
    @echo "📦 Building VS Code extension for {{target}}..."
    if (!(Get-Command npm -ErrorAction SilentlyContinue)) { Write-Error "npm not found"; exit 1 }
    Push-Location editors\vscode; try { npm ci --quiet; if ($LASTEXITCODE -ne 0) { throw "npm ci failed" } } finally { Pop-Location }
    Push-Location editors\vscode; try { npx --no-install vsce package --target "{{target}}" --out "..\..\beamtalk-{{target}}.vsix"; if ($LASTEXITCODE -ne 0) { throw "vsce package failed" } } finally { Pop-Location }
    @echo "✅ VS Code extension: beamtalk-{{target}}.vsix"

# Unix-only: depends on the Unix-only install recipe
# Create a distributable install in dist/. It does not build the VS Code
# extension: nothing consumed the platform .vsix it produced, and the published
# one is the universal package from release-vscode.yml (BT-5094). Run
# `just dist-vscode` for a local .vsix.
[unix]
dist: build-release build-stdlib
    #!/usr/bin/env bash
    set -euo pipefail
    echo "📦 Creating distribution in dist/..."
    rm -rf dist
    just install dist
    echo "✅ Distribution ready in dist/"
    echo "   Run: dist/bin/beamtalk repl"

# Create a distributable install in dist/ (Windows)
# Needs Git for Windows' `bash` on PATH (as the Windows release job has) for
# scripts/install-otp-apps.sh and scripts/install-share.sh, the one shared copy
# of each install rule.
[windows]
dist: build-release build-stdlib build-corpus
    @echo "📦 Creating distribution in dist/..."
    if (Test-Path dist) { Remove-Item -Recurse -Force dist }
    New-Item -ItemType Directory -Force -Path dist/bin | Out-Null
    Copy-Item target/release/beamtalk.exe dist/bin/
    Copy-Item target/release/beamtalk-compiler-port.exe dist/bin/
    Copy-Item target/release/beamtalk-lsp.exe dist/bin/
    Copy-Item target/release/beamtalk-mcp.exe dist/bin/
    Copy-Item target/release/beamtalk-exec.exe dist/bin/
    bash scripts/install-otp-apps.sh dist/lib/beamtalk/lib; if ($LASTEXITCODE -ne 0) { Write-Error "Installing OTP apps into dist/ failed."; exit 1 }
    if (!(Test-Path "runtime/tools/rebar3")) { Write-Error "Bundled rebar3 not found at runtime/tools/rebar3."; exit 1 }; New-Item -ItemType Directory -Force -Path "dist/lib/beamtalk/tools" | Out-Null; Copy-Item "runtime/tools/rebar3" "dist/lib/beamtalk/tools/rebar3"
    bash scripts/install-share.sh dist/share; if ($LASTEXITCODE -ne 0) { Write-Error "Installing share/ into dist/ failed."; exit 1 }
    @echo "✅ Distribution ready in dist/"
    @echo "   Run: dist\bin\beamtalk.exe repl"

# ═══════════════════════════════════════════════════════════════════════════
# Documentation
# ═══════════════════════════════════════════════════════════════════════════

# Generate and open Rust documentation
docs:
    @echo "📚 Generating Rust documentation..."
    cargo doc --workspace --no-deps --open

# Generate stdlib API documentation (HTML)
docs-api:
    @echo "📚 Generating stdlib API documentation..."
    cargo run --bin beamtalk -- doc stdlib/src/ --output docs/api/

# Check documentation for broken links
docs-check:
    @echo "🔍 Checking documentation..."
    cargo doc --workspace --no-deps

