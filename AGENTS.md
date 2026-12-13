# AGENTS.md - Beamtalk

Instructions for AI coding agents. For full, detailed guidance, examples, and workflows see [`docs/agents/expanded.md`](docs/agents/expanded.md).

Beamtalk is a Smalltalk/Newspeak-inspired language compiling to BEAM via Rust. The compiler generates Core Erlang, compiled to BEAM bytecode via erlc.

**Repo:** Owner: `jamesc`, Repo: `beamtalk`

## Essential Rules

- **Verify Beamtalk syntax** before writing any new `.bt` or Erlang FFI code: grep for 3+ existing examples (`examples/`, `stdlib/`, `tests/`), then confirm against `docs/beamtalk-language-features.md`. Never invent syntax or guess from Smalltalk memory.
- **No duplicate implementations:** Before writing a helper/list/table, grep for an existing implementation of the same rule and import or extract it — never copy. "Module X sits below Y in the dependency graph" is not a reason to duplicate; extract a shared leaf module below both instead. Never write a "keep in sync"/"mirrors" comment without a test that enforces the invariant. A rule crossing the Rust/Erlang boundary needs a shared conformance fixture or code generation, not a comment. See `docs/development/architecture-principles.md` § Duplication & the Shared-Leaf-Module Pattern.
- **Codegen:** All Core Erlang codegen uses the `Document` / `docvec!` + typed-leaf API (`leaf::atom`, `leaf::var`, `leaf::string_lit`, `leaf::int_lit`, `leaf::fname`, `leaf::binary_lit`, …). Never use `format!()` or string concatenation for Core Erlang fragments — not even atoms, arities, or map keys. Structure (`let`, `case`, `try`, `do`, `call`, `primop`) goes through the `beamtalk_cerl_doc::form` constructors (`let_in`, `case_of`/`clause`, `try_of_catch`, `seq`, `call`, `primop`), not `"let "` / `" in "` / `"catch <"` string literals; the shared try/wrap shapes are `try_catch_doc` and `wrap_and_reraise_doc` (`core_erlang/exception_forms.rs`). See `docs/ADR/0089-typed-document-leaves.md`.
- **State-threading codegen:** Loops, conditionals, exception handling (`on:do:`/`ensure:`), list-op accumulators, gen_server actor-state routing, outer-local rebinds (a `ThreadedValue` prelude family decided by the one recognizer `threaded_locals_of`, ADR 0131) and NLR boundaries all lower through `ThreadedIr` as the emission input, verified by its `verify()` (`crates/beamtalk-codegen/src/core_erlang/threaded_ir/mod.rs`). General expression codegen stays AST-directed. The `on:do:` catch boundary (`OnDoCatch`) is a plain `try`/`catch` checked by `CatchNlrNotPassedThrough`, `CatchWithoutStateRestore` and `CatchFilterNotClosed`. A violated invariant is a `VerifyError`, reported via the shared `report_threaded_ir_verify_errors` helper — never add a new ad-hoc `debug_assert!` at a state-threading call site. **A state-threading fix is general or it is not a fix:** state the invariant for every scope kind, fix it in the `ThreadedIr` node lowering that owns the scope (never a per-call-site sync/refresh/commit or a new runtime reconciliation mechanism), add the `VerifyError` that fails on the repro before the fix, and prove it over a generated corpus rather than the repro; `PIN-BUG` tests cite an open issue and a fix flips every pin for it. See `docs/agents/expanded.md` § State-Threading Codegen, `docs/development/debugging.md` § ThreadedIr verifier and `docs/ADR/0111-lowered-ir-verifier-for-state-threading.md`.
- **OTP window in CI:** A push to `main` and a pull request run the BEAM suites (`test-beam`, `test-runtime`, `test-dialyzer`) on the **newest** OTP in `otp-support.toml` only; every other suite runs on the `.tool-versions` OTP. The full window runs nightly (`otp-window.yml`, called by `nightly.yml`), before a release (`release.yml` runs it if the commit has no green window, `bt-ci otp-window-green`), and on a PR that changes `otp-support.toml`, `.tool-versions` or `runtime/rebar.config*` (the `otp_window` gate in `ci.yml`'s `changes` job). So a green `main` has not run the older OTP. The suites' steps live once, in `.github/actions/beam-suite-*`; never copy them into a workflow. See `docs/development/testing-strategy.md` § What each channel has passed.
- **Test timeouts:** A Linux Rust test still running after 120 s fails by name (`.config/nextest.toml`; split a slow test, never raise the limit). An EUnit test gets 5 s; a raise, `{timeout, N, Fun}`, needs a line in `scripts/ci/eunit-timeout-allowlist.txt` (`eunit-timeout<TAB>path<TAB>N raises: reason`, N exact; `just lint-eunit-timeouts`). Prefer a short timeout in the code under test or `beamtalk_test_wait`. See `docs/development/testing-strategy.md` § Test timeouts.
- **Opt-in CI labels:** The Rust corpus tier (`just test-corpus`, ~33 runner-min) runs on a push to `main` and on a PR with `ci:corpus`. There is no merge queue yet: it is off until the move to the `beamtalk-lang` organization (BT-6069), so the queue pieces in `ci.yml`, `claude-review-queue.yml` and `scripts/ci/test_merge_queue.py` are dormant. Once the queue is on, it runs the tier whenever `scripts/ci/corpus-gate.sh` matches the queue entry's combined change, and the label is only for an early run. Add **`ci:corpus`** to see the tier before merge, e.g. for a state-threading lowering change, a `PIN-BUG` fix or a new or changed `*_corpus`/`*agreement*` test. Add **`ci:core-diff`** for a codegen refactor meant to leave generated Core Erlang unchanged, or **`core-diff:enforce`** to fail on any diff. `just core-diff` trusts its own base worktree's `mise.toml` itself; if it still cannot run, snapshot on `main`, snapshot on your branch and compare (testing-strategy.md § Corpus `.core` diff harness). Add **`ci:uat`** when the PR changes release machinery or the launcher (`scripts/ci/package-release.sh`, `scripts/install*`, `release.yml`, the `beamtalk` launcher, bundle layout, `otp-support.toml`, `uat-pr.yml` itself); its uat gate is informational and never required. `ci:uat` also runs `full-env.yml`, the in-repo full-environment tier: `test-install`, `test-cluster` and the slow `beamtalk-cli` end-to-end tests (`just test-cli-slow`, the 13 names in `slow_cli_test_names` in the Justfile). None of those runs on a PR otherwise, and none is a required check; they run on a push to `main` and nightly. Add `ci:uat` for a change to the cluster or distribution code, the install layout, or `cli_release.rs`. Run `just test-corpus` (and `just test-cli-slow` for `cli_release.rs`) locally either way. See `docs/development/testing-strategy.md` § Opt-in CI checks.
- **Type annotations:** `::` (double-colon), never single `:`. E.g. `state: x :: Integer = 0`, `param :: Type -> ReturnType =>`.
- **Returns (`^`):** Use `^` only for early/non-local returns, never on the last expression. Inside a block, `^` exits the *enclosing method* immediately (standard Smalltalk semantics, via throw/catch in codegen).
- **Banned patterns:** `just lint-banned-patterns` (`scripts/ci/lint-banned-patterns.sh`, part of `just lint`/CI) keeps seventeen patterns at zero, each with a shared replacement: hand-written `'beamtalk_message_dispatch':'send'(` or `form::call("beamtalk_message_dispatch", "send", …)` → `runtime_send_call` / `runtime_send_doc`; raw `json!({"op": …})` → `RequestBuilder`; `catch error:#{error := …}` in Erlang tests → `?assertBtError`; `erlang:unique_integer` in Erlang tests → `beamtalk_test_unique`; `"_build"` literal → `BuildLayout`; `os:putenv("HOME"` → `beamtalk_test_fs:with_tmp_home`; `ensure_all_started(compiler)` → `beamtalk_test_boot:compiler/0`; `.name == "self"` → `Expression::is_self()`; `superclass_chain(…).any(` → `is_subclass_of`; inline `try gen_server:stop` → `beamtalk_test_proc:stop/1` / `beamtalk_test_class:stop/1`; hand-written `'$beamtalk_class'` / `'__class_mod__'` / `'__skip_initialize__'` in non-test runtime `.erl`/`.hrl` → `?BT_CLASS_TAG_KEY` / `?BT_CLASS_MOD_KEY` / `?BT_SKIP_INITIALIZE_KEY`; a bare `set_var`/`remove_var("BEAMTALK_HOME"` in `beamtalk-cli` → `BeamtalkPaths::for_root` / `Env::from_pairs`; a process-environment or home-directory read under `beamtalk-cli/src/commands/` (`std::env::var`, `Env::from_process`, `home_dir`, `beamtalk_root_dir`) → take an `&Env` / `&BeamtalkPaths` argument that `main` resolved once (`beamtalk-cli/src/env.rs`; BT-6056; every command group is converted, so the allowlist holds no entry for it and a new read fails the lint); `Command::new("erl")` outside the builder → `beamtalk_process::erl::ErlCommand` (`probe`, `eval_probe`, `node`, `detached_workspace_node`, `build_worker`: one program resolution, epmd pin and environment policy; BT-6055). A pdict read of the author key (`erlang:get('$beamtalk_author'`) or any reference to the `'$beamtalk_changelog_` keys in non-test runtime `.erl` → take `beamtalk_refactor_support:author()` as an argument, resolved once where the edit enters by `beamtalk_refactor_support:current_author_context/0` (ADR 0157). Erlang tests never hand-write a start-if-not-running `case whereis(X) of undefined -> {ok, _} = X:start_link() ...` block (use `beamtalk_test_boot:ensure_server/1,2,3`) and add no `sys:replace_state` or `ets:insert/delete` on a runtime-owned table (`just lint-test-hygiene`, `scripts/ci/lint-test-hygiene.escript`; existing sites sit in `scripts/ci/test-hygiene-allowlist.txt`, which only shrinks). Every test `timer:sleep`, and every `receive ... after N -> ok` that is only a wait, needs a `%% sleep: <why>` note on its line or the comment block above (`just lint-test-hygiene`; older sites are counted as `sleep` in `scripts/ci/test-hygiene-allowlist.txt`, which only shrinks). Wait with `beamtalk_test_wait`, never a new helper; a test of a timeout path passes a short timeout into the code under test (`beamtalk_test_boot:with_app_env/4` for an application-variable timeout) instead of waiting out the default. A genuine exception goes in `scripts/ci/banned-patterns-allowlist.txt` with a reason (a stale entry fails the check).
- **Structured errors:** Use `#beamtalk_error{}` for all user-facing/public API errors. Internal helpers (e.g. `runtime/**/*.erl`) may use `{ok, V} | {error, R}` if translated at public boundaries.
- **No image mechanics:** Keep Smalltalk's vocabulary, drop mechanisms that assume one live image. In new code, never add REPL-injected names, bootstrap-set singletons, or anything whose meaning differs between REPL, `beamtalk run`, `beamtalk test` and releases. Stateless services are sealed class-side facades; `current` must ask the runtime at call time; context-bound services raise a structured error, never `nil`. The existing `WorkspaceInterface`/`TranscriptStream` singletons predate this rule and will be removed as ADR 0129 (Accepted) is implemented; don't copy their pattern. See `docs/beamtalk-principles.md` §4.
- **DNU:** An unrecognised message raises `does_not_understand` (`#beamtalk_error{}`). Use `respondsTo:` to check before calling.
- **Blocks into class methods:** A class method, and any block passed into it, runs in the caller unless the selector is process-bound (`new`, `spawn`, `startLink`, …; a few constructor shapes still build in the caller, see language-features; runtime-fun class methods, e.g. from `ClassBuilder classMethods:`, follow the same rule); sealing plays no part, and a class has no state of its own (ADR 0153, ADR 0142). In the caller, `self()`, the process dictionary and any resource the method creates are the caller's, and nothing is serialised. A process-bound selector runs in the class's gen_server: values and `^` cross that boundary, process-local side effects do not, and messaging the same class back raises `dispatch_error`. See `docs/beamtalk-language-features.md` § Passing Blocks Through Class Methods.
- **Erlang logging:** OTP logger macros (`?LOG_ERROR`, …), never `io:format` or `logger:error()`. Set `domain` metadata in `init/1` via `logger:set_process_metadata(#{domain => [beamtalk, runtime]})` (`[beamtalk, stdlib]` for stdlib) so all calls inherit it.
- **License headers:** All source **code** files (`.rs`, `.erl`, `.bt`, `.hrl`) need `Copyright 2026 James Casey` / `SPDX-License-Identifier: Apache-2.0`. Not on `.md` files.
- **Test assertions:** Every expression in test files needs a `// =>` assertion (even `// => _`) — no assertion means no execution.
- **Cross-platform temp paths:** Never hardcode `/tmp/`. Use `File tempDirectory` (BT) / `beamtalk_file:'tempDirectory'()` (Erlang) and concatenate, or prefer relative temp filenames in runtime EUnit tests. See `docs/development/testing-strategy.md`.
- **Generated files:** Before editing `.app.src` or other generated artifacts, check if a build step owns them — `build_stdlib.rs` generates `beamtalk_stdlib.app.src`, so edit the generator.
- **REPL output:** Confirm with the user before changing any REPL display value, prompt format, or output behaviour — it's usually intentional and covered by e2e tests.
- **Surface parity:** When adding/modifying operations on any surface (CLI, REPL, MCP, LSP), update `docs/development/surface-parity.md`. Operations not labelled `surface-specific` must produce equivalent output across surfaces.

## CI Commands

```bash
just ci          # Everything ci.yml runs (minus the CI-only list in scripts/ci/ci-recipes.toml), independent groups in parallel. To change what CI runs (a job's recipes, a shard count, a path gate) edit scripts/ci/ci-table.toml, the one table CI and `just ci`/`just ci-changed` read; `just test-ci-ok` checks it against the workflows
just ci-serial   # The same groups one after another
just build       # Build Rust + Erlang runtime
just pack-build  # Pack a finished `just build` into target/ci-build: rust-tests.tar.zst (nextest archive), bins.tar (plain `cargo build --bins`), beam.tar (runtime/_build, stdlib ebin). `just unpack-build DIR` restores `bins` and `beam` into a checkout at the same path (BT-6089, ADR 0159 step B)
just run-test-bunit  # Run-only form: every `test-x` has a `run-test-x` (also `run-test-rust-shard N`, `-stdlib`, `-runtime`, `-examples`, `-repl-protocol`, `-mcp`, `-integration`, `-parity`, `-learn`, `-corpus`, `-hermetic-home`) that tests the build already in the tree, fails naming what is missing and never builds. `just test-x` is "build, then `run-test-x`". Use the run-only form after `just build` (`just ci` does) or after `unpack-build`; the Rust and integration ones also need the nextest archive (`just pack-rust-tests`, or the one `pack-build` made)
just test        # Rust fast tier + stdlib + BUnit + runtime tests
just test-rust-shard 1  # one `slice:i/N` shard of the Rust fast tier, as CI's `test-rust (i)` matrix job runs it (N = the `test-rust` row's `shards` in `scripts/ci/ci-table.toml`; `just check-rust-linux-partition` proves the shards cover every test once)
just test-isolation groups # EUnit as N fresh nodes at once (N = cores; shadow only, `test-runtime` still runs `rebar3 eunit`); `just test-isolation-groups-shadow` also checks it ran the same cases as `rebar3 eunit` (BT-6078)
just test-corpus # Rust slow tier: state-threading agreement/corpus proofs (~10 min); run when touching compiler crates (CI: a push to `main`, or a PR with `ci:corpus`; the merge queue is not on yet)
just test-stdlib # Compiled language feature tests (~14s)
just test-bunit  # BUnit TestCase tests
just verify-threaded-ir  # ThreadedIr verify() over full stdlib + bootstrap-test corpus
just test-repl-protocol  # REPL TCP-protocol tests (~50s); CI runs the integration suites as test-integration-a (REPL protocol, learning guide) and test-integration-b (MCP, workspace integration, parity), both required via ci-ok
just fmt         # Format all code
just clippy      # Lints (warnings = errors)
just dialyzer    # Erlang type checking
```

You may run `just`, `cargo`, `rustc`, `rustfmt`, and `git` without asking.

## Test Organization

| Test needs... | Where |
|---|---|
| Bootstrap primitives (arithmetic, booleans, equality, strings) | `stdlib/bootstrap-test/*.btscript` |
| Language features (collections, closures, regex, actors, etc.) | `stdlib/test/*.bt` (BUnit) |
| Stateful tests with setUp/tearDown | `stdlib/test/*.bt` (BUnit) |
| Workspace bindings, REPL commands, variable persistence | `tests/repl-protocol/cases/*.btscript` |

Prefer `stdlib/test/*.bt` (BUnit TestCase) for new tests. Use `stdlib/bootstrap-test/` only for bootstrap-critical primitives.

## Architecture

- **DDD contexts:** Language Service, Compilation, Runtime, REPL.
- **Dependencies flow down only** — `beamtalk-core` (Compilation: `ast`, `source_analysis`, `unparse`, `semantic_analysis`, `compilation`) never imports `beamtalk-cli`, `beamtalk-lsp`, `beamtalk-codegen` (Code Generation), or `beamtalk-language-service` (Language Service: `queries` + `language_service`) — the latter two depend on `beamtalk-core`, never the reverse, and it's cargo-enforced (a wrong-direction edge is a cyclic-package-dependency compile error). See `docs/development/architecture-principles.md` §1 and `docs/ADR/0117-beamtalk-core-crate-split.md`.
- **Never** panic/`unwrap()` on user input, or add deps without justification.
- **Always** return `(Result, Vec<Diagnostic>)` for user-facing operations.

## Workflow

- **Versioning & releases:** `VERSION` at repo root is the single source of truth; everything derives from it at build time. Don't hand-edit derived version strings. Full process: `docs/development/releasing.md`.
- **Issues (Linear):** Project prefix `BT`. Always set labels `agent-state`, `item-area`, `issue-type`, `item-size`, and blocking relationships for dependencies. Include context, acceptance criteria, files to modify, and references. See `docs/agents/expanded.md` § Work Tracking for label lists and templates.
- **Scope control:** Fix inline — formatting/typos in files you're touching, test failures from your changes. File follow-up issues for unrelated bugs, optimizations, or refactors not required for the task.

## Key References

| Resource | Location |
|----------|----------|
| Full agent guidelines | `docs/agents/expanded.md` |
| Language spec | `docs/beamtalk-language-features.md` |
| Architecture principles | `docs/development/architecture-principles.md` |
| Rust guidelines | `docs/development/rust-guidelines.md` |
| Erlang guidelines | `docs/development/erlang-guidelines.md` |
| Common tasks | `docs/development/common-tasks.md` |
| Debugging | `docs/development/debugging.md` |
| Surface parity | `docs/development/surface-parity.md` |
| Releasing | `docs/development/releasing.md` |
| ADRs | `docs/ADR/` |
