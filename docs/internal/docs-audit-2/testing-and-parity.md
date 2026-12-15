# Docs audit 2: testing-strategy.md and surface-parity.md (BT-6324)

Part of the docs accuracy audit (epic BT-6166). Each finding was checked against the code, the
workflows, the Justfile and `scripts/ci/`, or by running it (`beamtalk repl --ephemeral`,
`beamtalk 0.9.0-edge+f5bae88`). Line numbers are those of `origin/main` at `d0b59487`, before the
fixes in this change. Categories: **WRONG** (never true or no longer true and misleading),
**STALE** (was true, the code moved), **CONTRADICTION** (the doc disagrees with itself or with
another doc), **LINK** (a link or path that does not resolve).

## What was read

- `docs/development/testing-strategy.md`: all of it. Checked against `scripts/ci/ci-table.toml`,
  `scripts/ci/ci-budget.toml`, `scripts/ci/ci-recipes.toml`, `scripts/ci/just_recipes.py`, the
  Justfile (`ci`, `ci-group-*`, `run-*`, coverage and test recipes), `.github/workflows/`
  (`ci.yml`, `corpus.yml`, `core-diff.yml`, `otp-window.yml`, `nightly.yml`, `release.yml`,
  `fuzz.yml`, `ci-triage.yml`, `coverage.yml`), `.github/actions/beam-suite-*`,
  `.config/nextest.toml`, `otp-support.toml`, `.tool-versions`, the allowlists and budgets
  (`eunit-timeout-allowlist.txt`, `test-hygiene-allowlist.txt`, `doc-skip-budget.txt`,
  `stdlib-doc-skip-budget.txt`), ADR 0159 and its evidence file.
- `docs/development/surface-parity.md`: the parity contract, the inventory-source table, the
  `complete`, `hover` and `shutdown` rows (in full), the Server Operations table, the CLI-only,
  MCP-only and LSP-only tables (row names; the notes of the `textDocument/hover` row).
  `just check-surface-drift` passes before and after, so every REPL op, MCP tool, meta-command and
  LSP capability has a row; that is mechanical and was not re-checked by hand.

## What was not read (or not verified)

- testing-strategy.md: timing figures (`~70 min`, `~14s`, `~50s`, the measured suite times), the
  integration-shaped coverage modules list, the beamtalk-uat section (an external repository),
  the dormant merge-queue design, the Dependabot settings, the LiveView test layers, the fuzz
  commands themselves, the coverage artifact names. The "What stays in scripts/ci" and `bt-ci`
  subcommand tables were not checked line by line (`ci_tool/tests/test_inventory.py` enforces the
  first).
- surface-parity.md: the LiveView IDE and desktop sections (lines 41 to 227); the Notes column of
  every Core, Session, Actor, Module, Git, Navigation, Test, Dev and Performance row other than
  `complete`, `hover` and `shutdown`; the notes of the CLI-only, MCP-only and LSP-only rows other
  than `textDocument/hover`; the whole Cross-Surface Behaviours part (line 472 to the end).

## testing-strategy.md findings

### ADR 0159 as implemented

Verified correct against the implementation: the OTP-window section (one OTP on a PR and a push
to `main`, the full window on `otp_window`, a dispatch, nightly and release; the
`beam-suite-{beam,runtime,dialyzer}` actions shared by `ci.yml` and `otp-window.yml`;
`window-gate` and `bt-ci otp-window-green`), the Linux Rust shards section (four `slice:` shards,
partition check, hermetic-home and fixture readers on their shards), the integration jobs, the
build job and its artifacts (2-day retention, consumers, `from-build`), the run-only recipes, the
framework timeouts (`.config/nextest.toml`: 120 s on Linux, 300 s for `hermetic-home`; EUnit 5 s
plus the allowlist; BUnit 30 s), the slowest-test budgets (1 s / 10 s EUnit, 0.5 s BUnit) and the
`ci-budget` check. Where the ADR and the implementation differ, a note now lists the
differences in the doc (CI Pipeline, "Where the implementation differs from ADR 0159"): four Rust
shards, not the three of decision 8's table; the corpus tier builds for itself; EUnit node groups
are still a shadow run; more jobs than the table's rows; provisional budgets.

### Findings

1. **WRONG**, line 41. "`ci-changed` and CI run [`test-corpus`] only when the compiler crates ...
   change (`scripts/ci/corpus-gate.sh`)". `corpus.yml` runs on every push to `main` and on a PR
   labelled `ci:corpus`, with no path gate; `corpus-gate.sh` gates only `ci-changed` and the dormant
   merge-queue job. Replacement: "`ci-changed` runs it only when `scripts/ci/corpus-gate.sh` matches
   the diff (...); CI runs it (`corpus.yml`) on every push to `main` and on a PR labelled
   `ci:corpus`, whatever the paths".
2. **STALE**, lines 63-85. The hand-written `cargo llvm-cov` commands skip
   `commands::run::tests::test_run_calls_build` and `erlang_runtime_unit_tests`, which no longer
   exist, and are not what the coverage job runs. Replacement: `just coverage-rust`,
   `just coverage-open`, `just coverage-rust-cobertura`, with the skips in `coverage_rust_skip`.
3. **CONTRADICTION**, lines 233-244. "Current Coverage (as of BT-136)": Erlang 34%, below the
   50% `ERLANG_LINE_COVERAGE_MIN` the table above it enforces; and the "pre-existing failures"
   note no longer describes the skips (they are environment prerequisites, with reasons in
   `coverage_rust_skip`). Replacement: point at the badges and the `coverage.yml` job summary;
   describe the skip list.
4. **LINK** and **STALE**, lines 281-291. `crates/beamtalk-core/src/erlang.rs` does not exist, and
   `CoreErlangGenerator::new` / `generate_literal` are gone. Replacement: the real `lex_integers`
   test in `crates/beamtalk-core/src/source_analysis/lexer.rs`.
5. **STALE**, lines 392, 424, 1901, 1914. "~11 test files" and the bootstrap list: there are 13,
   including `type_pattern_class_hierarchy.btscript`. Replacement: 13, and the missing file added.
6. **WRONG**, lines 414-415. `// @load tests/repl-protocol/fixtures/counter.bt` "resolves from
   the workspace root": `@load` is CWD-relative and `just test-stdlib` runs from `stdlib/`; the
   bootstrap files use `// @load test/fixtures/counter.bt`. Replacement: that path and the right
   explanation.
7. **WRONG**, line 494. `self fail: 'not implemented'`: single-quoted strings are retired
   (the REPL answers "single-quoted strings are no longer supported, use double quotes").
   Replacement: `self fail: "not implemented"`.
8. **STALE**, lines 766, 777, 782-787, 794-804. Codegen simulation: the fixture module is
   `'bt@counter'`, not `counter`; the beam lands in `runtime/_build/*/lib/beamtalk_runtime/test/`;
   `cargo test` does not run the rebar3 pre-hook, and the `cargo build` happens inside
   `compile_fixtures.escript` (skipped under `BEAMTALK_RUN_ONLY=1`). Replacement: the current
   `spawn_zero_uses_default_state_test` and workflow.
9. **STALE**, lines 735-737. Pre-rule sleeps "are counted per file as `sleep` in
   `test-hygiene-allowlist.txt`": the allowlist holds no `sleep` entries (only `ets-write` and
   `replace-state`). Replacement: say it held them and holds none today.
10. **STALE**, lines 918-923. `core-diff-modes` runs "whenever `build_stdlib.rs`, `test.rs`,
    `test_stdlib.rs`, `util.rs` or the `core-diff*` Justfile recipes change": the
    `core_diff_modes` gate is `build_stdlib/*`, those three files, `core_diff_normalise.py` and
    any `Justfile` change. Replacement: name the gate and its patterns.
11. **CONTRADICTION**, lines 970-976 against 902-904. "runs only on a PR that touches
    `crates/beamtalk-codegen/` and carries the `ci:core-diff` label"; `core-diff.yml` has no
    `paths:` filter (BT-4959), as lines 902-904 say. Replacement: "runs on any PR that carries the
    `ci:core-diff` label, whatever files it changes".
12. **WRONG**, lines 1026 and 2217. `Transcript show: 'Hello'`: single-quoted string, an error
    today. Replacement: `Transcript show: "Hello"` (answers `nil`, checked in the REPL).
13. **STALE**, lines 1081-1104. Parity tests: BUnit execution also runs on the CLI; the `// @op`
    directive (`eval`, `load`, `lint`, `test`, `diagnose`) is not documented; the harness has four
    placeholders, not two (`<test_runner_project>`, `<mixed_project>`). Replacement: all added.
14. **STALE**, lines 1297-1301. The `[ci_only]` list named `test-desktop`, `otp-matrix`,
    `test-fixture-readers`; it is now `run-test-fixture-readers` and also holds
    `run-test-rust-shard`, `unpack-build`, `run-dialyzer-specs`, `run-check-rust-linux-partition`,
    `core-diff-compare-ci`, `test-isolation`. Replacement: the current list.
15. **WRONG**, line 1309. "the two CPU-bound Rust ones under `nice`": three groups run under
    `nice` (`ci-group-rust`, `ci-group-release`, `ci-group-relocation`). Replacement: name them.
16. **STALE**, lines 1315-1321. The `just ci` group table lists plain recipes; the groups run the
    run-only forms, and `ci-group-rust` also runs `run-check-slow-cli-tier` and `test-doctests`,
    `ci-group-lang` `run-test-stdlib-docs`, `ci-group-erlang` `build-rust-release`. Replacement:
    the Justfile's lists.
17. **CONTRADICTION**, line 1462 against 1439-1441. The run-only table says the `beamtalk`
    suites use "the `beamtalk` in `target/debug`"; the paragraph above (and `just_recipes.py`)
    says the plain copy in `target/plain/debug`. Both lists also omit `run-test-stdlib-docs`.
    Replacement: `target/plain/debug`, and `-stdlib-docs` added.
18. **CONTRADICTION**, lines 1469-1470 against 1442. "The Rust group extracts the archive over
    `target/`"; line 1442 and `just_recipes.py::extracted` say it is never extracted over the
    checkout, only into a private directory. Replacement: the private-directory wording.
19. **STALE**, lines 1615-1638. The job-timeout and budget table predates BT-6090 and BT-6272:
    `test-rust` 10 / 20 (doc 16 / 32), `test-runtime` 17 / 34 (22 / 44), `test-beam` 7 / 14
    (14 / 28), `test-integration-a` 8 / 16 (15 / 30), `test-integration-b` 5 / 10 (16 / 32);
    those five budgets are provisional (one run); `core-diff-modes` is now only the comparison
    and the three snapshot jobs are the cold builds; `build` is missing. Replacement: the table
    from `ci-budget.toml` and `ci.yml`, with the basis of each number.
20. **STALE**, lines 2029-2030. File-structure example names `erlang.rs` twice. Replacement:
    `source_analysis/lexer.rs`.
21. **STALE**, line 2046. The `erlang_runtime` serial lock is used nowhere; `color`,
    `workspace_integration` and `dependency_class_cache` are among the most used and were missing.
    Replacement: the used names and a command to list them.
22. **WRONG**, lines 2067 and 2078. The serial-lock example hardcodes `"/tmp"`, which the same
    doc (and AGENTS.md) forbids in tests. Replacement: `std::env::temp_dir()`.
23. **WRONG**, line 2208. "Create or edit a `.bt` file in `tests/repl-protocol/cases/`": the cases
    are `.btscript`. Replacement: `.btscript`.
24. **STALE**, lines 2321-2323. Metamorphic tests run "as part of the `test` job": there is no
    such job; `test-beam` runs them through `beam-suite-beam`. Replacement: the job and the
    run-only recipes.
25. **STALE**, line 2385. Fuzzing "auto-creates GitHub issues for crashes": `fuzz-triage.yml` files
    Linear issues; the GitHub-issue steps were removed (they never ran). Replacement: that.
26. **STALE**, lines 2512-2520, 2540, 2544. Five parser properties: there are nine
    (`mixed_*_nesting_is_bounded`, `mixed_long_chains_are_bounded`). Replacement: the four added,
    counts changed to 9, the cases source named.
27. **STALE**, line 2579. `near_valid_beamtalk()` is gone; the input is
    `test_support::near_valid_from(FRAGMENTS)`. Replacement: that.
28. **WRONG**, lines 2606 and 2608. `cargo test -p beamtalk-core --lib core_erlang_validity_tests`:
    the module is in `beamtalk-codegen`, so the command runs no tests. Replacement:
    `-p beamtalk-codegen`.
29. **LINK** and **STALE**, lines 2623-2634. The responsiveness targets are said to come from
    AGENTS.md, which has none; they are in `rust-guidelines.md` (with different rows). "Performance
    regression tests are planned but not yet implemented": `test-benches-smoke`, `test-perf-smoke`
    and `benchmarks.md` exist. Replacement: the rust-guidelines targets, a statement that no test
    enforces them, and what runs today.
30. **STALE**, line 2640. "non-required jobs such as `test-learn`": `test-learn` runs in
    `test-integration-a`, a `needs` of `ci-ok`. The triaged workflows are also `Nightly Coverage`,
    `Corpus Tier`, `Full-environment tier` and `CI Budget`. Replacement: the full list.
31. **CONTRADICTION**, line 2644 against 1792. Triage priority "for a red `platform-check` ... from
    a scheduled `CI (all platforms)` run": `ci-platforms.yml` has had no schedule since BT-6051
    (line 1792 says so). Replacement: "High otherwise, including a red `platform-check` or
    `platform-desktop`".

## surface-parity.md findings

1. **STALE**, line 18. "Historically meta-commands like `:bindings`, `:sync`, `:test` existed":
   all three are still in `REPL_COMMAND_TABLE`. Replacement: they date from before the object
   model was rich enough and are still there.
2. **STALE**, line 36. `classify_command()` is in `commands/repl/handlers.rs`, not `mod.rs`.
3. **STALE**, line 37. MCP `#[tool(...)]` handlers are in `crates/beamtalk-mcp/src/server/tools/*.rs`;
   `server/mod.rs` has none.
4. **WRONG**, `complete` row (line 236). `builtin_keywords/0` is in
   `beamtalk_repl_ops_dev_complete.erl`, not `beamtalk_repl_ops_dev.erl`. **STALE**, same row: the
   two keyword lists are "deliberately kept in sync" by comments; they are now pinned by
   `completion_keyword_vocabulary_corpus.json` and a test on each side. Replacement: both fixed.
   Verified correct on this row: REPL op `complete` (`read`, `always`), MCP tool `complete`, LSP
   `completion`, CLI tab completion, LiveView facade `:complete` and `BtAttach.Workspace.complete/2`,
   `resolve_type_via_compiler/1`, `type_annotation_prefix/1`, `get_alias_table/1`,
   `completion_word_start`, `parse_receiver_and_prefix/1`, the word-boundary and pipeline corpora.
5. **STALE**, `hover` row (line 237). "a line with an interpolated string shows no tooltip": BT-4463
   made those resolve. The op's optional `class`/`side` params and `self`/`super` resolution in a
   method editor were undocumented. Replacement: both described. Verified correct: no MCP hover
   tool, LSP `textDocument/hover` (static), facade `:hover`, `BtAttach.Workspace.hover/3`,
   `keyword_send_at/3`, `before`/`suffix`, op access `read`.
6. **STALE** (incomplete), `shutdown` row (line 389). "Graceful workspace shutdown" only. The op
   is `admin`, takes the node `cookie` (missing or wrong: `auth_error`), and the CLI also sends it
   when `repl --ephemeral` exits for a workspace it started; `workspace stop --force` skips it.
   Replacement: those facts. Verified correct: CLI `workspace stop` (`RequestBuilder::shutdown`),
   no MCP tool, no LSP capability, no REPL meta-command.
7. **CONTRADICTION**, line 455 (LSP-only `textDocument/hover`). "Wires to `Beamtalk help:
   ClassName`" contradicts the same row's "purely static" and the `hover` row: the LSP sends
   nothing to a workspace. The row also sits under "no REPL op equivalent" although a `hover` op
   exists. Replacement: it shows the same docs as `Beamtalk help:` computed statically, and it is
   listed here because the LSP does not use the `hover` op.
8. **STALE**, CLI-only table (lines 392-431). The hidden subcommands `test-metamorphic`,
   `otp-matrix` and `spawn-orphan` had no row. Replacement: rows added.

## Product bugs (not fixed here)

1. `fuzz.yml`'s `extended-proptest` job runs `cargo test -p beamtalk-core core_erlang_validity_tests`,
   but `core_erlang_validity_tests` is a module of `beamtalk-codegen`. The filter matches no test,
   so the nightly 10,000-case run of the Core Erlang validity and program-generator properties
   (`program_gen_round_trip`, `program_gen_codegen_validity`) runs nothing and passes.
2. `.github/claude-ci-triage-prompt.md` (the priority rule) and the header comment of
   `ci-triage.yml` still speak of a "scheduled `CI (all platforms)` run"; `ci-platforms.yml` has
   had no schedule since BT-6051 (`nightly.yml` calls `platform-checks.yml`).
3. 34 unnamed `#[serial]` attributes remain in `crates/` (`beamtalk-package/src/dependency_classes.rs`,
   `beamtalk-core/src/ffi_type_specs.rs`, `beamtalk-cli/src/commands/workspace/mod.rs`,
   `beamtalk-cli/src/commands/build/tests/stub_registry.rs`, `beamtalk-cli/tests/cli/cli_workspace.rs`,
   `beamtalk-exec/src/watchdog.rs`, `beamtalk-exec/src/main.rs`), against the documented rule
   "Never use unnamed `#[serial]`". The code diverges from the rule, not the doc.
4. The Justfile comment on `ci-budget` says "nightly.yml runs it daily"; since BT-6273 its own
   `ci-budget.yml` does.
