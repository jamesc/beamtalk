# Docs accuracy audit 2: `docs/development/` and `docs/internal/` (BT-6324)

Part of epic BT-6166. Audited against `origin/main` at `d0b5948` (2026-12-15), the
installed edge compiler (`beamtalk 0.9.0-edge+f5bae88`) and the Justfile, scripts,
workflows and sources in the tree.

## What was read

**Read in full and every checkable claim tested** (file paths, recipe names, flags,
env var names, crate and module names, Erlang `module:function`s, counts, cross-links;
REPL claims run with `beamtalk repl --ephemeral`, CLI flags with `--help`):

- `docs/development/`: `architecture-principles.md`, `common-tasks.md`, `debugging.md`,
  `rust-guidelines.md`, `environment-variables.md` (also `just lint-env-docs`),
  `releasing.md`, `remote-access.md`, `remote-sessions.md`, `repl-op-term-contract.md`,
  `native-actor-protocol.md`, `stdlib-api-consistency.md`, `README.md`.
- `docs/development/erlang-guidelines.md`: read in full; the `beamtalk_runtime_api`
  table checked export by export, the rest spot-checked.
- `docs/internal/README.md` (verdicts from BT-6063).

**Checked mechanically, not read line by line** (every relative link and anchor,
every backticked repo path, every `just` recipe, every `BEAMTALK_*`/`BT_*` env var name,
every backticked `snake_case`/`CamelCase` identifier and `beamtalk_*:fun` against the
tree; misses followed up by hand):

- `docs/development/`: `deploying.md` (also `[release]` keys against `ReleaseConfig`,
  launcher verbs, `beamtalk release --help`), `actor-state-cell.md`,
  `type-compatibility-structured-spec.md`, `system-navigation-native-wrappers.md`
  (a phase-1 design: names of phase-2 modules are planned, not missing).
- `docs/internal/`: `semantic-analysis.md`, `type-system-design.md`,
  `operator-implementation-status.md` (operators also run in the REPL),
  `repl-internals.md`, `beamtalk-protocols.md`, `set-theoretic-types-north-star.md`,
  `positioning.md`.

**Point-in-time reports: links and labelling only, findings not re-checked**
(per the brief): `benchmarks.md`, `perf-after-port.md`, `perf-baseline-daemon.md`,
`arg-check-benchmark.md`, `class-crash-recovery-audit.md`,
`codegen-audit-post-adr-0156.md`, `stdlib-argument-checks-probe.md`,
`adr-0114-site-discovery-spike-findings.md`, `profiling-real-programs.md`,
`upstream-reports/otp-beam-clean-jump/`, and in `docs/internal/` every file marked
**historical** in its README (`parser-architecture.md`, `design-self-as-object.md`,
`class-keyed-ets-tables-investigation.md`, `coverage-analysis.md`,
`beamtalk-gap-analysis.md`, both spike-findings files) plus `test-overlap-report.md`
and `test-overlap-report-generated.md`.

## What was NOT read

- `docs/development/testing-strategy.md` and `docs/development/surface-parity.md`
  (owned by another agent in BT-6324).
- The prose of the "checked mechanically" and "point-in-time" files above beyond the
  mechanical checks: claims that need a running release, a cluster, or a CI run
  (`deploying.md` TLS clustering, launcher cookie handling; `releasing.md` promotion
  flow, which also depends on the separate beamtalk-uat repository) were not executed.
- Most rows of the `debugging.md` `VerifyError` table were checked only for the
  existence of the names they cite, not for the accuracy of each invariant.

## Findings

Each finding: category, file and line (line in `origin/main` before this change),
evidence, and the replacement made. All were fixed in this change unless marked
otherwise.

### WRONG

1. `docs/development/architecture-principles.md:36`: layer diagram calls `beamtalk-exec`
   a "library" and the "REPL/execution engine". Evidence: `crates/beamtalk-exec/Cargo.toml`
   has a `[[bin]]` and describes itself as "OTP Port binary for subprocess management
   (ADR 0051)". Replacement: `beamtalk-exec (binary) ← OTP port: subprocess management (ADR 0051)`.
2. `docs/development/architecture-principles.md:61-63`: says `beamtalk-lint` depends on
   `beamtalk-language-service`. Evidence: `crates/beamtalk-lint/Cargo.toml` depends on
   `beamtalk-core` only; `beamtalk-package` does depend on it. Replacement: list
   `beamtalk-package` instead and say `beamtalk-lint` depends on `beamtalk-core` alone.
3. `docs/development/architecture-principles.md:94`: example `use beamtalk_core::parse::{lex, parse};`.
   Evidence: no `parse` module in `beamtalk-core/src/lib.rs`; `lex`/`parse` are re-exported
   from `source_analysis`. Replacement: `use beamtalk_core::source_analysis::{lex, parse};`.
4. `docs/development/architecture-principles.md:435,550`: tells contributors to run
   `cargo deny check`. Evidence: there is no `deny.toml` and nothing runs `cargo deny`;
   `advisory-scan.yml` / `scripts/ci/advisory-scan.sh` run `cargo audit`. Replacement:
   dropped the command; added a note that `cargo deny` is not configured and where `cargo audit` runs.
5. `docs/development/common-tasks.md:9-10`: "Add type checking in `analyse.rs`",
   "Add Core Erlang generation in `erlang.rs`". Evidence: neither file exists. Replacement:
   `crates/beamtalk-core/src/semantic_analysis/` (`type_checker/`) and
   `crates/beamtalk-codegen/src/core_erlang/`.
6. `docs/development/common-tasks.md:26`: `@primitive intrinsicName` pragma form.
   Evidence: stdlib uses bare `@primitive` or `@primitive "selector"`
   (`docs/beamtalk-language-features.md` § Pragma Annotations). Replacement: describes both forms.
7. `docs/development/common-tasks.md:180`: `BEAMTALK_DEBUG=1` prints intermediate
   representations. Evidence: no code reads `BEAMTALK_DEBUG`. Replacement:
   `BEAMTALK_CODEGEN_DIAGNOSTICS=1` (see `debugging.md` § Codegen Diagnostics), plus the real
   `.core` path.
8. `docs/development/debugging.md:29,322,349,359,375`: generated Core Erlang is at
   `build/<name>.core`. Evidence: `beamtalk build foo.bt` writes `build/bt@foo.core`.
   Replacement: `build/bt@<name>.core` in every command and in the sample error line.
9. `docs/development/debugging.md:299`: snapshots at `tests/snapshots/*.snap`. Evidence:
   no such directory; all 84 `.snap` files are in `test-package-compiler/tests/snapshots/`.
   Replacement: that path.
10. `docs/development/debugging.md:449-479` (`VerifyError` table): fault-injection names
    `LocalRebindFault::*`, `RelayFault::NoRelay`/`RebuildAtSite`/`ForeignOnErrorPath`,
    `NlrFault::CommitCarried`, `ensure_nlr_relay::fault`, `nlr::fault`,
    `repl_nlr::boundary_fault::without_boundary`. Evidence: BT-4688 merged all of them into
    one `Fault` enum in `crates/beamtalk-codegen/src/core_erlang/fault.rs`
    (`Fault::DropFamilyBind`, `Fault::RelayNoRelay`, `Fault::RelayRebuildAtSite`,
    `Fault::NlrCommitCarried`, `Fault::ReplBoundaryOff`, ...); `RelayForeignOnErrorPath` was
    retired with the threaded lowering (BT-5982, `tests/ensure_relay_corpus.rs:35`).
    Replacement: the `Fault::` names; the retired fault is said to be retired.
11. `docs/development/debugging.md:473`: test `ensure_relay_corpus_nested_cleanup_grows_as_three_to_the_depth`
    and "a nested cleanup compiles 3^depth times". Evidence: the test is now
    `ensure_relay_corpus_nested_cleanup_is_compiled_once_at_every_depth`; in cell mode the
    cleanup compiles once at every depth (`ensure_relay_corpus.rs:800-808`). Replacement:
    says both, with the new test name.
12. `docs/development/debugging.md:714,728`: remote shells `erl -name debug@127.0.0.1 -setcookie beamtalk`
    and `erl -remsh beamtalk@localhost`. Evidence: a detached workspace node is
    `beamtalk_workspace_<id>@localhost` (short name), its cookie is a random value in
    `~/.beamtalk/workspaces/<id>/cookie`. Replacement:
    `erl -sname debug@localhost -setcookie "$(cat ~/.beamtalk/workspaces/<id>/cookie)" -remsh beamtalk_workspace_<id>@localhost`.
13. `docs/development/debugging.md:854`: `typed_send_target` "in `dispatch_codegen.rs`".
    Evidence: it is in `dispatch_codegen/typed_guarded.rs:596`. Replacement: that path.
14. `docs/development/rust-guidelines.md:342`: `#[cfg(not(tarpaulin_include))]` for trivial
    code. Evidence: coverage uses `cargo-llvm-cov` (`coverage.yml`); tarpaulin is not used.
    Replacement: no per-item exclusion is in use.
15. `docs/development/rust-guidelines.md:344-347`: "Hard thresholds (CI failure)" incl. branch
    coverage < 80% and "any PR that decreases coverage". Evidence: `coverage.yml` runs on a
    daily schedule and dispatch, not on PRs; Rust line < 70% and Erlang line < 50% fail;
    branch < 80% only warns. Replacement: the actual thresholds and where they run.
16. `docs/development/erlang-guidelines.md:788-829`: `beamtalk_runtime_api` facade table.
    Evidence (`beamtalk_runtime_api.erl` exports): `class_display_name/1` and
    `is_class_name/1` are not exported; `class_name`, `class_methods`,
    `local_class_methods`, `local_instance_methods`, `instance_variables`, `superclass`
    delegate to `beamtalk_object_class_read:*_safe`; `hierarchy_foldl/2` delegates to
    `beamtalk_class_metadata:foldl/2` (`beamtalk_class_hierarchy_table` does not exist);
    13 exports were missing (`ensure_class/1`, `remove_class_from_system/1`, `is_typed/1`,
    `is_internal/1`, `class_doc/1`, `field_defaults/1`, `compiled_method/3`,
    `is_protocol/1`, `protocol_info/1`, `marked_instances/1`,
    `character_print_string/1`, `failures_left_suspended/1`, test-only `all_field_names/1`).
    Replacement: table regenerated from the module.
17. `docs/development/erlang-guidelines.md:392`: "Control logging via the `Beamtalk` facade".
    Evidence: the selectors are on `Logger` (all eight answer `respondsTo:` true).
    Replacement: "the `Logger` class". Also `:395` `Logger logLevel // => #debug`: a fresh
    workspace answers `#info`; changed to `#info`.
18. `docs/development/deploying.md:389`: `beamtalk repl --host <host> --port <port>` attaches to
    a release console. Evidence: `beamtalk repl` has no `--host`; attaching is
    `beamtalk workspace attach --port <port> --cookie <cookie>` (localhost port).
    Replacement: that command plus an SSH-tunnel note.
19. `docs/development/remote-access.md:36`: example output
    `Workspace started on ws://100.64.x.x:49152`. Evidence: the CLI prints no such line
    (the REPL prints `Connected to REPL backend on port N.`). Replacement: removed; notes
    the port is OS-assigned unless `--port` is given.
20. `docs/development/README.md:90`: integration tests at `runtime/test/*.erl`. Evidence:
    they are under `runtime/apps/*/test/`. Replacement: `runtime/apps/*/test/*.erl`.
21. `docs/development/repl-op-term-contract.md:75`: `Warnings` is `[binary()]`. Evidence:
    `op_result()` uses `[beamtalk_repl_protocol:warning()]`, `binary() | beamtalk_compiler_port:warning()`.
    Replacement: that type.

### STALE

22. `docs/development/architecture-principles.md:64-67`: "`beamtalk-mcp` is the one
    exception [depends on codegen], transitively via its `beamtalk-cli` dependency — see the
    BT-3362 paragraph below". Evidence: BT-4689 removed that edge (the same file says so at
    line 144); `beamtalk-mcp`'s dependency tree has no `beamtalk-codegen`; there is no
    BT-3362 paragraph below. Replacement: lsp, mcp and lint have no codegen dependency,
    direct or transitive; the diagram shows the main crates only.
23. `docs/development/architecture-principles.md:561-563`: `tracing` listed as a
    development dependency of `beamtalk-core`, `insta` as one of its dependencies.
    Evidence: `tracing` is a normal dependency of `beamtalk-core`; `insta` is used by
    `test-package-compiler` and `beamtalk-repl-protocol`, not `beamtalk-core`.
    Replacement: moved `tracing` to core dependencies, `insta` under test-only with its users.
24. `docs/development/common-tasks.md:171`: the remaining Windows twins are `ci`,
    `ci-changed`, `fmt-check`, `dialyzer-specs`. Evidence: `run-dialyzer-specs` is a
    `[windows]` twin too (Justfile:1592). Replacement: added it.
25. `docs/development/debugging.md:770-774`: "A class method executes in its class's
    `gen_server` process, not the caller's". Evidence and CONTRADICTION with AGENTS.md
    ("A class method ... runs in the caller unless the selector is process-bound", ADR 0153,
    ADR 0142). Replacement: runs in the caller; only process-bound selectors run in the
    class `gen_server`.
26. `docs/development/erlang-guidelines.md:428-444`: async future protocol shown first and
    "Default to async for actor-to-actor communication". Evidence: sends are sync by default
    (ADR 0043, `docs/beamtalk-language-features.md:4227`); the future form is FFI-only and
    `async_send/4` has no in-tree caller (BT-5909, `beamtalk_actor.erl` module doc).
    Replacement: sync default, `!` cast, async marked FFI-only.
27. `docs/development/environment-variables.md:16`: "the commands that have been converted
    receive both as arguments". Evidence: AGENTS.md and `lint-banned-patterns.sh`
    (`env-read-in-commands`): every command group is converted, no allowlist entry.
    Replacement: every command group receives both; a new read fails the lint.
28. `docs/development/native-actor-protocol.md:5,58,181-199`: "Phase 1 will add `native:` and
    `self delegate`", "(not yet supported)". Evidence: ADR 0056 status "Implemented
    (2026-04-01)", Phase 1 BT-1205–BT-1210 done; stdlib uses `native:` and `self delegate`.
    Replacement: Phase 1 shipped, link to `beamtalk-native-erlang.md` § Native Actors; this
    page kept as the hand-written facade and wire protocol record.
29. `docs/development/repl-op-term-contract.md:46-66`: `op_result()` tag table. Evidence: the
    type and the canonical table in `beamtalk_repl_ops.erl`'s module doc add
    `script_exit`, `children`, `diagnostics`, `inherited_methods`, and more producers
    (`list-tests`, `reload-findings`, `hover`); `clone` was removed (BT-5199,
    `tcp_clone_removed_test`). Replacement: table re-copied from the module doc, with a
    pointer to the canonical copy and the contract test.
30. `docs/development/repl-op-term-contract.md:98`: session ops include `clone`. Evidence:
    as above. Replacement: `clone` removed, noted as removed in BT-5199.
31. `docs/development/repl-op-term-contract.md:180-192`: "Where this lives" lists nine op
    modules. Evidence: `beamtalk_repl_ops_{browse,edit,git,process,state,watch}` also
    implement `handle_term/4`. Replacement: added a row for them.
32. `docs/development/remote-sessions.md:53`: "The hook kills the script at 360s". Evidence:
    `.claude/hooks/worktree-init.sh:291` runs `timeout 330`. Replacement: 330s (noting the
    script's comment still says 360s; see Product bugs).
33. `docs/development/remote-sessions.md:124`: `flock` "also taken by `build-erlang` in the
    Justfile". Evidence: `build-erlang` dispatches to `just_recipes.py erlang-compile`,
    which takes the lock (`just_recipes.py:985`). Replacement: says so.
34. `docs/development/README.md:57-63`: "5 core architectural principles". Evidence:
    `architecture-principles.md` has 7 (adds Duplication & Shared-Leaf-Module, and
    Consistency-Test Disposition). Replacement: 7, with the two added.
35. `docs/development/README.md:122`: Critical Rules forbid `beamtalk-core` importing
    `beamtalk-cli` or `beamtalk-lsp` only. Evidence: AGENTS.md § Architecture also forbids
    `beamtalk-codegen` and `beamtalk-language-service`. Replacement: all four.
36. `docs/development/README.md:13-43`: index omits `releasing.md`, `surface-parity.md`,
    `repl-op-term-contract.md`, `native-actor-protocol.md`. Replacement: rows added.
37. `docs/development/actor-state-cell.md:335`: "A new `VerifyError`, `FieldReadFromStateAcc`,
    fails if ..." in an unlabelled section. Evidence: the variant is gone (deleted with the
    Tier 2 stateful-block path, BT-5919, #6201). Replacement: marked historical.
38. `docs/development/actor-state-cell.md:879-880`: "the `keep_cell` rule ... follows the
    module's attribute and every current module carries it". Evidence: the same section
    (853-856) says BT-5950 deleted the `beamtalk_cell_mode` attribute; no `keep_cell` in the
    code. Replacement: aliased and `perform:` self-sends keep the cell in every module.

### LINK

39. `docs/internal/beamtalk-gap-analysis.md:737-739`: links to `beamtalk-ddd-model.md`,
    `beamtalk-architecture.md`, `beamtalk-principles.md` resolve inside `docs/internal/`.
    Replacement: `../beamtalk-*.md`.
40. `docs/internal/type-system-design.md:709`: link to `design-tooling-ide.md`, which does
    not exist (and is not in the repo's history). Replacement: `../beamtalk-tooling.md`.
41. `docs/development/benchmarks.md:2048`: link to the deleted
    `class-state-removal-inventory.md`. Replacement: plain text, "deleted ... (BT-5163)".

### Labelling of point-in-time reports

42. `docs/development/perf-baseline-daemon.md:1`: describes "the current daemon-based
    compilation architecture" with no historical banner (its sibling
    `perf-after-port.md` has one). Replacement: added a `Historical (2026-02-14)` banner.
43. `docs/development/adr-0114-site-discovery-spike-findings.md:1`: no date or historical
    banner. Replacement: added a historical banner in the style of the two
    `docs/internal/` spike files.

### CONTRADICTION with AGENTS.md

44. `docs/development/debugging.md:770` (class methods run in the class process): see
    finding 25. Fixed.
45. `docs/development/erlang-guidelines.md:683,693`: test examples use bare
    `timer:sleep(100)`. AGENTS.md: every test sleep needs a `%% sleep:` note and waits use
    `beamtalk_test_wait`. Replacement: `beamtalk_test_wait:sync/1` and
    `beamtalk_test_wait:until/1`.
46. `docs/development/README.md:122`: see finding 35. Fixed.

## Product bugs (not fixed here)

- **The `StaleConstructSeed` verifier check cannot fire on production IR.**
  `debugging.md:460` says `with_producer_head` records the seed's `base` on the
  `ConstructTuple`. No such function exists, and the only production builder,
  `threaded_ir/build.rs:505-519` (`build_family_construct_tuple`), always sets
  `scratch_base: None`; `ProducerSeed::base` (computed by `producer_scratch_seed`,
  `conditionals.rs:598`) is never stored. Only hand-built IR in
  `threaded_ir/tests/local_rebind.rs:1646` sets it. Either wire `base` into the tuple or
  retire the check and its row. The doc row was left as is until that is decided.
- **DDD Context labels in the runtime do not match the documented list.**
  `erlang-guidelines.md:51` says to use exactly one of seven labels. About 64 modules use
  `Runtime Context` (some with a trailing space or a "(test support)" suffix), one uses
  `runtime`, others `REPL Context (test support)` and `Compilation Context (test support)`;
  none of these is in the list, and no lint checks it. Either add `Runtime Context` to the
  list (and `docs/beamtalk-ddd-model.md`) or relabel the modules.
- **`scripts/refresh-edge.sh:59,80` comments say the SessionStart hook kills it at 360s**;
  the hook runs `timeout 330`. The budget check (under 300s) still holds; the comments
  are wrong.
