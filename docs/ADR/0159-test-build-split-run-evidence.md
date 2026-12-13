# ADR 0159 Evidence: CI Timing Baseline, Slowest Tests and OTP History

This file holds the measurements behind [ADR 0159](0159-how-tests-are-built-split-and-run.md). It is a snapshot of `main` at `7412750` on 2026-12-12. It is not kept up to date.

## How it was measured

- **CI timings** come from the GitHub REST API (`actions/workflows/ci.yml/runs` and `actions/runs/{id}/jobs`). A job's time is `completed_at - started_at`. A step's time is the same, per step. Runner-minutes are the sum of job times in a run. Billed minutes round each job up to a whole minute.
- **Build and test inside one step** were split by reading the job log's line timestamps (`actions/jobs/{id}/logs`) between the markers the recipes print.
- **Slowest tests** come from one local run on a 4-core, 15 GB Linux machine on OTP 28. CI runners are also 4 vCPU. One run only, so treat small differences as noise.
  - Rust: `NEXTEST_PROFILE=coverage just test-rust`, read from the JUnit file.
  - EUnit: `rebar3 eunit --cover=false -v`, both invocations `just test-runtime` makes.
  - BUnit: the runner reports no per-test time. A temporary local probe around `beamtalk_test_case:run_test_method/5` wrote one line per test; it is not in the repository.
- **OTP history** compares the matrix legs of every failed `ci.yml` run on `main` since 2026-09-12.

## 1. CI baseline

### 1.1 Whole run

| | Push to `main` (12 runs) | Pull request (20 runs) |
|---|---|---|
| Runs | `48951946966` to `48979092533`, 2026-12-12 | `48866024121` to `48978965067`, 2026-12-11 to 12-12 |
| Wall-clock, median (min to max) | 26.1 min (19.8 to 36.5) | 23.1 min (19.8 to 30.1) |
| Runner-minutes, median (min to max) | 130.0 (123.3 to 141.6) | 86.9 (80.6 to 109.8) |
| Billed minutes, median | 140.5 | 94.0 |
| Job queue wait, median / p90 / max | 0.1 / 7.3 / 12.2 min | 0.1 / 0.3 / 3.0 min |

All runs are successful runs. The pull-request sample is the 20 most recent successful runs that ran the code jobs (docs-only runs are left out).

A limit of the pull-request sample: the `changes` job compares the run's merge commit against `github.event.pull_request.base.sha`. When that base lags `main`, the comparison includes commits the pull request did not make, and path-gated jobs start that its own diff does not call for. One such run was seen (`48996698170`, a docs-only pull request that ran the code jobs). The sample was not checked for this, so its medians may be too high. It is measured again once the bug is fixed (BT-6070).

`corpus.yml` runs beside `ci.yml` on every push to `main`. Over 12 runs it used a median of 36.4 runner-minutes (shard 1: 20.0 min, shard 2: 14.8 min). So one merge costs about 166 runner-minutes on `main`.

The API lists no `merge_group` run of `ci.yml` or of `claude-review-queue.yml`, at any date.

### 1.2 Per job (minutes, median, min to max)

| Job | Push to `main` | Pull request | Share of PR runs that ran it |
|---|---|---|---|
| `test-rust` | 21.9 (19.3 to 28.6) | 22.4 (18.3 to 28.5) | 20 of 20 |
| `test-runtime` (OTP 29) | 16.3 (14.2 to 18.8) | 16.0 (13.8 to 19.0) | 20 of 20 |
| `test-runtime` (OTP 28) | 16.7 (14.5 to 19.9) | not run | |
| `test-integration` | 14.2 (13.2 to 18.5) | 14.6 (12.6 to 18.5) | 20 of 20 |
| `test-install` | 10.4 (8.3 to 12.7) | 9.9 (7.8 to 11.7) | 20 of 20 |
| `test-beam` (OTP 29) | 9.2 (7.5 to 11.2) | 9.5 (7.3 to 12.4) | 20 of 20 |
| `test-beam` (OTP 28) | 9.4 (8.1 to 12.1) | not run | |
| `test-dialyzer` (OTP 29) | 6.8 (5.4 to 8.0) | 5.1 (4.6 to 6.4) | 4 of 20 |
| `test-dialyzer` (OTP 28) | 7.3 (5.8 to 7.8) | not run | |
| `test-cluster` | 5.7 (5.0 to 7.1) | 5.7 (4.8 to 7.2) | 8 of 20 |
| `lint` | 4.8 (3.9 to 6.0) | 6.1 (5.2 to 10.2) | 20 of 20 |
| `check-release-build` | 3.1 (2.6 to 5.2) | 2.9 (2.1 to 3.5) | 15 of 20 |
| `core-diff-modes` | not run | 20.5 (one run) | 1 of 20 |
| `test-desktop` | not run | 3.5 | 2 of 20 |
| `otp-matrix` | 1.4 (1.2 to 1.7) | 1.5 (1.2 to 2.3) | 20 of 20 |
| `check-exec-windows`, `test-vscode`, `docs-checks`, `changes`, `ci-ok` | under 0.5 each | under 0.5 each | |

A pull request runs `test-beam`, `test-runtime` and `test-dialyzer` on one OTP, the newest in the window (BT-4209). The other jobs use the OTP in `.tool-versions` (28.5).

### 1.3 Per step, build apart from test (minutes, median over the PR sample unless noted)

| Job | Step | Median | Kind |
|---|---|---|---|
| `test-rust` | Setup | 0.4 | setup |
| | `just build`: Rust workspace | 3.0 | build |
| | `just build`: Erlang runtime | 0.1 | build |
| | `just build`: stdlib | 1.1 | build |
| | Compile the test binaries | 0.6 | build |
| | nextest run (14,092 tests) | 14.3 (11.9 to 18.7) | test |
| | Doctests | 0.1 | test |
| | `test-hermetic-home`: recompile | 1.7 | build |
| | `test-hermetic-home`: run | 0.5 | test |
| `test-runtime` | Build | 4.2 | build |
| | EUnit | 11.2 (9.9 to 13.0) | test |
| `test-beam` | Build | 4.5 | build |
| | BUnit | 3.2 | test (see 2.3: mostly compiling the test files) |
| | Stdlib `.btscript` tests | 0.7 | test |
| | Examples, metamorphic | 0.5 | test |
| `test-integration` | Build | 4.3 | build |
| | REPL protocol | 3.2 | test |
| | MCP | 2.2 | test |
| | Workspace integration | 1.5 | test |
| | Parity | 1.5 | test |
| | Learning guide | 1.2 | test |
| `test-cluster` | Build | 4.2 | build |
| | Three-node scenario | 0.8 | test |
| `test-dialyzer` | Build | 4.2 | build |
| | Dialyzer | 0.3 | check |
| `test-install` | One step: release build, debug build and smoke test | 9.3 | not separable from the API or the log markers |
| `lint` | Clippy, format and repo lints | 3.9 | not separable (clippy compiles) |
| | Dialyzer spec validation | 1.4 | check |
| `check-release-build` | One step | 2.4 | build |

The `test-rust` rows are from the logs of the 12 `main` runs. The step as a whole took 19.2 min there and 19.3 min on pull requests.

Where build and test could not be separated: `test-install` and `lint`. Each is one step that builds and checks, and prints no marker between the two.

**The same dev build runs in every job that needs it.** On a pull request that is four jobs every time (`test-rust`, `test-beam`, `test-runtime`, `test-integration`), about 17 runner-minutes, and up to six (with `test-cluster` and `test-dialyzer`), about 26. On a push to `main` it is nine jobs, about 40 of the 130 runner-minutes.

## 2. Where test time goes

### 2.1 Rust (nextest, fast tier)

14,092 tests ran in 778 s of wall-clock on 4 cores. The tests' own times add up to 3,097 s, so the run is CPU-bound at about 4 tests at a time.

| Test binary | Tests | Seconds (sum) | Share |
|---|---|---|---|
| `beamtalk-cli::cli` (drives the `beamtalk` binary as a subprocess) | 250 | 1,234 | 39.9% |
| `test-package-compiler::compiler_tests` (snapshot cases, through `erlc`) | 435 | 849 | 27.4% |
| `beamtalk-codegen` (unit tests) | 2,148 | 512 | 16.5% |
| `beamtalk-cli` (unit tests) | 2,020 | 164 | 5.3% |
| `beamtalk-core` (unit tests) | 6,086 | 94 | 3.1% |
| The other 48 binaries | 3,153 | 244 | 7.9% |

| Tests that take at least | Count | Seconds (sum) | Share of test time |
|---|---|---|---|
| 60 s | 1 | 182 | 6% |
| 10 s | 40 | 930 | 30% |
| 5 s | 200 | 2,085 | 67% |
| 1 s | 395 | 2,601 | 84% |

Inside `beamtalk-cli::cli`, the 28 `cli_release::` tests take 463 s (15% of all Rust test time) and the 10 `cli_native_deps::` tests take 138 s (4%).

### 2.2 EUnit

EUnit's own count is 12,055 test cases in the runtime, workspace and compiler run and 2,299 in the stdlib run, 14,354 in all. (About 7,800 test functions; a generator function yields several cases.)

| Part of the run | Seconds | Share |
|---|---|---|
| Whole of `just test-runtime` (two `rebar3 eunit` calls) | 681 | 100% |
| Test bodies | 353 | 52% |
| Fixture setup and teardown (module time minus test bodies) | about 213 | 31% |
| `rebar3` start, test-profile compile and report, twice | about 115 | 17% |

| App | Test modules | Seconds |
|---|---|---|
| `beamtalk_runtime` | 160 | 203 |
| `beamtalk_workspace` | 107 | 153 |
| `beamtalk_compiler` | 8 | 38 |
| `beamtalk_stdlib` | 48 | 16 |

| Modules that take at least | Count | Seconds (sum) |
|---|---|---|
| 20 s | 5 | 137 |
| 10 s | 14 | 264 |
| 5 s | 33 | 396 |
| 1 s | 82 | 510 |

| Tests that take at least | Count | Seconds (sum) |
|---|---|---|
| 5 s | 18 | 121 |
| 1 s | 71 | 218 |
| 0.1 s | 473 | 328 |

**Parallel nodes, one experiment.** `just test-isolation alone --jobs 4` runs every test module in its own fresh node, four nodes at a time. On the same machine it ran 325 modules and 14,463 test cases in 238 s of wall-clock with no failed module. The serial run above took 681 s.

**The nightly isolation job.** Over the last 14 Nightly runs, the `eunit-isolation` step (which also builds) failed 4 times in `alone` mode, 2 times in `reverse` and 3 times in `random`. It took 8.0 to 14.8 minutes in `alone` mode and 11.8 to 19.2 in `reverse`.

The 18 tests at 5 s or more are almost all tests of a timeout path. Each waits for a real 5 s, 6 s or 10 s timeout to expire.

Counts in the test code (`runtime/apps/*/test`): 71 `timer:sleep` calls, about 290 to 350 `receive ... after` waits depending on how they are counted, 347 raised EUnit timeouts (`{timeout, N, ...}`). The shared waiter `beamtalk_test_wait` is called 489 times.

### 2.3 BUnit

`just test-bunit` took 245 s for 10,896 tests in 551 files. The tests themselves ran in a 21 s window (their own times add up to 45 s; classes run concurrently). The other 224 s is compiling the 551 test files and starting the node. So BUnit is fast to run and slow to compile.

| Tests that take at least | Count | Seconds (sum) |
|---|---|---|
| 5 s | 3 | 16 |
| 1 s | 7 | 20 |
| 0.5 s | 16 | 25 |
| 0.1 s | 66 | 34 |

### 2.4 Local run, same machine

| Step | Seconds |
|---|---|
| `just build`, cold | 503 |
| `just test-rust` | 785 |
| `just test-bunit` | 245 |
| `just test-runtime` | 681 |
| `just test-isolation alone --jobs 4` (EUnit, one node per module, four at a time) | 239 |
| `cargo nextest archive` after the tests are built | 12 |

Size of what a build produces:

| Output | Size |
|---|---|
| `target/debug` | 8.4 GB |
| nextest archive of every test binary and the four binaries the integration tests run (`.tar.zst`) | 357 MB |
| `runtime/_build`, the stdlib `ebin` and `target/share`, gzip | 29 MB |

## 3. Failures only one OTP version caught

Window: 2026-09-12 to 2026-12-12. `ci.yml` on `main`, push events.

| | Count |
|---|---|
| Successful runs | 1,627 |
| Failed runs | 182 |
| Cancelled runs | 413 |
| Failed runs where a matrix job failed on every OTP leg | 9 |
| Failed runs where a matrix job failed on one leg and passed on the other | 28 |
| of those, the failed step was toolchain setup (infrastructure) | 5 |
| of those, the failed step was a test step | 23 |

The 23, each read from its job log and from the commit that fixed it:

| Verdict | Count |
|---|---|
| A defect that exists on one OTP version only | **0** |
| Flaky: a race or a timing assumption, in the test or in the runtime | 21 |
| Starved runner (three unrelated tests timed out in one run) | 1 |
| Unknown, probably flaky (passed on the next push with no fix) | 1 |

The failed leg was OTP 27 three times, OTP 28 thirteen times and OTP 29 seven times. Three tests failed on both legs in different runs, which accounts for 8 of the 23.

| Date | Commit | Job | Failed leg | Failing test | Cause | Fixed by |
|---|---|---|---|---|---|---|
| 12-11 | `c5cd27a` | test-runtime | 29 | `beamtalk_announcements_tests` dead-subscriber prune | Two ETS deletes in a racy order (runtime) | BT-6005 |
| 12-10 | `c6ed969` | test-runtime | 29 | `beamtalk_repl_eval_tests:early_return_announces_only_ran_assignments` | Test assumed an event order that was never guaranteed | BT-5995 |
| 12-10 | `3d173d4` | test-runtime | 29 | `beamtalk_workspace_install_job_tests` executor slot | Assert before the queue drained | BT-5978 |
| 12-10 | `a66472b` | test-runtime | 28 | same test | same | BT-5978 |
| 11-19 | `8868401` | test-runtime | 28 | `beamtalk_class_registry_tests` restart recovery | Restart race | BT-5056 |
| 11-19 | `b8e5985` | test-runtime | 29 | `beamtalk_supervisor_tests:start_honours_exit_signals_from_existing_links_test` | Exit-signal timing on a loaded runner | BT-5053 |
| 11-19 | `f9eed42` | test-runtime | 28 | three unrelated tests cancelled | EUnit timeouts, starved runner | none |
| 11-17 | `f0bb6f3` | test-runtime | 28 | `beamtalk_native_actor_announce_tests:stray_message_rehibernates` | Poll timeout | BT-5000 |
| 11-17 | `4449a55` | test-runtime | 28 | `beamtalk_native_actor_announce_tests:observer_hibernates_and_wakes` | Poll timeout | BT-5000 |
| 11-14 | `42a32a9` | test-runtime | 28 | `beamtalk_actor_redaction_tests:compiled_actor_get_status_redacts_test` | A random secret matched digits in a ref | BT-4855 |
| 11-12 | `00ec075` | test-runtime | 28 | `beamtalk_ws_log_handler_tests:subscriber_cleanup_on_death` | Cleanup race | BT-4750 |
| 11-12 | `e65e65c` | test-runtime | 29 | same test | same | BT-4750 |
| 11-12 | `2bd8ebb` | test-runtime | 29 | `beamtalk_trace_store_tests` concurrent alloc | Wrong assumption under concurrency | BT-4746 |
| 11-12 | `c3c653d` | test-runtime | 28 | `beamtalk_class_sup_tests` callback crash restart | Restart race | BT-4745 |
| 11-12 | `ddbff6e` | test-runtime | 28 | `beamtalk_object_class_tests` crash recovery restart | Restart race | BT-4748 |
| 11-12 | `54c212d` | test-runtime | 29 | `beamtalk_supervisor_tests:startChild_cached_kind_capped_test` | Waited on the wrong condition | BT-4741 |
| 10-27 | `f03267b` | test-runtime | 28 | `beamtalk_repl_loader_shape_recheck_tests` precheck | Race with an async worker | BT-4272, BT-3945 |
| 10-23 | `379b79d` | test-beam | 27 | `ClassSideFacadesTest testSystemNavigationImplementorsOfStatic` | A class removed mid-walk by a concurrent test (runtime) | BT-4095 |
| 10-22 | `267d05e` | test-beam | 27 | same test | same | BT-4095 |
| 10-21 | `864c289` | test-beam | 28 | same test | same | BT-4095 |
| 10-21 | `dc216bf` | test-beam | 28 | same test | same | BT-4095 |
| 10-14 | `6906081` | test-beam | 27 | `ProcessNavigationTest testDefaultIsProcessNavigation` | Class-process deadlock (runtime) | BT-3820 |
| 09-25 | `5c5b7f3` | test-beam | 28 | `InheritedInitializeTest testForgottenFieldErrorMentionsFieldName` | Not found; passed on the next push | none |

Limits of this count:

- Three of the 21 were real concurrency bugs in the runtime (BT-6005, BT-4095, BT-3820). None depends on the OTP version. A second leg is a second roll of the dice on scheduling, and that is what found them.
- The fix for BT-6005 says the race showed under "OTP 29 scheduling" and did not reproduce locally on OTP 28. That is a difference in timing, not in behaviour.
- The verdicts rest on the job logs and on commit titles and bodies. The checkout used was shallow, so most fix commits were read by title only.
- The run-list API returns at most 1,000 runs per query. The failed runs (182) are complete. No successful run in the window had more than one attempt among the 1,000 listed.
- Pull requests ran one OTP leg for most of the window, so they add nothing to this count.

## 4. What recent changes touch

The last 50 commits on `main` (the depth of the checkout used):

| Commit touches | Count |
|---|---|
| `crates/` at all | 32 |
| only `crates/` | 11 |
| `runtime/` source or tests, and no `crates/` or `stdlib/src` | 7 |
| `stdlib/test` | 19 |
| CI files (`.github`, `scripts`, `Justfile`) | 5 |

## 5. Slowest 50 tests per suite

### 5.1 Rust (nextest fast tier)

| # | Seconds | Binary | Test |
|---|---|---|---|
| 1 | 181.7 | `beamtalk-codegen` | `core_erlang::tests::generated_sources::the_construct_matrix_compiles_through_erlc` |
| 2 | 39.4 | `beamtalk-repl::main` | `repl_loop_body_return::repl_loop_body_returns_answer_like_a_method` |
| 3 | 39.3 | `beamtalk-cli::cli` | `cli_release::release_launcher_rpc_and_eval_pass_metacharacters_verbatim_test` |
| 4 | 32.7 | `beamtalk-cli::cli` | `cli_release::release_output_in_place_after_stop_test` |
| 5 | 31.3 | `beamtalk-codegen` | `core_erlang::tests::fresh_temp_namespace::hand_written_names_match_the_audit` |
| 6 | 26.0 | `beamtalk-cli::cli` | `cli_release::release_launcher_tls_distribution_opt_in_test` |
| 7 | 25.9 | `beamtalk-codegen` | `core_erlang::tests::field_assignment_value_position::parenthesised_non_last_statements_lower_like_bare_in_actors` |
| 8 | 24.5 | `beamtalk-cli::cli` | `cli_native_deps::native_git_dep_follows_beamtalk_lock` |
| 9 | 23.9 | `beamtalk-cli::cli` | `cli_release::release_upgrade_from_falls_back_to_on_the_fly_extraction_when_shapes_json_is_missing` |
| 10 | 23.6 | `beamtalk-cli::cli` | `cli_release::release_upgrade_from_accepts_a_tarball` |
| 11 | 22.7 | `beamtalk-cli::cli` | `cli_release::release_launcher_foreground_ping_eval_rpc_stop_lifecycle_test` |
| 12 | 22.6 | `beamtalk-cli::cli` | `cli_release::release_upgrade_from_the_output_being_replaced` |
| 13 | 22.3 | `beamtalk-cli::cli` | `cli_release::release_upgrade_from_reports_missing_migration_and_removed_class_verbatim` |
| 14 | 22.2 | `beamtalk-codegen` | `core_erlang::tests::actor_cell_mode::a_list_op_statement_in_a_class_or_value_method_compiles_in_every_position` |
| 15 | 21.6 | `beamtalk-cli::cli` | `cli_release::release_stages_native_modules_and_dependency_priv_test` |
| 16 | 21.6 | `beamtalk-cli::cli` | `cli_native_deps::changing_one_native_dep_keeps_others_pinned` |
| 17 | 19.4 | `beamtalk-cli::cli` | `cli_release::release_foreground_actor_program_exit_and_system_halt_test` |
| 18 | 19.1 | `beamtalk-cli::cli` | `cli_release::release_launcher_rpc_resolves_own_class_straight_after_ping_test` |
| 19 | 19.1 | `beamtalk-cli::cli` | `cli_release::release_launcher_eval_does_not_start_project_app_test` |
| 20 | 17.9 | `beamtalk-cli::cli` | `cli_native_deps::changed_hex_constraint_re_resolves_only_that_package` |
| 21 | 17.8 | `beamtalk-cli::cli` | `cli_release::release_builds_staged_tree_and_boot_artifacts` |
| 22 | 17.4 | `beamtalk-cli::cli` | `cli_native_deps::deps_update_moves_one_hex_package` |
| 23 | 17.2 | `beamtalk-cli::cli` | `cli_release::release_launcher_eval_adopts_program_exit_code_test` |
| 24 | 17.0 | `beamtalk-cli::cli` | `cli_release::release_tarball_unpacks_to_the_whole_startable_release_test` |
| 25 | 16.5 | `beamtalk-cli::cli` | `cli_logs::logs_after_create_background_see_startup_lines_under_parallel_load` |
| 26 | 16.1 | `beamtalk-repl::main` | `repl_loop_body_return::repl_root_and_arm_returns_answer_like_a_method` |
| 27 | 15.9 | `beamtalk-cli::cli` | `cli_release::release_default_build_has_erts_tarball_provenance_and_shapes_test` |
| 28 | 15.7 | `beamtalk-cli::cli` | `cli_release::release_launcher_version_verb_test` |
| 29 | 15.4 | `beamtalk-cli::cli` | `cli_release::release_strip_beams_removes_debug_info_but_keeps_meta_test` |
| 30 | 15.0 | `beamtalk-cli::cli` | `cli_release::release_writes_launcher_scripts_test` |
| 31 | 14.0 | `beamtalk-cli::cli` | `cli_release::release_launcher_foreground_boots_under_no_include_erts_test` |
| 32 | 11.0 | `beamtalk-cli::cli` | `cli_flags::test_shows_the_warning_by_default_and_no_warnings_suppresses_it` |
| 33 | 10.9 | `beamtalk-codegen` | `core_erlang::tests::field_assignment_value_position::parenthesised_non_last_statements_lower_exactly_like_their_bare_form` |
| 34 | 10.8 | `beamtalk-cli::cli` | `cli_native_deps::fresh_test_knows_native_dep_modules_but_warns_on_unknown` |
| 35 | 10.7 | `beamtalk-cli::cli` | `cli_build::build_check_and_lint_accept_declared_current_and_stdlib_package_qualifiers` |
| 36 | 10.5 | `beamtalk-cli::cli` | `cli_json_output::test_json_reports_per_test_results_and_summary` |
| 37 | 10.5 | `beamtalk-cli::cli` | `cli_run::run_script_mode_program_exit_and_system_halt_status` |
| 38 | 10.5 | `beamtalk-cli::bin/beamtalk` | `commands::release::launcher::tests::launcher_tests_ignore_a_deleted_process_cwd` |
| 39 | 10.3 | `beamtalk-cli::bin/beamtalk` | `commands::release::launcher::tests::launcher_sh_signal_kills_an_erl_that_ignores_term` |
| 40 | 10.2 | `beamtalk-cli::cli` | `cli_release::release_no_include_erts_skips_erts_and_still_boots_test` |
| 41 | 10.0 | `beamtalk-core` | `semantic_analysis::tests::local_threading::adr0131_statement_probe_pins` |
| 42 | 9.9 | `beamtalk-cli::cli` | `cli_native_deps::transitive_plaintext_native_git_dep_is_refused_before_fetch` |
| 43 | 9.6 | `beamtalk-cli::cli` | `cli_run::run_shows_frames_for_a_bare_erlang_reason_bt_4850` |
| 44 | 9.4 | `beamtalk-cli::cli` | `cli_native_deps::locked_hex_version_honoured_on_fresh_build` |
| 45 | 9.3 | `beamtalk-cli::cli` | `cli_release::release_launcher_refuses_out_of_range_otp_via_provenance_test` |
| 46 | 8.9 | `beamtalk-cli::cli` | `cli_test::test_raw_mfa_shows_raw_frames_bt_4821` |
| 47 | 8.9 | `beamtalk-cli::cli` | `cli_build::plain_rebuild_follows_stub_edits` |
| 48 | 8.9 | `beamtalk-cli::cli` | `cli_native_deps::native_dep_output_changed_after_build_is_rebuilt` |
| 49 | 8.9 | `beamtalk-cli::cli` | `cli_native_deps::legacy_hex_lock_without_outer_sha_is_accepted` |
| 50 | 8.8 | `beamtalk-cli::cli` | `cli_native_deps::transitive_native_git_dep_pinned_on_fresh_build` |

### 5.2 EUnit

Names of the form `-name/0-fun-N-` are cases of a generator function; the text in brackets is the case title.

| # | Seconds | Module | Test |
|---|---|---|---|
| 1 | 21.51 | `beamtalk_compiler_tests` | `stdlib_compiles_with_no_shadow_warnings (every stdlib module compiles with no BEAM shadow ` |
| 2 | 10.04 | `beamtalk_dist_failure_class_tests` | `-failure_class_test_/0-fun-3- (a silent node is timeout for every selector and path)` |
| 3 | 10.01 | `beamtalk_class_dispatch_tests` | `-class_send_spawn_slow_initialize_is_structured_timeout_test_/0-fun-3-` |
| 4 | 6.01 | `beamtalk_actor_tests` | `-safe_spawn_does_not_wait_for_initialize_continuation_test_/0-fun-5-` |
| 5 | 6.00 | `beamtalk_behaviour_intrinsics_tests` | `-class_remove_from_system_waits_for_busy_class_test_/0-fun-4-` |
| 6 | 6.00 | `beamtalk_actor_tests` | `-safe_spawn_named_does_not_wait_for_initialize_continuation_test_/0-fun-3-` |
| 7 | 5.50 | `beamtalk_repl_loader_changelog_entries_tests` | `append_waits_past_default_call_timeout` |
| 8 | 5.43 | `beamtalk_repl_eval_tests` | `trace_parity_binding_changed (trace parity: assignments announce BindingChanged like plain` |
| 9 | 5.28 | `beamtalk_dist_shape_skew_tests` | `-shape_skew_test_/0-fun-2- (a reload round that times out against the peer is retried)` |
| 10 | 5.06 | `beamtalk_actor_tests` | `-safe_spawn_monitored_failed_start_cleans_up_test_/0-fun-5- (initialize times out)` |
| 11 | 5.03 | `beamtalk_remove_supervised_tests` | `refuses_when_supervisor_cannot_be_queried` |
| 12 | 5.01 | `beamtalk_dist_failure_class_tests` | `-failure_class_test_/0-fun-0- (async kill and stop to a silent node do not block the sende` |
| 13 | 5.01 | `beamtalk_actor_tests` | `-safe_spawn_slow_initialize_times_out_and_kills_test_/0-fun-4-` |
| 14 | 5.00 | `beamtalk_repl_ops_session_api_tests` | `-attach_reports_ok_gone_and_timeout/1-fun-3- (attach answers ok, gone (stopped shell) and ` |
| 15 | 5.00 | `beamtalk_session_lifecycle_tests` | `-attach_to_busy_shell_answers_timeout_not_gone/1-fun-1- (BT-5129: a live shell that does n` |
| 16 | 5.00 | `beamtalk_session_join_tests` | `-close_against_a_busy_joined_shell_does_not_stop_it/1-fun-3- (a shell too busy to answer `` |
| 17 | 5.00 | `beamtalk_repl_ops_session_api_tests` | `-interrupt_of_a_wedged_session_is_a_structured_error/1-fun-1- (interrupt of a shell that d` |
| 18 | 5.00 | `beamtalk_compiler_server_tests` | `api_resolve_completion_type_timeout (resolve_completion_type/1 returns type_unknown on cal` |
| 19 | 4.25 | `beamtalk_repl_loader_tests` | `-loader_integration_test_/0-fun-57- (concurrent install_method writers on one class all la` |
| 20 | 3.88 | `beamtalk_trace_store_tests` | `-sweep_reclaims_dead_pid_rows_test_/0-fun-21-` |
| 21 | 3.71 | `beamtalk_trace_store_tests` | `-sweep_reclaims_dead_pid_rows_test_/0-fun-32-` |
| 22 | 3.53 | `beamtalk_repl_loader_tests` | `-loader_integration_test_/0-fun-58- (a caller killed before the source store cannot lose i` |
| 23 | 2.50 | `beamtalk_workspace_meta_tests` | `release_mode_no_disk_write_test` |
| 24 | 2.50 | `beamtalk_workspace_meta_tests` | `run_mode_no_disk_write_test` |
| 25 | 2.27 | `beamtalk_workspace_edit_interleaving_tests` | `-corpus_test_/0-fun-1- (seed 7)` |
| 26 | 2.27 | `beamtalk_repl_server_tests` | `-tcp_integration_test_/0-fun-39- (eval bigger than the pre-auth frame cap (BT-5780))` |
| 27 | 2.26 | `beamtalk_workspace_changelog_tests` | `rotation_edit_rotate_flush_sequence` |
| 28 | 2.16 | `beamtalk_workspace_changelog_tests` | `rotation_never_archives_unflushed_entries` |
| 29 | 2.15 | `beamtalk_workspace_edit_interleaving_tests` | `-corpus_test_/0-fun-1- (seed 1)` |
| 30 | 2.13 | `beamtalk_repl_loader_leaf_change_recheck_tests` | `-reloading_the_same_subclass_again_does_not_refire_test_/0-fun-1-` |
| 31 | 2.11 | `beamtalk_dist_shape_skew_tests` | `-shape_skew_test_/0-fun-21- (a shared class at matching versions, and a class not shared w` |
| 32 | 2.09 | `beamtalk_repl_loader_leaf_change_recheck_tests` | `-clean_leaf_change_recheck_does_not_announce_test_/0-fun-1-` |
| 33 | 2.07 | `beamtalk_dist_shape_skew_tests` | `-shape_skew_test_/0-fun-20- (reloading a class on one side while connected re-announces sk` |
| 34 | 2.07 | `beamtalk_workspace_edit_interleaving_tests` | `-corpus_test_/0-fun-1- (seed 3)` |
| 35 | 2.07 | `beamtalk_workspace_changelog_tests` | `rotation_archives_overflow` |
| 36 | 2.06 | `beamtalk_repl_alias_change_recheck_tests` | `-live_alias_redefinition_to_same_expansion_does_not_produce_findings_test_/0-fun-2-` |
| 37 | 2.05 | `beamtalk_git_tests` | `-run_git_in_timeout_logs_the_elapsed_time_test_/0-fun-6-` |
| 38 | 2.02 | `beamtalk_workspace_edit_executor_tests` | `-while_the_executor_restarts_an_edit_is_refused/1-fun-2-` |
| 39 | 2.01 | `beamtalk_dist_shape_skew_tests` | `-shape_skew_test_/0-fun-14- (matching versions announce no NodeVersionSkew)` |
| 40 | 2.00 | `beamtalk_workspace_meta_tests` | `debounce_coalesces_rapid_changes_test` |
| 41 | 2.00 | `beamtalk_exec_port_io_tests` | `kill_child_sleep_test` |
| 42 | 1.98 | `beamtalk_workspace_edit_interleaving_tests` | `-corpus_test_/0-fun-1- (seed 6)` |
| 43 | 1.97 | `beamtalk_trace_store_tests` | `-sweep_reclaims_dead_pid_rows_test_/0-fun-41- (rows a caller re-creates for a dead pid are` |
| 44 | 1.96 | `beamtalk_workspace_edit_interleaving_tests` | `-corpus_test_/0-fun-1- (seed 8)` |
| 45 | 1.90 | `beamtalk_workspace_edit_interleaving_tests` | `-corpus_test_/0-fun-1- (seed 5)` |
| 46 | 1.90 | `beamtalk_workspace_changelog_tests` | `archive_filenames_unique_within_same_second` |
| 47 | 1.88 | `beamtalk_trace_store_tests` | `-actor_churn_stays_flat_test_/0-fun-5-` |
| 48 | 1.83 | `beamtalk_repl_eval_tests` | `early_return_announces_only_ran_assignments (a taken ^ announces only the assignments that` |
| 49 | 1.76 | `beamtalk_trace_store_tests` | `-per_actor_stats_need_tracing_test_/0-fun-39- (class totals survive actor death; per-pid r` |
| 50 | 1.73 | `beamtalk_workspace_edit_interleaving_tests` | `-corpus_test_/0-fun-1- (seed 2)` |

Slowest 30 EUnit modules (tests plus fixtures):

| # | Seconds | Module |
|---|---|---|
| 1 | 35.8 | `beamtalk_hot_reload_tests` |
| 2 | 32.8 | `beamtalk_repl_loader_tests` |
| 3 | 25.0 | `beamtalk_actor_tests` |
| 4 | 22.0 | `beamtalk_compiler_tests` |
| 5 | 21.3 | `beamtalk_dist_shape_skew_tests` |
| 6 | 19.4 | `beamtalk_trace_store_tests` |
| 7 | 17.3 | `beamtalk_class_dispatch_tests` |
| 8 | 15.7 | `beamtalk_workspace_edit_interleaving_tests` |
| 9 | 15.1 | `beamtalk_dist_failure_class_tests` |
| 10 | 13.0 | `beamtalk_stdlib_tests` |
| 11 | 12.6 | `beamtalk_session_join_tests` |
| 12 | 12.6 | `beamtalk_repl_eval_tests` |
| 13 | 11.6 | `beamtalk_workspace_changelog_tests` |
| 14 | 10.1 | `beamtalk_repl_ops_session_api_tests` |
| 15 | 9.5 | `beamtalk_workspace_revert_tests` |
| 16 | 8.7 | `beamtalk_repl_loader_changelog_entries_tests` |
| 17 | 8.6 | `beamtalk_workspace_meta_tests` |
| 18 | 8.5 | `beamtalk_dist_global_scope_tests` |
| 19 | 8.3 | `beamtalk_compiler_port_tests` |
| 20 | 7.9 | `beamtalk_repl_server_tests` |
| 21 | 7.7 | `beamtalk_class_registry_tests` |
| 22 | 7.1 | `beamtalk_behaviour_intrinsics_tests` |
| 23 | 7.0 | `beamtalk_announcements_tests` |
| 24 | 6.8 | `beamtalk_node_monitor_tests` |
| 25 | 6.7 | `beamtalk_behaviour_intrinsics_rename_to_tests` |
| 26 | 6.6 | `beamtalk_session_primitives_tests` |
| 27 | 6.6 | `beamtalk_node_tests` |
| 28 | 5.5 | `beamtalk_compiler_server_tests` |
| 29 | 5.4 | `beamtalk_object_class_tests` |
| 30 | 5.2 | `beamtalk_remove_supervised_tests` |

### 5.3 BUnit

| # | Seconds | Class | Test |
|---|---|---|---|
| 1 | 6.00 | `ActorContinueWithTest` | `testSpawnReturnsBeforeSlowInitializeContinuation` |
| 2 | 5.20 | `TimeoutProxyTest` | `testProxyTimeoutExceedsDefaultFiveSeconds` |
| 3 | 5.00 | `SupervisedActorAwaitedStartTest` | `testChildInitializeCallingParentFailsStartNamingHangRule` |
| 4 | 1.00 | `TimerMessageTest` | `testDurationDelay` |
| 5 | 1.00 | `TimerMessageTest` | `testSelfReschedulingServer` |
| 6 | 1.00 | `TimerMessageTest` | `testOneShotDeliversToHandleInfo` |
| 7 | 1.00 | `ActorContinueWithTest` | `testSpawnDoesNotWaitForInitializeContinuation` |
| 8 | 0.60 | `TimerMessageTest` | `testRepeatingDeliversUntilCancelled` |
| 9 | 0.60 | `TimerMessageTest` | `testCancelBeforeFiringPreventsDelivery` |
| 10 | 0.50 | `TimeoutProxyTest` | `testWithTimeoutAcceptsDuration` |
| 11 | 0.50 | `TimerMessageTest` | `testCancelAfterFiringAnswersFalse` |
| 12 | 0.50 | `TimeoutProxyTest` | `testProxyTimesOutWithShortTimeout` |
| 13 | 0.50 | `TimeoutProxyTest` | `testSetTimeoutMsDurationBecomesTheTimeout` |
| 14 | 0.50 | `TimerMessageTest` | `testOneShotToPid` |
| 15 | 0.50 | `TimerMessageTest` | `testRepeatingDurationInterval` |
| 16 | 0.50 | `TimerMessageTest` | `testOneShotDeliversTupleMessage` |
| 17 | 0.50 | `WritingFoldDnuOverrideTest` | `testOnlyIntegerDefinesCountedLoopSelectors` |
| 18 | 0.40 | `ActorTimerSelfSendTest` | `testDeferredSelfCastFromMethod` |
| 19 | 0.32 | `ActorContinueWithTest` | `testRaisingInitializeContinuationCrashesActorAfterSpawn` |
| 20 | 0.30 | `ActorSpawnCallBackTest` | `testChildCallWhileParentStillInHandlerIsNotADeadlock` |
| 21 | 0.29 | `SystemNavigationFfiSitesTest` | `testArityQualifiedSpecDoesNotRaise` |
| 22 | 0.28 | `SystemNavigationFfiSitesTest` | `testWellFormedSpecDoesNotRaise` |
| 23 | 0.22 | `SupervisorStopWithinTest` | `testDynamicStopWithinDurationTimesOutLikeInteger` |
| 24 | 0.22 | `SupervisorStopWithinTest` | `testStopWithinDurationTimeoutKeepsShuttingDownInBackground` |
| 25 | 0.22 | `SupervisorStopWithinTest` | `testStopWithinTimeoutKeepsShuttingDownInBackground` |
| 26 | 0.22 | `SupervisorStopWithinTest` | `testStopWithinTimeoutChildExitsCleanly` |
| 27 | 0.22 | `SupervisorStopWithinTest` | `testDynamicStopWithinTimeoutKeepsShuttingDownInBackground` |
| 28 | 0.21 | `SupervisorStopWithinTest` | `testStopWithinOneMsTimesOut` |
| 29 | 0.21 | `SupervisorStopWithinTest` | `testDynamicStopWithinOneMsTimesOut` |
| 30 | 0.21 | `SupervisorStopWithinTest` | `testStopWithinZeroWaitTimesOut` |
| 31 | 0.21 | `ActorStopWithTest` | `testExternalStopWithOneMsTimeoutTimesOut` |
| 32 | 0.20 | `SupervisorStopWithinTest` | `testStopWithinNegativeDurationFailsLikeNegativeInteger` |
| 33 | 0.20 | `SupervisorStopWithinTest` | `testDynamicStopWithinAcceptsDuration` |
| 34 | 0.20 | `SupervisorStopWithinTest` | `testStopWithinGenerousWaitStopsCleanly` |
| 35 | 0.20 | `SupervisorStopWithinTest` | `testStopWithinInfinityStops` |
| 36 | 0.20 | `SupervisionShutdownTest` | `testDynamicChildWithinChildShutdownExitsCleanly` |
| 37 | 0.20 | `SupervisionShutdownTest` | `testChildWithinShutdownTimeoutExitsCleanly` |
| 38 | 0.20 | `SupervisionShutdownTest` | `testChildShutdownOverridesChildClassSpec` |
| 39 | 0.20 | `ActorTimerSelfSendTest` | `testTimerSelfCastUpdatesState` |
| 40 | 0.20 | `SupervisorStopWithinTest` | `testStopWithinDeadSupervisorGivesStaleHandle` |
| 41 | 0.20 | `SupervisorStopWithinTest` | `testStopWithinRejectsBadTimeout` |
| 42 | 0.20 | `SupervisorStopWithinTest` | `testStopWithinAcceptsDuration` |
| 43 | 0.20 | `SupervisorStopWithinTest` | `testDynamicStopWithinGenerousWaitStopsCleanly` |
| 44 | 0.17 | `NodeTest` | `testActorsOfFiltersByClass` |
| 45 | 0.17 | `TracingTest` | `testBottlenecksListsLiveActors` |
| 46 | 0.17 | `ArrayCanonicalTest` | `testLargeUpdateLoopCompletes` |
| 47 | 0.16 | `ActorTimerSelfSendTest` | `testMultipleTimerSelfCasts` |
| 48 | 0.16 | `ClassBuilderTest` | `testRemoveFromSystemInline` |
| 49 | 0.14 | `RemoveRuntimeClassMethodTest` | `testRemovingAFunPutTwiceRestoresTheCompiledMethod` |
| 50 | 0.14 | `NodeTest` | `testCurrentActorsIncludesSpawnedActor` |
