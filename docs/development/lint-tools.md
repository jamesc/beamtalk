# Lint and check tools

The scripts in `scripts/ci/` that fail a build when a repository rule is broken, with the language each is written in and the file that holds its exceptions. Allowlist formats differ on purpose (a count ratchet, a path list, a reason per line); read the header of the allowlist file before editing it. A stale entry fails every one of these checks that has an allowlist.

| Tool (`just` recipe) | Language | What it checks | Allowlist file |
|---|---|---|---|
| `lint-banned-patterns.sh` (`lint-banned-patterns`) | bash | Twenty-four known-bad code patterns that each have a shared replacement; one id per pattern | `banned-patterns-allowlist.txt` |
| `lint-test-hygiene.escript` (`lint-test-hygiene`) | Erlang | Erlang test hygiene over parsed forms: start-if-not-running blocks, `sys:replace_state` and runtime-table `ets` writes (a count ratchet), un-noted `timer:sleep` and `receive after` waits (the one sleep rule), `White-box:` reasons, and the runtime-owned table list | `test-hygiene-allowlist.txt`, `runtime-owned-ets-tables.txt` |
| `lint-eunit-timeouts.escript` (`lint-eunit-timeouts`) | Erlang | A raised EUnit timeout is listed with its reason | `eunit-timeout-allowlist.txt` |
| `lint-old-style-catch.escript` (`lint-old-style-catch`) | Erlang | No old-style `catch Expr` in runtime sources, tests, perf or benchmarks | none |
| `lint-dictionary-reads.escript` (`lint-dictionary-reads`) | Erlang | Runtime sources never read a process's whole dictionary (`process_info(Pid, dictionary)`), which copies a busy actor's state | none |
| `lint-binary-literal-encoding.escript` (`lint-binary-literal-encoding`) | Erlang | No non-ASCII inside an Erlang binary literal without `/utf8` | none |
| `lint-duplicate-erlang-modules.sh` (`lint-duplicate-erlang-modules`) | bash | Every Erlang module name under `runtime/apps/*/{src,test}` is unique | none |
| `lint-nlr-tuple-matches.sh` (`lint-nlr-tuple-matches`) | bash | The non-local-return tuple shape has one definition | none |
| `lint-removed-facade-names.sh` (`lint-removed-facade-names`) | bash | Names removed with ADR 0129 do not reappear | none |
| `lint-compiler-made-names.sh` (`lint-compiler-made-names`) | bash | User-facing output holds no compiler-made name | `compiler-made-names-allowlist.txt`, patterns in `compiler-made-name-patterns.txt` |
| `lint-workaround-comments.sh` (`lint-workaround-comments`) | bash | A workaround or limitation comment names a tracking issue | `workaround-comments-allowlist.txt` |
| `lint-coverage-skips.sh` (`lint-coverage-skips`) | bash | Every coverage `--skip` still matches a Rust function | none |
| `lint-unchecked-params.py` (`lint-unchecked-params`) | Python | Every `@unchecked(param)` in the stdlib is justified | none |
| `lint_retired_syntax.py` (`lint-retired-syntax`) | Python | Docs, doc comments and templates show no retired Beamtalk syntax | `retired-syntax-allowlist.txt` |
| `lint_duplicate_tests.py` (`lint-duplicate-tests`) | Python | No new group of tests with identical bodies | `duplicate-tests-allowlist.txt` |
| `check_adr_status.py` (`lint-docs-refs`) | Python | Each ADR's `## Status` word equals its row in `docs/ADR/README.md` | `adr-status-allowlist.txt` |
| `check_docs_refs.py` (`lint-docs-refs`) | Python | Every `just` recipe and repo path named in contributor docs exists | `docs-refs-allowlist.txt` |
| `check_env_docs.py` (`lint-env-docs`) | Python | Every environment variable the code reads is in `environment-variables.md` | none |
| `check-lint-parity.py` (`check-lint-parity`) | Python | A crate outside the Cargo workspace keeps the workspace lint levels | none |
| `check-pins.py` (`check-pins`) | Python | Downloaded build tools are pinned and repeated pins agree | none |
| `bt-ci` (`check-ci-recipes`, `test-ci-ok`, `test-workflow-paths`, `test-cache-keys`) | Python | Workflows, the CI table and the recipe list agree | `ci-recipes.toml`, `ci-table.toml` |
| `check_long_lines.py` (`lint-long-lines`) | Python | No line in the `.bt` files of `stdlib/` and `examples/` is too long | none |
| `ratchet.py` in `scripts/probes/stdlib_bad_args` (`lint-arg-ratchet`) | Python | The generated argument tests of the stdlib match its signatures | regenerate with `just gen-arg-ratchet` |
| `just_recipes.py` (`lint-path-test-modules`) | Python | An EUnit module whose name says it depends on paths or git has `-beamtalk_path_sensitive(true)`, or `(false)` with a reason | none |
| `check_generated.py` (`check-generated`) | Python | Generated files are up to date | regenerate with `just gen-generated` |
| `check_release_binaries.py` (`check-release-binaries`) | Python | No packaging file keeps its own list of the shipped binaries | none |
| `bt-ci` (`check-dependabot`) | Python | Dependabot covers the directories with action pins | none |
| `beamtalk lint` (`lint-beamtalk-stdlib`) | Rust | The stdlib and its tests pass Beamtalk's own lint | `@expect` in the file |

Python unit tests for these scripts run by discovery (`just test-ci-ok` runs every `scripts/ci/**/test_*.py`), so a new test file is picked up without a list to edit.
