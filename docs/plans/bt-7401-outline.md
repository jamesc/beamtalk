# BT-7401: where each rule of `AGENTS.md` and `docs/agents/expanded.md` goes

Outline for the owner to judge. No text has been moved yet. The proposed new file is [bt-7401-agents-md-proposal.md](bt-7401-agents-md-proposal.md).
Measured on `main` at d65cc790 (2026-12-30).

| File | Today | Proposed |
|---|---|---|
| `AGENTS.md` | 24,125 bytes, 100 lines | 10,245 bytes, 107 lines |
| `docs/agents/expanded.md` | 60,121 bytes, 825 lines | removed (question 1) |
| `docs/development/state-threading.md` | does not exist | about 24 KB, from `expanded.md` |
| `docs/development/issues.md` | does not exist | about 5 KB, from `expanded.md` |

How to read the tables:

- **stays**: in the new `AGENTS.md`, shorter where possible.
- **lint**: a tool reports it, so `AGENTS.md` only says to run the tool. I made each of these tools report an example of my own and read the message.
- **moves to X**: X does not say it yet, or not all of it.
- **is in X**: X says it already, so the copy goes.
- **out of date**: checked in the code; the check is in the table "Out of date".
- **?n**: I wasn't sure; see question n at the end.

Paths without a folder are in `docs/development/`.

## `AGENTS.md`

| # | Rule | Where it goes | Why |
|---|---|---|---|
| A1 | Verify Beamtalk syntax, three examples, then the guide | stays | No tool stops invented syntax before it is written. Now with the few mistakes from `expanded.md` that agents make most |
| A2 | No duplicate implementations; no "mirrors" comment without a test; Rust/Erlang boundary | stays; details are in `architecture-principles.md` § 6 and § 7, except for the Rust/Erlang boundary (E8) | No lint. Dozens of code comments name this rule, so the name stays |
| A3 | Codegen: only `Document`, typed leaves, `form` constructors | stays as two sentences; the list of leaves and constructors, `try_catch_doc` and `wrap_and_reraise_doc` move to `erlang-guidelines.md` § Core Erlang Generation | No lint for `format!()`. The section exists but doesn't mention the API |
| A4 | State-threading codegen: `ThreadedIr`, `verify()`, no new `debug_assert!`, a fix is general, `PIN-BUG` | stays as "read this first" and "a fix for one shape is not accepted"; the rest moves to `state-threading.md` | 1.4 KB that only matters for one part of codegen |
| A5 | OTP window: which suite runs on which OTP, when the full window runs | is in `testing-strategy.md` § The OTP window | Nobody needs it to write code |
| A6 | Never copy the BEAM suites' steps into a workflow | moves to `testing-strategy.md` § The OTP window | It says there is one definition, but not "never copy" |
| A7 | Model failures: replay, classify, never re-run until green | one sentence stays; the rest is in `testing-strategy.md` § When a model fails | No tool stops a re-run |
| A8 | Rust test over 120 s: split it, don't raise the limit | half a sentence stays; the rest is in `testing-strategy.md` § Test timeouts | The failure names the test, not what to do |
| A9 | EUnit test over 5 s needs an allowlist line | lint (`just lint-eunit-timeouts`) | The message gives the file, the format and the alternatives |
| A10 | Opt-in CI labels: which label when | one line per label stays; the rest is in `testing-strategy.md` § Opt-in CI checks | That section has the full table, but sends the reader back to `AGENTS.md`; that sentence changes |
| A11 | `ci:uat` also for `cli_ssh.rs` and `beamtalk_process::ssh_run`; run `just test-corpus`, and `just test-cli-slow` for `cli_release.rs` and `cli_ssh.rs`, locally in any case | moves to `testing-strategy.md` § Opt-in CI checks | Stands nowhere else |
| A12 | The merge queue is off, its parts are dormant | is in `testing-strategy.md` § Merge queue | |
| A13 | `core-diff`: trust of the base worktree, and the way by hand | is in `testing-strategy.md` § 7b | |
| A14 | Types with `::`, not `:` | lint (compiler error) | "Use `::` for type annotations, not `:`" |
| A15 | `^` only for early returns | stays, one line | The lint reports the extra `^` at the end. It doesn't explain what `^` does in a block |
| A16 | Banned patterns, 24 of them (4.6 KB) | lint (`just lint-banned-patterns`) | All 24 reported my example, each with file, line and replacement; table below |
| A17 | With `iolist_to_binary` or a bare `io_lib:format`, redact a term that may hold a value yourself | moves to `erlang-guidelines.md` and into the lint's message | The lint doesn't see these two spellings, and its message doesn't say so |
| A18 | Test hygiene: `ensure_server`, `sync/1`, `White-box:`, `sleep:`, `beamtalk_test_wait` | lint (`just lint-test-hygiene`) | Every form that I tried (seven) was reported, with the accepted one |
| A19 | Test a timeout path with a short timeout, `with_app_env/4` | is in `testing-strategy.md` (test hygiene) | |
| A20 | Structured errors, with the exception for internal helpers | stays, ?2 | No lint |
| A21 | No image mechanics | stays, shorter | No lint for new cases; the reasons are in `docs/beamtalk-principles.md` § 4 |
| A22 | ... the existing `WorkspaceInterface` and `TranscriptStream` will be removed | out of date | Done; a lint keeps the names out |
| A23 | DNU: an unknown message raises `does_not_understand`; ask `respondsTo:` first | is in the language guide (`docs/guide-messages.md`) and in `erlang-guidelines.md` (error kinds) | Describes the language, asks nothing of the agent |
| A24 | Blocks into class methods run in the caller; keep resources in an Actor | stays, shorter; the rest is in `docs/guide-actors.md` and `docs/guide-classes-and-values.md` | The lint reports a constructor that makes an ETS table, but not an ordinary class method that does |
| A25 | Erlang logging: macros, `domain` metadata | stays, one line; the rest is in `erlang-guidelines.md` § Logging with OTP Logger | No lint for `io:format` |
| A26 | License headers | stays | No lint |
| A27 | Test assertions: `// =>` or `self assert:equals:` | stays, shorter | Both wrong forms are reported, but one has to know it to write the test |
| A28 | Doc examples: which pages, display form, markers, budget file | is in `testing-strategy.md` § Documentation Examples; the budget check reports the rest | A missing reason and a marker too many both fail, with the file and what to do |
| A29 | Stdlib `///` examples: the same | is in `testing-strategy.md` § Stdlib `///` Examples | |
| A30 | Correct an example, don't mark or weaken it | stays | No tool sees a weakened example. `testing-strategy.md` has only half of it |
| A31 | Temp paths | stays | No lint |
| A32 | Generated files | stays | The hook that blocks the edit works in Claude Code only |
| A33 | REPL output: ask first | stays | No lint can know what is intended |
| A34 | Surface parity | stays | `check-surface-drift` sees a missing row, not a different output |
| A35 | CI commands: the list | stays, 13 lines | |
| A36 | ... comments on `build-plain`, artifacts, `pack-build`, `run-*` recipes, shards, one node, integration jobs (about 3 KB) | is in `testing-strategy.md` §§ Build once, The build job, CI Pipeline | Only for work on CI |
| A37 | You may run `just`, `cargo`, `rustc`, `rustfmt`, `git` without asking | stays | |
| A38 | Test organization table | stays, with a line for Erlang tests | |
| A39 | DDD contexts, four names | is in `docs/beamtalk-ddd-model.md`, ?3 | |
| A40 | Dependencies point down only | stays, one sentence; the rest is in `architecture-principles.md` § 1 | Cargo refuses a cycle, with a message that doesn't give the rule |
| A41 | No panic on user input; `(Result, Vec<Diagnostic>)`; reason for a dependency | stays | No lint |
| A42 | Versioning | stays, one line | |
| A43 | Changelog in the description of the pull request | stays; who does edit the file is in `releasing.md` | Factory workers read the format here |
| A44 | Issues: prefix, four labels, content | the prefix stays; the rest moves to `issues.md` | |
| A45 | Scope: correct here or file an issue | stays, ?5 | |
| A46 | Key references | stays, sorted by kind of task | |

### The 24 banned patterns

I put one example of each into a real file and ran the lint: 24 of 24 were reported and the run failed. "Message is enough" means that it says all that the paragraph in `AGENTS.md` says.

| Pattern in the lint | Message is enough |
|---|---|
| `send-literal`, `send-form-call`, `raw-op-json`, `catch-error-map`, `unique-integer`, `build-literal`, `putenv-home`, `boot-compiler`, `self-name`, `chain-any`, `module-new-call`, `try-stop`, `sentinel-key-literal`, `raw-home-env`, `env-read-in-commands`, `bare-erl-command`, `str-type-param`, `text-test-on-type-name`, `latin1-format`, `latin1-format-rust`, `bytes-of-chars`, `author-pdict-read` | yes |
| `bare-git-command` | yes; `AGENTS.md` doesn't mention this one |
| `raw-term-text` | no, see A17 |

`lint-tools.md` says "Nineteen" patterns; part 2 corrects that.

## `docs/agents/expanded.md`

| # | Section or rule | Where it goes | Why |
|---|---|---|---|
| E1 | Repository information, `gh` examples | owner and name are in `AGENTS.md`; the rest goes | |
| E2 | Project overview, "interactive first", Smalltalk-like | is in `docs/beamtalk-principles.md` and `docs/beamtalk-syntax-rationale.md` | |
| E3 | Table of invented syntax, 8 rows | five go into A1, corrected; the others are reported by the compiler or out of date | The row for `Point new:` shows a wrong map key itself |
| E4 | Test file rules, the example that is skipped | the rule stays as A27; the example of a line that never runs moves to `testing-strategy.md` § 4 | That document doesn't say that an expression without `// =>` isn't run. `just test-stdlib` does fail and name the line |
| E5 | Where to verify syntax; the parser tests as a source | A1; the parser tests move to `common-tasks.md` | |
| E6 | Pattern lookup, with `grep` lines | moves to `common-tasks.md`, shorter | |
| E7 | Duplication: search first, shared leaf module, "keep in sync" comments, what to do with a test that compares two copies | is in `architecture-principles.md` § 6 and § 7 | |
| E8 | Rust/Erlang boundary: what drifts, the existing fixtures | moves to `architecture-principles.md` § 6 | § 7 covers tests across the boundary, but not the rule "shared fixture or generated code" |
| E9 | DDD: use the domain's terms | is in `docs/beamtalk-ddd-model.md` | |
| E10 | DDD: header in each new module | is in `erlang-guidelines.md`; the Rust form moves to `rust-guidelines.md`, ?3 | |
| E11 | EEP-59 documentation attributes | is in `erlang-guidelines.md` | |
| E12 | Architecture principles, "never" and "always" lists | is in `architecture-principles.md` §§ 1 to 5 | The rules that matter each day are A40 and A41 |
| E13 | Structured errors: record, helpers, kinds, Core Erlang form, benefits | is in `erlang-guidelines.md`; the rule stays as A20 | |
| E14 | Logging in Erlang | is in `erlang-guidelines.md` | |
| E15 | Logging in Rust: `tracing` for diagnostics, `RUST_LOG` | moves to `rust-guidelines.md` | Stands in no other guideline |
| E16 | ... `println!` for users | out of date | Now `beamtalk_process::console` |
| E17 | A feature is done when it works in the REPL; checklist | moves to `common-tasks.md` § Example-Driven Development | |
| E18 | Scope: correct here or file an issue | A45, ?5 | |
| E19 | Scope: warning signs, more than 10 files | goes, ?6 | 6 of the last 15 merged pull requests have more |
| E20 | Debugging: pointer to the guide | in the table of A46 | |
| E21 | Stuck for 30 minutes: stop and ask | stays, ?6 | |
| E22 | Issue number in commits and titles | stays, one line | |
| E23 | States of an issue | moves to `issues.md` | |
| E24 | Labels: agent state, item area, type, size | moves to `issues.md` | The factory's triager reads this list. `lsp` and `deferred` are missing and get added |
| E25 | Epics | moves to `issues.md`, ?4 | |
| E26 | What an agent-ready issue contains, with an example | moves to `issues.md`, the example shorter | |
| E27 | Blocking relationships: always set them | moves to `issues.md` | |
| E28 | ... the GraphQL text for it | goes | The Linear tools do it with `blocks` and `blockedBy` |
| E29 | ADRs: when, name, format | is in `docs/ADR/README.md` and `docs/ADR/TEMPLATE.md` | |
| E30 | Agent skills: list, "not stored in the repository" | out of date | |
| E31 | Repository structure | goes; `CONTRIBUTING.md` has one | Old numbers |
| E32 | Dependency direction of the OTP applications | out of date | Wrong way round |
| E33 | Test organization, six layers | is in `testing-strategy.md` §§ 4 to 8 | |
| E34 | Table: which test where | out of date | Contradicts A38 and `testing-strategy.md` |
| E35 | Test fixtures | is in `testing-strategy.md` § Test Fixtures | |
| E36 | Development guidelines, table | in the table of A46 | |
| E37 | CI commands | A35 | |
| E38 | License headers | A26; also in `rust-guidelines.md` | |
| E39 | Beamtalk style: `^`, new lines, `//` | A1 and A15 | |
| E40 | Blocks into class methods | is in `docs/guide-actors.md` and `docs/guide-classes-and-values.md`; the rule stays as A24 | |
| E41 | Codegen: only the Document API; convert old string code that you meet | A3; "convert" moves with it to `erlang-guidelines.md` | |
| E42 | State threading: overview | moves to `state-threading.md` | |
| E43 | ... the typed value carrier (`ThreadedCarrier`, `CarrierRef`, table of readers) | moves to `state-threading.md` | Stands nowhere else |
| E44 | ... outer locals as a family, 15 KB | moves to `state-threading.md`, less two old facts | Stands nowhere else as a whole |
| E45 | ... the class-method threaded entry, "removed" | goes; is in ADR 0133 | Only describes deleted code |
| E46 | ... "a fix is general or it is not a fix", six points | moves to `state-threading.md`, unchanged and at the top | What a reviewer checks; ADRs 0130 to 0133, 0153 and 0156 refer to it |
| E47 | Clippy: never suppress without a reason | moves to `rust-guidelines.md` | It shows `#[expect]` with a reason, but doesn't demand the reason |
| E48 | ... fewer than 30 suppressions | out of date | 453 today |
| E49 | File conventions (extensions) | goes | |
| E50 | Resources, links | the project's own are in A46; the outside links move to `rust-guidelines.md` and `erlang-guidelines.md` where they are missing | |

## Out of date, and how I checked it

| Text | In the code |
|---|---|
| A22: the singletons "will be removed as ADR 0129 is implemented" | ADR 0129 is implemented since 2026-09-30, and `scripts/ci/lint-removed-facade-names.sh` keeps the names at zero. `AGENTS.md` can then leave that lint's list of exceptions |
| E3: `Point new: #{x => 3}` | The compiler refuses it: "did you mean '#x'?" |
| E3: `:load` in the REPL | Not in the REPL's command list (`crates/beamtalk-cli/src/commands/repl/commands.rs`); it is `Workspace load:` |
| E3: `@primitive` only with a quoted selector | `stdlib/src` has 288 without and 44 with one |
| E16: `println!` | `beamtalk-cli` and `beamtalk-process` warn on it |
| E30: skills | They are a clone of `jamesc/skills` in `.claude`; the list lacks six |
| E31, E33: "12 files", one runtime fixture | 13, and dozens |
| E32: runtime depends on stdlib | `beamtalk_stdlib.app.src` depends on `beamtalk_runtime`, not the reverse |
| E34: collections and actors in `stdlib/bootstrap-test` | `AGENTS.md` and `testing-strategy.md` say `stdlib/test` |
| E44: `ThreadingPlan::condition_rebind_frame` | No longer in the code. The other names, about 330, are |
| E44: a binding written in a REPL condition "is not carried yet (BT-4015)" | BT-4015 is done, in `while_loops.rs` |
| E48: under 30 suppressions | 453; 422 have a reason beside them |

## What else part 2 has to change

- **References to `expanded.md`:** ADRs 0130, 0131, 0132, 0133, 0153 and 0156, `docs/beamtalk-agent-native-development.md`, `actor-state-cell.md`, `architecture-principles.md` (three links to sections), `factory/workers/triager/worker.md`, `scripts/ci/check_docs_refs.py`, a comment in the `Justfile`, and outside this repository `skills/review-code/SKILL.md` in `jamesc/skills`.
- **References to rules of `AGENTS.md` by name:** code comments, ADRs 0153 and 0159, the factory's workers and the skills name "Essential Rules", "No duplicate implementations", "Structured errors", "Blocks into class methods", "REPL output", "Generated files", "Versioning & releases", "Cross-platform temp paths", "Opt-in CI labels" and "CI Commands". The proposal keeps all ten.
- **References that are wrong today:** `.github/copilot-instructions.md` and the skill `create-issue` name sections of `AGENTS.md` that don't exist.
- **Wrong elsewhere:** `CONTRIBUTING.md` says that `main` merges through a merge queue. `docs/development/README.md` has a third copy of the principles; it also has to list the two new documents.
- `just lint-docs-refs` on the proposal reports only the two documents that don't exist yet.

## Questions

1. **Remove `expanded.md`, or keep a page of about 1 KB that says where each section went?** I would remove it and correct the references. A kept page is safer for links from old issues and pull requests.
2. **Bare `{ok, V} | {error, R}` in internal helpers:** `AGENTS.md` allows it, `erlang-guidelines.md` says "NO bare tuple errors EVER!". I kept `AGENTS.md` and would correct the other.
3. **DDD header:** is it still wanted in every new module, and with which names? `expanded.md` has four, `erlang-guidelines.md` seven, and the code uses more. In `beamtalk-core` 369 of 536 Rust files have no header.
4. **Epic:** from five issues (`expanded.md`) or for any set of several issues (skill `create-issue`)?
5. **Unrelated findings:** file an issue (`AGENTS.md`), or correct them in the same pull request unless they are large or need a decision (the skills)? I kept `AGENTS.md`.
6. **"More than 10 files is a warning sign" and "stuck for 30 minutes: ask":** I dropped the first and kept the second. Right?
7. **May part 2 also change `jamesc/skills`,** where two skills name sections that move or don't exist?
