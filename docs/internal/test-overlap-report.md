# Tests that cover the same behaviour at more than one layer

Research report for BT-6068. Measured on `main` at `7412750`, 2026-12-12, on a
4-core Linux container with OTP 28 and a debug build.

The tool was `scripts/test-overlap/` (removed in BT-6342; the last commit that
held it is `d76e321`; checking that out and running `just test-overlap all` regenerates the numbers below, and "What was run" says how they were produced).
Its full output for this run, with every table quoted here and a sample of 40
named pairs, is in
[`test-overlap-report-generated.md`](test-overlap-report-generated.md).

## Summary

**Recommendation: drop it as a way to save test time, and do not add it to
nightly.** Keep the script in the tree for on-demand audits of one module.

* The overlap is real. In the `List` and `Dictionary` primitives, 131 of the
  150 mutants that any test kills are killed by both EUnit and BUnit (87%).
* Removing it would save almost nothing. The tests that the mutation check
  confirms as redundant on the slice cost 1.8 s (EUnit) and 0.7 s (BUnit) of
  test-body time. Extrapolated to both suites the ceiling is under one runner
  minute out of about 93 per PR run.
* Test count is not what costs time. All 10,896 BUnit test bodies run in 41 s
  serially; most of the rest of the BUnit step is compiling 551 files. Half of
  the EUnit time is in 16 of 327 modules, and none of those is one of the
  slice's test modules.
* Most candidates are not removable. 79% of the BUnit tests that execute the
  slice's Erlang lines are tests of something else (actors, state threading,
  JSON) that happen to send `at:` or `detect:ifNone:`.
* A "new test adds no coverage" flag would fire on nearly every new test: 670
  of the 676 BUnit tests that touch the slice lines add no line that EUnit
  does not already reach.

What is worth keeping is the layer rules below, and four things the run turned
up on the way (see [Side findings](#side-findings)).

## What was measured

The slice, as the issue suggests:

| Part | Modules | Size |
|------|---------|------|
| `List` primitives | `beamtalk_list` (Erlang), `bt@stdlib@list` (compiled class) | 102 executable lines, 46 methods |
| `Dictionary` primitives | `beamtalk_map` (Erlang), `bt@stdlib@dictionary` (compiled class) | 30 executable lines, 21 methods |
| One REPL op | `beamtalk_repl_ops_actors`, the handler of `actors`, `inspect`, `kill`, `interrupt` | 52 executable lines |

Layers:

| Layer | Granularity | How |
|-------|-------------|-----|
| EUnit (`runtime/apps/*/test`) | per test function or generator | driver, `cover` on the slice modules |
| BUnit (`stdlib/test`) | per test method | driver, `cover` on the slice modules |
| bootstrap `.btscript` (`stdlib/bootstrap-test`) | whole suite | existing `STDLIB_COVER` hook |
| REPL-protocol (`tests/repl-protocol`) | whole suite | existing `E2E_COVER` hook |
| Rust tests, parity, MCP, learning guide, UAT | not measured | see [What was run and what was inferred](#what-was-run-and-what-was-inferred) |

A test's **footprint** is the set of slice lines it executes plus the set of
slice methods it calls. The compiled class modules have no abstract code, so
`cover` cannot instrument them; the driver counts calls per method function
with `call_count` tracing instead.

Sizes of the two per-test layers, as measured:

| | EUnit | BUnit |
|---|---|---|
| Files | 327 test modules | 551 files, 550 classes |
| Tests | 8,075 functions and generators (14,354 tests as EUnit counts them) | 10,896 |
| Suite wall time, uninstrumented, local | 609 s + 17 s (two `rebar3 eunit` passes) | 244 to 270 s (`beamtalk test`) |
| Time inside test bodies, serial | 555 s | 41 s |
| Tests that touch the slice | 246 in 27 modules | 1,538 in 219 files |
| Tests that execute slice lines | 198 | 676 in 99 files |

## Results by method

### Method 2: lines by layer

| Module | Executable lines | EUnit | BUnit | Both | EUnit only | BUnit only | Neither |
|--------|------------------|-------|-------|------|------------|------------|---------|
| `beamtalk_list` | 102 | 100 | 79 | 78 | 22 | 1 | 1 |
| `beamtalk_map` | 30 | 30 | 29 | 29 | 1 | 0 | 0 |
| `beamtalk_repl_ops_actors` | 52 | 40 | 0 | 0 | 40 | 0 | 12 |

For the primitives, 107 of 132 lines (81%) are reached by both layers. The 23
lines only EUnit reaches are mostly clauses that reject a bad argument (see
method 4).

The REPL handler is reached by one measured layer only. The REPL-protocol
suite ran with the handler instrumented and executed none of its 52 lines.

The two suite-level hooks cannot answer the question for the primitives:
`STDLIB_COVER` and `E2E_COVER` cover-compile the runtime and workspace apps
but not `beamtalk_stdlib`, where `beamtalk_list` and `beamtalk_map` live. Only
the EUnit and BUnit passes of `coverage.yml` instrument them.

Cost: nothing beyond what nightly coverage already runs, once the per-suite
`.coverdata` files are read separately instead of merged. Value: it shows
where overlap is, not which tests are redundant.

### Method 3: selector map

Measured map (tests that call the method function in the compiled class):

* 66 selectors in the two classes. 34 are called from both layers, 21 from
  BUnit only, none from EUnit only, 11 from neither.
* 38 of the 55 EUnit callers are in two modules:
  `beamtalk_list_dispatch_tests`, whose 20 tests call
  `'bt@stdlib@list':dispatch/3` directly, and `beamtalk_map_tests` (18).
* The heavy selectors are called from hundreds of BUnit tests each:
  `Dictionary>>at:` 305 tests in 62 files, `List>>includes:` 278 in 64,
  `List>>size` 205 in 79, `Dictionary>>at:put:` 200 in 38.
* The 11 selectors called from neither layer are `++`, `allSatisfy:`,
  `anySatisfy:`, `count:`, `detect:`, `dropWhile:`, `flatMap:`, `groupBy:`,
  `partition:`, `sort:` and `takeWhile:` on `List`. The compiler inlines these
  sends at the call site (`count:` on a list becomes `lists:filter/2` plus
  `length/1` behind an `is_list` guard), so the method in the class module
  runs only for a dynamic send, and no test in either layer makes one.

Static map (the selector's name appears in the BUnit test method's text),
compared with the measured one over (test, selector) pairs:

| | Pairs |
|---|---|
| Static and measured | 792 |
| Static only: the name is sent, but not to a `List` or `Dictionary` | 2,382 |
| Measured only: reached through a helper, a fixture or the runtime | 1,512 |

Precision 25%, recall 34%. The static map is cheap and wrong three times out
of four, because `at:`, `size` and `do:` are sent to many classes. The
measured map costs one 2-minute BUnit run and is exact, but "calls the
selector" still is not "tests the selector": most callers are incidental.

### Method 1: footprint containment

A candidate pair is (a, b) in different layers where the slice lines of a are
a subset of the slice lines of b.

| Layer of a | Tests with slice lines | Inside one test of the other layer | Identical to one | Inside the other layer as a whole |
|------------|------------------------|------------------------------------|------------------|-----------------------------------|
| EUnit | 198 | 145 (73%) | 113 | 151 (76%) |
| BUnit | 676 | 555 (82%) | 475 | 670 (99%) |

That is 6,923 ordered pairs. With methods added to the footprint there are
12,613.

Containment is nearly universal because a primitive call executes two to five
lines, and those same lines are executed by every other caller. Containment
alone has no power to separate a redundant test from an incidental one.

Cost: about 2 minutes for BUnit and about 11 minutes for EUnit, one serial run
each, with only the slice modules instrumented.

### Method 4: mutation check

The driver makes one small change at a time and re-runs every test that
executes the changed function:

* in the Erlang modules: a relational or arithmetic operator swapped, an
  integer literal incremented, `true`/`false` flipped, or a clause body
  replaced by the atom `'$mutant'`;
* in the compiled class modules: one method body replaced by `'$mutant'`.

283 mutants: 125 in `beamtalk_list`, 34 in `beamtalk_map`, 57 in
`beamtalk_repl_ops_actors`, 46 and 21 in the two class modules.

**By layer, Erlang primitives:**

| Module | Mutants | Killed by both | EUnit only | BUnit only | Survive both |
|--------|---------|----------------|------------|------------|--------------|
| `beamtalk_list` | 125 | 100 | 12 | 4 | 9 |
| `beamtalk_map` | 34 | 31 | 3 | 0 | 0 |

Of the 150 mutants some test kills, 131 (87%) are killed by both layers.

The 15 that only EUnit kills are all in clauses that reject a bad argument: a
non-integer index in `at/2` and `from_to/3`, a non-block argument in `detect`,
`detect_if_none`, `do`, `reject`, `group_by`, `partition`, a non-list in
`zip`, and the threading fallback in `beamtalk_map:pairs_for_threading/2`.
BUnit tests execute these functions but never with a wrong-typed argument.

The 4 that only BUnit kills are a boundary in `from_to/3` (line 277) and
`reverse_group_values/1`, which only `groupBy:` from Beamtalk reaches.

The 9 that survive both layers are not overlap. Reading the code afterwards,
4 are missing assertions (the empty range that starts at 1 in `from_to/3`,
and the hint text from `describe_value/1`), 1 is a `catch` clause in `at/2`
that looks unreachable, and 4 are equivalent mutants that an earlier clause
makes unobservable (`from_to/3` lines 287 and 300, `strict_member_sorted/2`).

**By layer, compiled classes and the REPL handler:**

| Module | Mutants | Killed by both | EUnit only | BUnit only | Survive | Not reached |
|--------|---------|----------------|------------|------------|---------|-------------|
| `bt@stdlib@list` | 46 | 19 | 0 | 16 | 0 | 11 |
| `bt@stdlib@dictionary` | 21 | 14 | 0 | 7 | 0 | 0 |
| `beamtalk_repl_ops_actors` | 57 | 0 | 50 | 0 | 2 | 5 |

Breaking a method in the class module is detected by EUnit for 33 of the 67
methods, and BUnit detects every one of those 33 as well. BUnit detects 23
more. The 11 not reached are the inlined selectors from method 3.

The REPL handler is the opposite case: EUnit kills 50 of 57, BUnit cannot
reach it, and there is nothing to deduplicate.

**By pair.** The 6,923 line-containment pairs, checked against the mutants in
functions both tests execute:

| Layer of a | Pairs | Confirmed | a kills a mutant b misses | a kills none |
|------------|-------|-----------|---------------------------|--------------|
| EUnit | 4,056 | 3,007 | 1,048 | 1 |
| BUnit | 2,867 | 2,071 | 732 | 64 |

5,078 of 6,923 pairs (73%) survive the check: every mutant a kills, b kills
too. That is far more than the 20 pairs the issue asks for; the generated
report lists 40 of them by name.

**By test.** A test is redundant on the slice when at least one partner
confirms it:

| Layer of a | Tests in some pair | Confirmed by some b | Kill nothing | Not confirmed | Body time of the confirmed tests |
|------------|--------------------|---------------------|--------------|---------------|----------------------------------|
| EUnit | 145 | 141 | 1 | 3 | 1.8 s |
| BUnit | 555 | 520 | 32 | 3 | 0.7 s |

Twelve confirmed pairs, to show what they look like:

| a | b | Shared mutants | a kills | b kills |
|---|---|----------------|---------|---------|
| EUnit `beamtalk_list_tests:at_empty_list_test` | BUnit `EmptyCollectionAccessTest>>testListAtMessageNamesTheCondition` | 11 | 3 | 3 |
| EUnit `beamtalk_list_tests:at_zero_index_test` | BUnit `EmptyCollectionAccessTest>>testEmptyListAtZeroRaisesIndexOutOfBounds` | 11 | 3 | 3 |
| EUnit `beamtalk_list_tests:detect_not_found_test` | BUnit `CollectionDetectParityTest>>testListDetectNoMatchRaisesNotFound` | 10 | 7 | 7 |
| EUnit `beamtalk_list_tests:detect_if_none_not_found_block_test` | BUnit `ActorSelfSendPositionMatrixTest>>testDetectIfNoneSelfSend` | 12 | 8 | 8 |
| EUnit `beamtalk_array_tests:slice_from_list_test` | BUnit `ArrayTest>>testTakeAndDrop` | 13 | 10 | 11 |
| EUnit `beamtalk_list_tests:at_first_test` | BUnit `ActorConditionalMutationsTest>>testSelfSendAsBinaryOpArgumentInBoundsThreadsMutation` | 10 | 4 | 4 |
| EUnit `beamtalk_list_dispatch_tests:dispatch_at_test` | BUnit `ActorClosureCellTest>>testBlockLiteralCapturesAfterSiblingWriteInClosure` | 11 | 2 | 2 |
| BUnit `ActorSelfSendPositionMatrixTest>>testSortBlockSelfSend` | EUnit `beamtalk_list_tests:sort_with_ascending_test` | 4 | 3 | 3 |
| BUnit `ActorNonLocalReturnTest>>testNonLocalReturnInActorBlocks` | EUnit `beamtalk_map_tests:dictionary_at_if_absent_test` | 5 | 5 | 5 |
| BUnit `ActorSelfSendPositionMatrixTest>>testRaisingOperandBeforeSelfSendOutOfRange` | EUnit `beamtalk_list_tests:at_out_of_bounds_test` | 11 | 3 | 3 |
| BUnit `ActorSpawnMonitoredTest>>testFastNormalExitsAlwaysReportNormalNeverNoproc` | EUnit `beamtalk_list_tests:unique_removes_strict_duplicates_test` | 14 | 14 | 14 |
| BUnit `ActorSelfSendHomTest>>testBlockWithInnerLoopLocal` | EUnit `beamtalk_class_direct_constructor_tests:explicit_class_new1_test_` | 14 | 5 | 10 |

The first three are what the issue had in mind: an EUnit test of the Erlang
function and a BUnit test of the same edge case. The rest show the limit of
the method. `ActorClosureCellTest` is a test of closure capture in actors. It
is "redundant on the slice" because it sends `at:` once, and it is in no
sense a duplicate of `dispatch_at_test`.

Of the 676 BUnit tests that execute the slice's Erlang lines, 141 are in files
named for collections. The other 535 (79%) are in files such as
`mutation_matrix_test.bt`, `adr0131lookup_test.bt` and `json_mapping_test.bt`.

**Smallest test set.** A greedy set cover over the kill matrix:

| Scope | Mutants killed | Tests that kill any | Tests needed | Body time of all killers | Body time of the needed tests |
|-------|----------------|---------------------|--------------|--------------------------|-------------------------------|
| EUnit and BUnit | 256 | 1,713 | 54 (30 EUnit, 24 BUnit) | 45 s | 5.1 s |
| EUnit alone | 229 | 242 | 77 | 33 s | 6.7 s |
| BUnit alone | 191 | 1,471 | 38 | 12 s | 0.02 s |

54 tests detect everything that 1,713 detect. This is the strongest statement
of the overlap, and also of how little it costs: the other 1,659 tests take
40 s in total, and most of that is integration tests that are there for
other reasons.

Cost: the BUnit mutation run takes 2 minutes. The EUnit run takes 19 minutes,
almost all of it on the 57 REPL-handler mutants, because each one re-runs
integration tests that take 8 to 14 s.

### Method 5: Rust tests with `cargo llvm-cov`

Assessed only, as asked. A sample on `beamtalk-codegen` (2,484 tests, 70 MB
instrumented test binary, 158 s to build instrumented):

| Per test, mean of 27 sampled tests | |
|---|---|
| Run with its own `LLVM_PROFILE_FILE` | 146 ms |
| `llvm-profdata merge -sparse` | 76 ms |
| `llvm-cov export -format=lcov` | 423 ms |
| `.profraw` size | 2.7 MB |
| `.profdata` size | 0.2 MB |
| lcov export size | 4.9 MB |

About 0.65 CPU-seconds per test, so about 2.5 CPU-hours for 14,000 tests and
about 40 minutes on four cores, if each profile is reduced to a set of
functions and then deleted. Keeping raw profiles would need about 38 GB.

So per-test output is practical as a weekly job and not practical per PR. Per
test binary it is free, since that is what `coverage.yml` already produces.
It needs a small harness that runs each test with `--exact` and its own
profile file; `cargo llvm-cov` and nextest do not do that on their own. I did
not build it.

It would also answer a different question. Rust tests cover the compiler, so
they can only overlap each other (several tests reaching the same codegen
functions), not the runtime layers. For that question,
`scripts/coverage-fn-classify.py` already groups `core_erlang/` functions by
which profiles reach them.

## Answers to the questions in the issue

**1. Which method gives useful candidates at a cost that allows running it
weekly?** Only the mutation check gives candidates that mean anything, and for
leaf primitives it is cheap (2 minutes for BUnit). Coverage containment
(methods 1 and 2) is cheap enough but marks nearly everything. The static
selector map is wrong three times out of four. Mutation does not scale to the
whole runtime weekly: the 57 handler mutants alone took most of 19 minutes,
and the runtime has about 300 modules.

**2. How many candidate pairs are there in the slice, and what share survive
the mutation check?** 6,923 line-containment pairs; 5,078 (73%) survive.
Counted by test, 661 of 700 tests in a pair (94%) are confirmed by at least
one partner.

**3. What is the estimated time saved?** Small. See the next section.

**4. Which overlaps are intended?** See [Proposed layer rules](#proposed-layer-rules).

**5. Can the report run in nightly and flag a new test that adds no coverage
over existing tests?** It can run: the footprint pass is about 13 minutes with
no change to any workflow. It should not, because the flag carries no
information. 99% of BUnit tests that touch the slice lines add no line over
the EUnit layer, and most of them are there for a good reason. A flag on "kills
no mutant that another test misses" would mean something, and costs too much
for nightly.

## Estimate of time saved

**Measured on the slice.** If every confirmed test were deleted from one
layer, the saving in test-body time is 1.8 s (the 141 EUnit tests) or 0.7 s
(the 520 BUnit tests), not both. No compile time is saved unless a whole file
goes.

**Extrapolated to the suites.** Method: take the share of slice test time
that is confirmed redundant, and apply it to the whole layer as a ceiling.

| | EUnit | BUnit |
|---|---|---|
| Body time of tests that execute slice lines | 31 s | 1.0 s |
| Of which confirmed redundant | 1.8 s (6%) | 0.7 s (76%) |
| Body time of the whole layer, local | 555 s | 41 s, of which 12 s outside five timer files |
| Ceiling, local | 33 s (6% of 555 s) | 9 s (76% of 12 s) |
| CI step for the layer | 12.8 min | 2.8 min |
| Ceiling scaled to the CI step | about 40 s | about 10 s |

The EUnit ceiling is scaled by 12.8 min of CI against 10.4 min locally. The
BUnit ceiling leaves out the five files that wait on timers, since a timer
test cannot be a duplicate of a primitive test.

Under a minute, against about 93 runner-minutes of jobs per PR run (mean of
five PR runs on 2026-12-12: `test-rust` 21.0, `test-runtime` 16.7,
`test-integration` 14.8, `test-beam` 9.8, `test-install` 9.4, others 21.7).

This is a ceiling for three reasons:

* The slice is the most-shared code in the runtime. Everything sends `at:` to
  a list. Other modules will show less overlap, and some show none: BUnit
  reaches 0 lines of the REPL handler.
* The BUnit figure assumes the incidental tests could go. They cannot.
* CI runs BUnit classes concurrently, so 9 s of serial body time is less than
  9 s of wall time.
* The EUnit time is not in primitive tests. The ten slowest modules hold 39%
  of it (`beamtalk_hot_reload_tests` 36 s, `beamtalk_repl_loader_tests` 31 s,
  `beamtalk_compiler_tests` 26 s, `beamtalk_actor_tests` 25 s, the
  distribution tests). `beamtalk_list_tests` runs 70 tests in 0.2 s.

**Where the time is instead.** These came out of the measurement and are
larger than anything overlap removal could give:

* BUnit: 41 s of test bodies inside a 244 s local run. Most of the rest is
  compiling 551 test files and their fixtures (a run of one test file takes
  102 s; I did not time the compile phase on its own). Five files that wait on timers hold 70%
  of the body time (`actor_continue_with_test.bt`, `timeout_proxy_test.bt`,
  `timer_message_test.bt`, `supervised_actor_awaited_start_test.bt`,
  `supervisor_stop_within_test.bt`).
* EUnit: 16 modules hold half the time. Single generators take 10 to 26 s
  (`beamtalk_compiler_tests`, `beamtalk_dist_shape_skew_tests`,
  `beamtalk_dist_failure_class_tests`, `beamtalk_session_join_tests`).

## Proposed layer rules

Input for the test-running ADR (BT-6067).

| Layer | It is for | It is not for |
|-------|-----------|---------------|
| Rust tests (`crates/*`) | What the compiler produces: parse, diagnostics, types, the shape of generated Core Erlang. | What the generated code does when it runs. |
| EUnit | One Erlang function at a time: argument guards, error kind and message, edge cases, process and OTP behaviour, anything that needs a hand-built term or fault injection. | Proving that a class answers a selector. |
| BUnit | The language-level contract of a class: each selector once for its documented answer and once for its documented error. Also everything that exists only after compilation: state threading, non-local return, actors written in Beamtalk. | Repeating every edge case of the Erlang function behind a selector. |
| Bootstrap `.btscript` | The primitives BUnit itself needs in order to run. | Anything BUnit can express. |
| REPL-protocol, parity, MCP | The wire contract of an op: request and response keys, session state, the same answer on every surface. One round trip per op. | What the evaluated expression computes. Branches of the handler. |
| UAT | User journeys on the installed artifact. | Anything a layer above can show. |

Rules for the layer pairs:

1. **EUnit and BUnit on a primitive.** EUnit owns the edge cases and the
   bad-argument clauses of the Erlang function. BUnit has one value assertion
   and one error assertion per selector. *Evidence:* 87% of killed mutants are
   killed by both layers; the 15 only EUnit kills are all bad-argument clauses;
   the 4 only BUnit kills are a boundary EUnit does not assert and a helper
   only `groupBy:` reaches.
2. **EUnit tests that call `bt@stdlib@*:dispatch`.** Do not add them. That is
   a BUnit test written in Erlang. *Evidence:* every one of the 33 method
   mutants that EUnit kills is also killed by BUnit, and BUnit kills 23 more.
3. **EUnit and REPL-protocol on an op.** EUnit tests the handler's branches on
   terms. The protocol suite makes one round trip per op and checks the
   response shape. *Evidence:* the two do not overlap today; for the `actors`
   handler the protocol suite reaches nothing, which by this rule is a gap.
4. **Incidental use is not duplication.** A test whose subject is something
   else is not a duplicate of the primitive's own test because it sends the
   primitive's selector. *Evidence:* 79% of BUnit tests on the slice lines.
5. **Choose the layer by the fault, not by where you are working.** A wrong
   answer from an Erlang function goes in EUnit. A selector that is missing or
   wired to the wrong function goes in BUnit. A wrong response key goes in the
   protocol suite.

## Recommendation

**Drop**, with the script kept for on-demand use.

* As a time saver it returns under a minute of roughly 93, at best.
* As a nightly report it would flag nearly every new test.
* As an on-demand audit it is useful in two cases: before pruning one layer's
  tests of a module (run it with `OVERLAP_COVER_MODS` set to that module and
  read the "one layer only" table), and to check the BT-6049 verdicts for a
  suite that has a cover hook.

No follow-up issues are filed for the overlap tool itself. The four side
findings below were filed afterwards at the owner's request.

## Side findings

1. **Nine mutants in `beamtalk_list` survive both layers** (BT-6072). Four
   are missing assertions, one is a probably unreachable clause, and four are
   equivalent mutants; see method 4. A mutation run over one module finds
   these in minutes, and that is a better use of the tool than the overlap
   report.
2. **Eleven `List` methods are never called through the class** (BT-6073).
   The compiler inlines their sends, so the method bodies in `list.bt` for
   `count:`, `detect:`, `sort:` and eight others run only for a dynamic send
   (`perform:`), and no test makes one.
3. **`STDLIB_COVER` and `E2E_COVER` do not instrument the `beamtalk_stdlib`
   app** (BT-6074). Nightly coverage for `beamtalk_list`, `beamtalk_map` and
   the other stdlib Erlang modules comes from the EUnit and BUnit passes only.
4. **The REPL-protocol suite never reaches the `actors`, `inspect`, `kill` or
   `interrupt` handler** (BT-6075). EUnit covers 40 of its 52 lines. Whether
   the parity or MCP suites reach it was not measured.

## What was run and what was inferred

Run on this machine, at the commit above:

* The uninstrumented BUnit and EUnit suites, for the baseline times.
* `scripts/test-overlap/run.sh`: per-test footprints for all 10,896 BUnit
  tests and all 327 EUnit modules, the bootstrap `.btscript` and REPL-protocol
  suites with their cover hooks, and all 283 mutants against both layers.
  Every table under "Results by method" except method 5 comes from that
  output. The steps were run in two invocations, not one: `run.sh all` through
  `prepare`, `footprints` and `layers`, then, after a fix to the driver,
  `run.sh footprints mutate report` (34 minutes). The `just test-overlap`
  recipe that wraps the script was added afterwards and run for the `report`
  step only.
* The method 5 sample: an instrumented build of `beamtalk-codegen` and 27
  tests run one at a time. This was a one-off script and is not checked in.
* CI job and step durations, read from the GitHub API for five successful PR
  runs of `ci.yml` on 2026-12-12.

Inferred, not measured:

* The whole-suite saving. It is the slice's share applied as a ceiling.
* The 14,000-test cost for method 5, scaled from 27 tests of one crate.
* That the Rust, parity, MCP, learning-guide and UAT layers reach the slice.
  Those layers were not instrumented. A text search finds the `actors` op in
  `crates/beamtalk-repl-protocol/tests` and `crates/beamtalk-mcp/src/server/tests`.
* That the 11 uncalled `List` methods are unreachable except by a dynamic
  send. I read the generated Core Erlang for `count:` only.
* The split of the 9 surviving mutants into missing assertions, dead code and
  equivalent mutants. It comes from reading `beamtalk_list.erl`, not from a
  run.

Known limits of the measurement:

* Tests ran serially in one node. Three EUnit tests did not pass under the
  driver and are excluded: two in `beamtalk_behaviour_intrinsics_tests` and
  `beamtalk_repl_eval_tests:eval_success_test_`.
* Local body times were taken while other jobs ran on the same machine, so
  they are good to perhaps 20%. The baselines and the CI times are not
  affected.
* The mutants are simple. A test that survives all of them can still be the
  only test of a behaviour the operators do not touch.
* A mutant is "killed" by any failure, including a timeout. No test timed out
  on any mutant in the final run.
