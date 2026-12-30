# ADR 0163: Property-Based Testing in BUnit

## Amendment 2026-12-19 (BT-6500): `Gen` and `Generator` became `Arbitrary`

The first draft had two stdlib classes: `Gen`, a sealed class-side factory (`Gen integer`, `Gen listOf:`), and `Generator`, the value it returns. The maintainer replaced both with one class, `Arbitrary`, the term QuickCheck and fast-check use. Within a package every class sees every other by its short name, so `Generator` would clash with a user class of that name (code generators, ID generators) and is the word other languages use for `yield`-based producers, which Beamtalk may want later; `Gen` was cryptic in a stdlib that spells names out. Neither name had been released. The constructors keep their selectors (`Arbitrary integer`, `Arbitrary integerFrom:to:`, `Arbitrary listOf:`); an instance is an `Arbitrary(T)` with `map:`, `bind:` and `filter:`. The engine module `beamtalk_property` keeps its name. The examples and the class table below use the new name. The "Facade name" question and the phase issue titles keep the old names as history.

## Amendment 2026-12-23 (BT-6930): `spawnAs:` actors are not linked, and the runner stops the named ones

"Cleanup of linked resources" (decision 2) listed `spawnAs:` and a `Supervisor` among what goes away with the worker. Neither does: `spawnAs:`, `spawnWith:as:` and a top-level supervisor drop the link to the caller (ADR 0079, ADR 0135). A named actor from one case was therefore still there in the next, whose `spawnAs:` failed with `name_registered`.

Each case's worker now has a group leader of its own, which forwards I/O and which every process the case starts inherits, however it is spawned (`Parallel`, `fork`, `spawn`). After each evaluation, and after its `ensure:`, the runner stops every Beamtalk actor and supervisor with that group leader that holds a registered name (local or `global`, on this node). A process that was already running keeps its own group leader, so it never matches. (OTP `$ancestors` would not do: a plain spawn does not record them.) A supervisor the case started is stopped in place of its named children, which it would otherwise restart. Unnamed actors are still left to `ensure:`.

Since 2026-12-30 (BT-7468) the cases of a property share this group leader. It has to be taken back from the processes that are left, which scans all processes of the node, and that cost far more than the cases when it was done after each. It is now done once, when the property ends. The named actors are still stopped after each evaluation.

## Status
Accepted (2026-12-19). Amended 2026-12-19 after phase 0 (BT-6449, [evidence](0163-property-tests-evidence.md)), by the maintainer's decisions recorded on BT-6450:

- the span pass is in the first version (decision 1);
- `Arbitrary integer`, and an integer range that contains 0, draw the magnitude and then the sign (decision 1);
- shrinking's evaluation budget is 20,000, not 2,000 (decision 3);
- the shrink-quality gate was relaxed to "found, and shrinks to the pre-registered value or within one shrink step of it" (Implementation, phase 0), until BT-6469 added the three missing shrink passes; it is "the pre-registered value" again;
- example 2 bounds its resizes by the decoder's protocol maximum (decision 2).

Amended 2026-12-20 by phase 6 (BT-6463), after the pilots: decision 4 adds no state-machine API. A stateful property is a command list as data, with a model step method and, where commands depend on the state, a generator that threads the model through `bind:`. The features the pilots needed, and what would reopen the question, are under decision 4; the pilots' code is read in the [evidence](0163-property-tests-evidence.md#phase-6-what-the-pilots-wrote-by-hand) file.

The figures about the library repositories come from a read of their `main` branches on 2026-12-19. Phase 0 measured a throwaway engine on hpack; its results are in the evidence file beside this ADR.

## Context

### The problem

Beamtalk has property-based testing in two places, and neither reaches code written in Beamtalk:

- **Rust.** `proptest` checks parser and codegen invariants (`crates/beamtalk-core/src/test_helpers.rs`, `proptest_config_default()`: at least 512 cases on a pull request, 10,000 nightly in `fuzz.yml`'s `extended-proptest` job). `cargo-fuzz` runs two coverage-guided targets nightly (`parse_arbitrary`, `compile_pipeline`), and `fuzz-triage.yml` files what they find (ADR 0011).
- **The Erlang runtime.** ADR 0162 brought in PropEr for model tests of the class registry and the edit executor. PropEr has already found real races (BT-6417, BT-6430 to BT-6433). It is GPL-3.0-or-later and was accepted as an exception to the dependency rule on three conditions (`docs/development/architecture-principles.md` § Licence exception: PropEr): it is in the `test` profile only; only `beamtalk_test_model` calls it; and it never enters a release, a bundle or the default profile.

A Beamtalk library cannot use either. BUnit (`stdlib/src/test_case.bt`, ADR 0014) has example tests only. The libraries written in Beamtalk are where plain properties pay off most: codecs and parsers with a round-trip law, a "never crashes on bad input" law, and a state that two sides must keep in step.

| Library | What a property would check | What it has today |
|---|---|---|
| `jamesc/beamtalk-hpack` (about 80 BUnit tests) | `encode` then `decode` is the identity; the encoder's and decoder's dynamic tables stay in step through resizes and evictions | Eleven "seeded loops" (at `be33f8b`), ported from hpax's StreamData properties. There are 4 in `hpacktest.bt`, 3 in `hpackcontext_test.bt`, 2 in `hpacktypes_test.bt`, and 1 each in `hpacktable_test.bt` and `hpackhuffman_test.bt`; `testIntegersCircularSeeded` and `testEncodeDecodeCircularSeeded` are two of them. Each uses a fixed `rand` seed, runs 50 to 300 iterations and does not shrink. A failure prints the `assert:equals:` mismatch, but not the seed, the iteration or the input. `seedRandom:` and `randomBytes:` are copied into five test classes; `randomName`, `randomHeaders:` and `randomActionHeaders:` into two |
| `jamesc/beamtalk-yaml` (24 BUnit tests, 67 EUnit) | `parse: (generate: v)` answers `v` for every `YamlValue`; malformed text answers an error `Result` and never raises | Fixed round-trip examples only; no randomness |
| `jamesc/beamtalk-mint` (about 155 tests) | `MintHTTP1` parses a response the same way whatever the byte splits; `parseDecimal:`/`parseChunkSize:` agree with printing; HTTP/2 frame parse of serialise | Fixed examples; `MintHTTP1 buffered:` takes the whole input at once |
| `jamesc/beamtalk-http` (about 328 tests) | Query-string and router laws (`QueryParser parse:`, `HTTPRouter match:path:`). It has no HTTP/1.1 parser of its own: that is buccaneer's (server) and mint's (client) | Fixed examples |
| `jamesc/beamtalk-buccaneer` (about 900 tests) | `HTTP1Socket` chunked decoding under any split; `H2Frame` and WebSocket `Frame` `deserialize:` of `serialize:` | `test/stress/stress_fuzz.erl`, 148 lines of Erlang: random pipelined requests in random byte splits against four servers, checked byte for byte. It never seeds `rand`, so a failure cannot be replayed. It does not shrink, and it does not print the request bytes |

So each library either has no randomised tests or builds its own, and none of them shrinks. hpack's comment says what the missing piece is: "`Random` exposes no seeder itself, so this one FFI line does what Catalina's fuzz does (`rand:seed(exsss, ...)`)".

### What exists already

- **BUnit.** `TestCase` is a `Value` subclass. Each test runs in its own process with `setUp` and `tearDown`, under a per-test timeout of 30 s (`beamtalk_test_case.erl`, `DEFAULT_TEST_TIMEOUT_MS`), raised per selector by `class testTimeouts -> Dictionary`. Test classes run concurrently unless `class serial` answers `true`. `beamtalk test` takes a path, `-j`, `--quiet`, `--raw-mfa`, `--profile`, `--junit` and `--format json`. It has no seed option, because nothing in BUnit is random.
- **`Random`** (`stdlib/src/random.bt`, `beamtalk_random.erl`). The class side draws from the process dictionary's `rand` state. `Random seed: n` makes an instance with explicit state, but that state never advances: "calling next on the same instance always returns the same value." Beamtalk code therefore has no reproducible stream of random numbers without the FFI line hpack uses.
- **ADR 0162's conventions** for the Erlang models:
  - Each pull-request case is generated from its own fixed seed, so changing one case shifts no other.
  - The nightly run uses a random seed and prints it first.
  - A failure is saved as the counterexample, not as the seed (decision 5).
  - A counterexample becomes an example test before its fix merges (decision 5).
  - A failure is replayed and classified, never re-run until it goes green (ADR 0162 decision 6).
- **ADR 0159's budgets.** A BUnit test has a 0.5 s budget, which is reported but does not fail the run, and the framework's timeout is the only limit that fails a test. A pull request targets 14 minutes and 78 runner-minutes.

### Constraints

- **The stdlib ships.** `TestCase` is in `stdlib/src` and is in every release, so anything BUnit's property support depends on is in the bundle. That rules out a GPL dependency outright: it would break ADR 0162's third condition, and the exception covers PropEr only "in the `test` profile" behind one module.
- **The dependency rule.** A permissive licence (Apache-2.0 or MIT compatible), active maintenance and a stated reason, per `architecture-principles.md`.
- **No image mechanics** (`docs/beamtalk-principles.md` §4). A property must mean the same in the REPL, `beamtalk test`, `beamtalk run` and a release: no hidden global seed, no state left behind in a session.
- **Reproducibility.** "A failing test must be reproducible by the person who gets it" (ADR 0162). On a pull request that means the same cases every run.
- **Blocks run in the caller.** A block passed into a class method runs in the calling process (ADR 0153). A property's block runs in the test's process, as an assertion does today.

## Decision

The short form:

1. **Engine:** a native engine in the stdlib, written in Erlang behind Beamtalk classes. Shrinking is integrated, in Hypothesis's style: generators draw from a recorded *choice sequence*, and the shrinker shrinks that sequence and replays it. No third-party library.
2. **API:** the generators are immutable `Arbitrary` values, one stdlib class. Its class side builds them (`Arbitrary integer`, `Arbitrary listOf:`); its instance side reshapes them. A test states a property with `self forAll: anArbitrary check: [:value | ...]`. The case count is set per selector by `class propertyCases`, mirroring `testTimeouts`.
3. **Seeds:**
   - On a pull request, generation is fixed: case *i* of a test comes from a seed derived from the run's base seed (0 by default), the class, the selector and *i*.
   - `beamtalk test --property-seed random` explores, and `--property-cases N` scales.
   - A failure prints the base seed, the case, the shrunk value and a replay token. The shrunk value becomes an example test before its fix merges (ADR 0162 decision 5).
4. **Stateful testing:** a command list generated as plain data and folded through the system and a model. There is no state-machine API (decided by phase 6, after the pilots): commands that depend on the state are drawn by a generator that threads the model through `bind:`, and shrinking keeps every shrunk program valid. Parallel, linearizability-checked properties stay with PropEr (ADR 0162).
5. **Pilot:** beamtalk-hpack first, then yaml, mint and buccaneer. The work is staged in the phases under Implementation. A nightly "soak" of the same properties, with random seeds and more cases, came in phase 4 (`just test-properties-soak`, the `nightly.yml` job `properties-soak`) and is triaged as a "Nightly" failure, not through `fuzz.yml`.
6. **Where it lives:** split, on Go's model (decided 2026-12-19). A small core is in the stdlib: the engine, `forAll:check:` on `TestCase`, the basic `Arbitrary` combinators over the stdlib's own value classes, and the runner and CLI integration. Domain generators (HPACK headers, YAML documents, HTTP requests) live in each library's `test/` directory, or later in a shared package when several libraries need the same ones.

Decisions 1 to 5 include the maintainer's answers of 2026-12-19 to the first draft's seven open questions. Those answers are listed under [Decided questions](#decided-questions).

### 1. Engine: native, with shrinking over a choice sequence

**How it works.** A generator does not produce a value directly. It reads from a source of choices, where each choice is a non-negative integer below a bound the generator gives (`draw(n)` answers an integer in `[0, n)`):

- On a fresh case, the source is a seeded PRNG, and every choice is recorded.
- On a replay, the source is a recorded sequence. A replay that runs off the end of the sequence answers 0.

Generating a value is a deterministic function of its choice sequence. Shrinking therefore needs no knowledge of the value's type. The shrinker edits the sequence and asks one question: does the property still fail on the value this sequence generates? It keeps an edit when the answer is yes and the sequence is smaller in shortlex order (shorter, or the same length and lexicographically smaller). That order is well-founded, so shrinking terminates.

The first version has the span pass described below and five block passes, repeated until a full round makes no progress or the budget runs out:

1. Delete a block of consecutive choices, in sizes 8, 4, 2, 1.
2. Set a block to zero.
3. Minimise one choice by binary search towards 0.
4. Decrement a choice and delete the choices after it. This is the "shorter list" move.
5. Sort a block. This handles commuting operations.

These are essentially the passes of Minithesis, David MacIver's small reference implementation of Hypothesis's design. Minithesis shows that a few hundred lines can shrink well over a choice sequence. Hypothesis's own reducer has many more passes (MacIver and Donaldson, ECOOP 2020).

**Where five passes fall short: nested structure.** Without spans, that is, without knowing which run of choices one generator call produced, pass 1 deletes blocks of fixed size, and a variable-length element (an `actionHeader` whose name and value are each a string) rarely lines up with a block of 8, 4, 2 or 1 choices. Deleting one element of a list of such elements then needs several lucky passes, or none succeeds and the shrunk list keeps elements it does not need. The cost is a worse shrink, not a wrong one: the result still fails and is still a value the generator could produce. Two things follow:
- Phase 0 includes a nested-structure shrink target and measures it with and without spans.
- **Span-aware deletion is in the first version** (amended after phase 0). The engine records, for each generator call, the start and end of its choices; a list element's span starts at its "continue?" flag. That is nearly free, because the engine interprets the `Arbitrary` tree itself. Each round first deletes whole spans, largest first, then zeroes them. Phase 0's nested target missed without spans and hit with them, and spans raised its hits over 20 base seeds from 10 to 20 ([evidence](0163-property-tests-evidence.md#the-spans-decision)).
- **Three more passes** (BT-6469, after phase 0), run after the five block passes in each round:
  - *Lower equal choices together.* Every copy of a repeated non-zero choice moves to the same smaller value, 0 first and then by binary search. A sorted list with a duplicate, found as `#(6, 6)`, cannot lose either 6 alone.
  - *Reorder sibling spans* (a span pass). Spans with the same parent that follow one another, such as a list's elements, are put in the order that makes the whole sequence smallest (X before Y when X's choices followed by Y's are smaller than the reverse); if that order passes, each pair is swapped. A list element starts with its flag, so the sort pass never swaps elements.
  - *Switch a `oneOf:` alternative.* The engine records where each `oneOf:` drew its index. The pass lowers the index and zeroes (or deletes) the choices the old alternative drew. Lowering the index alone makes the new alternative read the old one's choices.

  Phase 0's misses each needed one of them; with them, every phase 0 target and planted bug reaches its pre-registered value ([evidence](0163-property-tests-evidence.md#after-bt-6469-the-three-added-passes)).

**What a generator author must do: the simplest value at choice 0.** Each built-in generator is written so that smaller choices mean simpler values:

- An integer range draws its offset from the lower bound. When the range contains 0 it draws the magnitude, then the sign (0 positive) when both signs are in range. `Arbitrary integer` first draws a size class, then the magnitude and the sign; on a replay the magnitude is clamped to its class, so lowering the class moves the value into the smaller class instead of making the replay invalid. Binary search over a magnitude is monotone, which a zigzag is not (amended after phase 0, where T3 needed up to 1,000 one-step shrinks under a zigzag).
- A list draws a "continue?" flag before each element, so 0 means stop.
- `oneOf:` takes its first alternative at choice 0.
- `elements:` takes its first element at choice 0.

A user generator built from these with `map:`, `bind:` and `filter:` gets shrinking for free. That includes `bind:`, where a generator depends on an earlier value. The library's own documentation says so: "the simplest value first" is the one rule for `oneOf:` and `elements:` argument order.

**Why this and not the others** (each is argued in Alternatives Considered):

- *Integrated, not type-directed.* A shrunk value is always one the generator could produce. Under QuickCheck-style shrinking, a shrinker written per type can break a generator's invariant: an even-number generator shrinks to an odd number, and a sorted list to an unsorted one. The usual workarounds are a filter or a newtype.
- *A choice sequence, not rose trees.* Shrinking works through `bind:` and through any user-written combination with no extra code. A Hedgehog- or StreamData-style tree shrinks a `bind` poorly, because it keeps the first value and then regenerates the second. A choice sequence also reproduces without the seed, the case count or the PRNG: it is a list of small integers. That is ADR 0162 decision 5 ("the unit of reproduction is the counterexample, not the seed") in its cheapest form. Lazy trees would also put a closure at every node of every value. That is cheap in Haskell, but on the BEAM it is allocation that a `Value` class cannot share.
- *Native, not a library.* There is no permissive, maintained Erlang library to wrap (Prior Art). StreamData is Elixir, and Gleam's `qcheck` would mean vendoring Gleam's standard library into the stdlib (Alternatives).

**Where the code goes** (the stdlib core of decision 6; domain generators are not here).

| Piece | Location | Notes |
|---|---|---|
| Engine: the choice source, generation, the shrinker, the replay token | `runtime/apps/beamtalk_stdlib/src/beamtalk_property.erl` | One module, the only owner of the PRNG state. Its own SplitMix64 PRNG with explicit state (decision 3, Derivation). It uses neither `rand` nor the process dictionary. It is the single source for the token format |
| `Arbitrary` | `stdlib/src/arbitrary.bt`, `sealed typed Value subclass: Arbitrary(T) native: beamtalk_property` | An immutable description of how to make values: a built-in tag with arguments, or a `map:`/`bind:`/`filter:` node holding a block. The engine interprets it. User blocks receive plain values and never see the choice source. Its class side holds the constructors below, and has no state |
| *(removed)* | | An earlier draft had a second class, `Gen`, as a class-side facade that built the values (`Generator`). The 2026-12-19 amendment merged both into `Arbitrary` |
| `forAll:check:` and friends | `stdlib/src/test_case.bt` | Thin `self delegate` methods into the engine |

Generating inside Erlang keeps the per-case cost to one interpreter walk plus the user's blocks. It also keeps the PRNG and the choice record out of Beamtalk values entirely: a Beamtalk generator never threads state, because the engine threads it.

The engine is not built on `Random`, and this ADR does not change `Random`. Fixing `Random`'s instance side to advance is a separate issue ([decided question](#decided-questions) 6).

### 2. API

**The constructors.** These are the first version's constructors. Each answers an `Arbitrary`, typed `Arbitrary(T)`:

| Message | Values | Simplest (choice 0) |
|---|---|---|
| `Arbitrary integer` | Any integer, mostly small; occasionally a large one | `0` |
| `Arbitrary integerFrom: lo to: hi` | `lo..hi` | `0` if in range, else `lo` |
| `Arbitrary boolean` | `false`, `true` | `false` |
| `Arbitrary byte` | `0..255` | `0` |
| `Arbitrary float` | Finite floats, plus `0.0` and `-0.0`. NaN and the infinities are excluded, as Beamtalk floats cannot hold them. The choices are ordered so that simpler means smaller, after Hypothesis's float encoding. A first choice picks a whole number (then drawn as an integer, so it shrinks to small whole numbers) or a general float (an exponent and a mantissa, ordered so that small exponents and short mantissas come first). The sign is the last choice, with 0 for positive | `0.0`; then `1.0`, `2.0`, …; then simple fractions such as `0.5` |
| `Arbitrary binary`, `Arbitrary binaryMaxSize: n` | `Binary` | empty |
| `Arbitrary string`, `Arbitrary stringMaxSize: n` | Valid UTF-8 `String`, weighted to ASCII with some multi-byte graphemes | `""` |
| `Arbitrary asciiString`, `Arbitrary asciiStringMaxSize: n` | Printable ASCII `String` | `""` |
| `Arbitrary constant: v` | `v` | `v` |
| `Arbitrary elements: aList` | One element | the first |
| `Arbitrary oneOf: aTuple` | A value from one of the generators | the first generator's |
| `Arbitrary frequency: aTuple` | `{weight, generator}` pairs | the first pair's |
| `Arbitrary listOf: g`, `Arbitrary listOf: g maxSize: n`, `Arbitrary listOf: g minSize: m maxSize: n` | `List` | the shortest |
| `Arbitrary tuple: aTuple` | A `Tuple` with one value per generator | each component's simplest |
| `Arbitrary dictionaryOf: k to: v maxSize: n` | `Dictionary` | empty |
| `Arbitrary recursive: [:inner \| ...] base: g` | Recursive data, with depth bounded by the engine | `g`'s simplest |
| `Arbitrary splitsOf: aBinary` | A `List` of `Binary`s whose concatenation is the argument | one piece |

**Defaults and encodings (fixed in BT-6451, amended).** The sizes the table leaves open: `listOf:`, `binary`, `string` and `asciiString` make up to 32 elements, bytes or characters; `recursive:base:` expands at most 4 levels (each level draws 0 for `base`, else expands); `splitsOf:` cuts at up to 256 places. An `Arbitrary` is a tagged `Value` map holding the engine's description, so `bind:` and `recursive:base:` blocks, which answer `Arbitrary` values, need no unwrapping. Text is drawn from an alphabet ordered simplest first (letters, digits, space, punctuation), so a shrunk string is `"aa"`, not spaces. `Arbitrary string` mixes in two-, three- and four-byte characters (one draw in three; never a surrogate). `Arbitrary float` draws a kind (0 whole, 1 general), then a whole number's magnitude as `Arbitrary integer` draws it, or a general float's exponent class, exponent magnitude, exponent sign, mantissa bit count and mantissa bits (`(1 + m / 2^bits) * 2^e`, `e` in -1022..1022, so `0.5` is exponent 1 with sign 1), then the float's sign last, so `-0.0` is reachable. Construction errors are `invalid_argument` for a value (an empty `elements:`/`oneOf:`/`frequency:`, an inverted range, a negative size or weight) and `type_error` for a type (an argument or collection element that is not an `Arbitrary`).

`Arbitrary`'s instance side:

- `map: [:x | ...]`, `bind: [:x | aGenerator]` and `filter: [:x | aBoolean]`. A filter that rejects too often fails the test with a message naming the filter.
- **The discard limit** covers both `filter:` rejections and `assume:` discards, counted together per property. A property that discards more than 10 cases per accepted case, after at least 50 attempts, fails with a message naming whichever discarded more ("`assume:` discarded 512 of 560 cases"). This is Hypothesis's health check. Shrinking counts a discarded evaluation as "does not fail".
- `sample: n seed: s` (deterministic) and `sample: n`, for the REPL. `sample:` draws from a fresh random seed and is documented as nondeterministic.

**The property.** These are `TestCase` instance methods:

```beamtalk
self forAll: aGenerator check: [:value | ...]
self forAll: g1 and: g2 check: [:a :b | ...]
self assume: aBoolean     // inside a check block: discard this case, not fail it
```

A case **fails** when its block:

- raises: a failed `assert:`/`deny:`/`assert:equals:`/`fail:`, a `does_not_understand`, or any other error;
- or answers `false`.

Any other answer passes. That lets a block end on an assertion or on a plain Boolean.

`skip:` inside a block skips the whole test, as it does today. More than two generators go through `Arbitrary tuple:`.

`setUp` and `tearDown` run once per property test, not once per case, as in Hypothesis and ExUnitProperties. That is decided (2026-12-19), and it has three consequences:

- A property whose cases change shared state must reset that state itself, at the start of each case, inside the block. Shared state here means an actor made in `setUp`, a registered name, a table or a file. Without the reset, a case's result depends on the cases before it, and neither shrinking nor replay of that case is sound.
- The simplest way to need no reset is to build what a case needs inside the block, as the hpack examples below do with their tables.
- A case's own resources are cleaned up by the engine and by `ensure:`, described next.

**Each evaluation runs in its own process.** The engine runs every evaluation of the block, generation and shrinking alike, in a fresh worker process. It monitors the worker and kills it when the evaluation ends, however it ends. This gives three things:
- **Cleanup of linked resources.** A process the case linked to the worker gets the exit signal (`startLink`, ports), and anything the case left in the worker's process dictionary goes with it. (`spawnAs:` and a `Supervisor` are not linked; see the 2026-12-23 amendment.)
- **The per-case deadline** below.
- **No leak from a raising case** into later cases or into shrinking.

The worker copies the test instance, as a test process does today. The block still runs in a process of the test, never in a class process (ADR 0153).

**`forAll:check:ensure:`** handles what a kill does not reach: an unlinked actor (`spawn`, `spawnWith:`), a registered name on a process the case did not start, a file, a row in a shared table. Its third block is the teardown of one case. It runs after every evaluation, in the test process, after the worker is gone, whether the case passed, failed, timed out or was discarded, and during shrinking too. It receives the generated value, so it can find what the case made:

```beamtalk
self forAll: Arbitrary string
  check: [:text |
    path := File tempDirectory ++ "/bunit-prop.txt"
    (File writeAll: path contents: text) unwrap
    self assert: (File readAll: path) unwrap equals: text]
  ensure: [:text | File delete: File tempDirectory ++ "/bunit-prop.txt"]
```

A failure in `ensure:` fails the test with its own message and stops shrinking, because the cases after it are no longer independent.

**The shrinker accepts an edit only if the failure is the same failure.** "The same" means:
- the same outcome kind: raised, answered `false`, or past the case deadline;
- for a raise, the same error kind (the `#beamtalk_error{}` kind, or the Erlang class and reason head);
- the same raising method, where the stack has one.

A smaller value that fails differently (a leaked name now answering `already_registered`, say) is rejected as a shrink. Without this rule, a leak or a second bug would be "shrunk to" in place of the first bug. Hypothesis uses the same rule, keyed on exception type and location.

`forAll:check:`, `forAll:and:check:` and `assume:` are defined on `TestCase` only (decided 2026-12-19). They are not on `Object`, because a property uses the test's assertions and the runner's seed, case count and timeout. In the REPL, a property is run as its test is (`run:`). A generator is explored there with `sample:seed:`.

**Case counts.** These are per selector, set by an override with the same shape as `testTimeouts`:

```beamtalk
TestCase subclass: HPACKPropertyTest
  class propertyCases -> Dictionary => #{#testTablesStayInStep => 300}
```

The default is 100, matching QuickCheck, Hypothesis and StreamData.

**Example 1: hpack round-trip** (replaces `testEncodeDecodeCircularSeeded` and the copied helpers):

```beamtalk
// test/hpack_gen.bt: one place for hpack's generators (replaces the copied helpers)
sealed Object subclass: HPACKGen
  class headerName -> Arbitrary =>
    Arbitrary oneOf: {
      Arbitrary elements: #(":method", ":path", "content-type", "x-a"),
      Arbitrary asciiStringMaxSize: 12}
  class headerValue -> Arbitrary => Arbitrary binaryMaxSize: 16
  class action -> Arbitrary => Arbitrary elements: #(#store, #store_name, #no_store, #never_store)
  class actionHeader -> Arbitrary => Arbitrary tuple: {self action, self headerName, self headerValue}
  class headerBlock -> Arbitrary => Arbitrary listOf: self actionHeader maxSize: 6

// test/hpack_property_test.bt
TestCase subclass: HPACKPropertyTest

  testEncodeDecodeRoundTrip =>
    self forAll: HPACKGen headerBlock check: [:headers |
      enc := HPACK newTable: 4096
      dec := HPACK newTable: 4096
      {io, enc} := HPACK encode: headers table: enc
      {#ok, decoded, dec} := HPACK decode: (Binary fromIolist: io) table: dec
      self assertHeaders: decoded equals: (self plainHeaders: headers)]
```

**Example 2: hpack tables stay in step.** This is the stateful pilot of decision 4: a command list as data, folded through both sides.

```beamtalk
  testTablesStayInStep =>
    step := Arbitrary frequency: {
      {4, HPACKGen headerBlock map: [:hs | {#block, hs}]},
      {1, (Arbitrary integerFrom: 0 to: 256) map: [:n | {#resize, n}]}}
    self forAll: (Arbitrary listOf: step maxSize: 30) check: [:steps |
      enc := HPACK newTable: 256
      dec := HPACK newTable: 256
      steps do: [:s |
        (s at: 1) =:= #resize
          ifTrue: [enc := HPACK resize: enc newMax: (s at: 2)]
          ifFalse: [
            {io, enc} := HPACK encode: (s at: 2) table: enc
            {#ok, decoded, dec} := HPACK decode: (Binary fromIolist: io) table: dec
            self assertHeaders: decoded equals: (self plainHeaders: (s at: 2))
            self assert: dec entries equals: enc entries]]]
```

The decoder's entries are compared after each header block, not after a resize. A resize takes effect at the next block, which carries the size update. Resizes go up to 256, the decoder's protocol maximum: a size update above it is a protocol error in correct code (`HPACK decodeResize:table:`), so a bound of 512 over a 256-byte table fails on a correct hpack (amended after phase 0, which found it).

**Example 3: yaml round-trip and malformed input.**

```beamtalk
TestCase subclass: YamlPropertyTest

  scalar => Arbitrary oneOf: {Arbitrary constant: nil, Arbitrary boolean, Arbitrary integer, Arbitrary float, Arbitrary string}

  yamlValue =>
    Arbitrary recursive: [:inner |
      Arbitrary oneOf: {
        Arbitrary listOf: inner maxSize: 4,
        Arbitrary dictionaryOf: Arbitrary asciiString to: inner maxSize: 4}]
      base: self scalar

  testGenerateThenParse =>
    self forAll: self yamlValue check: [:v |
      self assert: (Yaml parse: (Yaml generate: v)) unwrap equals: v]

  testAnyTextAnswersAResult =>
    // Raising is the failure; any Result, ok or error, passes.
    self forAll: Arbitrary string check: [:text | self assert: ((Yaml parse: text) isKindOf: Result)]
```

The round-trip test is the kind that finds something on its first run, for example a string that YAML reads back as a Boolean or a number. A failure then decides whether `generate:` should quote such strings. That is the point of the test, and it is the "contract undecided" row of ADR 0162 decision 6, applied to a library.

**What a failure prints.** As built (the first draft proposed a `Class>>selector FAILED` header and a file path in the replay line; the runner's ordinary `FAIL` line is used instead, and the token alone names the test, so `--property-replay` takes no path):

```
FAIL HPACKPropertyTest testTablesStayInStep: property falsified at case 37 of 100 (base seed 0); shrunk in 58 steps to:
    #(#(#block, #(#(#store, "x-a", ""))), #(#resize, 0), #(#block, #(#(#store, "x-a", ""))))
  failure: assert:equals: expected #() but got #(#("x-a", ""))
  replay: beamtalk test --property-replay "HPACKPropertyTest>>testTablesStayInStep#1=p1.AwEAAgEC"
```

The shrunk value is the argument as `printString` shows it. For `forAll:and:check:` it is both arguments. The replay token is the property's name (`Class>>selector#k`), then the version tag `p1` and the shrunk choice sequence as base64url varints. `--property-replay` runs that one case, once. If shrinking stops at its budget, the line says "shrinking stopped at its limit" and prints the smallest value found so far.

**The REPL.** A property is run the way a test is today (`HPACKPropertyTest run: #testTablesStayInStep`), with the same seeds. So the REPL, `beamtalk test` and MCP's test tool see the same cases. A failure's token is replayed in the REPL with `HPACKPropertyTest run: #testTablesStayInStep replay: aToken`. That is a new process-bound selector beside `run:`, routed the same way. Generators can be explored directly:

```beamtalk
(Arbitrary integerFrom: 1 to: 6) sample: 5 seed: 42      // => a List of 5 Integers, the same every time
((Arbitrary listOf: Arbitrary byte) sample: 20 seed: 1) allSatisfy: [:l | l class =:= List]   // => true
```

**Misuse.** The errors are `#beamtalk_error{}`:

- `self forAll: 42 check: [...]` raises a `type_error` naming the argument (`forAll:check: expects an Arbitrary, got Integer`).
- A check block with the wrong arity raises the usual block-arity error.
- An empty `Arbitrary elements: #()` raises when the generator is built, not at the first case.
- `(Arbitrary integerFrom: 5 to: 1)` raises when built.

### 3. Seeds, reproducibility and CI

**Derivation.** A property is named by `Class>>selector#k`, where *k* is the ordinal of the `forAll:` call within one run of the test method: 1 for the first `forAll:` the method reaches, 2 for the second, and so on. Two properties in one test therefore get different streams and different tokens. The 64-bit seed of case *i* of that property is the first 8 bytes of a SHA-256 hash (`crypto:hash(sha256, ...)`) of a fixed encoding: the tag `bt-prop-v1`, the base seed as 64 bits, the class name and the selector as UTF-8 each ended by a zero byte, then *k* and *i* as 32 bits each. `erlang:phash2` was considered: it is documented stable, but it is 32 bits, and collisions across the cases of a large soak would repeat cases.

**The engine owns its PRNG.** The choices come from SplitMix64, seeded with that 64-bit value: about twenty lines of Erlang on 64-bit integers, in `beamtalk_property`. A bounded draw uses rejection sampling. The engine does not use `rand`, so an OTP release that changes an algorithm or `uniform_s/2`'s range mapping cannot shift a pull request's cases. A guard test pins the first values generated for fixed seeds. It runs in the OTP window like every BEAM test: both versions in `otp-support.toml` (28 and 29 today) nightly, and both on a pull request that changes the window.

As in ADR 0162 decision 4, every case stands alone:

- A new test, a reordered class, or a change to one test's generator shifts no other test's cases.
- Running one test alone (`run:`) generates the same cases as the full run.
- **Renaming a class or a selector changes its cases**, as does inserting a `forAll:` before another in the same method. The pull-request cases of a renamed test are new cases. That is accepted: the rename is in the same diff, and its reviewer sees the result.

**On a pull request,** the base seed is 0 and the case count is the default or `propertyCases`. A pull request therefore runs the same cases every time, and a red property is the change's fault. This is Hypothesis's `derandomize` on CI and ADR 0162's fixed pull-request generation. It is not `proptest`'s default, which draws a fresh seed for each run: see the table below.

**Exploring.** `beamtalk test` gains three flags:

| Flag | Effect |
|---|---|
| `--property-seed N\|random` | The base seed. `random` draws one and prints it first (`property base seed: 8412093`). The default is 0 |
| `--property-cases N` | Overrides every property's count. Use it for a soak |
| `--property-replay TOKEN` | Runs exactly the one case named by a failure's replay token, once, and runs no other test |
| `--property-timeout-cap S` | The most a property test's deadline may be extended to, in seconds (decision 3, Budgets). The default is 30, the ordinary test timeout. The soak raises it |

The CLI also reads `BEAMTALK_PROPERTY_SEED` and `BEAMTALK_PROPERTY_CASES`. `main` resolves them once into the run's options (`beamtalk-cli/src/env.rs`, BT-6056), and the runner passes the options to each test process it starts.

**The same three options on every surface.** `surface-parity.md` treats `test` as one operation across the CLI, the REPL protocol, MCP and the LiveView pane, so the options are not CLI-only:

- The `test` op, and so MCP's `test` tool, takes optional `propertySeed`, `propertyCases` and `propertyReplay` parameters with the CLI flags' meaning.
- In Beamtalk, `run:replay:` replays a token.
- A plain `run:` or an op without the parameters uses the defaults (base seed 0, each property's own count), which is what a pull request runs.
- The LiveView Tests pane gets no new control. It runs with the defaults, recorded in `surface-parity.md` as `surface-specific: LiveView pane runs default property options`. `--format json` gains the base seed and, for each failing property, `property: {case, shrunk, token, shrinkSteps}`. `--junit` puts the same text in the failure body.

**Budgets.** A property is one BUnit test, under ADR 0159's 0.5 s budget, which is reported, and the 30 s timeout. At 100 cases, the budget allows about 5 ms per case. A slower property lowers its `propertyCases` or makes its cases cheaper; it does not raise its timeout first. The engine stops generating by case count, never by time, because a time-based stop would make which cases run depend on the machine.

**Why the runner has to change.** Today `beamtalk_test_case:run_test_method/5` resolves the timeout from the class and the selector before it spawns the test process. On expiry it kills the process and returns only `timeout_message/3`. There is no channel from a running test back to the runner, and `--format json` prints one document at the end. So a property killed by its timeout would lose everything it knew: the case it was on, the failure it had found, the best shrink so far. A case that hangs (a `receive` that never matches, an actor call that never answers; the likely failure in actor code) never fails, so it never reaches the point where it would print. Three changes fix this. All three are in `beamtalk_test_case` and `beamtalk_property`, and phase 1 builds them.

1. **Progress messages to the runner.** The runner gives the test process a property context: its own pid and a reference, the same pair it already uses for the result. The engine sends the runner `{property, Ref, Event}`, where `Event` is:
   - `{case_no, Name, CaseNo, Token}` before each case;
   - `{failed, Name, CaseNo, Token, ValueText, ErrorText}` when a case first fails, before shrinking starts;
   - `{shrunk, Name, Steps, Token, ValueText}` after each accepted shrink, at most one per 100 ms.

   The runner's wait loop keeps the last message per test. If the test ends normally, the messages are dropped and the engine's own failure text is the result. If the runner kills the test at its deadline, it builds the `fail` entry from the last message: "property `Class>>selector#k` timed out at case 37 of 100", or "timed out while shrinking; failed at case 37 of 100 with …" or "… best so far after N steps: …", each followed by its `replay:` line. So the text output, the JSON document and the JUnit failure body all carry it, through the one `fail` entry they already share. This is ADR 0162's "write the unshrunk case before shrinking", with the runner as the place it is written.
2. **The engine announces the property and its budget.** When `forAll:` starts, the engine sends `{property, Ref, {start, Name, Cases, CaseLimitMs}}`. The runner then sets that test's deadline to the later of its current deadline and *Cases × CaseLimitMs + shrink budget*, capped at the run's property cap. The cap is 30 s by default, so a pull-request run keeps ADR 0159's timeout. It is raised by `--property-timeout-cap S`, which the soak sets. Only a test that announces a property is extended, so example tests keep their 30 s. A second `forAll:` in the same test announces again and extends from where the deadline stands.
3. **A per-case deadline.** Each evaluation runs in its own worker (decision 2). The engine kills a worker that passes the case limit and records the case as failed with the outcome "exceeded the N ms case limit". It is shrunk like any other failure, and only edits that also exceed the limit are accepted. The limit defaults to 1,000 ms and is set per selector by `class propertyCaseLimits -> Dictionary`, the same shape as `testTimeouts`. A hang therefore fails at its case, with its token, instead of at the test's deadline with nothing.

**Shrinking's budget.** Shrinking stops at the first of three limits: 20,000 property evaluations, 10 s, or the test's remaining time (as extended in point 2) less a 1 s margin. It then reports the smallest value found so far, with its token. (The first draft said 2,000 evaluations. Phase 0 hit that limit in 13 runs, each in under 0.3 s, and with 20,000 every one reached a fixpoint in at most 4,100, so the time limits are the ones that bind.) A property whose cases took 25 s of a 30 s deadline shrinks for at most about 4 s. If it is killed anyway, point 1 has already given the runner the unshrunk case and the best shrink.

**Nightly soak ("fuzz mode").** The same properties run with `--property-seed random --property-cases N --property-timeout-cap S`:

- **In the main repository,** a job in `nightly.yml` beside ADR 0162's `models-soak` runs it over `stdlib/test`, through a `.github/actions/beam-suite-*` action and a `just test-properties-soak` recipe. It has its own step timeout, like `models-soak`. Nightly failures are triaged by `ci-triage.yml`, which already lists the "Nightly" workflow. `fuzz.yml` is not used: `ci-triage.yml` does not list "Nightly Fuzzing", and `fuzz-triage.yml` is written for `cargo-fuzz` crash artifacts.
- **In each library repository,** it is a scheduled workflow with the same command.
- **The figures** start at N = 10,000 and S = 300. As ADR 0162 does for its soak (its question 8), they are reset after ten nights, so that the step takes about half its timeout.

The soak is not coverage-guided and does not replace `cargo-fuzz`. A failure prints its property name, case and token in the log, where `ci-triage.yml` reads it. In a library, the failing run is the report until decided question 7 settles that library's triage.

**From counterexample to test.** This is ADR 0162 decision 5, applied to BUnit. Before a fix merges, the shrunk value becomes an example test in the same class. The example test is the shrunk argument written out as a literal, not the token, because a token depends on the generator's code and a literal does not. The fix's pull request shows the example failing before the fix. The pull-request seed is never changed to make room for a fix. A soak failure is replayed with its token and classified with ADR 0162 decision 6's four kinds: runtime bug, contract gap, contract undecided, or model bug, where the model here is the property.

**Against the repository's other property and fuzz tools:**

| | `proptest` (Rust) | `cargo-fuzz` (Rust) | PropEr models (ADR 0162) | BUnit properties (this ADR) |
|---|---|---|---|---|
| Tests | Compiler internals: parser, unparse, codegen structure | The compiler binary, for crashes, on raw bytes | The runtime's two concurrent cores, with parallel and fault commands | Beamtalk code: the stdlib and the libraries, as a user sees it |
| Inputs | Rust strategies over Rust types | Bytes, coverage-guided | Erlang command lists | Beamtalk values, typed generators |
| Pull request | 512 cases, fresh random seed each run | Not run | 100 sequential cases, fixed seeds | Default 100, fixed seeds |
| Nightly | 10,000 cases | 5 minutes per target | 20,000 cases, random seed, printed | 10,000 cases, random seed, printed |
| Unit of reproduction | Seed or regression file | Crash artifact | Saved counterexample term | Replay token, then the example test |

BUnit properties add the language-level law: a semantic property, such as a round-trip, in the same terms and on the same values a library's user writes. They replace none of the other three. The pull-request divergence in the first row is a separate issue ([decided question](#decided-questions) 4).

### 4. Stateful testing

**A command list as data.** A generated `List` of commands is folded through the system under test and, where it helps, through a plain model, with an assertion after each step. Example 2 is this pattern. Choice-sequence shrinking shrinks the list with no extra code: pass 1 deletes commands and pass 3 simplifies them. It covers the hpack table, and a differential test of `HPACKContext` (an `Actor`) against the functional `HPACK` API.

The first version deferred a state-machine API (preconditions, symbolic references to earlier results, a `next_state`/`postcondition` model, parallel runs) until the pilots had written the pattern by hand. Phase 6 (BT-6463) read their code and amends this decision: **there is no state-machine API.** The rest of this section gives the features, the comparison and the pattern.

**What the pilots needed.** Five library repositories use properties: hpack, mint, buccaneer, http and yaml. The evidence file has the read of each pilot's tests ([phase 6](0163-property-tests-evidence.md#phase-6-what-the-pilots-wrote-by-hand)). This table lists each feature a state-machine API gives and the pilots that needed it:

| Feature | `proper_statem` | Hypothesis `RuleBasedStateMachine` | Needed by | How the pilot did it |
|---|---|---|---|---|
| Commands generated as data | `command/1` | `@rule` with strategies | **hpack** (`testTablesStayInStep`, `HPACKContextTest testMatchesFunctionalApi`: `{#block, headers}` or `{#resize, n}`). mint's split property generates the reads a scripted socket answers, but they are one kind of input, not commands | `HPACKArbitrary step`, an `oneOf:` of tagged tuples, and `Arbitrary listOf: step maxSize: 20`. Five lines |
| A dispatch over commands | `{call, M, F, Args}` | one method per rule | **hpack** | `{kind, arg} := step` and an `ifTrue:ifFalse:` on the tag, about ten lines per test |
| An assertion after every step | `postcondition/3` | `@invariant`, `assert` in a rule | **hpack** | `assert:` inside the loop: the decoder's entries, sizes and maximum equal the encoder's after each block, and `size <= maxTableSize` after each resize |
| A model of the expected state | `next_state/3` | the machine's own fields | **none**. hpack checks one implementation against another (encoder table against decoder table; the `HPACKContext` actor against `HPACK`). mint checks a split read against one whole read. buccaneer and http carry the expected value in the generated case | Two systems in step, or the expected value in the case |
| Preconditions | `precondition/2` | `@precondition` | **none that depend on the state.** hpack's one constraint, a resize no larger than the decoder's protocol maximum, holds in every state, so the generator's range carries it (`Arbitrary integerFrom: 0 to: 500`; phase 0 found it) | The generator's bounds |
| References to earlier results | symbolic `{var, N}` | `Bundle` | **none** | — |
| Shrinking the command list | deletes commands, then re-checks preconditions | the same engine as this ADR's | **every stateful property, with no code.** Planted bug B shrinks to `#(#(#resize, 0), #(#block, #(h)))`, and mint's split property shrank its bug to one read (`testCloseDelimitedBodyInHeadReadLeavesNoBuffer`) | The engine's passes |
| Setup and teardown of each case's system | `reset/0` in `beamtalk_test_model` | `teardown()` | **hpack and mint**, both for actors made in the case | Not done well: see below |
| Parallel runs | `parallel_commands/1` | none | **none** | — |

So the pilots used the first three rows and shrinking. No pilot needed state-dependent preconditions, a model distinct from a second implementation, references to earlier results or parallel runs.

**One gap the pilots hit: actors made in a case.** hpack's three `HPACKContext` properties spawn their actors with `spawnWith:` in every case and never stop them. mint stops its `MintScriptedSocket` after the read, but not in an `ensure:`, so a case that raises leaks it. `spawn` and `spawnWith:` start an unlinked actor, so the worker's kill does not reach it. Measured (evidence file): a property that spawns one actor per case and does not stop it leaves 100 processes after 100 passing cases, and 24 after a failing property with its shrinking. With `[...] ensure: [actor stop]` inside the check block, it leaves none. `forAll:check:ensure:` does not help here: its block gets the generated value, not the actor the case made. The pattern below stops such an actor in an `ensure:` inside the check block. That fails to run only when the engine kills a case at its deadline, so a hanging case still leaks its actor. A state-machine API would not change that.

**Why no API.**

- *It would add no capability the engine lacks.* A command that depends on the state is drawn by a generator that threads the model through `bind:` (the pattern below). Shrinking edits the choice sequence and replays the generator, so a shrunk program is drawn again from the model and is valid by construction. `proper_statem` must re-check preconditions after deleting commands, because its commands are values, not draws. Hypothesis's `RuleBasedStateMachine` is a layer over the same kind of engine as this one. Its rules are drawn as the machine runs, and its shrinking is the engine's. So here an API would be notation, not capability.
- *The pilots needed none of what it adds.* Preconditions, a model, bundles and parallel runs went unused in five libraries. The gaps they did hit were the cleanup of a case's actors and a failure that does not name its step. A state-machine class would not fix the first and is not needed for the second.
- *Parallel runs stay with PropEr,* for the reason already given: a Beamtalk actor's concurrency is a property of the BEAM scheduler, which BUnit cannot replay. ADR 0162's models run them, with the real-time-order check of `beamtalk_test_model`.

**The pattern.** It has four parts. [TestCase: stateful properties](../beamtalk-language-features.md#stateful-properties--a-command-list) has a worked example, `QueueModelTest`, which `just test-learn` runs.

1. **Commands are tagged tuples**, `{#enqueue, 3}` or `{#dequeue, nil}`, so a failure prints a readable program.
2. **One model step method,** `next: model after: command`, answers `{newModel, expectedReply}`. The generator and the check both call it, so the model is written once. Where a second implementation is the model, as in hpack, this method is that implementation's step.
3. **Commands that depend on the state are drawn in the model's state.** A method `commandIn: model` answers the `Arbitrary` of the commands allowed there (`#dequeue` only when the model is not empty). A method `commands: n in: model` binds one command, steps the model and recurses. That is `proper_statem`'s `command/1` and `precondition/2` in one place. Where every command is allowed in every state, as in hpack, `Arbitrary listOf: step` is enough.
4. **The check folds the commands** through the system and the model, and asserts `{i, command, reply}` against `{i, command, expected}`, so a failure names the step and the command. A system that is an actor is spawned inside the check block and stopped in an `ensure:` around the steps.

With a planted disagreement (the model's dequeue takes the last element), the example fails at case 2 of 100 and shrinks to the smallest program that shows it: `#({#enqueue, 0}, {#enqueue, 1}, {#dequeue, nil})`, failing at step 3.

**What would reopen this.** A pilot that needs a command argument only an earlier reply can supply: a stream ID that an HTTP/2 connection allocates, a handle, a registered name the system chooses. The model can predict some of these, and then the pattern still works. For the rest, the first candidate is not a state-machine class. It is `self draw: anArbitrary` inside a check block, Hypothesis's `data.draw()`. It would record the draw on the case's choice sequence, so commands could be drawn from the real system's state and replies as they happen, and shrinking and replay would work unchanged. It would be one `TestCase` method and an engine change, planned as its own issue when that pilot exists. A second reason would be a third library that spawns actors in its cases. Then a per-case cleanup registration, like Go's `t.Cleanup`, would cover the deadline kill that an `ensure:` inside the block misses.

**Follow-ups in the pilots** (not this ADR's work): hpack's `HPACKContextTest` properties should stop their actors; mint's `parts:` helper should stop its socket in an `ensure:`; mint's `testParseChunkSizeOfHexLineIsIdentity` passes a case it cannot check by skipping its assertion, and `assume:` would count those discards.

### 5. Pilot

hpack goes first:

- It has the most randomised tests to replace: eleven seeded loops, with their helpers copied into up to five classes.
- Its laws are pure and clear-cut.
- Its table is the natural first stateful case.
- It is a dependency of mint and buccaneer, so a bug found there helps three repositories.

The order and gates are under Implementation.

### 6. Where it lives: a stdlib core, with domain generators outside it

**Decided (2026-12-19), by the maintainer: split, on Go's model.**

| In the stdlib (the core) | Outside the stdlib |
|---|---|
| The engine (`beamtalk_property`): the choice sequence, the shrinker, the per-case seeds, the replay token | **Domain generators.** HPACK header lists, YAML documents, HTTP requests and responses, H2 and WebSocket frames, query strings |
| `Arbitrary`, with the combinators of decision 2's table. These cover the stdlib's own value classes (`Integer`, `Float`, `Boolean`, `Binary`, `String`, `List`, `Tuple`, `Dictionary`) and the structural combinators (`oneOf:`, `frequency:`, `recursive:base:`, `splitsOf:`, `map:`, `bind:`, `filter:`) | They live first in the library's own `test/` directory, as a sealed class-side generator class (`HPACKGen`, `YamlGen`, …) built from `Arbitrary`'s combinators, beside the tests that use them |
| `TestCase>>forAll:check:`, `forAll:and:check:`, `assume:`, `class propertyCases` | **Later, a shared package** when two or more libraries need the same generators. HTTP/1.1 messages are the likely first case: mint, buccaneer and http all parse or produce them |
| The runner and CLI integration: `--property-seed`, `--property-cases`, `--property-replay`, the environment variables, timeout scaling, the failure section, and the JSON and JUnit fields | |

**The rule for what joins the core.** A generator joins the stdlib only if it produces a stdlib value class, or combines generators without knowing a domain. A generator whose name is a protocol, a format or a library's class stays with that library. A new core generator is a stdlib change, reviewed as one. A domain generator is the library's own test code.

**Why Go is the model.** Go's standard library carries the engine and the runner integration (`testing.F`, `go test -fuzz`, and the seed corpus under `testdata/fuzz`). A fuzz target's arguments are limited to basic types (`[]byte`, `string`, integers, floats, `bool`). Each package's own test decodes those into its domain values, and nothing domain-specific is in `testing`. Here the core plays the role of `testing` plus its basic types, and a library's `HPACKGen` plays the role of a package's fuzz target body. The difference from Go is that `Arbitrary` has structural combinators, so a library composes typed generators rather than decoding bytes, and shrinking follows the composition.

**A shared generator package needs a test-only dependency.** `beamtalk.toml` has only `[dependencies]` today (see the table below). A shared package of HTTP generators, declared there, would become a runtime dependency of every application that uses mint or buccaneer. So the first shared generator package waits for `[dev-dependencies]` (resolved for `beamtalk test` only, outside the runtime closure in `beamtalk.lock`). That is a package-manager feature with its own issue and is not part of this ADR's phases. Until it exists, a library that needs another library's generators copies none: it writes its own, or its tests use the other library's public API to build values.

**What was weighed.** The decision was between a stdlib engine and a separate package for the whole engine. The comparison follows. The split takes the integration rows from A, and from B the rule that domain code does not belong in the stdlib.

**Option A: in the stdlib, beside `TestCase`** (recommended). The engine and `Arbitrary` are in `stdlib/src` and `beamtalk_stdlib`. `forAll:check:` is a `TestCase` method.

**Option B: a separate package.** For example `jamesc/beamtalk-property`, with its own repository and release. A library adds it to `beamtalk.toml`, and its test classes use `self forAll:check:` through a trait or a `PropertyTestCase` subclass.

| | A: stdlib | B: separate package |
|---|---|---|
| **Runner and CLI integration** | Direct. `--property-seed`, `--property-cases` and `--property-replay`, the timeout scaled with the case count, the JSON and JUnit fields, and the "print before shrinking" rule all live in the runner that already owns `testTimeouts` (`beamtalk_test_case`, `beamtalk_test_runner`) | The runner still needs hooks for all of these: a way to pass the run's seed and case count to the test process, a way to scale one test's timeout, and a place in the failure output. Those hooks are stdlib changes for a client that is not in the stdlib. Without them, the flags become package-specific environment variables and the failure output is plain text inside an assertion message |
| **Release coupling** | A fix to a generator or the shrinker ships with a Beamtalk release. Libraries get it when they move to that release | The package releases on its own and can change faster, for example to grow the shrinker's passes. Each package release must still match the runner hooks of the Beamtalk releases it supports |
| **What ships in production images** | One Erlang module and two small classes in every release, never called outside a test. `TestCase`, `TestRunner` and `TestResult` already ship the same way | Nothing. That holds only if the package is a test-only dependency (next row) |
| **How library repos depend on it** | Nothing to declare. A library needs a Beamtalk release with phases 1 and 2 | `beamtalk.toml` has no dev or test dependency section today: `[dependencies]` is all there is (`docs/beamtalk-packages.md`). So a library that uses the package makes it a runtime dependency of every application that depends on that library. Option B therefore needs a new package-manager feature (`[dev-dependencies]`, resolved for `beamtalk test` only and left out of the lock file's runtime closure) before the hpack pilot |
| **One rule for every surface** | The REPL's `run:`, `beamtalk test` and MCP see the same cases (`surface-parity.md`) | The same, once the hooks exist, for any test class whose package declares the dependency |
| **Who maintains it** | The stdlib's owners, under the stdlib's review, its `///` examples (`just test-stdlib-docs`) and its CI | A second repository with its own CI, release machinery and triage, on the model of the library repositories |

**Prior art, by where it lives:**

| Language | Where | Integration |
|---|---|---|
| **Go** | `testing/quick` is in the standard library, but has been frozen for years with no shrinking. Native fuzzing (`testing.F`, `go test -fuzz`, since Go 1.18) is also in the standard library | Fuzzing is built into the test runner: seed corpus in `testdata/fuzz`, failing inputs written there, and flags on `go test`. That integration is what being in the standard library made possible. `testing/quick` shows the other risk: in the standard library, it was too costly to improve |
| **Elixir** | StreamData and `ExUnitProperties` are a separate package, a dev/test dependency. Inclusion in Elixir itself was planned and then not done | It uses ExUnit's seed and `check all` without runner hooks, because Mix has `only: :test` dependencies and ExUnit exposes its seed |
| **Python** | Hypothesis is a separate package | A pytest plugin (`--hypothesis-seed`, the `ci` profile) on pytest's plugin system. The runner was built to be extended by packages |
| **Rust** | `proptest` and `quickcheck` are separate crates, dev-dependencies. `cargo-fuzz` is a separate tool | Through ordinary `#[test]` functions and environment variables (`PROPTEST_CASES`). There are no runner hooks: a failure is a panic with a message |
| **Smalltalk** | SUnit is in the image. Pharo's QuickCheck was a separate package | Loaded into the image beside SUnit |

The pattern: a separate package works where the package manager has test-only dependencies and the runner has an extension point (Mix, pytest, Cargo). It degrades to environment variables and panic messages where the runner has no extension point (Rust). Beamtalk has neither yet. Being in the standard library buys runner integration (Go's fuzzing), at the price of release coupling and a slower rate of change (Go's `testing/quick`).

**What the comparison recommended: A, for the core.** BUnit itself is in the stdlib. Decision 3's rules (fixed seeds, timeout scaling, print before shrinking, replay flag) all live in the runner, and Option B would add the same hooks to the stdlib anyway, plus a package-manager feature, before the first pilot can start. The production cost of A is one module that is never called. *What would change the recommendation:* `[dev-dependencies]` arriving for other reasons, together with a runner extension point (seed, case count, per-test timeout, failure section) that another tool also needs. Then B costs only the package. Phase 1 should keep the engine's Erlang module and the two classes free of runner internals, so that a move to B later is a move of files and not a rewrite. The split keeps that property: the core knows nothing of any domain, and a library's generators know nothing of the runner.

## Prior Art

**QuickCheck** (Haskell, Claessen and Hughes, ICFP 2000; BSD-style). It introduced random properties and shrinking. Shrinking is type-directed: a separate shrink function per type, independent of the generator, so a shrunk value can break the generator's invariant. Quviq's Erlang QuickCheck (commercial) added `eqc_statem` and parallel testing. *Adopted:* the property form and the default of 100 cases. *Not adopted:* type-directed shrinking.

**Hypothesis** (Python, MPL-2.0).
- Shrinking is integrated through a recorded choice sequence. The reducer is described in MacIver and Donaldson, "Test-Case Reduction via Test-Case Generation" (ECOOP 2020).
- `max_examples` defaults to 100.
- Under its `ci` profile, `derandomize` is on, there is no example database, and the failure blob is printed.
- `@reproduce_failure(version, blob)` replays one case.
- `RuleBasedStateMachine` provides stateful tests.

*Adopted:* the engine's design, fixed generation on CI, and the replay token, which is our `@reproduce_failure`. *Not adopted:* the example database, a directory of past failures replayed first. It is per-machine state that CI throws away, and the example test of decision 3 does its job in the repository. *Not adopted:* `RuleBasedStateMachine`. Its rules are drawn during the run on the same kind of engine, so a model threaded through `bind:` gives the same programs and shrinking; no pilot needed its bundles or preconditions (decision 4, phase 6). Its `data.draw()` is the first candidate if a pilot ever needs commands drawn from the real system's replies.

**Hedgehog** (Haskell, BSD-3-Clause; ports to Scala, F# and R). Shrinking is integrated through rose trees: "shrinks obey invariants by construction". It shares integrated shrinking with this ADR's engine. It differs in representation, and a tree shrinks a monadic bind poorly. *Adopted:* the name `Arbitrary` and the combinator vocabulary.

**PropEr** (Erlang, GPL-3.0-or-later, 1.5.0 on hex). The QuickCheck interface, including `proper_statem` and parallel commands; ADR 0162 uses it. *Not adopted for BUnit*, because of the licence: BUnit ships in the stdlib (see Constraints). **PropCheck** (Elixir) wraps PropEr and inherits its licence.

**Triq** (Erlang, Apache). Its last release is 1.3.0, from 2018-09-19. *Not adopted:* it is unmaintained, as ADR 0162 also found.

**StreamData** (Elixir, Apache-2.0, 1.4.0 in 2026-07, maintained).
- Each generator carries its own shrink logic, so shrinking is integrated.
- `check all x <- gen do ... end` (ExUnitProperties).
- `max_runs` defaults to 100.
- The seed defaults to ExUnit's seed, so `mix test --seed N` reproduces a run.

It is the closest permissive model on the BEAM. *Adopted:* the idea of seeding from the test runner's seed, though fixed by default here. *Not adopted:* the library itself (Alternatives).

**qcheck** (Gleam, Apache-2.0 and MIT, 1.0.5 in 2026-08). Integrated shrinking, maintained. *Not adopted* (Alternatives).

**Smalltalk.**
- Pharo has `zeroflag/QuickCheck` on SmalltalkHub, a legacy host. Its API is `For all: generators where: filterBlock check: assertBlock samples: n`. Its licence and maintenance could not be checked: the host answered 503.
- GNU Smalltalk had `mcandre/quicksmash`, archived in 2024 with no licence.
- No maintained Smalltalk property library was found, and SUnit example tests remain the practice.

*Adopted:* the `check:` keyword, which reads well in keyword syntax. The receiver is the test (`self forAll:`), not a global `For`, so the property can use the test's own assertions.

**In this repository.**
- `proptest`, `cargo-fuzz` and ADR 0162 are compared in decision 3's table.
- The Rust corpus tier (ADR 0111) has the same shape: generated inputs, an invariant, and a slow tier off the pull request. It also has the same rule: a fix is proved over the generated corpus, not over the repro.

## User Impact

**Newcomer.** `forAll:check:` reads as English, and a property is an ordinary test method. A failure prints the smallest input, not a random one. The error for a wrong argument names the expected class. `Arbitrary` is discoverable by tab completion and `Arbitrary methods`, and `sample: 5 seed: 1` shows what a generator makes before it is used.

**Smalltalk developer.** It is SUnit with one more message on `TestCase`. Generators are objects built by sending messages, and a property is a block. Nothing in it is new syntax. Pharo's QuickCheck used the same keyword shape.

**Erlang/BEAM developer.** It works like PropEr or StreamData, without the licence question. A generator is a value that can be built in Beamtalk and passed around. `beamtalk_property` is a plain Erlang module, and an EUnit test in a library's `native/test` can call it directly. It is not a replacement for PropEr's `statem` in the runtime.

**Operator.** Nothing changes at run time. The core ships in the stdlib beside `TestCase`: about one module and two small classes, never called outside a test. Domain generators are test code in each library and never ship (decision 6).

**Library author** (hpack, yaml, mint, buccaneer):
- The seeded loops and their copied helpers become one generator class and a few properties.
- A failure is a short value to paste into an example test.
- There is a nightly soak to switch on.

**Tooling developer.** No syntax, AST or codegen change. The LSP sees ordinary sends. `Arbitrary(T)` is a generic type, so the type checker can check `map:` and the check block's parameter like any other block.

## Steelman Analysis

The options not taken are argued in their strongest form under Alternatives Considered. This section is about where the cohorts pull against each other.

### Tension points

- **Engine cost against a library's maturity.** The BEAM veteran's strongest case is: "StreamData and qcheck have years of shrinking heuristics; yours has five passes." It is a fair point: Hypothesis's reducer took years. The answer has two parts. Choice-sequence shrinking is good with few passes, because the passes act on one integer list and not on every type. And the passes can grow behind the same API without changing any test. Phase 0's gate is that the shrinker reaches the minimal case on a set of known bugs (Implementation). If it does not, the design is reconsidered before anything merges.
- **Fixed seeds on a pull request.** The newcomer and the maintainer want a red pull request to be their own change's fault. The language designer wants every run to explore. ADR 0162 settled this for the runtime, and this ADR follows it. Exploring is the nightly soak's job, and `--property-seed random` is one flag away locally.
- **Stateful now or later.** The Smalltalk purist would like a proper `StateMachine` class from day one. The maintainer would rather not freeze an API before two libraries have used the pattern. Decision 4 took the maintainer's side and made the data pattern good enough for the hpack pilot. Phase 6 then found that five libraries needed no more than the pattern, so the class was not added (decision 4).
- **Stdlib or a package** (decision 6). The operator and the Erlang developer would rather keep test machinery out of production images and let it release on its own schedule. The maintainer and the library author would rather have one runner with the flags built in and nothing to declare. The split gives the second group the runner and keeps the first group's cost to one small core. Domain generators, the part that grows and changes fastest, stay out of the stdlib.
- **`setUp` once per test, not per case.** A newcomer may expect a fresh fixture per case, as each test method gets. Per-case `setUp` would make shrinking slow, since it runs a fixture per evaluation. Hypothesis and StreamData also do it once. The documentation says it plainly, and a property that needs a fresh object builds it inside the block.

## Alternatives Considered

### Wrap PropEr

Expose PropEr's generators and `quickcheck/2` to Beamtalk through a stdlib wrapper. The case for it:
- PropEr is already a dependency, already trusted by ADR 0162, and has mature shrinking and `statem` (BEAM veteran).
- One property engine in the repository, not two (maintainer).
- Its `statem` would give a state-machine API for free (language designer). Phase 6 found that the pilots needed none of what it adds (decision 4).

Rejected, because it is not available under the rules this repository has set. BUnit is in the stdlib, which ships. A wrapper would put a GPL-3.0-or-later dependency in the default profile and the release bundle, which breaks condition 3 of the exception. It would also call PropEr from a second module, which breaks condition 2. Every library repository would carry PropEr in its test chain too, a decision for each of those repositories and not for this ADR. If the exception were widened, the engine would still be PropEr's type-directed shrinker, which this ADR also argues against.

### Wrap a permissively licensed Erlang library (Triq)

The case for it: Apache-licensed, an Erlang API close to PropEr's, and already supported by OTP's `ct_property_test`. Rejected: its last release is from 2018, and the dependency rule asks for active maintenance. ADR 0162 rejected it for the same reason. No other maintained, permissive Erlang property library was found.

### Use StreamData through Elixir interop

The case for it:
- Apache-2.0, maintained, integrated shrinking.
- A large user base (about 40 million downloads).
- Its seed already follows the test runner's (BEAM veteran, operator).

Rejected for now:
- It is Elixir. Calling it needs the Elixir runtime in every test node, and ADR 0151's Elixir interop is still Proposed.
- Its `check all` form is a macro, so Beamtalk would use the `check_all/3` function and rebuild the per-case loop, the seed and the failure output around it anyway.
- The stdlib would depend on Elixir for one feature.

If ADR 0151 is accepted and Elixir is present in every test environment, this is worth comparing again against phase 0's engine.

### Vendor Gleam's `qcheck`

The case for it: Apache-2.0 and MIT, maintained, integrated shrinking, and compiled to BEAM modules that Beamtalk can call (language designer, BEAM veteran). Rejected:
- It needs Gleam's standard library alongside it, so vendoring would add two foreign codebases to the stdlib.
- Its generators are written for Gleam's types (records, `Result`, Gleam lists of a single type), and every combinator would need a Beamtalk translation layer.
- A fix to it needs the Gleam toolchain.

The engine it would save is about one module.

### Rose trees in a native engine (Hedgehog / StreamData style)

The case for it: a well-known design with good shrinking for `map:` and the built-ins; each generator's shrink is local and easy to test (language designer). Rejected for the choice sequence:
- It shrinks `bind:` poorly, and `bind:` is how a command list depends on earlier commands (decision 4).
- A tree node is a closure per value, which costs allocation on the BEAM.
- A tree's failure reproduces only from the seed and the case, not from a short token.

### Type-directed shrinking (QuickCheck, Pharo QuickCheck)

A generator and a separate shrinker per class, perhaps through a `shrink` message that each value class answers. The case for it: very Smalltalk, because objects shrink themselves; the simplest engine; and a newcomer can read a shrinker (Smalltalk purist). Rejected: a shrunk value can break the generator's invariant (an even number shrinks to an odd one; a valid HPACK header list shrinks to one the encoder rejects), so the user ends up writing filters or custom shrinkers per generator. The choice sequence gives the same result with no per-class code.

### Keep seeded loops, and add a helper that prints the seed

Keep hpack's pattern, but put `seedRandom:` and a `repeat: n seeded: s do: [:i | ...]` helper in `TestCase` that prints the seed and iteration on failure. The case for it: tiny (an afternoon); it fixes buccaneer's and hpack's worst problem, an unreplayable or uninformative failure; it needs no new concepts (newcomer, maintainer). Not chosen as the end state: it has no shrinking, so a failure is still "iteration 73 of a 300-iteration loop" over a header list of random bytes, and every library still writes its own generators. Its useful part, a printed seed and case, is in decision 3.

### A seed that is random on every pull request (`proptest`'s default)

The case for it: more inputs explored for free, and no fixed seed to maintain. Rejected for BUnit for the reason in ADR 0162 decision 4: a pull request would fail on a case unrelated to its diff, and the person least able to classify it would be holding it. The nightly soak explores.

## Consequences

### Positive
- Beamtalk code gets property tests with shrinking, under the repository's licence, in the language's own terms.
- A failure is a short value and a replay token, and becomes an example test by ADR 0162's rule.
- hpack's eleven seeded loops and their copied helpers become one generator class. buccaneer's unreplayable fuzzer has a replayable, shrinking form available for its pure codecs.
- The same rules apply in the runtime and in the libraries: fixed seeds on the pull request, random seeds nightly with the seed printed, counterexample to example test, and no re-runs to green.
- The engine is a candidate for the in-repository runner that ADR 0162 names as its fallback if the PropEr exception is ever reversed.

### Negative
- An engine to own. The shrinker is the part that is easy to get subtly wrong, and Hypothesis's took years to tune. Phase 0's shrink-quality gate is the check.
- The "simplest value at choice 0" rule binds every built-in generator. A generator that breaks it still shrinks, but to a value that looks less simple.
- A replay token depends on the generator's code. After a generator changes, an old token may replay a different value. The example test, not the token, is what is kept.
- `setUp` runs once per property, not per case, which can surprise someone who expects a fresh fixture.
- Every evaluation runs in a process of its own. That costs a spawn per case (microseconds), and a case cannot leave anything in the test process's dictionary for the next case. That is intended, but it differs from a seeded loop.
- The runner changes: a property context, a wait loop that extends the deadline, and a timeout entry built from the last progress message. This is the part of phase 1 that touches the existing BUnit path.
- Renaming a property test changes its pull-request cases.
- A pull request does not explore. A bug outside the fixed cases is found by the soak, the next morning.
- `beamtalk test` gains three flags and two environment variables, and the JSON output gains fields. `surface-parity.md` is updated.
- The libraries can use properties only from the first Beamtalk release that has phases 1 and 2.

### Neutral
- No syntax, parser, codegen or type-checker change. It is library code in the stdlib.
- `Random` is unchanged. Whether its instance side should advance is a separate issue (decided question 6).
- `proptest`, `cargo-fuzz` and the PropEr models are unchanged.
- The stdlib gains no domain generators. Each library keeps its own in `test/`. A shared generator package waits for `[dev-dependencies]`, which is a package-manager issue outside this ADR (decision 6).
- ADR 0159's budget table and layer table gain no row. A property is a BUnit test.

## Implementation

Each phase ships on its own. `/plan-adr` cuts the issues after acceptance. Effort is S/M/L as in the issue labels.

| # | Phase | Effort | Components | Gate |
|---|---|---|---|---|
| 0 | **Throwaway and measure.** The engine with the five passes, the integer, list, `oneOf:`, `map:`, `bind:` and `filter:` generators, and `forAll:check:`, on a branch that does not merge. Port hpack's `testEncodeDecodeCircularSeeded` and plant three bugs in a local copy of hpack (an off-by-one in `evictToSize:`, a dropped pending resize, a Huffman length error). **Before running anything,** write into the evidence file beside this ADR the shrunk value expected for each planted bug and each shrink target. Then record the cost per case and the shrunk outputs against those expectations. Measure the nested target with and without span tracking (decision 1) | M | throwaway | Each planted bug is found within 100 cases at base seed 0, and shrinks to the value written down for it in advance. A suite of 10 known shrink targets, written down in advance, each reaches its target. (After phase 0 the gate was relaxed to "or within one shrink step of it" until BT-6469 added the three missing passes; it asks for the exact value again.) Examples: "a list whose sum exceeds 100" shrinks to `#(101)`; "a sorted list with a duplicate" shrinks to `#(0, 0)`. One target is nested: "a header list in which some value contains byte 255" shrinks to one header with the simplest name and the value `#[255]`. If that target misses without spans, spans join phase 1 (it did, and they did). 100 cases of the hpack round-trip take under 0.5 s |
| 1 | **Engine and API.** `beamtalk_property.erl`, `Arbitrary` (the table in decision 2), `TestCase>>forAll:check:`, `forAll:and:check:`, `forAll:check:ensure:`, `assume:`, `class propertyCases` and `class propertyCaseLimits`. Per-evaluation workers, the same-failure rule and the discard limit. The runner side of decision 3: the progress messages, the deadline extension and the timeout `fail` entry built from the last message. The failure format and the token. BUnit tests of the engine, including a guard test that pins the values generated for fixed seeds, so a change to generation fails there first (it runs in the OTP window), and the shrink targets from phase 0. `///` examples on every `Arbitrary` message, which run under `just test-stdlib-docs` | L | `runtime/apps/beamtalk_stdlib`, `stdlib/src`, `stdlib/test` | Phase 0's gates, in CI. `just test-stdlib-docs` passes with no new btskip. A property whose case hangs fails at that case with its token. A property killed at its deadline reports its last case in the text, JSON and JUnit output |
| 2 | **CLI, surfaces, JSON and docs.** `--property-seed`, `--property-cases`, `--property-replay` and `--property-timeout-cap`, plus the environment variables, resolved through `Env`. The `test` op's `propertySeed`, `propertyCases` and `propertyReplay` parameters (REPL protocol and MCP), and `run:replay:`. The JSON and JUnit fields. A `docs/development/testing-strategy.md` section on BUnit properties. A `docs/beamtalk-language-features.md` § Testing subsection with run examples. `surface-parity.md` rows for the options on each surface, and the LiveView exception | M | `beamtalk-cli`, `beamtalk_test_runner`, docs | Replaying a token from a planted failure reproduces it, from the CLI, from `run:replay:` and through MCP. A test run twice with the same flags produces identical JSON once the duration fields are removed |
| 3 | **hpack pilot.** Needs a Beamtalk release with phases 1 and 2. In `beamtalk-hpack`: `HPACKGen`, and the eleven seeded loops become properties: integers and strings (`hpacktypes_test.bt`), the Huffman round-trip (`hpackhuffman_test.bt`), add and lookup (`hpacktable_test.bt`), the single-action and encode/decode round-trips and the two resize rejections (`hpacktest.bt`), and the context's three (`hpackcontext_test.bt`). Add `testTablesStayInStep` and the `HPACKContext` against `HPACK` differential property. Delete the copied helpers | M | `jamesc/beamtalk-hpack` | All eleven seeded loops and every copy of their helpers are gone. The phase 0 planted bugs are caught by the new properties. Each failure found becomes an example test before its fix |
| 4 | **Nightly soak.** In the main repository, a `nightly.yml` job beside `models-soak`, through a `beam-suite-*` action and `just test-properties-soak` (`--property-seed random --property-cases 10000 --property-timeout-cap 300`, with a step timeout of its own), triaged by `ci-triage.yml` as a "Nightly" failure. In hpack, a scheduled workflow with the same command | S | `nightly.yml`, `.github/actions`, `Justfile`, hpack's workflows | The soak runs green for ten nights, or its failures are classified |
| 5 | **More libraries,** one issue each. yaml: the generate/parse round-trip and any-text-answers-a-result. mint: the parse helpers, then split-invariance with `Arbitrary splitsOf:`, which needs a scripted `MintSocket` (a library change, decided there). buccaneer: `H2Frame` and WebSocket `Frame` round-trips, and chunked decoding from `HTTP1Socket withBuffer:`. `stress_fuzz.erl` stays: it is a differential, multi-server load test that a property does not replace. Seeding it and printing its failing bytes is a buccaneer issue, not this ADR's. http: `QueryParser` and `HTTPRouter` laws | M each | the library repositories | Each library's properties run in its CI |
| 6 | **The state-machine decision,** by amendment to this ADR, after two of phases 3 and 5 have used the command-list pattern | S (decision) | this ADR | The amendment names the features those pilots needed. *Done (BT-6463):* no API; the features, the comparison and the pattern are in decision 4, and the worked example is in `beamtalk-language-features.md` |

**Single sources of truth.**
- `beamtalk_property` is the only owner of the PRNG state, the choice sequence, the replay token format and the per-case seed derivation.
- `beamtalk-cli`'s `Env` is the only reader of the two environment variables.
- `class propertyCases` and `class propertyCaseLimits` have the same shape as `class testTimeouts`, and the runner reads all three through one helper (`beamtalk_test_case`'s per-selector override lookup), not three copies.
- The runner's wait loop in `run_test_method/5` is the one place a test's deadline is enforced and extended, and the one place the timeout `fail` entry is built.
- The pull-request-fixed, nightly-random rule is stated once, in `testing-strategy.md`, for both ADR 0162 and this ADR.
- Nothing crosses the Rust and Erlang boundary except the CLI passing the run's options to the runner, which the existing run options already do.

### Decided questions

The first draft (2026-12-19) left seven questions open. The maintainer answered all seven the same day, each with the draft's recommendation. They are kept here with their answers.

1. **Facade name.** *Decided:* `Gen` for the facade, `Generator` for the values (decision 2). *Superseded 2026-12-19 (BT-6500):* one class, `Arbitrary`; see the amendment at the top.
2. **Where `forAll:check:` is defined.** *Decided:* on `TestCase` only. In the REPL, use `run:` for a property and `sample:seed:` for a generator (decision 2).
3. **`setUp` per test or per case.** *Decided:* once per property test. A property whose cases change shared state resets that state itself, inside the block (decision 2). A `forAll:fresh:check:` is the extension if a pilot needs per-case fixtures.
4. **Fixed `proptest` seeds on a pull request.** *Decided:* a separate issue, outside this ADR. It would set a fixed `rng_seed` in `proptest_config_default()` and keep the nightly 10,000 cases random. Decision 3's table records the difference until then.
5. **A coverage-guided soak.** *Decided:* not now. The soak of decision 3 is random, not coverage-guided. Reconsider after six months of soak results.
6. **A reproducible stream from `Random`** (an instance side that answers a value and a new `Random`). *Decided:* a separate issue, because it changes documented behaviour. This ADR's engine does not need it.
7. **How library soak failures are triaged.** *Decided:* in phase 4, from hpack's first month: either each library's own workflow, or a shared reusable workflow in this repository.

### Open questions

None. Decision 6, the last open question, was decided on 2026-12-19 (the split). The independent review ran the same day and its findings are in this text; the ADR was accepted on 2026-12-19.

## Implementation Tracking

**Epic:** BT-6448
**Issues by phase:**
- Phase 0 (throwaway and measure): BT-6449
- Phase 1 (engine and API): BT-6450 (`beamtalk_property`), BT-6451 (`Generator` and `Gen`), BT-6452 (`forAll:check:` and its workers), BT-6453 (runner progress and timeout report)
- Phase 2 (CLI, surfaces, docs): BT-6454 (property options on every surface), BT-6455 (docs)
- Phase 3 (hpack pilot): BT-6457
- Phase 4 (nightly soak): BT-6456 (main repository), BT-6458 (hpack)
- Phase 5 (more libraries): BT-6459 (yaml), BT-6460 (mint), BT-6461 (buccaneer), BT-6462 (http)
- Phase 6 (state-machine decision): BT-6463

**Follow-up:** BT-6469 (done: the three shrink passes phase 0 found missing: reorder sibling spans, lower equal choices together, switch a `oneOf:` alternative)
**Related:** BT-6464 (fixed `proptest` seeds on a pull request, decided question 4), BT-6465 (a reproducible stream from `Random`, decided question 6)
**Status:** In progress. Done: phases 0, 1 and 2, phase 3 (hpack #22), phase 4 in the main repository (BT-6456) and in hpack (hpack #23), and phase 5 (yaml #23, mint #31, buccaneer #84, http #65). Phase 6: decision 4 amended 2026-12-20 (BT-6463), no state-machine API. BT-6498 simplified the engine and runner code with no change to these decisions.

## Migration Path

No user code changes. In the libraries, phases 3 and 5 replace hand-rolled seeded loops with properties in the same pull request that adds them. Each replaced loop's law is kept by a property, and its seed is not kept.

## References
- Evidence: [phase 0 throwaway engine on hpack](0163-property-tests-evidence.md) (BT-6449): planted bugs, the ten shrink targets, spans, the evaluation budget and cost
- Related ADRs: [ADR 0162](0162-model-based-and-fault-injection-tests-for-the-concurrent-cores.md) (PropEr model tests; decisions 4, 5 and 6 reused), [ADR 0159](0159-how-tests-are-built-split-and-run.md) (budgets, timeouts), [ADR 0014](0014-beamtalk-test-framework.md) (BUnit), [ADR 0011](0011-robustness-testing-layered-fuzzing.md) (fuzzing and proptest), [ADR 0151](0151-elixir-interop-and-mix-backed-packages.md) (Elixir interop), [ADR 0153](0153-remove-class-variables.md) (class methods and their blocks run in the caller), [ADR 0111](0111-lowered-ir-verifier-for-state-threading.md) (corpus tier)
- Related issues: BT-6417, BT-6430 to BT-6433 (races found by ADR 0162's models), BT-6056 (`Env`), BT-6080 (BUnit per-test timeout)
- Documentation: `docs/development/testing-strategy.md` (§ Property Testing (Nightly Extended), § Fuzzing, model tests), `docs/development/architecture-principles.md` (dependency rule; PropEr exception), `docs/beamtalk-principles.md` §4
- Library repositories: `jamesc/beamtalk-hpack` (`test/hpacktest.bt`, `test/hpacktypes_test.bt`), `jamesc/beamtalk-yaml`, `jamesc/beamtalk-http`, `jamesc/beamtalk-mint` (`src/mint_http1.bt`), `jamesc/beamtalk-buccaneer` (`test/stress/stress_fuzz.erl`)
- Hypothesis: settings and CI profile <https://hypothesis.readthedocs.io/en/latest/reference/api.html>, stateful <https://hypothesis.readthedocs.io/en/latest/stateful.html>, integrated shrinking <https://hypothesis.works/articles/integrated-shrinking/>; MacIver and Donaldson, "Test-Case Reduction via Test-Case Generation: Insights from the Hypothesis Reducer", ECOOP 2020
- Hedgehog: <https://github.com/hedgehogqa/haskell-hedgehog>
- QuickCheck: Claessen and Hughes, "QuickCheck: A Lightweight Tool for Random Testing of Haskell Programs", ICFP 2000
- PropEr: <https://github.com/proper-testing/proper>; PropCheck: <https://hex.pm/packages/propcheck>; Triq: <https://hex.pm/packages/triq>
- StreamData: <https://hex.pm/packages/stream_data>, <https://stream-data.hexdocs.pm/ExUnitProperties.html>
- qcheck (Gleam): <https://hex.pm/packages/qcheck>, <https://qcheck.hexdocs.pm/>
- Pharo QuickCheck: <http://smalltalkhub.com/zeroflag/QuickCheck/>; quicksmash (GNU Smalltalk): <https://github.com/mcandre/quicksmash>
- Survey: "The sad state of property-based testing libraries" <https://stevana.github.io/the_sad_state_of_property-based_testing_libraries.html>
