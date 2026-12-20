# ADR 0163 Evidence: A Throwaway Property Engine on hpack

> **Amendment 2026-12-19 (BT-6500):** the stdlib classes `Gen` and `Generator` that [ADR 0163](0163-property-based-testing-in-bunit.md) names were merged into one class, `Arbitrary`, because both names were too generic for a shared package namespace. This file is a snapshot, so the throwaway engine's own terms are unchanged, but the stdlib API in it is written with the new name.

This file holds the phase 0 measurements behind [ADR 0163](0163-property-based-testing-in-bunit.md) (BT-6449). It is a snapshot. It is not kept up to date. Decision numbers below are the ADR's.

The file was written in two commits. The first holds only the design of the experiment and the expected results (the [Pre-registration](#pre-registration) section), committed before the engine was built or any property was run. The second adds the [Results](#results). The pre-registration section is not edited after the first commit; where a result differs from it, the Results section says so.

## Pre-registration

### The engine

A throwaway engine, `bt_prop.erl`, kept on a branch that does not merge. It follows decision 1 and decision 3:

- **Choices.** `draw(N)` answers an integer in `[0, N)`. On a fresh case it comes from SplitMix64 with rejection sampling, and is recorded. On a replay it comes from the recorded sequence; past the end it answers 0; a recorded choice `>= N` makes the replay invalid (it counts as "does not fail").
- **Seeds.** Case *i* (1-based) of a property is seeded with the first 8 bytes, big-endian, of `sha256(<<"bt-prop-v1", Base:64, Class, 0, Selector, 0, K:32, I:32>>)`. The base seed is 0 and *k* is 1.
- **Each evaluation** (fresh case or shrink attempt) runs generation and the check block in a fresh, monitored process, killed after 1,000 ms.
- **A failure** is the block raising or answering `false`. Its signature is `{Class, Kind}`: the `#beamtalk_error{}` kind, or the Erlang class and the head of the reason. The raising method is not part of the signature in the throwaway. A shrink is accepted only if it fails with the same signature and its consumed choice sequence is smaller in shortlex order.
- **Shrink passes**, repeated until a round makes no progress, or 2,000 evaluations, or 10 s:
  1. delete a block of 8, 4, 2, 1 choices at every position;
  2. set a block of 8, 4, 2, 1 choices to zero;
  3. minimise each choice by binary search towards 0 (try 0, then bisect);
  4. decrement a choice and delete the 8, 4, 2 or 1 choices after it;
  5. sort a block of 8, 4 or 2 choices.
- **The span pass (optional, a flag).** Each generator call records the start and end of its choices. A list element's span starts at its "continue" flag. When the flag is on, each round first tries deleting each span, largest first, then zeroing each span.

### The generators

| Generator | Choices | Simplest |
|---|---|---|
| `integerFrom: lo to: hi`, `lo >= 0` | `lo + draw(hi - lo + 1)` | `lo` |
| `integerFrom: lo to: hi`, `hi <= 0` | `hi - draw(hi - lo + 1)` | `hi` |
| `integerFrom: lo to: hi`, `lo < 0 < hi` | `c := draw(2m + 1)` with `m = max(-lo, hi)`, zigzag `0, 1, -1, 2, -2, ...`; out of range is invalid | `0` |
| `integer` | `k := draw(16)`: `k < 12` gives magnitudes up to 2^7, `k < 15` up to 2^16, else 2^64; then the zigzag over that magnitude | `0` |
| `listOf: g minSize: a maxSize: b` | before each element past `a` and below `b`, a flag `draw(5)`: 0 stops, 1 to 4 continue | the shortest |
| `oneOf: gs`, `elements: xs` | `draw(size)` | the first |
| `tuple: gs` | each component in order | each component's simplest |
| `map:`, `bind:` | no choice of their own | |
| `filter:` | up to 3 attempts, each drawing afresh; then the case is invalid (discarded) | |
| `constant:` | none | |

`elements:`, `tuple:` and `constant:` are not in the issue's list. They are added because they are one line each and the hpack generators read better with them.

### hpack, the generators and the two properties

hpack is a local clone of `jamesc/beamtalk-hpack` at `be33f8b` (0.1.2), with the engine in `native/`. Nothing is pushed to hpack. The generators are the ADR's `HPACKGen`, written with the throwaway's combinators:

- `headerName`: `oneOf: {elements: #(":method", ":path", "content-type", "x-a"), asciiString}`, where `asciiString` is a list of at most 12 bytes in `32..126`, as a `Binary`;
- `headerValue`: a list of at most 16 bytes in `0..255`, as a `Binary`;
- `action`: `elements: #(#store, #store_name, #no_store, #never_store)`;
- `actionHeader`: `tuple: {action, headerName, headerValue}`;
- `headerBlock`: `listOf: actionHeader maxSize: 6`.

**P1, the port of `testEncodeDecodeCircularSeeded`.** `forAll: (listOf: headerBlock maxSize: 10)`. Both tables are made once per case with `HPACK newTable: 500 huffman: #always` and threaded through the blocks, as the seeded loop threads them through its 100 iterations. For each block: encode, decode, assert the decode answered `#ok`, and assert the decoded headers equal the plain headers. One deviation from the seeded loop: the seeded loop's tables are `huffman: #never`, so it could not see a Huffman bug. Every check is an assertion, so every failure of P1 has the same signature unless something raises.

**P2, tables in step** (the ADR's example 2, extended). `forAll: (listOf: step maxSize: 20)`, where `step` is `oneOf: {headerBlock map: [{#block, hs}], (integerFrom: 0 to: 500) map: [{#resize, n}]}`. Both tables are `HPACK newTable: 500` (`#never`), made once per case. A resize step resizes the encoder and then asserts `enc size <= enc maxTableSize`. A block step encodes and decodes as P1 does, then asserts `dec entries = enc entries` and `size <= maxTableSize` on both tables. The resize bound is 500, not the ADR's 512 over a 256 table: a size update above the decoder's protocol maximum is a protocol error in correct code (`HPACK decodeResize:table:`), so the ADR's example 2 would fail on a correct hpack. That is a fix for phase 3, recorded here before running.

Why two properties: the encoder and the decoder share `HPACKTable`, so a bug in the table that both sides run the same way cannot show in a round-trip. The ADR's example 1 alone would miss planted bugs A and B below. P2's in-step and size checks are what catch them.

### The planted bugs

One at a time, each against an otherwise unchanged hpack.

| Bug | The change |
|---|---|
| **A**: off-by-one in `evictToSize:` | In its helper `dropOldest:size:target:`, a fencepost: before dropping the oldest entry, it checks whether the size *after* the drop fits, and if so returns without dropping it. So eviction always stops one entry short and the table ends above its target |
| **B**: dropped pending resize | `HPACK encode:table:` pops the pending resizes from the table but emits no dynamic size update (`prefix := #()`). The encoder has evicted to its new maximum; the decoder is never told |
| **C**: Huffman length error | `HPACKTypes encodeBytes:huffman:` writes the Huffman string's length prefix from the plain byte count, not the encoded byte count |

### Expected results

Each planted bug runs P1 and P2 at 100 cases, base seed 0, with and without spans.

| Bug | Found by | Expected shrunk value | Not found by |
|---|---|---|---|
| A | P2, within 100 cases | `#(#(#block, #(#(#store, ":method", #[]))), #(#resize, 0))`: store one header, then resize to 0; the encoder keeps the 39-byte entry under a maximum of 0 | P1 (no resizes; a table filled past 500 bytes evicts the same wrong way on both sides) |
| B | P2, within 100 cases | `#(#(#resize, 0), #(#block, #(#(#store, ":method", #[]))))`: resize to 0, then store one header; the encoder stores nothing under a maximum of 0, the decoder still has 500 and stores it | P1 (no resizes) |
| C | P1, within 100 cases | `#(#(#(#store, ":method", #[0])))`: one block, one header, value byte 0, whose Huffman code is 13 bits, so 2 bytes claimed as 1 | P2 (`#never` tables) |

`":method"` is the first `elements:` name, so its index into the static table is used and only the value is a literal. `#[]` is the empty `Binary` and `#[0]` the one-byte `Binary` holding 0.

### The ten shrink targets

Pure properties, no hpack. Each runs at 100 cases, base seed 0, with and without spans, except T10, which runs 1,000 cases because a byte of 255 is rare (about 5% of cases have one).

| # | Generator | Fails when | Expected shrunk value | What it exercises |
|---|---|---|---|---|
| T1 | `listOf: (integerFrom: 0 to: 1000) maxSize: 10` | sum > 100 | `#(101)` | deleting elements, binary search |
| T2 | `(listOf: (integerFrom: 0 to: 10) maxSize: 10) map: sort` | two adjacent elements are equal | `#(0, 0)` | `map:`, zeroing |
| T3 | `integer` | x > 100 | `101` | the size class choice and the zigzag under binary search |
| T4 | `listOf: integer maxSize: 10` | size >= 3 | `#(0, 0, 0)` | zeroing whole elements |
| T5 | `(integerFrom: 0 to: 10) bind: [:n \| (listOf: (integerFrom: 0 to: n) maxSize: 5) map: [:l \| {n, l}]]` | some element >= 5 | `{5, #(5)}` | `bind:` |
| T6 | `(integerFrom: 0 to: 1000) filter: [:x \| x isEven]` | x >= 50 | `50` | `filter:` under binary search |
| T7 | `oneOf: {integerFrom: 0 to: 100, (listOf: (integerFrom: 0 to: 9) maxSize: 20) map: [:l \| l size]}` | x >= 5 | `5`, from the first alternative | `oneOf:` |
| T8 | `tuple: {integerFrom: 0 to: 100, integerFrom: 0 to: 100}` | x + y >= 10 | `{0, 10}` | moving a value to 0 while another keeps the failure |
| T9 | `listOf: (integerFrom: 0 to: 1000) maxSize: 10` | it holds two different values | `#(0, 1)` | sorting a block |
| T10 | `listOf: actionHeader maxSize: 6` (hpack's generator) | some header's value contains 255 | `#(#(#store, ":method", #[255]))` | nested, variable-length elements |

Risks written down in advance: T3 and T6 bisect over a failing set that is not an interval of choices (odd zigzag choices for T3, even choices for T6), so binary search may stop one or two above the minimum. T1 can stop at a list of two elements that each are at most 100 (such as `#(51, 50)`), because no pass moves value from one element to another; that needs every early failing case to hold one element above 100.

### The spans decision rule

The nested target T10 is run at base seed 0 with and without the span pass. As the ADR says, if it misses the expected value without spans, spans are in BT-6450 (phase 1). As supporting evidence, T10 is also run at base seeds 1 to 19, with and without spans, and the hit count is recorded. If spans hit at seed 0 without being needed there, but the no-span hit count over the 20 seeds is lower than the span hit count, the recommendation is still to include spans.

### Cost

P1 and P2 are each run at 100 cases on a correct hpack, with no failure. The time recorded is the engine's own wall-clock time for the property (generation, the per-evaluation processes and the checks), on this machine, three runs. The target for P1 is under 0.5 s.

## Results

The pre-registration above was committed as `30a1300` (2026-12-19 10:26 UTC) before the engine was written. The engine, the harness, the bug patches and every raw report are on the branch `claude/bt-6449-phase0-throwaway-engine` (`scratch/adr0163-phase0/`), which is not merged.

**Setup.** A 4-core Linux container, OTP 28, `beamtalk 0.10.0-edge+5de81a6`, hpack at `be33f8b`. Each run is `beamtalk test -j 1` on the one property file.

**Changes after the pre-registration.** One engine defect showed in the first smoke run and was fixed before the measured runs. `Arbitrary integer`'s 64-bit class asks for `draw(2^65 + 1)`; rejection sampling over one 64-bit word then never accepts, and T4 hit the 1 s case limit. The fix draws as many 64-bit words as the bound needs. It leaves every bound up to 2^64 drawing exactly as before. Every other smoke result equals the measured one. After the main runs, two switches were added that do not change generation: `BT_PROP_REPLAY` (evaluate one given choice sequence) and `BT_PROP_BUDGET` (the evaluation budget). Nothing in the pre-registration was changed.

### Gate summary

| Gate (ADR phase 0) | Without spans | With spans |
|---|---|---|
| Each planted bug found within 100 cases at base seed 0 | Met: A and B by P2 at case 11, C by P1 at case 1 | Met (same cases) |
| Each planted bug shrinks to its pre-registered value | **1 of 3** (C) | **2 of 3** (A, C) |
| The 10 shrink targets reach their values at base seed 0 | **8 of 10** (misses T9, T10) | **8 of 10** (misses T2, T9) |
| 100 hpack round-trip cases under 0.5 s | Met: 0.09 to 0.14 s | Met |

The shrink-quality gate is not met as written, with or without spans. Every pre-registered value that was missed was replayed and does fail (below). So the misses are the shrinker's, not the predictions'. They fall into three kinds, each a known Hypothesis reducer pass that the five passes lack (see [What BT-6450 should add](#what-bt-6450-should-add)).

### Planted bugs, base seed 0, 100 cases

| Bug | Found by, at case | Not found by | Shrunk without spans | Shrunk with spans |
|---|---|---|---|---|
| A | P2, case 11 | P1 (as predicted) | `#(#(#block, #(h, h)), #(#resize, 0))`: **miss**, two headers where one suffices (17 choices against 12). 418 evaluations, 0.014 s | `#(#(#block, #(h)), #(#resize, 0))`: **hit**. 598 evaluations, 0.016 s |
| B | P2, case 11 | P1 (as predicted) | `#(#(#block, #(h)), #(#resize, 0), #(#block, #()))`: **miss** (15 choices against 12). 393 evaluations, 0.013 s | the same: **miss**. 818 evaluations, 0.022 s |
| C | P1, case 1 | P2 (as predicted) | `#(#(#(#store, ":method", #[0])))`: **hit**. 210 evaluations, 0.012 s | **hit**. 239 evaluations, 0.010 s |

Here `h` is `#(#store, ":method", #[])`. Every failure of P1 and P2 had the signature `{error, assertion_failed}`, so the same-failure rule never rejected a shrink here.

**Replays of the pre-registered values.** Each expected sequence was replayed with `BT_PROP_REPLAY`. On its bug, each fails P1 or P2 as predicted, with the signature `{error, assertion_failed}`. On a correct hpack, each passes. So B's expected value, a resize to 0 before one stored header, is a real counterexample, smaller than the one found. Reaching it needs the resize moved before the block. No pass reorders.

**Over base seeds 0 to 19** (with the 2,000-evaluation budget):

| Bug | Found (latest failing case) | Hits without spans | Hits with spans |
|---|---|---|---|
| A | 20 of 20 (case 11) | 2 of 20 | 12 of 20; 14 of 20 with a 20,000 budget |
| B | 20 of 20 (case 13) | 3 of 20 | 8 of 20; unchanged with a 20,000 budget |
| C | 20 of 20 (case 2) | 19 of 20 (one run stops at a literal name `"["` with an empty value, the same length and a larger choice) | 20 of 20 |

A's misses without spans keep extra stored headers or an extra empty block. Its misses with spans are a different counterexample, `#(#(#resize, 39), #(#block, #(two headers)))`, the same reordering problem as B.

### The ten shrink targets

Base seed 0, then the hit count over base seeds 0 to 19. "Max evaluations" is the most any of the 40 runs used.

| # | Expected | Seed 0, no spans | Seed 0, spans | Hits over 20 seeds (no spans / spans) | Max evaluations | Notes |
|---|---|---|---|---|---|---|
| T1 | `#(101)` | hit | hit | 20 / 20 | 90 | |
| T2 | `#(0, 0)` | hit | **`#(4, 4)`** | 8 / 3 | 154 | misses are `#(n, n)`: no pass lowers two equal choices together |
| T3 | `101` | hit | hit | 17 / 17; 20 / 20 with a 20,000 budget | 2,000 | the 3 misses hit the budget; with 20,000 they reach `101` after 693 to 1,027 accepted shrinks |
| T4 | `#(0, 0, 0)` | hit | hit | 20 / 20 | 209 | |
| T5 | `{5, #(5)}` | hit | hit | 20 / 20 | 116 | `bind:` shrank cleanly |
| T6 | `50` | hit | hit | 20 / 20 | 149 | the risk written down did not happen |
| T7 | `5`, first alternative | hit | hit | 16 / 16 | 326 | misses are `5` from the second alternative (a 5-element list): lowering the `oneOf:` index reinterprets the alternative's choices |
| T8 | `{0, 10}` | hit | hit | 20 / 20 | 43 | |
| T9 | `#(0, 1)` | **`#(1, 0)`** | **`#(1, 0)`** | 0 / 0 | 126 | the sort pass sorts adjacent choices, but each element is preceded by its list flag, so it never sorts the elements |
| T10 | `#(#(#store, ":method", #[255]))` | **three headers** | hit | 10 / 20 | 794 | without spans, the stored empty headers before the 255 stay |

T10 was found at case 31 of 1,000 at seed 0.

### The spans decision

**BT-6450 (phase 1) should include the span pass.** At base seed 0, T10 misses without spans (it keeps two extra headers) and hits with them. That is the ADR's own rule. Over 20 seeds, T10 goes from 10 to 20 hits, and planted bug A from 2 to 12 (14 with a larger budget). The pass is cheap to build: the engine already interprets the generator tree, and the throwaway records spans with a few lines in its generator walk.

Spans are not free, and they do not fix everything:

- They spend more evaluations (up to 794 against 490 for T10), and they ran into the 2,000 budget in 5 of the 60 bug runs with spans, against 2 of the 60 without.
- They made T2 worse (8 to 3 hits of 20): an early span deletion leads to a different local minimum `#(n, n)`. That needs the duplicate-lowering pass below, not fewer spans.
- They do not help with reordering (B, T9) or with switching a `oneOf:` alternative (T7).

### The evaluation budget

The ADR's 2,000-evaluation limit was hit in 7 runs (A with spans at 3 seeds, B at 4) and 6 T3 runs, always in under 0.3 s of wall time. Rerun with a 20,000 budget, every one reached a fixpoint in 2,000 to 4,100 evaluations and under 0.3 s, and all of A's and T3's reached their expected values. At these costs the 10 s time limit is the one that should bind. **BT-6450 should raise the evaluation limit to at least 20,000** (or drop it and keep the time limit and the test's remaining time).

### Cost

| Run | 100 cases (correct hpack, no failure) |
|---|---|
| P1, the hpack round-trip, base seed 0, three runs | 0.092, 0.096 and 0.142 s |
| P1 over all 42 passing runs (seeds 0 to 19, both span modes, three repeats) | 0.077 to 0.142 s, median 0.097 s |
| P2 over the same runs | 0.010 to 0.023 s |

So **100 round-trip cases cost about 0.1 s**, about 1 ms per case including a fresh process per evaluation, under the 0.5 s target. Shrinking took at most 0.26 s in any run.

### Findings for later phases

- **A round-trip alone misses table bugs** (phase 3, BT-6457). The encoder and the decoder share `HPACKTable`, so a table bug that both sides run the same way (A) or a resize the decoder is never told about (B) round-trips fine. P1 did not find either in 100 cases at any of 20 seeds. hpack's phase 3 properties need P2's checks: `dec entries = enc entries` after each block, and `size <= maxTableSize` on both tables after each step.
- **The ADR's example 2 fails on a correct hpack** (phase 3). With 256-byte tables and resizes up to 512, it shrinks to `#(#(#resize, 257), #(#block, #()))` with "Expected ok, got error": a size update above the decoder's protocol maximum is a protocol error. Resizes must be bounded by the decoder's protocol maximum. The ADR's text should get the same fix when phase 3 lands.
- **The same-failure rule was never exercised:** every hpack failure was `assertion_failed`. A test of the rule needs a planted bug that fails two different ways.

### What BT-6450 should add

The misses are of three kinds. Each is a pass in Hypothesis's reducer, and each acts on the choice sequence and spans, so none changes the API or the "simplest at choice 0" rule.

1. **Reorder sibling spans**: swap or sort adjacent spans of one list by their choice subsequences. This is the missing move in B (the resize before the block), A with spans and T9.
2. **Lower equal choices together**: find choices with the same value and binary-search them down as one. This is T2's `#(n, n)`.
3. **Switch an alternative and zero its span**: when lowering a `oneOf:` index, also zero (or delete) the span of the alternative it selected. This is T7.

And two engine changes:

4. **The integer encoding.** With `Arbitrary integer`'s size class and zigzag, a value in a large class cannot move to a smaller class (the old choice is out of the new bound, so the replay is invalid), and bisection over zigzag choices is not monotone. T3 needed up to 1,000 accepted one-step shrinks. Drawing the magnitude and then the sign, and clamping rather than invalidating when the class shrinks, fixes both.
5. **The evaluation budget**, as above.

Whether the gate needs these five before phase 1 merges, or the misses are accepted with these passes filed as the first extensions, is the maintainer's call. The engine design itself held: integrated shrinking through `bind:`, `filter:`, `map:` and `oneOf:` worked with no per-type code, and its cost is well inside the budget.

## After BT-6469: the three added passes

Added later, by BT-6469. The sections above are unchanged.

`beamtalk_property` (BT-6450) shipped without the three passes above. BT-6469 adds them, run after the five block passes in each round:

- **Lower equal choices together.** Every copy of a repeated non-zero choice moves to the same smaller value: 0 first, then a binary search.
- **Reorder sibling spans** (a span pass). Spans with the same parent that follow one another are put in the order that makes the sequence smallest: X before Y when X's choices followed by Y's are smaller than the reverse. If that order does not fail, each pair is swapped. Shortlex order of the siblings themselves is the wrong order: a resize's 3 choices `1, 1, 0` are shorter than a block's but must follow it, since the block starts `1, 0`.
- **Switch a `oneOf:` alternative.** The engine records where each `oneOf:` drew its index. The pass lowers the index and zeroes, or deletes, the choices the old alternative drew.

Each pass keeps the same-failure rule and the evaluation budget. The measurements below use the engine itself, `beamtalk_property` with spans on, at its default options (a 20,000-evaluation budget). The "before" column is `beamtalk_property` as BT-6450 merged it.

**Setup.** A Linux container, OTP 28, `beamtalk 0.10.0-edge+d4994bf`. The shrink targets run in EUnit (`beamtalk_property_tests`). The planted bugs run in the phase 0 harness on hpack `be33f8b`, with `bt_prop` replaced by a shim over a copy of the engine.

### Shrink targets

| # | Expected | Seed 0, before | Seed 0, after | Hits over seeds 0 to 19, before / after | Max evaluations after |
|---|---|---|---|---|---|
| T1 | `#(101)` | hit | hit | 20 / 20 | 47 |
| T2 | `#(0, 0)` | **`#(6, 6)`** | hit | 4 / 20 | 69 |
| T3 | `101` | hit | hit | 20 / 20 | 27 |
| T4 | `#(0, 0, 0)` | hit | hit | 20 / 20 | 137 |
| T5 | `{5, #(5)}` | hit | hit | 20 / 20 | 59 |
| T6 | `50` | hit | hit | 20 / 20 | 65 |
| T7 | `5`, first alternative | hit | hit | 20 / 20 | 157 |
| T8 | `{0, 10}` | hit | hit | 20 / 20 | 19 |
| T9 | `#(0, 1)` | **`#(1, 0)`** | hit | 0 / 20 | 64 |
| T10 | `#(#(#store, ":method", #[255]))` | hit | hit | 20 / 20 | 146 |

All 10 reach their pre-registered value at base seed 0 and at every seed from 0 to 19. Every target's shrink takes at most 2 ms.

T7 already hit at every seed before BT-6469: magnitude-then-sign integers fixed its misses. The switch pass is still tested on its own: `switch_alternative_and_zero_its_span_test` starts from a sequence that the other passes leave at `{c, 2, 3}` and that the switch pass takes to `{b, 0, 0}`. Each pass has such a test, and each test fails with its pass removed.

### Planted bugs

| Bug | Found (latest failing case) | Seed 0, before | Seed 0, after | Hits over seeds 0 to 19, before / after |
|---|---|---|---|---|
| A | 20 of 20 (case 11) | hit | hit | 14 / 20 |
| B | 20 of 20 (case 13) | **`#(#(#block, #(h)), #(#resize, 0), #(#block, #()))`** | hit | 8 / 20 |
| C | 20 of 20 (case 2) | hit | hit | 20 / 20 |

B now reaches `#(#(#resize, 0), #(#block, #(h)))`. From the old shrunk value, swapping the first and last steps gives `#(#(#block, #()), #(#resize, 0), #(#block, #(h)))`, which fails the same way; the span pass then deletes the leading empty block. A's 6 misses before were a resize followed by a block of two stored headers, such as `#(#(#resize, 39), #(#block, #(h1, h2)))`. Replayed, the swapped order fails with the same signature; the reorder pass now finds it, and the other passes take it to `#(#(#block, #(h)), #(#resize, 0))`.

### Cost

The slowest shrink in any of these runs was planted bug B: 3,289 evaluations and 133 ms, inside the 20,000-evaluation and 10 s budget. Before, B's slowest was 3,294 evaluations and 169 ms.

### The gate

With the three passes, the phase 0 gate holds as first written: every planted bug and every shrink target reaches its pre-registered value at base seed 0. ADR 0163's gate is restored to "the pre-registered value".

## Phase 6: what the pilots wrote by hand

Phase 6 (BT-6463) read the property tests of the five pilot libraries on their `main` branches on 2026-12-20, after these pull requests merged: hpack #22 (BT-6457) and #23 (its soak), mint #31 (BT-6460), buccaneer #84 (BT-6461), http #65 (BT-6462) and yaml #23 (BT-6459). It looked for command lists, model state, preconditions, references to earlier results and hand-written shrinking. ADR 0163 decision 4 draws its conclusion from this section.

### Per pilot

| Pilot | Property files | Stateful properties | What they write by hand |
|---|---|---|---|
| hpack | `test/hpacktest.bt`, `hpackcontext_test.bt`, `hpacktable_test.bt`, `hpacktypes_test.bt`, `hpackhuffman_test.bt`; generators in `test/fixtures/hpackarbitrary.bt` | `testTablesStayInStep` and `HPACKContextTest testMatchesFunctionalApi` fold a mixed command list, `HPACKArbitrary step` (`{#block, headers}` or `{#resize, n}`, up to 20). `testEncodeDecodeCircular`, `testSingleActionCircular`, `HPACKContextTest testRoundTrip` and `testSingleActionRoundTrip` fold a list of one kind of command (header blocks) | The step generator (an `oneOf:` of two `map:`s); a dispatch on the tag; the threading of two tables (`enc`, `dec`) or of an actor and a table (`ctx`, `t`); assertions after every step. No model: the second side is the oracle. The one constraint, a resize no larger than the decoder's protocol maximum of 500, holds in every state, so it is the generator's range |
| mint | `test/mint_property_test.bt`; `test/fixtures/mint_arbitrary.bt`, `mint_scripted_socket.bt` | `testResponseParsesTheSameHoweverItIsSplit`: a response and a split of its bytes (`bind:` into `Arbitrary splitsOf:`), answered one read at a time by `MintScriptedSocket` | The scripted socket, an `Actor` spawned in every evaluation and stopped after the read (not in an `ensure:`). The oracle is the same response read whole. No commands, no model |
| buccaneer | `test/http2/h2frame_property_test.bt`, `test/http1/http1chunked_property_test.bt`, `test/websocket/frame_property_test.bt` | None. `testReadingInPiecesDecodesToTheBody` loops `readData:` with a generated limit until the body is read, but the system drives that loop, not a generated list | The expected body is in the generated case |
| http | `test/query_parser_property_test.bt`, `test/httprouter_property_test.bt` | None | `HTTPArbitrary patternAndPath` generates the expected bindings with the path |
| yaml | `test/yaml_property_test.bt` | None | Round trips and totality |

No pilot wrote a state-dependent precondition, a model distinct from a second implementation, a reference to an earlier result, any shrinking code or a parallel run.

### Two smaller findings

- **Actors made in a case leak.** `spawn` and `spawnWith:` start an unlinked actor, which the worker's kill does not reach. hpack's three `HPACKContextTest` properties never stop their actors; mint stops its socket, but a raising case skips the stop. A scratch package measured it on edge `0.10.0-edge+635ae17` with `beamtalk test --jobs 1`, as the change in `erlang:system_info(process_count)` across one `forAll:check:`, less the change for a property that spawns nothing (1):

  | Property body | Processes left |
  |---|---|
  | `b := Box spawn. b bump. true`, 100 passing cases | 100 |
  | the same, failing from case 1 and shrinking (`self assert: i < 50`) | 24 |
  | `b := Box spawn. [b bump. self assert: i < 50] ensure: [b stop]`, failing and shrinking | 0 |
  | `b := Box spawn. [b bump. true] ensure: [b stop]`, 100 passing cases | 0 |

  An `ensure:` inside the check block does not run when the engine kills the worker at the case deadline.
- **A skipped assertion is not a discard.** mint's `testParseChunkSizeOfHexLineIsIdentity` asserts only when the line is short enough, so a long line passes without a check. `self assume:` would count it under the discard limit.

### The pattern, tried

A model-based property of a bounded stack actor, and the `Queue` example now in `beamtalk-language-features.md` § Stateful properties, both draw each command in the model's state with `bind:` (a pop or a dequeue only when the model is not empty). Neither ever drew an invalid program while shrinking. With planted bugs, base seed 0, 100 cases:

| System | Planted bug | Shrunk to | Failing step |
|---|---|---|---|
| Stack of at most 3 (actor) | holds only 2 | `#({#push, 0}, {#push, 0}, {#push, 0})` | 3 |
| Stack of at most 3 (actor) | `pop` answers the bottom | `#({#push, 0}, {#push, 1}, {#pop, nil})` | 3 |
| `Queue` against a `List` model | the model dequeues from the back | `#({#enqueue, 0}, {#enqueue, 1}, {#dequeue, nil})` | 3 |

Each is the smallest program that shows its bug.
