# ADR 0163 Evidence: A Throwaway Property Engine on hpack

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

Not yet run.
