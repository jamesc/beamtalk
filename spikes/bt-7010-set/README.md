# BT-7010 spike: how should `Set` keep its elements?

Measurements and throwaway prototypes, 2026-12-23, for the decision in BT-7010.
Nothing here is built into the runtime. "Today" is `beamtalk_set` at c0261c0, a
sorted list in a tagged map.

**State of the decision:** open. The owner asked whether a `Set` needs an order
at all. An independent review (comments on BT-7010) recommends one `Set` in term
order, a list up to 32 elements and another form above. The first two reports
were written before that review. The third compares the two candidates for the
large form and recommends the sorted tuple.

## Files

| File | What it is |
|---|---|
| `run.sh` | Builds everything in a temporary directory; `check`, `time`, `grow`, `small`, `worst` or `all` |
| `exact.hrl` | Exact total order: term order, and `1` before `1.0` |
| `hyb.src` | List up to a threshold, map above (options 1 and 3; threshold 0 is option 1) |
| `treap.src` | Treap, priority stored or recomputed (option 4) |
| `lt32.erl` | List up to 32, treap above (option 5) |
| `tup32.erl` | List up to 32, sorted tuple with binary search above (option 6) |
| `tupf.erl` | `tup32.erl` with faster short lists: the version to build from |
| `small.erl` | Sets of 1 to 100 elements, averaged over every place in the order |
| `grow.erl` | Builds sets by adding one element after the other (third report) |
| `check.erl` | Compares every prototype with a model, 1,500 random cases each |
| `b3.erl`, `tab.py` | Timings and their table (second report) |
| `w.erl` | Worst cases: equal hashes, 100,000 elements, hashes on another node, raw printing |
| `proto.erl`, `bench.erl`, `bench2.erl` | First report: map prototype and its measurements |
| `results/` | `timings-table.txt` is the third report's run: all options and operations, atoms, strings and tuples. `timings-raw.txt` and `first-run-while-building.txt` belong to the second and first report, `grow.txt` and `small.txt` to the third |

All figures: OTP 28, 4 cores, functions called directly from Erlang, not through
compiled Beamtalk. The same cell of the second report varied by up to 1.5 to 2
times between runs, and `add:` at 10,000 elements by up to 3 times.

## The options

1. Map with the elements as keys, sorted on each iteration.
2. The same map, with `do:` and `collect:` in the map's own order.
3. Sorted list up to a threshold, map above it.
4. Treap: a search tree whose shape depends only on its elements, so equal sets
   are the same term. Priority is a hash of the element, stored (4a) or
   recomputed (4b).
5. Sorted list up to 32 elements, treap above.
6. Sorted list up to 32 elements, sorted tuple with binary search above.

## First report: a map, and whether to sort

Atoms, µs, today → map. "Work" is a block that hashes and formats its element.
A single run on a quiet machine.

| Elements | `do:`, empty, sorted | `do:`, empty, unordered | `do:`, work, sorted | `do:`, work, unordered | `includes:` | `add:` |
|---|---|---|---|---|---|---|
| 10 | 0.10 → 0.30 | 0.10 → 0.14 | 1.35 → 2.40 | 1.35 → 1.47 | 0.065 → 0.014 | 0.17 → 0.24 |
| 100 | 0.85 → 8.8 | 0.85 → 1.82 | 14.7 → 24.3 | 14.7 → 18.2 | 0.41 → 0.015 | 1.1 → 0.12 |
| 1,000 | 7.9 → 227 | 7.9 → 19 | 231 → 499 | 231 → 269 | 6.7 → 0.017 | 17 → 0.12 |
| 10,000 | 83 → 3,086 | 83 → 180 | 1,682 → 5,026 | 1,682 → 1,890 | 35 → 0.017 | 111 → 0.15 |

- Sorting makes iterating clearly slower at ordinary sizes. That is the stop
  condition of the issue, so nothing was built.
- Without sorting, iterating takes 1.2 to 2.5 times today with an empty block
  (integers and strings included), because walking a map costs more than walking
  a list. With a block that does work the difference is mostly small.
- The order of a map with more than 32 keys is not specified by Erlang. I
  expect it can differ between runs and nodes, but did not test that. It
  would matter for code that must replay the same way, such as Exdura
  workflows.
- `results/first-run-while-building.txt` covers all operations, but a build was
  running, so it gives orders of magnitude only.

## Second report: all options

Strings, µs, median of 3 runs, at 10 / 100 / 1,000 / 10,000 elements.

| | Today | 1: map, sorted | 3: list to 32, map | 4b: treap | 5: list to 32, treap |
|---|---|---|---|---|---|
| `do:`, empty block | 0.11 / 0.85 / 11 / 112 | 0.43 / 14 / 316 / 3,140 | 0.11 / 15 / 229 / 3,700 | 0.10 / 0.64 / 7.7 / 109 | 0.10 / 0.65 / 7.6 / 113 |
| `asList` | 0.02 at any size | 0.37 / 13 / 225 / 4,040 | 0.02 / 14 / 220 / 3,070 | 0.11 / 0.69 / 7 / 95 | 0.02 / 0.70 / 8.9 / 103 |
| `includes:` | 0.13 / 1.1 / 17 / 117 | 0.06 / 0.04 / 0.06 / 0.05 | 0.08 / 0.04 / 0.04 / 0.05 | 0.07 / 0.16 / 0.29 / 0.48 | 0.07 / 0.17 / 0.42 / 0.47 |
| `add:` | 0.06 / 0.23 / 2.6 / 502 | 0.26 / 0.15 / 0.22 / 0.28 | 0.12 / 0.14 / 0.15 / 0.10 | 0.24 / 0.58 / 0.70 / 1.5 | 0.12 / 0.62 / 1.2 / 1.4 |
| `remove:` | 0.13 / 0.40 / 41 / 76 | 0.09 / 0.09 / 0.15 / 0.18 | 0.09 / 0.08 / 0.09 / 0.15 | 0.13 / 0.29 / 0.35 / 0.66 | 0.09 / 0.31 / 0.54 / 0.63 |
| `withAll:`, shuffled | 0.95 / 16 / 327 / 4,890 | 0.39 / 6.5 / 139 / 1,490 | 0.67 / 5.7 / 103 / 1,560 | 1.2 / 19 / 279 / 5,140 | 0.70 / 18 / 388 / 3,710 |
| `union:` | 1.4 / 20 / 199 / 1,830 | 0.17 / 1.6 / 21 / 316 | 0.82 / 1.9 / 14 / 290 | 0.84 / 11 / 181 / 2,040 | 0.37 / 12 / 259 / 2,030 |
| `intersection:` | 0.33 / 6.6 / 71 / 613 | 0.86 / 7.2 / 112 / 1,280 | 0.64 / 7.3 / 97 / 1,290 | 0.42 / 7.2 / 112 / 1,460 | 0.74 / 7.7 / 167 / 1,350 |
| `difference:` | 0.31 / 6.6 / 70 / 560 | 0.81 / 6.0 / 112 / 1,490 | 0.66 / 6.5 / 86 / 1,100 | 0.83 / 8.1 / 108 / 1,430 | 0.71 / 8.2 / 177 / 1,310 |
| equality | 0.01 / 0.16 / 4.1 / 39 | 0.02 / 0.37 / 4.0 / 83 | 0.01 / 0.38 / 3.8 / 75 | 0.06 / 0.39 / 3.6 / 89 | 0.01 / 0.53 / 5.3 / 89 |
| memory, words | 28 / 208 / 2,008 / 20,008 | 32 / 386 / 3,742 / 37,736 | 28 / 386 / 3,742 / 37,736 | 51 / 411 / 4,011 / 40,011 | 28 / 411 / 4,011 / 40,011 |

Option 2 has the same figures as option 1 except for `do:`, which is in the first
report. Options 4a (priority stored) and 3 with a threshold of 128 are in
`results/timings-table.txt`, from a later run. Storing the priority saves up to about half on
`add:` and costs 25% more memory. The threshold of 128 makes set operations at
100 elements 7 to 9 times slower than today.

If iterating must stay in term order, I recommended option 5. Its costs:

- At 10 elements, `add:` takes 0.12 instead of 0.06 µs, and `intersection:` and
  `difference:` about twice as long.
- Above 32 elements: about twice the memory, equality up to about 6 times today,
  `intersection:` and `difference:` 1.2 to 5 times, `isSubsetOf:` about 4 to 6
  times, and `asList` walks the set.
- Two to three times the code of the map.

## Third report: treap or sorted tuple above 32 elements

Strings, µs, median of 3 runs, at 100 / 1,000 / 10,000 elements. This run was
quieter than the second report's: most cells varied by less than 1.3 times.

| | Today | 5: treap above 32 | 6: tuple above 32 |
|---|---|---|---|
| `do:`, empty block | 0.82 / 10 / 111 | 0.63 / 6.6 / 103 | 1.1 / 11 / 102 |
| `asList` | 0.02 at any size | 0.66 / 6.9 / 84 | 0.13 / 1.4 / 14 |
| `includes:` | 1.1 / 9.8 / 112 | 0.16 / 0.27 / 0.45 | 0.16 / 0.24 / 0.33 |
| `add:` | 0.22 / 1.7 / 263 | 0.56 / 0.67 / 1.3 | 0.21 / 0.55 / 4.3 |
| `remove:` | 0.40 / 25 / 53 | 0.28 / 0.32 / 0.59 | 0.19 / 0.54 / 4.4 |
| `withAll:`, shuffled | 15 / 220 / 3,270 | 17 / 248 / 3,530 | 12 / 200 / 2,840 |
| `withAll:`, sorted | 6.1 / 58 / 650 | 8.2 / 89 / 936 | 3.8 / 35 / 362 |
| `union:` | 12 / 134 / 1,660 | 11 / 155 / 1,890 | 4.5 / 57 / 685 |
| `intersection:` | 4.2 / 46 / 563 | 6.9 / 109 / 1,240 | 3.6 / 44 / 547 |
| `difference:` | 4.2 / 46 / 546 | 7.4 / 105 / 1,260 | 3.5 / 42 / 512 |
| `isSubsetOf:` | 0.33 / 4.7 / 50 | 1.7 / 19 / 201 | 0.60 / 5.9 / 73 |
| equality | 0.14 / 3.6 / 32 | 0.40 / 3.5 / 84 | 0.04 / 0.28 / 3.6 |
| memory, words | 208 / 2,008 / 20,008 | 411 / 4,011 / 40,011 | 109 / 1,009 / 10,009 |

With atoms, `intersection:` and `difference:` take 1.4 to 1.7 times today with the
tuple and 3.4 to 5 times with the treap.

Building a set of strings by adding one element after the other, in ms, added in
shuffled / ascending order (`results/grow.txt`):

| Elements | Today | 3: map above 32 | 5: treap above 32 | 6: tuple above 32 |
|---|---|---|---|---|
| 1,000 | 11 / 21 | 0.2 / 0.2 | 1.0 / 0.6 | 0.6 / 0.7 |
| 10,000 (today: one run) | 1,047 / 2,077 | 3.5 / 3.4 | 15 / 7.4 | 40 / 38 |
| 100,000 (one run) | not measured | 74 / 49 | 250 / 101 | 8,323 / 6,842 |

**I'd take the tuple as the only large form.**

- It is as fast as today or faster at nearly everything, and takes half of
  today's memory. The exceptions: `isSubsetOf:` 1.2 to 2.1 times, `asList` a copy
  instead of free, `intersection:` and `difference:` of atoms as above, `do:`
  from 33 to about 1,000 elements up to 1.3 times, and `add:` of an element that sorts
  first in a set of 100 atoms 1.4 times (averaged over all places it is faster).
- Its shape is only its elements in order. There is no hash, so crafted elements
  can't slow it down, and no balance to get wrong. Equal sets are equal terms as
  long as the order is right.
- It needs about 50 dense prototype lines, where the treap version needs about 90
  plus helpers from `hyb.src`. Raw Erlang output stays readable: `{a,b,c}`.

**What it costs:** each `add:` and `remove:` copies the tuple, so building a large
set one element at a time is quadratic. That is 26 times faster than today or more
at 10,000 elements, but takes 6 to 8 s at 100,000, where the treap takes 0.1 to
0.25 s. `withAll:`, `asSet` and `union:` don't have the problem; the class comment
should point to them. Erlang also limits a tuple to 16,777,215 elements, so a
larger set needs a structured error.

I'd choose the treap instead if sets of more than some 30,000 elements that grow
one element at a time are a real use.

### Small sets

The table of all operations showed `add:` of a string to 10 elements at 0.06 µs
today and 0.12 µs with every form that starts as a short list. That is
recovered, in `tupf.erl`:

- **Where the time went:** the prototypes first searched the whole list for the
  element, then walked it again to insert, comparing up to twice per element.
  Today's code stops at the element's place. The benchmark added one element,
  and it sorts before all others, which is today's best case.
- **The change:** find the place, stop there, and copy up to it without comparing.

`add:` of a new string to 10 elements, ns, by the number of elements before it:

| Place | 0 | 2 | 5 | 8 | 10 |
|---|---|---|---|---|---|
| Today | 58 | 145 | 264 | 389 | 423 |
| `tup32` | 113 | 177 | 271 | 325 | 367 |
| `tupf` | 58 | 90 | 138 | 189 | 194 |

Averaged over all places, `add:` with `tupf` is no slower than today at any
measured size from 1 to 100, for atoms, strings and tuples (`results/small.txt`).

Up to 32 elements these stay slower than today, by the ns given per call:

| | Slower by | Example, atoms, 10 elements |
|---|---|---|
| `isSubsetOf:` of an equal set | 9 to 28 ns | 50 to 72 ns |
| `intersection:`, `difference:` | up to 12 ns (once 21, 3%) | 85 to 95 ns, 75 to 81 ns |
| `remove:` at 1 and 3 elements | up to 8 ns | faster than today |
| `includes:` at 1 element | 3 to 4 ns | faster than today |

Writing the walks as today's code does and not updating the old map got part of
this back. The rest was not tracked down.

## Findings

- **Priority.** `phash2` of an atom follows its letters, which made a treap 566
  deep at 100,000 atoms. Hashing the result again gives 48. All treap figures use
  the double hash.
- **Worst case.** With all hashes equal the treap is a chain. At 100,000 elements
  it still works, with `add:` at about 6 ms (today about 1.8 ms). Lists of
  integers with equal hashes can be crafted: 512 of them in about 0.3 s. I found
  no such groups for tuples and did not try to craft them for strings.
- **Correctness.** Every prototype agrees with the model. Order is as today,
  except that `1` always comes before `1.0`.
- **A bug today.** `(Set withAll: #(1.0, 1)) =:= (Set withAll: #(1, 1.0))` answers
  `false`, because the stored order depends on the order of adding. Every option
  fixes it if ties are ordered exactly.
- **Old sets.** The plan was to convert them when met: in the methods of `Set`, in
  `Binary deserialize:` and when decoding messages from other nodes. One gap
  stays: `=:=` compiles to the Erlang operator, so an old set read with a raw
  `binary_to_term` is unequal to a new one until it is converted.
- **Packages.** I read 20 repositories, not the private `beamtalk-uat-security`.
  Exdura stores event payloads with raw `term_to_binary`, so a `Set` in one has
  the old form, and `execution_process.bt:1447` compares payload values with
  `=:=`. Factory journals are JSON lines and hold no `Set` form. I found no
  package that reads the `elements` of a `Set`. `beamtalk-collections` already has
  a `SortedSet`.
- **What shows the inside today.** `aSet elements`, `fieldAt: #elements` and
  `Json generate:` (`{"elements":[1,2,3]}`) answer the list. In the runtime,
  `beamtalk_error`, `beamtalk_primitive`, `beamtalk_inspector`, `beamtalk_stream`
  and `beamtalk_workspace_interface_primitives` read it directly.
- **Secrets.** `beamtalk_actor_redaction:redact_slots/2` does not look at map keys.
  With elements as map keys, secrets in a `Set` could reach crash logs unless
  that is changed too.
- **Between nodes.** A treap has to be rebuilt if its elements change in transit.
  Sending a set as its sorted list avoids that.
