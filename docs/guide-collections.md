# Collections and JSON

Part of the [language guide](beamtalk-language-features.md): lists, tuples, intervals, bags, queues, streams, shared tables and JSON.

**On this page:** [List Cons Literal](#list-cons-literal) · [Tuple Literals (ADR 0136)](#tuple-literals-adr-0136) · [Accessing an Empty Collection](#accessing-an-empty-collection) · [Lookups That Find Nothing](#lookups-that-find-nothing) · [Interval — Arithmetic Sequences](#interval--arithmetic-sequences) · [Bag(E) — Multisets](#bage--multisets) · [Stream — Lazy Pipelines](#stream--lazy-pipelines) · [JSON of a Collection](#json-of-a-collection) · [JsonMapping — Declarative JSON Field Mapping](#jsonmapping--declarative-json-field-mapping) · [Ets — Shared In-Memory Tables](#ets--shared-in-memory-tables) · [Queue — O(1) Amortised FIFO Queue](#queue--o1-amortised-fifo-queue) · [AtomicCounter — Lock-Free Shared Counter](#atomiccounter--lock-free-shared-counter)

## List Cons Literal

`#(head | tail)` builds a list by prepending to an existing list, the expression form of
Erlang's `[H | T]`. Several heads may come before the `|`, and the tail is any unary
expression (parenthesise a binary or keyword send). The tail list is not changed:

```beamtalk
tail := #(1, 2, 3)
#(0 | tail)        // => #(0, 1, 2, 3)
#(1, 2 | #(3, 4))  // => #(1, 2, 3, 4)
#(1 | #())         // => #(1)
```

The same form is a pattern, in a `match:` arm and on the left of `:=`: see
[List Patterns](guide-pattern-matching.md#list-patterns-bt-5301).

## Tuple Literals (ADR 0136)

`{e1, e2, ...}` builds a raw Erlang tuple (class `Tuple`). It is the expression
form of the `{a, b}` tuple pattern, and the value is exactly the Erlang term:
symbols and `true`/`false`/`nil` are atoms, so `{#active, false}` is Erlang's
`{active, false}`. This makes FFI option lists read like the Erlang docs:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
(Erlang gen_tcp) listen: port with: #(#binary, {#active, false}, {#reuseaddr, true}, {#backlog, 1024})

pair := {#backlog, opts at: #backlog}   // elements are keyword-level expressions
{#ok, 1} =:= (Tuple withAll: #(#ok, 1)) // => true
{#a, 1} at: 2                           // => 1  // inferred Integer
single := {#ok}                          // 1-tuple
empty := {}                              // 0-tuple
opts := #({#local, path}, {#nodelay, true},)  // trailing comma is allowed
```

- Elements are separated by `,` — Smalltalk's `{a. b}` brace-array form is a
  syntax error (`.` separates statements). A cascade or assignment inside an
  element needs parentheses, as in a list.
- At the start of a statement, `{a, b} := x` is still a destructuring
  assignment; `{a, b} size` is an expression. `{a, b} := {b, a}` swaps.
- A tuple literal infers the positional type `Tuple(T1, …, Tn)`, so `at:` with a
  literal index is typed (see above). `{}` infers as bare `Tuple`.
- The same positional type can be written as an annotation — parameter, return,
  `state:` and local — with any number of element types (`Tuple()` is bare
  `Tuple`). An annotated tuple behaves exactly like an inferred one:

  <!-- btskip: method or declaration shown without its enclosing class -->
  ```beamtalk
  marker -> Tuple(Symbol, Reference | Nil) => {#emitted, self.spanContext}

  countOf: entry :: Tuple(Symbol, Integer) -> Integer => entry at: 2   // inferred Integer
  ```

  `Tuple(A, B)` is assignable to bare `Tuple`, and a bare `Tuple` (or `Dynamic`)
  flows into `Tuple(A, B)` gradually. Element types are checked slot by slot, and
  an arity mismatch between two positional tuple types (`Tuple(A, B)` vs
  `Tuple(A, B, C)`) is a type error.
- **`{#ok, x}` is a `Tuple`, not a `Result`.** FFI `ok`/`error` conversion
  (ADR 0076) applies only to values *returned* from Erlang; arguments pass
  through unchanged. Use `Result ok:` / `Result error:` to build a `Result`.
- To interpolate a tuple literal in a string, add a space: `"pair: { {a, b} }"`.
  `"{{...}}"` is rejected as a mistaken literal-brace escape.
- The `#()` List literal takes arbitrary expressions as elements, unlike
  Smalltalk's literal-only arrays: `#(code)` with a bound variable, or
  `#((Point x: 1 y: 1))`, evaluates its elements.
- Tuple literals are not supported inside `when:` guards (nor are list literals).
- Caveat: a tuple whose first element is a runtime tag atom (`#beamtalk_object`,
  `#beamtalk_supervisor`) is misclassified by the runtime's class lookup. This
  is not new — `Tuple withAll:` behaves the same.

## Accessing an Empty Collection

Element accessors and subsequence operations differ deliberately on an empty
collection ([BT-3021](https://linear.app/beamtalk/issue/BT-3021)):

**Element accessors raise `empty_collection`.** `first`, `last`, and `at:` have
no element to answer, and `nil` would be indistinguishable from a stored `nil`:

```beamtalk
#() first  // => ERROR: empty_collection
#() last  // => ERROR: empty_collection
#() at: 1  // => ERROR: empty_collection
"" first  // => ERROR: empty_collection
"" at: 1  // => ERROR: empty_collection
#[] first  // => ERROR: empty_collection
#[] last  // => ERROR: empty_collection
(Array withAll: #()) at: 1  // => ERROR: empty_collection
(Binary fromBytes: #()) at: 1  // => ERROR: empty_collection
(1 to: 0) first  // => ERROR: empty_collection
#() max  // => ERROR: empty_collection  // also min, average
```

`Queue` predates this kind and keeps its own `empty_queue` for compatibility,
but classifies as a `RuntimeError` like the rest of the family, so a single
`on: RuntimeError do:` covers both.

`empty_collection` is a `RuntimeError`, so it can be caught on its own —
crucially, *separately* from a genuine typo, which raises
`does_not_understand`:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
[orders first] on: RuntimeError do: [:e | e kind =:= #empty_collection]
```

**Ordered vs. unordered: `first`/`last` vs. `anyOne`**
([BT-3027](https://linear.app/beamtalk/issue/BT-3027)). Only collections with
a defined iteration order — `Array`, `List`, `Interval`, `String`, `Binary` —
have `first`/`last`. `Set`, `Bag`, and `Dictionary` are unordered and
deliberately do **not** have `first`/`last`: either name would misleadingly
promise an ordering guarantee the collection does not make. Sending `first` or
`last` to one of them raises `does_not_understand`, exactly like any other
unimplemented selector — it is not treated as an empty-collection condition:

```beamtalk
Set new first  // => ERROR: does_not_understand
(Bag withAll: #(1, 2)) last  // => ERROR: does_not_understand
```

Instead they answer `anyOne` — *some* element with no ordering guarantee (the
answer may differ between calls), raising `empty_collection` when there is
nothing to answer. `anyOne` is defined once on the abstract `Collection`
class in terms of `do:`, so every collection has it, but it is most useful on
the unordered three:

```beamtalk
(Set new add: 1) anyOne           // => 1
Set new anyOne  // => ERROR: empty_collection
(Bag withAll: #(1, 1, 2)) anyOne  // => 1  // or 2 — no ordering guarantee
#{#a => 1} anyOne                 // => 1  // a *value*, consistent with do:
```

If you specifically want the order `asList` currently answers in, convert
first: `aSet asList first`. That order is an implementation detail, not a
contract, and may change in a later version — prefer `anyOne` when any single
element will do.

**The order of a `Set`.** `do:`, `collect:`, `asList`, `printString` and
`Json generate:` go through the elements of a Set in no promised order. Where
the order matters, sort first: `aSet asList sort`, or `sort:` with a block for
elements that have no `<`. An Exdura workflow has to do the same steps again on
replay, so sort a Set there before you go through it, as you do with the keys of
a Dictionary. For a set that keeps its elements in order, use `SortedSet` from
the `collections` package.

```beamtalk
(Set withAll: #(3, 1, 2)) asList sort  // => #(1, 2, 3)
```

**Large sets.** `includes:` stays fast however large a Set is, but `add:` and
`remove:` copy the elements. Build a large Set in one go, with
`Set withAll: aList` or `aList asSet`, not by adding one element at a time. A
Set holds at most 16,777,215 elements; a larger one raises `resource_error`.

**Subsequence operations stay total** and answer the empty collection. `rest`,
`take:`, and `drop:` all have a well-defined answer on empty, so they never
raise — which keeps recursive idioms working without a guard at every step:

```beamtalk
#() rest                   // => #()
#() take: 3                // => #()
#() drop: 3                // => #()
#() sum                    // => 0  // identity element, unlike max/min
```

An out-of-range index into a *non-empty* collection is a different condition
again, and raises `index_out_of_bounds`:

```beamtalk
#(1, 2, 3) at: 9  // => ERROR: index_out_of_bounds
#(1, 2, 3) at: 0  // => ERROR: index_out_of_bounds  // index < 1 is malformed
```

**`Interval>>at:` always raises `index_out_of_bounds`, never
`empty_collection`, for any out-of-range index** — including on an empty
interval. This differs from `first`/`last` (which do raise
`empty_collection` on an empty interval): `at:` is a bounds-checked keyed
accessor like `Array>>at:`, and `empty_collection` is reserved for no-argument
accessors (`first`, `last`, `anyOne`) where there is no index to blame:

```beamtalk
(1 to: 10) at: 1     // => 1
(1 to: 10) at: 11  // => ERROR: index_out_of_bounds
(1 to: 0) at: 1  // => ERROR: index_out_of_bounds  // not empty_collection
```

## Lookups That Find Nothing

A lookup on a *non-empty* collection can still fail, and each way it fails gets
its own kind ([BT-3025](https://linear.app/beamtalk/issue/BT-3025)). None of
them is `does_not_understand` — the receiver understands the selector, so
reporting a dispatch failure would send the reader hunting for a typo.

**`detect:` raises `not_found`** when the search runs to completion with no
element matching. `detect:ifNone:` is the non-raising alternative:

```beamtalk
#(1, 2, 3) detect: [:x | x > 10]  // => ERROR: not_found
#(1, 2, 3) detect: [:x | x > 10] ifNone: [0] // => 0
```

Every receiver agrees ([BT-3028](https://linear.app/beamtalk/issue/BT-3028)) —
`List`, `Set`, `Bag`, `Dictionary`, `Interval`, `String`, and `Stream`.
`detect:` answers `E`, and `E` has no in-band way to say "nothing matched", so
the raise is the honest encoding; reach for `detect:ifNone:` whenever a miss is
expected:

```beamtalk
#(1, 2, 3) asSet detect: [:x | x > 10]  // => ERROR: not_found
(1 to: 3) detect: [:x | x > 10]  // => ERROR: not_found
(Stream on: #(1, 2, 3)) detect: [:n | n > 10]  // => ERROR: not_found

(1 to: 3) detect: [:x | x > 10] ifNone: [0] // => 0
```

The error names the *receiver's* class, so a no-match on a Set reports `Set`
rather than the abstract `Collection` the shared implementation lives on. An
empty receiver is just the degenerate no-match case and raises `not_found` too,
not `empty_collection` — `detect:` is a search, not an element accessor.

**`List from:to:` raises `index_out_of_bounds`** for a start index below 1,
matching `at:`. Its other edge cases stay total — an end below the start is an
empty range, and an end past the last index is clamped:

```beamtalk
#(1, 2, 3) from: 0 to: 2  // => ERROR: index_out_of_bounds
#(1, 2, 3) from: 3 to: 1   // => #()  // empty range, not an error
#(1, 2, 3) from: 2 to: 99  // => #(2, 3)  // clamped
```

`not_found` is a `RuntimeError`, like `empty_collection` and
`index_out_of_bounds`, so `on: RuntimeError do:` catches the whole family and
`e kind` discriminates within it.

## Interval — Arithmetic Sequences

An `Interval` represents an arithmetic sequence of integers without materialising a list. Create one with `to:` or `to:by:` on any `Integer`:

```beamtalk
1 to: 10                    // => (1 to: 10)  // 10 elements: 1, 2, ..., 10
1 to: 10 by: 2             // => (1 to: 10 by: 2)  // 5 elements: 1, 3, 5, 7, 9
10 to: 1 by: -1            // => (10 to: 1 by: -1)  // 10 elements: 10, 9, ..., 1

(1 to: 10) size            // => 10
(1 to: 10) first           // => 1
(1 to: 10) last            // => 10
(1 to: 10) at: 5            // => 5  // bounds-checked; out-of-range raises
                             // index_out_of_bounds (see "Accessing an Empty
                             // Collection" above), never empty_collection
(1 to: 10) includes: 5     // => true

// Interval supports the full Collection protocol:
(1 to: 5) inject: 0 into: [:sum :x | sum + x]   // => 15
(1 to: 10) select: [:x | x isEven]              // => #(2, 4, 6, 8, 10)
(1 to: 5) collect: [:x | x * x]                 // => #(1, 4, 9, 16, 25)
```

A step of `0` raises, and a step or limit that is `nil` or not a number raises `TypeError`. An `Interval` holds integers only, so `to:by:` also raises `TypeError` ("Interval step must be an Integer") for a step that is a number but not an Integer, such as `1 to: 2 by: 0.5` or `1 to: 10 by: 2.0` ([BT-5217](https://linear.app/beamtalk/issue/BT-5217)). Likewise `to:` and `to:by:` raise `TypeError` ("Interval limit must be an Integer") for a limit that is not an Integer, such as `1 to: 2.5` ([BT-5245](https://linear.app/beamtalk/issue/BT-5245)); `to:do:` and `to:by:do:` still take any number as the limit. In typed code the `to:by:do:` block parameter is `Integer` when the start and the step are both statically `Integer`, and `Number` otherwise ([BT-5246](https://linear.app/beamtalk/issue/BT-5246)).

`(a to: b) do: [...]` and `(a to: b by: s) do: [...]` with a literal block that writes a captured variable or a field compile to the same counted loop as `a to: b do: [...]`: no `Interval` is built. The answers and errors are those of the `Interval`, and a hot-loaded replacement of `Interval>>do:` or `Integer>>to:` takes effect the next time the loop is entered ([BT-6689](https://linear.app/beamtalk/issue/BT-6689)).

The counted loop `to:by:do:` is not an `Interval` and takes any `Number` step: `1 to: 2 by: 0.5 do: [:x | ...]` runs with `x` = 1, 1.5, 2.0. Its block is declared `Block(Number, Object)`, so the type checker treats the loop variable as a `Number` ([BT-5216](https://linear.app/beamtalk/issue/BT-5216)), except when the start and the step are both statically `Integer`, where it is an `Integer` ([BT-5246](https://linear.app/beamtalk/issue/BT-5246)). A step of `0` or `0.0` raises, and a step or limit that is `nil` or not a number raises `TypeError`; the compiled counted-loop path raises the same errors. See [Control Flow Constructs](guide-blocks-and-control-flow.md#control-flow-constructs).

## Bag(E) — Multisets

`Bag(E)` is an unordered collection that allows duplicate elements. It is backed by a `Dictionary(E, Integer)` mapping elements to occurrence counts. Like other collections, Bag is immutable — mutating operations return a new Bag.

```beamtalk
Bag new class                           // => Bag
(Bag new add: 1) occurrencesOf: 1      // => 1

b := Bag withAll: #(1, 2, 1, 3, 1)
b size                                  // => 5  // total occurrences
b occurrencesOf: 1                      // => 3
b includes: 2                           // => true
b includes: 9                           // => false

// Bag mutating operations return new Bags:
b2 := b add: 2                         // one more occurrence of 2
b2 occurrencesOf: 2                    // => 2
b3 := b add: 4 withCount: 5           // add 5 occurrences of 4
b4 := b remove: 1                      // remove one occurrence of 1
b4 occurrencesOf: 1                    // => 2

// do: iterates each element once per occurrence:
(Bag withAll: #(1, 1, 2)) inject: 0 into: [:sum :x | sum + x]  // => 4

// Bag is unordered, so it has no first/last — use anyOne for a single
// element (no ordering guarantee), or sort first for a fixed one (aBag asList sort first):
(Bag withAll: #(1, 1, 2)) anyOne        // => 1  // or 2, no ordering guarantee
Bag new anyOne  // => ERROR: empty_collection
```

`Set` and `Dictionary` are unordered the same way and follow the same rule —
see "Accessing an Empty Collection" above for the full `first`/`last`/`anyOne`
split.

`Bag collect:`, `select:` and `reject:` with a stateful (outer-local–writing) block raise `stateful_block_dispatch`. Use `asList` first if you need to filter with side-effects.

## Stream — Lazy Pipelines

Stream is Beamtalk's universal interface for sequential data. A single, sealed, closure-based type that unifies collection processing, file I/O, and generators under one protocol.

Operations are either **lazy** (return a new Stream) or **terminal** (force evaluation and return a result). Nothing computes until a terminal operation pulls elements through.

### Constructors

<!-- btskip: reads files that a checkout does not have -->
```beamtalk
// Infinite stream starting from a value, incrementing by 1
Stream from: 1                     // 1, 2, 3, 4, ...

// Infinite stream with custom step function
Stream from: 1 by: [:n | n * 2]   // 1, 2, 4, 8, ...

// Stream from a collection (List, String, Set)
Stream on: #(1, 2, 3)             // wraps collection lazily

// Collection shorthand — List, String, and Set respond to `stream`
#(1, 2, 3) stream                  // same as Stream on: #(1, 2, 3)
"hello" stream                     // Stream over characters
(Set new add: 1) stream            // Stream over set elements

// Dictionary iteration — use doWithKey: instead of stream
#{#a => 1} doWithKey: [:k :v | Transcript show: k]

// File streaming — lazy, constant memory
(File lines: "data.csv") unwrap     // Stream of lines
File open: "data.csv" do: [:handle |
  handle lines take: 10           // block-scoped handle
]
```

### Lazy Operations

Lazy operations return a new Stream without evaluating anything:

| Method | Description | Example |
|--------|-------------|---------|
| `select:` | Filter elements matching predicate | `s select: [:n \| n > 2]` |
| `collect:` | Transform each element | `s collect: [:n \| n * 10]` |
| `reject:` | Exclude elements matching predicate | `s reject: [:n \| n isEven]` |
| `drop:` | Skip first N elements | `s drop: 5` |

```beamtalk
// Build a pipeline — nothing computes yet
s := Stream from: 1
s := s select: [:n | n isEven]
s := s collect: [:n | n * n]
// s is still a Stream — no values computed
```

### Terminal Operations

Terminal operations force evaluation and return a concrete result:

| Method | Description | Example |
|--------|-------------|---------|
| `take:` | First N elements as List | `s take: 5` → `#(2, 4, 6, 8, 10)` |
| `asList` | Materialize entire stream to List | `s asList` → `#(1, 2, 3)` |
| `do:` | Iterate with side effects, return nil | `s do: [:n \| Transcript show: n]` |
| `inject:into:` | Fold/reduce with initial value | `s inject: 0 into: [:sum :n \| sum + n]` |
| `detect:` | First matching element; raises `not_found` if none | `s detect: [:n \| n > 10]` |
| `detect:ifNone:` | First matching element, or the default if none | `s detect: [:n \| n > 10] ifNone: [0]` |
| `anySatisfy:` | True if any element matches | `s anySatisfy: [:n \| n > 2]` |
| `allSatisfy:` | True if all elements match | `s allSatisfy: [:n \| n > 0]` |

```beamtalk
// Terminal forces computation through the pipeline
((Stream from: 1) select: [:n | n isEven]) take: 5
// => #(2, 4, 6, 8, 10)

(Stream on: #(1, 2, 3, 4)) inject: 0 into: [:sum :n | sum + n]
// => 10
```

### printString — Pipeline Inspection

Stream's `printString` shows pipeline structure, not values — keeping the REPL inspectable even for lazy data:

```beamtalk
(Stream from: 1) printString
// => "Stream(from: 1)"

(Stream on: #(1, 2, 3)) printString
// => "Stream(on: [...])"

((Stream from: 1) select: [:n | n isEven]) printString
// => "Stream(from: 1) | select: [...]"
```

### Eager vs Lazy — The Boundary

Collections keep their **eager** methods (`select:`, `collect:`, `do:`, etc.) for simple cases. The `stream` message is the explicit opt-in to **lazy** evaluation:

<!-- btskip: example output is illustrative and differs from a live run (e.g. `Stream  (unevaluated — call as` vs `Stream(on: [...]) | select: [.`) -->
```beamtalk
// Eager — List methods return a List immediately
#(1, 2, 3, 4, 5) select: [:n | n > 2]
// => #(3, 4, 5)  // a List

// Lazy — stream methods return a Stream (unevaluated)
(#(1, 2, 3, 4, 5) stream) select: [:n | n > 2]
// => Stream  (unevaluated — call asList or take: to materialize)
```

The receiver makes the boundary visible: you always know whether you're working with a Collection (eager) or a Stream (lazy).

### File Streaming

`File lines:` returns a `Result` holding a lazy Stream of lines — constant memory, safe for large files:

<!-- btskip: reads files that a checkout does not have -->
```beamtalk
// Read lines lazily
(File lines: "data.csv") unwrap do: [:line | Transcript show: line]

// Pipeline composition
(File lines: "app.log") unwrap select: [:l | l includes: "ERROR"]

// Block-scoped handle for explicit lifecycle control
File open: "data.csv" do: [:handle |
  handle lines take: 10
]
// handle closed automatically when block exits
```

On Linux, `File lines:` and `File open:do:` on a named pipe or a terminal (`/dev/stdin`) answer each line as soon as it arrives. On macOS and Windows the lines come in chunks, once the writer has filled a read buffer or closed the pipe. For a program's own stdin, prefer `Console linesDo:`.

**Across processes:** another process can consume a file-backed Stream while the process that created it is alive, but only one process at a time. To hand the data on without that dependency, materialize first: `(File lines: "data.csv") unwrap take: 100` returns a List. Collection-backed Streams have no such restriction.

### File I/O and Directory Operations

`File` provides class methods for reading, writing, and managing files and directories. Both relative and absolute paths are accepted; security relies on OS-level permissions (ADR 0063).

| Method | Returns | Description |
|--------|---------|-------------|
| `File exists: path` | `Boolean` | A file (not a directory) is at the path; `entryType:` answers for any entry |
| `File readAll: path` | `Result(String, Error)` | Read entire file contents |
| `File writeAll: path contents: text` | `Result(Nil, Error)` | Write text to file (create/overwrite) |
| `File appendAll: path contents: text` | `Result(Nil, Error)` | Append text to file (create if needed) |
| `File writeNew: path contents: text` | `Result(Nil, Error)` | Create a file only if nothing is at the path (`already_exists` otherwise); `writeNewBinary:contents:` for bytes |
| `File writeNew: path contents: text mode: 8r600` | `Result(Nil, Error)` | The same, with the given permissions from the start; `writeNewBinary:contents:mode:` for bytes |
| `File info: path` | `Result(FileInfo, Error)` | `type`, `size`, `isExecutable`, `mode`, `inode` and `device`, links not followed |
| `File size: path` | `Result(Integer, Error)` | Size in bytes, links followed; a directory is an `io_error` |
| `File makeLink: newPath to: existingPath` | `Result(Nil, Error)` | Hard link: a second name for a file |
| `File makeSymlink: linkPath to: target` | `Result(Nil, Error)` | Symbolic link holding `target` as given |
| `File setMode: path mode: 8r600` | `Result(Nil, Error)` | Set the permissions |
| `File isFile: path` | `Boolean` | Test if path is a regular file |
| `File isDirectory: path` | `Boolean` | Test if path is a directory |
| `File mkdir: path` | `Result(Nil, Error)` | Create a directory (parent must exist) |
| `File mkdirAll: path` | `Result(Nil, Error)` | Create directory and all parents |
| `File listDirectory: path` | `Result(List(String), Error)` | List entry names in a directory |
| `File delete: path` | `Result(Nil, Error)` | Delete a file or empty directory (a symbolic link is removed, not its target) |
| `File deleteAll: path` | `Result(Nil, Error)` | Recursively delete a directory tree |
| `File rename: from to: to` | `Result(Nil, Error)` | Rename/move a file or directory |
| `File syncDirectory: path` | `Result(Nil, Error)` | Force a directory's entries to disk, so a rename or new file survives a power cut |
| `File absolutePath: path` | `Result(String, Error)` | Resolve path to absolute |
| `File parentDirectory: path` | `String` | The path without its last part (`"."` for a bare name) |
| `File fileName: path` | `String` | The last part of a path |
| `File extension: path` | `String` | The extension of the last part, with its dot, or `""` |
| `File tempDirectory` | `String` | OS temporary directory path |
| `File open: path mode: mode` | `Result(FileHandle, Error)` | Open a handle the caller must close |
| `File open: path mode: mode do: block` | `Result(R, Error)` | Block-scoped handle, closed on exit |
| `File openHandles` | `Array` | Outstanding `open:mode:` handles: `#[path, mode, owner]` |

```beamtalk
File writeAll: "output.txt" contents: "hello"
(File readAll: "output.txt") unwrap     // => "hello"
File mkdirAll: "target/data/logs"
(File listDirectory: "target/data") unwrap  // => #("logs")
File rename: "output.txt" to: "target/data/output.txt"
File delete: "target/data/output.txt"
File deleteAll: "target/data"
```

**Creating a file only once.** `writeNew:contents:` tests and creates in one step, so of many processes exactly one succeeds. Another process can see the file before all of its contents are written. It does not create missing parent directories. A path that ends in a slash never creates a file: `already_exists` if the directory is there, else `io_error`.

**Permissions.** A mode is an Integer in octal, such as `8r640`. With `writeNew:contents:mode:` the file never exists with other permissions and appears complete, so a secret is never readable by others. A bit that the system cannot apply is an `unsupported` error, never ignored.

**Replacing a file.** `rename:to:` over an existing file takes one step: another process sees the old file or the new one, also when the node is killed. On Windows this uses the `beamtalk-exec` helper that comes with Beamtalk. Without the helper the log has a warning, and a node that is killed at that moment can leave the old file beside its place as `erl-<hex>-<hex>.tmp`.

**Surviving a power cut.** Write a new file, `sync` its handle, `rename:to:` it over the old one, then `syncDirectory:` the directory.

| | Linux | macOS | Windows |
|---|---|---|---|
| `writeNew:contents:` | yes | yes | yes |
| `writeNew:contents:mode:`, `setMode:mode:` | yes, except the sticky bit | yes, except the sticky bit | `unsupported` error |
| `File info:`'s `mode` | permission bits | permission bits | `nil` |
| `syncDirectory:` | `fsync` | `F_FULLFSYNC`, which also empties the drive's cache | `unsupported` error |

On Linux and macOS, `writeNew:contents:mode:` needs a file system with permissions and hard links; FAT and some network shares answer `unsupported`.

### Incremental File I/O — FileHandle

`File open:mode:` and `File open:mode:do:` give you a `FileHandle` for reading
and writing against the file's *current position*, instead of whole-file
class methods. This is what an append-only log wants: one open handle, an
explicit `sync` per record. The path must be a regular file (or a link to one): a
directory, a named pipe or a device is an `io_error`.

| Mode | Behaviour |
|------|-----------|
| `#read` | Read only; the file must exist |
| `#write` | Truncate or create, write only |
| `#append` | Create if absent; every write lands at end-of-file |
| `#readWrite` | Create if absent; existing contents kept |

Write-capable modes create missing parent directories.

| Method | Returns | Description |
|--------|---------|-------------|
| `handle read: n` | `Binary` | Up to `n` bytes from the current position |
| `handle readAll` | `Binary` | From the current position to end-of-file |
| `handle write: data` | `nil` | Write a String or Binary |
| `handle writeLine: data` | `nil` | Write followed by a newline |
| `handle position` | `Integer` | Current byte offset |
| `handle seek: offset` | `Integer` | Move to an absolute offset, returns it |
| `handle flush` | `nil` | Push buffered writes to the OS |
| `handle sync` | `nil` | fsync — force data to physical storage |
| `handle close` | `nil` | Close the handle (idempotent) |
| `handle isOpen` | `Boolean` | Whether the handle is still open |
| `handle lines` | `Stream(String)` | Lazy lines from the current position, which moves past each line answered |

Every method returns a `Result` except `isOpen`, which answers a Boolean, and
`lines`, which answers a Stream — with no Result to carry an error, `lines`
raises on a closed or write-only handle instead.

<!-- btskip: reads files that a checkout does not have -->
```beamtalk
// Block scope — the handle is closed however the block exits
(File open: "events.log" mode: #append do: [:handle |
  handle writeLine: "an event".
  handle sync
]) unwrap

// Caller-owned handle — you close it
handle := (File open: "data.bin" mode: #read) unwrap
(handle seek: 16) unwrap
header := (handle read: 4) unwrap
handle close
```

Reading past end-of-file is not an error: `read:` returns a binary shorter than
requested, and an empty binary once the handle is at end-of-file.

**Closed handles error, they don't crash.** Every operation on a closed handle
returns a structured `Result error:`, as does a read on a `#write` handle or a
write on a `#read` handle:

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
(File open: "notes.txt" mode: #read do: [:handle |
  handle close.
  handle read: 1        // => Result error: FileHandle is closed
]) unwrap
```

Handles are process-scoped values (`HandleScoped(#process)`): they can be held
across calls but not sent to another actor. The descriptor underneath is a BEAM
process, so it keeps working wherever the handle is held on this node — but it
does not survive crossing a node boundary.

A handle from `open:mode:` is yours to close, but you are not the only backstop.
Beamtalk registers it against an *owner* and closes an owner's outstanding
handles when the owner dies. The rule is the same under the REPL,
`beamtalk run`, `beamtalk test` and a release, and whether the send is static
(`File open: p mode: m`) or dynamic (`File perform: #open:mode: ...`):

1. At the REPL, the **session** owns it, so the handle survives from one
   statement to the next.
2. Otherwise the **calling process** owns it — an actor, a supervisor worker,
   or the plain process a test method or `beamtalk run` script executes in.

The underlying descriptor lives exactly as long as its owner, no longer and no
shorter. `File openHandles` lists every outstanding handle as
`#[path, mode, owner]` for diagnostics. Still, reach for `open:mode:do:`
whenever a block scope will do — it needs no owner at all.

**Open blocks run in your own process.** `open:do:` and `open:mode:do:` are
lowered at the call site (ADR 0109), so only the open itself touches the `File`
class — the block, and the close that follows it, run where you called from.
A block may therefore message `File` again, holds no shared resource, and is
under no time limit:

```beamtalk
// Fine — the block is running in your process, not inside File
File open: "a.txt" mode: #read do: [:h | File exists: "b.txt"]
```

### Side-Effect Timing ⚠️

Side effects in lazy pipelines run at **terminal** time, not at definition time:

```beamtalk
// This prints NOTHING — the pipeline is just a recipe
s := (Stream on: #(1, 2, 3)) collect: [:n | Transcript show: n. n * 2]

// This is when printing actually happens
s asList
// Transcript shows: 1, 2, 3
// => #(2, 4, 6)
```

If you need immediate side effects, use the eager collection method (`List do:`) or call a terminal operation right away.

## JSON of a Collection

`Json generate:` writes a collection as the array of its elements, in the order of `asList`; a `Dictionary` becomes an object. The rule is a method, `Collection>>asJson`, so your own `Collection` subclass follows it, and overrides `asJson` where another form fits better (a sorted map would answer a Dictionary). All elements are written out: `(1 to: 1000000)` gives a million numbers, and a `Bag` repeats each element as often as it occurs; write `aBag counts` for the short form. A `Tuple` and a `Stream` have no JSON form and raise a `type_error`: a Stream may never end, so send it `take:` first. For the same reason, a `Collection` of your own that never ends needs its own `asJson`.

```beamtalk
Json generate: #[1, (Queue withAll: #(2, 3))]  // => "[1,[2,3]]"
Json generate: (Stream from: 1)                // => ERROR: type_error
```

## JsonMapping — Declarative JSON Field Mapping

`JsonMapping` describes which fields of an object go on the wire, under which key, and through which optional converter block. `encode:` applies the mapping and answers a Dictionary. Unmapped fields are omitted.

`JsonMappable` is a protocol: implement class-side `jsonMapping -> JsonMapping` and `asJson` is provided. `Json generate:` finds it through the ordinary `asJson` hook, so nested mapped objects convert recursively. A hand-written `asJson` in the class body wins (ADR 0127 §3a). A `Collection` subclass already inherits an `asJson`, so there it needs `uses: JsonMappable overriding: #(#asJson)`.

```beamtalk
Value subclass: Issue
  uses: JsonMappable
  field: issueId = ""
  field: title = ""
  field: secret = "x"

  class jsonMapping -> JsonMapping =>
    JsonMapping new
      |> mapField: #issueId to: "issue_id"
      |> mapField: #title
```

`mapField:to:using:` takes a converter block for custom encoding. Chain entries with `|>`, not a cascade — `JsonMapping` is a Value and a cascade drops every update but the last (ADR 0145). A duplicate key in `mapField:to:` raises at build time; a field missing from the object raises at encode time. Works on Actors as well as Values.

Rules (BT-5191):

- **Built once per class.** `asJson` encodes with `JsonMapping forClass: self class`: `class jsonMapping` runs once, is validated, and is cached until any class is loaded, reloaded or removed. It must answer the same mapping every time.
- **nil.** A nil (converted) value is emitted as `null`. `|> omittingNil` answers a mapping that leaves such keys out.
- **Inheritance.** A subclass inherits `asJson` and the parent's `class jsonMapping`. If it declares fields of its own, `asJson` raises a `user_error` naming them; override `class jsonMapping` (`super jsonMapping |> mapField: #extra`, or `super jsonMapping` to keep them off on purpose).
- **Secrets.** On an Actor, a mapped `secretState` slot (inherited ones included) is emitted as `"[redacted]"`, as in `sys:get_status`. A `Value`'s `secretFields` are not redacted in JSON: leave the field out of `class jsonMapping` to keep it off the wire. A converter on a secret slot's entry is the explicit opt-out: it receives the real value, so *any* converter on a secret slot (even `[:v | v asString]`) puts the secret on the wire. If the secret metadata cannot be read, `encode:` raises a `runtime_error`.
- **Validation.** `encode:` validates the entries however they were built (`withEntries:` included): each needs a Symbol `#field`, a String or Symbol `#key` and a Block or nil `#using`, with no repeated key.
- **Errors and cycles.** A converter's error is re-signalled as the same exception (class and kind kept) with a message naming the field and key. `encode:` is shallow; `Json generate:` encodes converter results and nested `asJson` objects, and raises a `type_error` on a cycle.

## Ets — Shared In-Memory Tables

`Ets` wraps OTP ets tables: either shared between actors without message-passing overhead, or private to one actor.

| Constructor | Name | Who may read / write | Use for |
|---|---|---|---|
| `Ets new: #name type: t` | node-global | any process / any process | State shared between actors |
| `Ets newOrExisting: #name type: t` | node-global | any process / any process | Shared state that may already exist |
| `Ets private: t` | none | owner only / owner only | One actor's internal state, secrets |
| `Ets protected: t` | none | any process / owner only | One writer, many concurrent readers |

### Creating a Table

```beamtalk
// Create a named public table
cache := Ets new: #myCache type: #set

// Table types
Ets new: #t1 type: #set          // one entry per key (unordered)
Ets new: #t2 type: #orderedSet   // one entry per key (sorted keys)
Ets new: #t3 type: #bag          // multiple entries per key, values differ
Ets new: #t4 type: #duplicateBag // multiple identical entries per key

// Look up an existing named table from another actor
cache := Ets named: #myCache

// Unnamed tables, owned by the caller
secrets := Ets private: #set      // only this process may use it
board := Ets protected: #set      // others may read, only this process writes
```

A named table's name is global to the node, so a second instance of the same actor cannot create the same name again (`already_exists`). Unnamed tables avoid that: create one per actor in `initialize` and keep it in a field typed `:: Ets`. They have no name, so `Ets named:` cannot find them. Using one from a process its protection forbids, or calling `delete` from any process but the owner, raises `access_denied`, not a raw `badarg`. At the REPL, a named table (`new:type:`, `newOrExisting:type:`) belongs to the session, so it stays usable across inputs and is deleted when the session ends (see [Table Lifecycle](#table-lifecycle)); an unnamed table (`private:`, `protected:`) belongs to the short-lived process that evaluated the input and is deleted when that input finishes, so create it in the actor that uses it. Printing or inspecting an `Ets` never shows its entries.

```beamtalk
Actor subclass: SessionStore
  state: table :: Ets

  initialize -> Nil =>
    self.table := Ets private: #set
    nil

  remember: id state: s => self.table at: id put: s
  claim: id => self.table removeKey: id ifAbsent: [nil]
```

### Reading and Writing

```beamtalk
cache at: "key" put: 42         // => _  // insert or update
cache at: "key"                 // => 42
cache at: "missing"             // => nil  // not an error
cache at: "missing" ifAbsent: [0]  // => 0  // evaluate block when absent
cache at: "key" ifPresent: [:v | v + 1]  // => 43  // evaluate block if present; nil if absent
cache at: "key" ifPresent: [:v | v * 10] ifAbsent: [0]  // => 420  // one lookup; a stored nil is present
cache includesKey: "key"        // => true
cache includesKey: "other"      // => false
cache includes: 42              // => true  // scan values
```

### Iteration and Snapshots

`Ets` conforms to `Enumerable(V)`, so collection messages work over a point-in-time snapshot of values:

```beamtalk
cache do: [:v | Transcript show: v printString]  // => _
(cache select: [:v | v > 10]) size  // => 1
(cache collect: [:v | v * 2]) first  // => 84

// Key/value iteration (doWithKey: is an alias of keysAndValuesDo:)
cache keysAndValuesDo: [:k :v | Transcript show: k printString ++ " => " ++ v printString]  // => _
cache doWithKey: [:k :v | Transcript show: k]  // => _

// Snapshot to Dictionary
d := cache asDictionary          // => #{"key" => 42}

// Snapshot values to List
vs := cache values               // => _
vs first                         // => 42
```

### Atomic Operations

For `#set` and `#orderedSet` tables only (raises `unsupported_table_type` on bag tables):

```beamtalk
cache at: "hits" increment: 1   // => _  // atomic add via ets:update_counter; missing key starts at 0
cache at: "key" update: [:v | (v ifNil: [0]) + 1]  // => _  // atomic read-modify-write (CAS loop)
```

`at:update:` runs an optimistic compare-and-swap loop: the block receives the current value (`nil` if missing) and must be side-effect-free, since it may run more than once under contention.

### Other Operations

```beamtalk
cache size                      // => 2  // number of entries
cache isEmpty                   // => false
cache isNotEmpty                // => true
cache keys size                 // => 2  // List of all keys (order unspecified for #set)
cache removeKey: "key"          // => _  // delete entry; no-op if key is absent
cache removeKey: "key" ifAbsent: [nil]  // => nil  // atomically remove and answer the value (ets:take)
cache removeAll                 // => _  // remove all entries, keep the table
cache delete                    // => _  // destroy the table; frees all memory
```

### Cross-Actor Sharing

Tables made with `new:type:` are process-owned but publicly readable and writable. Create a named table in one actor, then retrieve it from another:

```beamtalk
// Actor A — create the table
cache := Ets new: #requestCache type: #set
cache at: "token" put: "abc123"

// Actor B — retrieve by name
cache := Ets named: #requestCache
cache at: "token"               // => "abc123"
```

### Table Lifecycle

The owning process (the one that called `Ets new:type:`, `private:` or `protected:`) holds the table. When that process terminates, the table is automatically deleted by the OTP runtime. Only the owning actor should call `delete` on the table — other actors should request deletion by messaging the owner. A named table is public, so ETS does not stop another process deleting it; a `private:`/`protected:` table raises `access_denied` on a `delete` from any process but the owner. A `delete` of a table that is already gone raises `stale_table`, for named and unnamed tables alike. Call `delete` explicitly in the owner to release memory before the process exits.

At the REPL and through MCP `evaluate`, every input runs in a short-lived worker process, so it would be the owner of a table it creates. A named table is instead inherited by the session when the worker exits (an ETS `heir`, BT-6225): `t := Ets new: #cache type: #set` in one input and `t at: "a" put: 1` in the next work, and the table is deleted when the session ends. A `private:`/`protected:` table is not handed on: its protection ties it to the evaluating process.

## Queue — O(1) Amortised FIFO Queue

`Queue` wraps Erlang's `:queue` module, providing O(1) amortised enqueue and dequeue. It is a value type: each mutation returns a new `Queue` rather than modifying the receiver. Use `Queue` instead of `List` when O(1) amortised head/tail access matters.

### Creating a Queue

```beamtalk
q := Queue new        // empty queue
```

### Enqueueing and Dequeueing

```beamtalk
q2 := q enqueue: 1
q3 := q2 enqueue: 2
result := q3 dequeue         // => {1, _}
value := result at: 1       // => 1
rest := result at: 2        // => _  // the queue holding [2]
```

`dequeue` returns a `Tuple` of `{value, newQueue}`. Raises `empty_queue` if the queue is empty.

### Iterating a Queue

`Queue` is a `Collection`, so it answers `do:`, `collect:`, `select:`, `reject:`, `detect:ifNone:`, `inject:into:` and `includes:`, iterating front first. `collect:`, `select:` and `reject:` answer a new `Queue` in the same order. `Queue withAll:` builds a queue from a list (or any `Collection`), and `asList` answers the elements front first (BT-6407).

```beamtalk
q := Queue withAll: #(1, 2, 3, 4)
(q collect: [:x | x * 10]) asList           // => #(10, 20, 30, 40)
(q select: [:x | x isEven]) asList          // => #(2, 4)
q inject: 0 into: [:acc :x | acc + x]       // => 10
```

### Other Operations

<!-- btskip: does not run as written: empty_queue error in 'peek' on Queue -->
```beamtalk
q peek                        // => front element without removing (raises empty_queue if empty)
q isEmpty                     // => true  // or false
q size                        // => number of elements (O(n))
```

## AtomicCounter — Lock-Free Shared Counter

`AtomicCounter` provides a named integer counter backed by Erlang's `atomics`. Increments and decrements are atomic and safe for concurrent access from multiple actors without message-passing overhead.

### Creating a Counter

```beamtalk
c := AtomicCounter new: #requests     // create named counter starting at 0
c := AtomicCounter named: #requests   // look up existing counter from another actor
```

### Atomic Operations

```beamtalk
c increment                    // atomically add 1, return new value
c incrementBy: 5               // atomically add N, return new value
c decrement                    // atomically subtract 1, return new value
c decrementBy: 3               // atomically subtract N, return new value
c compareAndSet: 7 to: 8       // atomically set 8 if the value is 7, return whether it was
c value                        // instantaneous read; may observe a stale value under concurrent updates or reset
c reset                        // set to 0, return nil (not atomic with concurrent increments/decrements)
c delete                       // delete the counter, return nil
```

### Cross-Actor Sharing

```beamtalk
// Actor A — create
c := AtomicCounter new: #hits

// Actor B — look up by name and increment
c := AtomicCounter named: #hits
c increment
```

### Counter Lifecycle

A counter belongs to the runtime, not to the process that created it: it lives until `delete` or until the node stops. After `delete` the counter is stale, and any operation on it raises `stale_counter`, until `new:` creates a counter with the same name again. The stale counter can then use the new one, but not delete it: `delete` only deletes the counter it was sent to.

The value is a signed 64-bit integer. An operation that would leave that range raises `argument_error` and leaves the counter unchanged.
