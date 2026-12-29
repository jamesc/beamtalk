# Collections, Files and JSON

Part of the [language guide](beamtalk-language-features.md): lists, tuples, intervals, bags, queues, streams, files, JSON and shared tables.

| You want | Use |
|---|---|
| to put elements in front of a list | [`#(head \| tail)`](#lists) |
| a fixed group of values, or an Erlang tuple | [`{a, b}`](#tuples) |
| an element, or something else if it isn't there | [`detect:ifNone:`, `anyOne`, `at:`](#when-there-is-no-such-element) |
| a range of integers | [`1 to: 10`](#intervals) |
| to count how often things occur | [`Bag`](#bags) |
| first in, first out | [`Queue`](#queues) |
| to go through much data, or endless data, step by step | [`Stream`](#streams) |
| to read, write and move files | [`File`, `FileHandle`](#files) |
| to write objects as JSON | [`Json generate:`, `JsonMappable`](#json) |
| a table or a counter that many processes share | [`Ets`](#ets-tables), [`AtomicCounter`](#atomic-counters) |

Collections are immutable: a "change" answers a new collection. `Ets` and `AtomicCounter` are the exceptions.

## Lists

`#(head | tail)` puts elements in front of an existing list, which stays as it is:

```beamtalk
tail := #(1, 2, 3)
#(0 | tail)        // => #(0, 1, 2, 3)
#(1, 2 | #(3, 4))  // => #(1, 2, 3, 4)
#(1 | #())         // => #(1)
```

- Elements may be any expressions, not only literals: `#((Point x: 1 y: 1))`.
- The tail is a unary expression. Put parentheses around a binary or keyword send.
- The same form is a pattern: see [List Patterns](guide-pattern-matching.md#list-patterns).

## Tuples

`{a, b}` is an Erlang tuple, class `Tuple`. Symbols, `true`, `false` and `nil` are atoms, so `{#active, false}` is Erlang's `{active, false}`, and option lists look as in the Erlang documentation:

```beamtalk
opts := #(#binary, {#active, false}, {#backlog, 1024},)  // a trailing comma is allowed
{#backlog, 1000 + 24}                   // => {#backlog, 1024}
{#ok, 1} =:= (Tuple withAll: #(#ok, 1)) // => true
{#a, 1} at: 2                           // => 1
{} size                                 // => 0
{a, b} := {1, 2}
{a, b} := {b, a}                        // swaps
a                                       // => 2
```

- **`{#ok, x}` is a `Tuple`, not a `Result`.** Only values that *come back* from Erlang are converted; arguments are passed as they are. Write `Result ok:` or `Result error:` for a `Result`.
- Separate elements with `,`. Smalltalk's `{a. b}` is a syntax error. A cascade or an assignment as an element needs parentheses, as in a list.
- At the start of a statement `{a, b} := x` [takes a tuple apart](guide-pattern-matching.md#destructuring), and `{a, b} size` is an expression.
- In a string, put a space before the tuple: `"pair: { {a, b} }"`. `"{{...}}"` is an error.
- Neither a tuple nor a list literal is allowed in a `when:` guard.
- Don't use `#beamtalk_object` or `#beamtalk_supervisor` as the first element: the runtime takes such a tuple for an actor or a supervisor.

**Types.** A tuple literal has the type `Tuple(T1, …, Tn)`, so `at:` with a literal index is typed. You can write that type for a parameter, a return value, a `state:` or a local:

```beamtalk
typed Object subclass: Tally
  class entryFor: word :: String -> Tuple(String, Integer) => {word, word size}
  class countOf: entry :: Tuple(String, Integer) -> Integer => entry at: 2
```

- Element types are checked slot by slot, and two tuple types of different length don't fit each other.
- `Tuple(A, B)` fits a bare `Tuple`, and a bare `Tuple` or `Dynamic` is accepted for `Tuple(A, B)`. `{}` and `Tuple()` are the bare `Tuple`.

## When There Is No Such Element

| You send | It raises |
|---|---|
| `first`, `last`, `at:`, `max`, `min`, `average`, `anyOne` to an empty collection | `empty_collection` |
| `at:` with a key that a `Dictionary` doesn't have, also an empty one | `key_error` |
| `at:` with a wrong index, to a collection that isn't empty, or to any `Interval` | `index_out_of_bounds` |
| `from:to:` with a start below 1 to a `List` | `index_out_of_bounds` |
| `detect:` that finds nothing, also in an empty collection | `not_found` |
| `first` or `last` to a `Set`, `Bag`, `Dictionary` or `Queue` | `does_not_understand` |
| `peek` or `dequeue` to an empty `Queue` | `empty_queue` |

```beamtalk
#() first                         // => ERROR: empty_collection
"" at: 1                          // => ERROR: empty_collection
(Binary fromBytes: #()) at: 1     // => ERROR: empty_collection
(1 to: 0) first                   // => ERROR: empty_collection
#() max                           // => ERROR: empty_collection
#(1, 2, 3) at: 9                  // => ERROR: index_out_of_bounds
#(1, 2, 3) at: 0                  // => ERROR: index_out_of_bounds
(1 to: 0) at: 1                   // => ERROR: index_out_of_bounds
#(1, 2, 3) from: 0 to: 2          // => ERROR: index_out_of_bounds
#(1, 2, 3) detect: [:x | x > 10]  // => ERROR: not_found
Set new first                     // => ERROR: does_not_understand
```

All but `does_not_understand` are a `RuntimeError`. Catch them together and tell them apart by `e kind`:

```beamtalk
[#() first] on: RuntimeError do: [:e | e kind]  // => #empty_collection
```

These don't raise:

```beamtalk
#(1, 2, 3) detect: [:x | x > 10] ifNone: [0]  // => 0
#() rest                   // => #()
#() take: 3                // => #()
#() drop: 3                // => #()
#() sum                    // => 0
#(1, 2, 3) from: 3 to: 1   // => #()
#(1, 2, 3) from: 2 to: 99  // => #(2, 3)
```

`detect:` and `detect:ifNone:` work alike for every collection and for a `Stream`. The error names the class of the receiver.

### Collections Without an Order

`Array`, `List`, `Interval`, `String` and `Binary` have an order, and so `first` and `last`. `Set`, `Bag` and `Dictionary` have none. Ask them for `anyOne`, or sort:

```beamtalk
(Set new add: 1) anyOne                // => 1
(Bag withAll: #(1, 1, 2)) anyOne       // => _  // 1 or 2
#{#a => 1} anyOne                      // => 1  // a value, as for do:
Set new anyOne                         // => ERROR: empty_collection
(Set withAll: #(3, 1, 2)) asList sort  // => #(1, 2, 3)
```

- `anyOne` works for every collection. It may answer another element the next time.
- `do:`, `collect:`, `asList`, `printString` and `Json generate:` take the elements of a `Set` in no promised order, and a later version may change it. Where it matters, use `sort`, or `sort:` with a block for elements that have no `<`.
- An Exdura workflow must do the same steps on replay: sort a `Set`, or the keys of a `Dictionary`, before you go through it.
- For a set that keeps its order, use `SortedSet` from the `collections` package.
- **Large sets:** `includes:` is always fast, but `add:` and `remove:` copy the elements. Build a large `Set` in one go, with `Set withAll: aList` or `aList asSet`. A `Set` holds at most 16,777,215 elements; a larger one raises `resource_error`.

## Intervals

`to:` and `to:by:` make a sequence of integers without building a list. An `Interval` has the whole `Collection` protocol:

```beamtalk
1 to: 10                    // => (1 to: 10)
(1 to: 10 by: 2) asList     // => #(1, 3, 5, 7, 9)
(3 to: 1 by: -1) asList     // => #(3, 2, 1)
(1 to: 10) size             // => 10
(1 to: 10) last             // => 10
(1 to: 10) at: 5            // => 5
(1 to: 10) includes: 5      // => true
(1 to: 5) inject: 0 into: [:sum :x | sum + x]   // => 15
(1 to: 10) select: [:x | x isEven]              // => #(2, 4, 6, 8, 10)
```

- Start, limit and step are Integers. Anything else (`1 to: 2.5`, `1 to: 2 by: 0.5`, `nil`) raises a `TypeError`. A step of 0 raises too.
- **The loop `to:by:do:` isn't an `Interval`** and takes any number as limit and step: `1 to: 2 by: 0.5 do: [:x | ...]` runs with 1, 1.5 and 2.0. A step of `0` or `0.0` raises, and one that is no number raises a `TypeError`, as does such a limit. `to:do:` takes any number as limit, too.
- In typed code the block parameter of `to:by:do:` is an `Integer` if start and step are known to be `Integer`, otherwise a `Number`. See [Conditionals and Loops](guide-blocks-and-control-flow.md#conditionals-and-loops).

## Bags

A `Bag` has no order and counts how often each element occurs:

```beamtalk
b := Bag withAll: #(1, 2, 1, 3, 1)
b size                                     // => 5  // all occurrences
b occurrencesOf: 1                         // => 3
b includes: 9                              // => false
(b add: 2) occurrencesOf: 2                // => 2
(b add: 4 withCount: 5) occurrencesOf: 4   // => 5
(b remove: 1) occurrencesOf: 1             // => 2  // removes one occurrence
(Bag withAll: #(1, 1, 2)) inject: 0 into: [:sum :x | sum + x]  // => 4
```

- `do:` and `inject:into:` see an element once per occurrence. `counts` answers the elements with their counts as a `Dictionary`.
- A block for `collect:`, `select:` or `reject:` that writes an outer local raises `stateful_block_dispatch`. Send `asList` first.
- For a single element see [Collections Without an Order](#collections-without-an-order).

## Queues

A `Queue` adds at the back and takes from the front, both in constant time on average. For a `List` one of the two is slow.

```beamtalk
q := (Queue new enqueue: 1) enqueue: 2
q peek                       // => 1  // stays in the queue
{value, rest} := q dequeue   // the element and the queue without it
value                        // => 1
rest asList                  // => #(2)
q size                       // => 2
rest isEmpty                 // => false
Queue new dequeue            // => ERROR: empty_queue
```

- `size` counts the elements, so it takes longer for a long queue. `isEmpty` doesn't.
- A `Queue` is a `Collection`, front first: `do:`, `collect:`, `select:`, `reject:`, `detect:ifNone:`, `inject:into:`, `includes:` and `asList`. `collect:`, `select:` and `reject:` answer a `Queue` in the same order. `Queue withAll:` takes a list or another collection:

```beamtalk
((Queue withAll: #(1, 2, 3, 4)) select: [:x | x isEven]) asList  // => #(2, 4)
```

## Streams

A `Stream` is a recipe for a sequence. Nothing is computed until a terminal operation asks for elements, so a stream may be endless:

```beamtalk
s := (Stream from: 1) select: [:n | n isEven]   // 2, 4, 6, ...
s take: 5                                       // => #(2, 4, 6, 8, 10)
(Stream from: 1 by: [:n | n * 2]) take: 4       // => #(1, 2, 4, 8)
(#(1, 2, 3) stream collect: [:n | n * 10]) asList  // => #(10, 20, 30)
(Stream on: #(1, 2, 3, 4)) inject: 0 into: [:sum :n | sum + n]  // => 10
```

| Makes a stream | |
|---|---|
| `Stream from: 1` | 1, 2, 3, … without end |
| `Stream from: 1 by: aBlock` | each element from the one before, without end |
| `Stream on: aCollection`, `aCollection stream` | the elements of a `List`, `String` (its characters) or `Set` |
| `(File lines: path) unwrap`, `handle lines` | the [lines of a file](#reading-line-by-line) |

A `Dictionary` has no `stream`: use `doWithKey:`.

| Lazy: answers a new `Stream` | |
|---|---|
| `select:`, `reject:` | the elements that match, or that don't |
| `collect:` | each element transformed |
| `drop: n` | without the first n elements |

| Terminal: computes the answer | |
|---|---|
| `take: n` | the first n elements as a `List` |
| `asList` | all elements as a `List` |
| `do:` | runs the block for each element, answers `nil` |
| `inject:into:` | folds, starting with a value |
| `detect:`, `detect:ifNone:` | the first match; without one `not_found`, or the answer of the block |
| `anySatisfy:`, `allSatisfy:` | `true` or `false` |

- **`select:` on a `List` works at once and answers a `List`.** Only `stream` makes it lazy.
- `printString` shows the recipe, not the elements:

```beamtalk
#(1, 2, 3, 4, 5) select: [:n | n > 2]          // => #(3, 4, 5)
#(1, 2, 3, 4, 5) stream select: [:n | n > 2]   // => Stream(on: [...]) | select: [...]
```

**Side effects run when the terminal operation runs,** not where the pipeline is written. If you need them at once, use the collection's own `do:`.

```beamtalk
s := (Stream on: #(1, 2, 3)) collect: [:n | Transcript show: n. n * 2]  // shows nothing
s asList                                       // => #(2, 4, 6)  // shows 1, 2, 3
```

## Files

Most `File` methods answer a `Result`:

```beamtalk
File writeAll: "output.txt" contents: "hello"
(File readAll: "output.txt") unwrap     // => "hello"
File mkdirAll: "target/data/logs"
(File listDirectory: "target/data") unwrap  // => #("logs")
File rename: "output.txt" to: "target/data/output.txt"
File delete: "target/data/output.txt"
File deleteAll: "target/data"
```

Paths may be relative or absolute. Only the permissions of the operating system limit them.

| Read and write | Answers | |
|---|---|---|
| `File readAll: path` | `Result(String, Error)` | the whole contents |
| `File writeAll: path contents: text` | `Result(Nil, Error)` | creates or overwrites |
| `File appendAll: path contents: text` | `Result(Nil, Error)` | appends; creates the file if needed |
| `File writeNew: path contents: text` | `Result(Nil, Error)` | creates, or `already_exists` if anything is at the path. Bytes: `writeNewBinary:contents:` |
| `File writeNew: path contents: text mode: 8r600` | `Result(Nil, Error)` | the same with these permissions from the start. Bytes: `writeNewBinary:contents:mode:` |
| `File lines: path` | `Result` with a `Stream` | the [lines](#reading-line-by-line), one by one |
| `File open: path mode: mode do: block` | `Result(R, Error)` | a [handle](#file-handles) for the block, closed after it |
| `File open: path do: block` | `Result(R, Error)` | the same, for reading |
| `File open: path mode: mode` | `Result(FileHandle, Error)` | a handle that you close |
| `File openHandles` | `Array` | the handles of `open:mode:` that are open: `#[path, mode, owner]` |

| Ask | Answers | |
|---|---|---|
| `File exists: path` | `Boolean` | is a file there? `false` for a directory; `entryType:` answers for any entry |
| `File isFile: path` | `Boolean` | is it a regular file? |
| `File isDirectory: path` | `Boolean` | |
| `File info: path` | `Result(FileInfo, Error)` | `type`, `size`, `isExecutable`, `mode`, `inode`, `device`; doesn't follow links |
| `File size: path` | `Result(Integer, Error)` | bytes; follows links; `io_error` for a directory |
| `File listDirectory: path` | `Result(List(String), Error)` | the names in a directory |
| `File absolutePath: path` | `Result(String, Error)` | |
| `File parentDirectory: path` | `String` | the path without its last part, `"."` for a bare name |
| `File fileName: path` | `String` | the last part |
| `File extension: path` | `String` | with its dot, or `""` |
| `File tempDirectory` | `String` | the system's directory for temporary files |

| Change (answers `Result(Nil, Error)`) | |
|---|---|
| `File mkdir: path`, `File mkdirAll: path` | creates a directory; `mkdir:` needs the parent, `mkdirAll:` creates it too |
| `File delete: path` | deletes a file, an empty directory, or a symbolic link (not its target) |
| `File deleteAll: path` | deletes a directory with all that is in it |
| `File rename: from to: to` | renames or moves a file or directory |
| `File makeLink: newPath to: existingPath` | a hard link: a second name for the file |
| `File makeSymlink: linkPath to: target` | a symbolic link that holds `target` as given |
| `File setMode: path mode: 8r600` | sets the permissions |
| `File syncDirectory: path` | forces the directory's entries to disk |

- **Create once.** Of many processes that call `writeNew:contents:`, exactly one succeeds. Another process may see the file before it is complete. Missing parent directories aren't created. A path that ends in a slash never creates a file: it is `already_exists` if the directory is there, else `io_error`.
- **Permissions** are an Integer in octal, such as `8r640`. With `writeNew:contents:mode:` the file never has other permissions and appears complete, so others can't read a secret at any time. A bit that the system can't apply is an `unsupported` error.
- **Replace.** `rename:to:` over an existing file is one step: others see the old file or the new one, also when the node is killed. On Windows this needs the `beamtalk-exec` helper that comes with Beamtalk. Without it the log has a warning, and a node killed at that moment can leave the old file beside its place as `erl-<hex>-<hex>.tmp`.
- **Survive a power cut.** Write a new file, `sync` its handle, `rename:to:` it over the old one, then `syncDirectory:` the directory.

| | Linux | macOS | Windows |
|---|---|---|---|
| `writeNew:contents:` | yes | yes | yes |
| `writeNew:contents:mode:`, `setMode:mode:` | yes, except the sticky bit | yes, except the sticky bit | `unsupported` error |
| `mode` of `File info:` | permission bits | permission bits | `nil` |
| `syncDirectory:` | `fsync` | `F_FULLFSYNC`, which also empties the drive's cache | `unsupported` error |

On Linux and macOS, `writeNew:contents:mode:` needs a file system with permissions and hard links. FAT and some network shares answer `unsupported`.

### Reading Line by Line

`File lines:` holds a lazy [`Stream`](#streams), so a large file needs little memory:

```beamtalk
File writeAll: "app.log" contents: "ERROR a\nok\nERROR b\n"
((File lines: "app.log") unwrap select: [:l | l includesSubstring: "ERROR"]) asList  // => #("ERROR a", "ERROR b")
(File open: "app.log" do: [:handle | handle lines take: 1]) unwrap                   // => #("ERROR a")
File delete: "app.log"
```

- **Pipes and terminals:** on Linux, `File lines:` and `File open:do:` on a named pipe or `/dev/stdin` answer each line as it arrives. On macOS and Windows the lines come in chunks, when the writer has filled a buffer or closed the pipe. For the program's own stdin use `Console linesDo:`.
- **In another process** the stream of a file works only while the process that made it is alive, and for one process at a time. To hand the data on, make a list first, with `take:` or `asList`. A stream over a collection has no such limit.

### File Handles

A `FileHandle` reads and writes at a current position. That suits a log that you only append to, with a `sync` per record:

```beamtalk
(File open: "events.log" mode: #append do: [:handle |
  handle writeLine: "an event".
  handle sync
]) unwrap

handle := (File open: "events.log" mode: #read) unwrap   // you close this one
(handle seek: 3) unwrap                  // => 3
(handle read: 5) unwrap asString unwrap  // => "event"
(handle read: 99) unwrap size            // => 1  // the newline; at the end of the file 0
handle close
(handle read: 1) isError                 // => true
File delete: "events.log"
```

| Mode | |
|---|---|
| `#read` | reads; the file must exist |
| `#write` | writes; empties or creates the file |
| `#append` | creates the file if needed; every write goes to the end |
| `#readWrite` | creates the file if needed; keeps its contents |

The modes that write create missing parent directories. The path must be a regular file or a link to one: a directory, a named pipe or a device is an `io_error`.

| Method | The `Result` holds | |
|---|---|---|
| `read: n` | `Binary` | up to `n` bytes; fewer, or none, at the end of the file |
| `readAll` | `Binary` | the rest of the file |
| `write: data`, `writeLine: data` | `nil` | a `String` or `Binary`; `writeLine:` adds a newline |
| `position` | `Integer` | the current offset in bytes |
| `seek: offset` | `Integer` | goes to an absolute offset and answers it |
| `flush` | `nil` | hands buffered writes to the operating system |
| `sync` | `nil` | forces the data to disk (fsync) |
| `close` | `nil` | may be sent twice |

Two methods don't answer a `Result`: `isOpen` answers a `Boolean`, and `lines` a `Stream(String)` from the current position, which moves past each line answered.

- **Errors are in the `Result`:** any operation on a closed handle, a read with `#write`, a write with `#read`. Only `lines` raises instead, if the handle is closed or write-only.
- **Prefer `open:mode:do:`.** It closes the handle however the block ends. The block runs in your own process, may use `File` again, and has no time limit.
- **A handle of `open:mode:` is closed when its owner ends.** The owner is the process that opened it (an actor, a test, a script) or, at the REPL, the session, so the handle lives from one input to the next.
- You can keep a handle in a field, but not [send it to another actor](guide-actors.md#sendability-tiers-adr-0103) or to another node.

## JSON

`Json generate:` writes a `Dictionary` as an object and every other collection as an array, in the order of `asList`:

```beamtalk
Json generate: #[1, (Queue withAll: #(2, 3))]  // => "[1,[2,3]]"
Json generate: (Stream from: 1)                // => ERROR: type_error
```

- All elements are written: `(1 to: 1000000)` gives a million numbers, and a `Bag` repeats each element. Write `aBag counts` for the short form.
- A `Tuple` and a `Stream` raise a `type_error`. Send the stream `take:` first.
- `asJson` decides the form. Your own `Collection` subclass inherits one that answers the elements. Override it where another form fits better (a sorted map would answer a `Dictionary`), or if the collection never ends.

### Objects as JSON

An object that uses `JsonMappable` says which fields go into the JSON, and under which key. Other fields are left out:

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

```beamtalk
(Issue issueId: "7" title: "Bug" secret: "s") asJson
// => #{"issue_id" => "7", "title" => "Bug"}
Json generate: (Issue issueId: "7" title: "Bug" secret: "s")
// => "\{""issue_id"":""7"",""title"":""Bug""}"
```

- It works for actors too, and nested objects are converted as well. `mapField:to:using:` takes a block that converts the value.
- **Chain with `|>`, not with a cascade:** a `JsonMapping` is a value, and a cascade drops every entry but the last.
- **Your own `asJson` in the class body wins.** A `Collection` subclass inherits an `asJson` already, so it needs `uses: JsonMappable overriding: #(#asJson)`.
- **nil** is written as `null`, also when the converter answers it. `|> omittingNil` leaves such keys out.
- **`class jsonMapping` runs once per class** and is kept until any class is loaded, reloaded or removed. It must answer the same mapping every time. `JsonMapping forClass: aClass` answers the kept one.
- **A subclass** inherits the mapping. If it declares fields of its own, `asJson` raises a `user_error` that names them, until you override `class jsonMapping`: `super jsonMapping |> mapField: #extra`, or just `super jsonMapping` to leave them out on purpose.
- **Secrets.** A mapped `secretState` field of an actor, also an inherited one, is written as `"[redacted]"`. But **any** converter on it, even `[:v | v asString]`, gets the real value and puts it into the JSON. The `secretFields` of a `Value` are **not** redacted: leave them out of the mapping. If the runtime can't tell which fields are secret, `encode:` raises a `runtime_error`.
- **`encode:`** applies a mapping to one object and answers a `Dictionary`. It doesn't convert nested objects; `Json generate:` does, and raises a `type_error` for a cycle.
- **Errors.** A key that is used twice raises when the mapping is built, and a field that the object doesn't have when it is encoded. An error in a converter keeps its class and kind, and its message names the field and the key.
- `encode:` checks the entries, also those of `withEntries:`: each needs a Symbol `#field`, a String or Symbol `#key`, and a block or `nil` as `#using`, and no key twice.

## Ets Tables

`Ets` wraps Erlang's ets tables. Processes share a table without sending messages, or an actor keeps one for itself.

| Constructor | Name | Reads | Writes | For |
|---|---|---|---|---|
| `Ets new: #name type: t` | node-wide | any process | any process | state that actors share |
| `Ets newOrExisting: #name type: t` | node-wide | any process | any process | the same, if the table may exist already |
| `Ets private: t` | none | owner | owner | one actor's own state, secrets |
| `Ets protected: t` | none | any process | owner | one writer, many readers |

| Type | Holds |
|---|---|
| `#set` | one entry per key, no order |
| `#orderedSet` | one entry per key, sorted by key |
| `#bag` | several entries per key, all different |
| `#duplicateBag` | several entries per key, also equal ones |

```beamtalk
cache := Ets new: #myCache type: #set
cache := Ets named: #myCache       // in another actor

cache at: "key" put: 42            // => _
cache at: "key"                    // => 42
cache at: "missing"                // => nil
cache at: "missing" ifAbsent: [0]  // => 0
cache at: "key" ifPresent: [:v | v + 1]  // => 43  // nil if absent
cache at: "key" ifPresent: [:v | v * 10] ifAbsent: [0]  // => 420  // one lookup; a stored nil is present
cache includesKey: "key"           // => true
cache includes: 42                 // => true  // goes through all values
```

**Atomic changes** work for `#set` and `#orderedSet`; the bag types raise `unsupported_table_type`:

```beamtalk
cache at: "hits" increment: 1      // => 1  // a missing key counts from 0
cache at: "key" update: [:v | (v ifNil: [0]) + 1]  // => 43  // v is nil if the key is missing
```

The block of `at:update:` may run more than once when others write too, so it must have no side effects.

**The rest:**

```beamtalk
cache size                         // => 2
cache isEmpty                      // => false
cache isNotEmpty                   // => true
cache keys size                    // => 2  // a List; no order for a #set
cache removeKey: "hits" ifAbsent: [nil]  // => 1  // removes and answers the value in one step
cache removeKey: "none"            // => _  // nothing happens if the key is absent
(cache collect: [:v | v * 2]) first  // => 86
cache values                       // => #(43)
cache asDictionary                 // => #{"key" => 43}
cache keysAndValuesDo: [:k :v | Transcript showCr: "{k}: {v}"]  // => _  // or doWithKey:
cache removeAll                    // => _  // keeps the table
cache delete                       // => _  // the table is gone
```

- `do:`, `select:`, `collect:` and the other messages of `Enumerable(V)` work on the values as they were when the message was sent.
- Printing or inspecting a table never shows its entries.

### Who Owns a Table

The process that creates a table owns it. When the owner ends, the table is deleted. For an actor's own table, use a field typed `:: Ets`:

```beamtalk
Actor subclass: SessionStore
  state: table :: Ets

  initialize -> Nil =>
    self.table := Ets private: #set
    nil

  remember: id state: s => self.table at: id put: s
  claim: id => self.table removeKey: id ifAbsent: [nil]
```

- **A name exists once per node.** A second actor of the same class that creates `#myCache` again gets `already_exists`. Unnamed tables avoid that; `Ets named:` can't find them.
- **`access_denied`** is raised if another process uses a `private:` table, or writes to or deletes a `protected:` one.
- **`delete`** frees the memory before the owner ends. Leave it to the owner, and send the owner a message from elsewhere: nothing stops another process from deleting a named table. `delete` of a table that is gone raises `stale_table`.
- **At the REPL and in MCP `evaluate`,** each input runs in a short-lived process. A named table belongs to the session: it stays for the next inputs, and is deleted when the session ends. A `private:` or `protected:` table is deleted when the input that created it has finished, so create it in the actor that uses it.

## Atomic Counters

An `AtomicCounter` is an integer with a name that many processes can count up and down without messages:

```beamtalk
c := AtomicCounter new: #requests     // starts at 0
c := AtomicCounter named: #requests   // in another actor
c increment                    // => 1
c incrementBy: 7               // => 8
c decrement                    // => 7
c compareAndSet: 7 to: 10      // => true  // sets 10 only if the value is 7
c decrementBy: 3               // => 7
c value                        // => 7
c reset                        // => nil  // sets 0
c delete                       // => nil
c value                        // => ERROR: stale_counter
```

- `value` may be out of date at once when others count. `reset` isn't atomic with increments and decrements that run at the same time.
- **A counter lives until `delete`** or until the node stops, also when the process that created it ends.
- After `delete`, every operation raises `stale_counter`, until `new:` creates a counter with the same name. The old object can then use the new counter, but not delete it.
- The value is a signed 64-bit integer. An operation that would leave that range raises `argument_error` and changes nothing.
