<!-- btfixture: learning/fixtures/counter.bt -->

# Workspace and Reflection

Part of the [language guide](beamtalk-language-features.md): `Beamtalk`, `Workspace`, `Program`, code queries and sessions.

## Workspace and Reflection API

Beamtalk exposes system reflection and workspace operations as typed message
sends to **class-side facades** (ADR 0040, ADR 0129). `Beamtalk`, `Workspace`,
`Transcript` and `SystemNavigation` are ordinary sealed, stateless classes:
every operation is a `class sealed` method sent to the class itself, there is no
instance to construct, and `Beamtalk new` (etc.) is a compile error. They are
not injected names, so they resolve exactly like `Integer` does and mean the same
thing in the REPL, `beamtalk run`, `beamtalk test` and releases. There is no
`current`, `default` or singleton accessor to call first.

| Facade | Purpose | Needs a workspace? |
|--------|---------|--------------------|
| [`Beamtalk`](#beamtalk--system-reflection) | Class registry, help, release reflection | No |
| [`Workspace`](#workspace--project-operations) | Loading, testing, bindings, flush/change log | Yes (except `isAvailable`) |
| [`Transcript`](#transcript--the-repls-shared-log) | REPL shared log; day-0 output convenience | Only `recent` / `clear` |
| [`SystemNavigation`](#systemnavigation--cross-class-code-queries) | Cross-class code queries | No |

Facts about the BEAM node or the running program are on `Node` and `Program`, and
logging control is on `Logger`; none of these are on `Beamtalk`.

### `Beamtalk` — System reflection

Provides access to the class registry, documentation and release provenance.
Analogous to Smalltalk's `Smalltalk` global. Works everywhere, with no workspace.

| Method | Returns | Description |
|--------|---------|-------------|
| `version` | `String` | Beamtalk version string |
| `allClasses` | `List(Class)` | All registered classes (class objects) |
| `classNamed: #Name` | `Class` or `nil` | Look up a class by name (Symbol or String) |
| `help: aClass` | `String` | Class documentation: name, superclass, method signatures. Accepts a class, a Symbol or a String |
| `help: aClass selector: #sel` | `String` | Documentation for a specific method |
| `erlangHelp: "module"` | `String` | Type signatures and EEP-48 docs for an Erlang module |
| `erlangHelp: "module" selector: #fun` | `String` | Documentation for one function of an Erlang module |
| `releaseInfo` | `Dictionary` | This node's release provenance; `#{#release => nil}` on a non-release node (never an error) |
| `shapeManifest` | `Dictionary` | `className -> #{#version, #fields, #migrations}` for every registered project class (ADR 0125 §3.4) |
| `codeMark` | `CodeMark` | A mark of the code loaded now; only for `codeChangedSince:` |
| `codeChangedSince: mark` | `Boolean` | Whether code was loaded since the mark was taken |

```beamtalk
Beamtalk version
// => "_"

Beamtalk allClasses includes: Integer
// => true

Beamtalk classNamed: #Counter
// => Counter  // or nil if not loaded

Beamtalk help: Integer
// => "== Integer < Number ==\n_"

Beamtalk help: Integer selector: #+
// => "== Integer >> + ==\n_"
```

A long-running engine that holds processes or blocks can ask whether a reload may be behind a loss.
Code that has been replaced twice is purged: a process still running it is ended, and a block made by
it raises `badfun`. Take the mark no later than you start the process or obtain the block, and keep
it as long as you hold that: one taken anew at each step can miss a reload.

```beamtalk
mark := Beamtalk codeMark
Beamtalk codeChangedSince: mark
// => false
Object subclass: MarkProbe
Beamtalk codeChangedSince: mark
// => true
```

The mark moves before the load's own call returns: for every class load and removal, including a
`code:load_file` or release upgrade of a compiled class, and for a native Erlang module that
`Workspace` loads or removes. A native module loaded by other means does not move it.
Reloading a protocol moves it only through the classes that use it. It may answer
`true` although nothing you use changed, and is always `true` for a mark taken during a load. A mark
means nothing on another node or after a restart.

`aClass beamModuleName` answers the BEAM module that holds a class's compiled code, or `nil`. It is
for tools; the compiler chooses the name.

`Beamtalk` has no namespace-snapshot accessor. Use `Beamtalk classNamed:` / `Beamtalk allClasses`
for the class registry, or `SystemNavigation` for queries over it.

**Logging and debug control are on `Logger`, not `Beamtalk`** (ADR 0129 §3,
BT-3653). The selectors are unchanged and, like `Logger info:`, need no
workspace:

| Method | Returns | Description |
|--------|---------|-------------|
| `Logger logLevel` / `Logger logLevel: level` | `LogLevel \| #all \| #none` / `Nil` | Read / set the OTP primary log level |
| `Logger logFormat` / `Logger logFormat: format` | `LogFormat` / `Nil` | Read / set the log output format |
| `Logger debugTargets` | `List(Symbol)` | Debug targets available to enable |
| `Logger enableDebug: target` / `Logger disableDebug: target` | `Nil` | Turn debug logging on or off for a target; see [Debug targets](beamtalk-tooling.md) |
| `Logger activeDebugTargets` | `List(Symbol)` | Targets with debug logging currently on |
| `Logger disableAllDebug` | `Nil` | Turn all debug logging off |

### `Workspace` — Project operations

Provides file loading, testing, bindings and the flush/change-log loop. Scoped to
the running workspace: every selector raises a structured `no_workspace` error where
no workspace runs (e.g. `beamtalk test`); `Workspace isAvailable` asks without
raising. It works under `beamtalk run`, `workspace` and `release` modes.

Facts about the BEAM node or the running program are **not** on `Workspace`
(ADR 0129 amendment): node introspection lives on [`Node`](#node-introspection-adr-0129-amendment)
and the root supervisor on `Program rootSupervisor`.

| Method | Returns | Description |
|--------|---------|-------------|
| `isAvailable` | `Boolean` | True iff a workspace is running on this node. Never raises |
| `load: "path"` | `List(Behaviour)` or Error | Compile and load one `.bt` file; a directory raises `eisdir` (use `sync` for a project) |
| `newClass: source at: path` | `List(Behaviour)` | Create a brand-new class from source at `path`; logs a `kind: #'new-class'` ChangeEntry (ADR 0082) |
| `moveClass: AClass to: "path"` | `Behaviour` | Move a class's declaration to another file (ADR 0114) |
| `classes` | `List(Behaviour)` | All loaded user classes (those with a recorded source file) |
| `testClasses` | `List(Behaviour)` | Loaded classes that inherit from `TestCase` |
| `bindings` | `BindingsView` | Live, write-through view of the `bind:as:` entries (see [Sessions and binding layers](#sessions-and-binding-layers-adr-0081)) |
| `bind: value as: #Name` | `Nil` | Register a value under a name for REPL evals. Refuses any registered class name (`name_conflict`) |
| `unbind: #Name` | `Nil` | Remove a registered name; raises if it is not found |
| `currentSession` | `Session` or `nil` | The calling process's REPL session (same value as `Session current`); `nil` outside a REPL eval |
| `sessions` | `List(Session)` | All live REPL sessions as `Session` values |
| `sync` | `Dictionary` | Incrementally compile the project's changed files (`:sync`) |
| `recheckImage` | `Dictionary` | Whole-image type re-check, with `checked` / `stale` / `findings` (ADR 0105) |
| `test` | `TestResult` | Run all loaded test classes |
| `test: AClass` | `TestResult` | Run a specific test class |
| `changes` | `ChangeLog` | Pending in-memory changes (ADR 0082) — see [Saving live edits back to disk](guide-live-code.md#saving-live-edits-back-to-disk--compilesource-changelog-and-flush-adr-0082) |
| `flush` | `FlushResult` | Write every durable + flushable ChangeEntry back to its source file (ADR 0082) |
| `flush: filter` | `FlushResult` | Flush a subset (Class / Symbol kind / `#{#file => path}`) |
| `flush: filter confirmDestructive: bool` | `FlushResult` | Flush a subset, confirming destructive entries (ADR 0113) |
| `flushIncludingDestructive` | `FlushResult` | Flush including destructive entries (ADR 0113) |
| `autoflush` | `Boolean` | Workspace setting (default `false`); persists across restarts |
| `autoflush: enabled` | `Boolean` | Toggle write-through: every durable patch immediately flushes (best-effort) |
| `startSupervisor: AClass` / `stopSupervisor: AClass` | `Supervisor` / `Nil` | Attach / stop a supervisor under the workspace supervisor |
| `dependencies` | `Dictionary(String, Package)` | Direct dependency packages of the workspace |

<!-- btskip: reads files that a checkout does not have -->
```beamtalk
Workspace isAvailable
// => true  // false under `beamtalk test`, where every other selector raises no_workspace

Workspace load: "examples/counter.bt"
// => #(Counter)  (Counter is now registered)

Workspace classes includes: Counter
// => true

Workspace testClasses includes: CounterTest
// => true

(Workspace test: CounterTest) failed
// => 0  (all tests pass)

Node current actors unwrap size
// => 3  (number of live actors; see Node introspection below)
```

### Text and bytes (`Console`)

Text is UTF-8. Every launcher (`beamtalk run`, `beamtalk test`, releases, the escript) boots the node with `-kernel standard_io_encoding unicode`, so `Console printLine: "café"` writes the UTF-8 bytes `63 61 66 c3 a9` to a pipe, a file or a terminal alike, and `Console readLine` decodes UTF-8 from stdin. `String` is text; `Binary` is bytes. Files are byte-oriented: `File readBinary:` / `writeBinary:` move bytes unchanged, and decoding to a `String` is an explicit, checked step (`File readAll:` and `Binary asString` answer an error `Result` for invalid UTF-8). `Binary split:` cuts bytes at a separator without decoding them. File names follow the same rule: `File listDirectory:` and `File readLink:` answer an error `Result` carrying the raw bytes for a name that is not valid UTF-8, never a shortened list. `File isFile:` and `isDirectory:` follow symbolic links; `File isSymlink:`, `readLink:`, `entryType:` and `info:` look at the link itself (`info:` answers a `FileInfo` with `type`, `size`, `isExecutable`, `mode`, `inode` and `device`). `File makeLink:to:` (hard) and `makeSymlink:to:` create links; the first argument is the new name. `File delete:`, `deleteAll:` and `rename:to:` act on a link itself and never on its target, unless the path is written with a trailing `/`, which names what the link points at (`deleteAll: "link/"` then deletes the target's contents). A path names the file whose name is the UTF-8 bytes of the `String`, whatever the locale, so non-ASCII names work under `LANG=C`.

**Arguments, environment variables and file names.** These are UTF-8 too, whatever the locale: every launcher boots the node with `+fnu`, so a program started with no locale (`LC_ALL=C`, a minimal container, cron, ssh) gets the same text as one started in a UTF-8 terminal. Bytes that are not valid UTF-8:

- A program argument cannot be a `String`, so the program ends with `invalid_argument` ("Program argument is not valid UTF-8") and exit status 1 before `main:` runs. `beamtalk run` refuses it itself, with exit status 2.
- An environment variable is read as Latin-1: the bytes `61 ff` answer `"aÿ"`.
- A file name is an error `Result` carrying the bytes, as above.
- The current directory must have a UTF-8 path. In one that has not, Erlang/OTP fails while it starts, prints an error report and does not exit. The same happens to any Erlang program in a UTF-8 locale.

On macOS and Windows Erlang uses Unicode for these by default, so there the locale never mattered.

**Reading input.** `Console readLine` answers one line of stdin with its newline stripped, or `nil` at end of input. `Console readAll` answers everything left on stdin as one `String`, line endings kept, or `""` at end of input. Use `readAll` for a program that consumes piped input as a whole (a filter, a parser): it reads through the same io server in large chunks, several times faster than joining `readLine` results, and it can follow `readLine` calls, answering what they left. `Console linesDo: [:line | ...]` runs a block with each line left on stdin. It answers the same lines as a `readLine` loop. On a pipe or a terminal the block runs with each line as soon as it arrives (`tail -f log | program`), at about the speed of that loop. When stdin is redirected from a file (`program < file`), it reads a megabyte at a time, several times faster (on Windows, line by line). What it has read past the current line stays with the calling process, so a block may call `readLine` itself, and after a block that leaves early (`^`, an exception) `readLine`, `readAll` and `linesDo:` in that process go on with the following line. Under the REPL stdin is closed, so `readLine` answers `nil`, `readAll` answers `""` and `linesDo:` runs no block. So do they in a release started with `foreground`, and in a program started without an input (`< /dev/null`, `< NUL`, a scheduled task) by `beamtalk run`, as an escript, or by a release's `eval` or `rpc`, and always under `beamtalk test`. On Windows, start an escript by its `.cmd` file for that: with `escript name < NUL`, what the program prints after its first read is lost.

**Asking for a terminal.** `Console isTerminal`, `isErrorTerminal` and `isInputTerminal` answer whether stdout, stderr and stdin are a terminal rather than a pipe or a file; each can be redirected alone. `Console columns` answers the width of the terminal the program writes to, or `nil` without one. Use them to write colours or progress lines for a person only, and to ask a question only when someone can answer:

```beamtalk
esc := (Character value: 27) asString
bold := [:text | Console isTerminal ifTrue: [esc ++ "[1m" ++ text ++ esc ++ "[0m"] ifFalse: [text]]
Console printLine: (bold value: "done")
```

They answer for the program's own streams under `beamtalk run`, as an escript and in a release. A release started with `foreground` has an empty stdin, so `isInputTerminal` is `false` there. Code in a REPL or under `beamtalk run --connect` runs in the workspace's node, which cannot know the caller's terminal: the three answer `false` and `columns` answers `nil`.

**Writing bytes.** `Console print:` and `printLine:` write *text*, so a `Binary` that is not valid UTF-8 cannot go through them. Use `Console writeBytes:` for an image, gzip data or a binary protocol: it writes the `Binary` to stdout unchanged, whatever its byte values, and returns `nil`. A `String` is a `Binary`, so `writeBytes:` writes its UTF-8 bytes; any other value raises `type_error`. There is no byte path for stderr.

```beamtalk
Console writeBytes: (Binary fromBytes: #(104, 105, 10))
// => nil
```

`writeBytes:` switches the device to latin1 (a byte pass-through) for the one write and then restores the previous encoding. The switch, write and restore run in a helper process under a node-local lock, so a caller that is killed mid-write cannot leave stdout in latin1 and concurrent `writeBytes:` calls take turns. Text another process prints during the write is written as latin1: code points up to U+00FF come out as single non-UTF-8 bytes, and a code point above U+00FF cannot be encoded, so that other write may fail with an `io_error`. The lock is node-wide, so a device that never answers stalls every `writeBytes:` caller. In the REPL the capture device refuses the switch and re-encodes as UTF-8, so a byte above 0x7F is not written unchanged there: use `writeBytes:` from `beamtalk run` programs and scripts.

**Invalid UTF-8 on input.** Not detected yet. When a stdin line is not valid UTF-8 the BEAM decodes it as latin1 before `Console readLine` sees it, so `0xFF` reads as `ÿ` and the result is a valid but wrong `String`. This is a limitation of stdin only: the shared `user` io device does not give the raw bytes. Read input that may not be UTF-8 as bytes instead, from a file with `File readBinary:` or from a socket, and decode it explicitly: `Binary asString` answers an error `Result` naming the bad offset, and `Binary asStringLossy` replaces each invalid sequence with U+FFFD and always answers a `String`.

**Windows.** Piped and redirected output is UTF-8 bytes on every platform; the reader decodes it. The console's own code page is a property of the console, not of the process, and Beamtalk does not change it (a deliberate choice for now: no `SetConsoleOutputCP` in the CLI, no `chcp` around the BEAM in the `.cmd` launcher; it will be revisited if a Windows user reports a problem): on a legacy code page (conhost with an OEM page) non-ASCII output can be shown wrongly even though the bytes are right. Run `chcp 65001` first, or use Windows Terminal. Windows PowerShell 5.1 decodes a native command's output with `[Console]::OutputEncoding`, so set `[Console]::OutputEncoding = [Text.UTF8Encoding]::new()` before running `beamtalk run`; PowerShell 7 needs nothing.

### `Transcript` — The REPL's shared log

`Transcript` is a sealed, stateless class-side facade (ADR 0129 §5). It has no
instance, no stream protocol and no capture API. Its behaviour depends on whether
an interactive workspace is running:

| Selector | In an interactive workspace | Elsewhere (`run`, `test`, releases) |
|----------|-----------------------------|-------------------------------------|
| `show: value` | Appends the value's text to the workspace transcript | One Logger `notice` event, domain `[beamtalk, user, transcript]` |
| `cr` | Appends a newline | No-op |
| `showCr: value` | `show:` then `cr` | One Logger event |
| `recent` | The buffered lines (`List(String)`) | Raises `no_workspace` |
| `clear` | Empties the buffer | Raises `no_workspace` |

```beamtalk
Transcript showCr: "Hello"
Transcript show: "a"; cr; show: "b"
Transcript recent
```

Outside a workspace the Logger route prints plain text, one line per event, so two
consecutive `show:` sends are two events, not one line. Each send writes to stdout
before it returns, as `Console` does: no line is dropped, what one process prints
through the two stays in order, and a reader that doesn't keep up slows the program
down. A process started from another node (from a remote shell, say) prints here in
the same way, and also sends each line to that node, to the process's group leader, so
it appears where `Console` output does. So `bin/<name> rpc` prints on its stdout what
the entry, and the processes it starts, print through `Transcript`. The printing
process does not wait for that node: a reader there that has stopped, or gone, does not
hold up the program, and what it has not yet read waits on that node. Silencing or redirecting the output is
ordinary Logger configuration on the transcript domain, on the node that prints; it
covers both copies. (A release whose `sys.config` gives `beamtalk_transcript_log`
another handler module sends the other node's copy through OTP's `logger_proxy`, whose
queue drops events when very many wait.)

**Guidance:** `Transcript` exists for newcomers and REPL use. Programs should use
`Logger` (structured logging, ADR 0064) for diagnostics and `Console` for plain
stdout/stderr. The `show:` / `showCr:` convenience methods on `Object` delegate to
`Transcript`. There is no `showLine:`; use `showCr:`.

### Node introspection (ADR 0129 amendment)

Reads of *node* state are per-node queries on `Node` (ADR 0126), not `Workspace`
selectors. Every one answers a `Result` on every receiver, including
`Node current`, so a selector has one return type; a peer is reached via `erpc`
and its failures come back as `Error` values (`node_down`, `timeout`,
`resource_error`, `insecure_distribution`, `remote_code_mismatch`), never raised. They work in every
boot context, including `beamtalk test`.

| Method | Returns | Description |
|--------|---------|-------------|
| `aNode actors` | `Result(List(Actor), Error)` | Every live actor on the node (runtime-owned actor registry) |
| `aNode actorsOf: AClass` | `Result(List(Actor), Error)` | Live actors of the class or a subclass |
| `aNode actorAt: pidStr` | `Result(Actor \| Nil, Error)` | The live actor with that pid string, or `nil` |
| `aNode processes` | `Result(SupervisionTree, Error)` | The node's `default`-scope supervision tree (ADR 0092) |
| `aNode supervisors` | `Result(List(Supervisor), Error)` | Root application supervisor plus workspace-attached ones |
| `aNode shapeSkew` | `Result(Integer, Error)` | Classes whose shape version differs from this node's (ADR 0126 §8) |
| `Node connected` | `List(Node)` | Visible connected peers (replaces `Workspace nodes`) |

`aNode actors` lists **every** live actor, whereas `Actor allRegistered` /
`Actor allRegisteredOn: aNode` list only the **name-registered** ones (`Actor named:`).
The root supervisor and the declared supervisor class are program/manifest facts:

<!-- btskip: example output is illustrative and differs from a live run (e.g. `Result ok: #(...)` vs `Result ok: #(Actor(Counter, 0.`) -->
```beamtalk
Node current actors unwrap size          // every live actor on this node
Node current actorsOf: Counter           // => Result ok: #(...)
Node connected collect: [:n | n shapeSkew unwrap]
Program rootSupervisor                   // running application's root supervisor, or nil
(Package named: "my_app") supervisorClass  // declared [application] supervisor class, or nil
(Package named: "my_app") repository       // the address of its source in beamtalk.toml, or nil
```

### Class-based reload via `Behaviour >> reload`

Every class records the source file it was compiled from. You can reload a class
directly via a message send — no file path needed:

| Method | Returns | Description |
|--------|---------|-------------|
| `sourceFile` | `String` or `nil` | Path the class was compiled from; `nil` for stdlib/dynamic classes |
| `reload` | `self` | Recompile from `sourceFile`, hot-swap BEAM module |

<!-- btskip: example output is illustrative and differs from a live run (e.g. `"examples/counter.bt"` vs `nil`) -->
```beamtalk
Counter sourceFile
// => "examples/counter.bt"

Counter reload
// => Counter  (recompiled and hot-swapped)

Integer sourceFile
// => nil  // stdlib built-in, no source file

Integer reload
// => Error: Integer has no source file — stdlib classes cannot be reloaded
```

Hot-swap semantics follow BEAM conventions: live actors running the old code
continue their current message; the next dispatch uses the new code.

#### `removeFromSystem` — removing a whole class (BT-785, ADR 0113)

`removeFromSystem` tears a class down entirely: stops its live actors and
what its constructors made, purges the BEAM module, and purges every derived
registry (xref, protocol conformance, compiler cache, workspace
source). It is a hard, unconditional refusal for stdlib classes and
classes with subclasses — there is no in-memory-but-non-flushable
escape hatch.

It also refuses while any supervisor still holds a child of the class (a
static child spec, a `DynamicSupervisor` child, or a child started through a
`withClassMethod:` factory), including supervisors nested anywhere in a tree
and a `transient` child that has exited normally but whose spec remains
([BT-4936](https://linear.app/beamtalk/issue/BT-4936)). The error names the
supervisor and the child, and nothing is stopped or removed. Remove the child
from the supervisor first (`terminateChild:` then `deleteChild:`), then remove
the class. Unsupervised actors of the class are stopped as before.

A constructor of the class that is still running is waited for, for 5 seconds.
Then `removeFromSystem` raises a `timeout` error, and the class stays. Its
unsupervised actors have been stopped by then. Remove the class again once the
constructor has ended.

If a process still runs a method of the class, the class is removed all the same
and the removal is in the ChangeLog, but its code can't be unloaded.
`removeFromSystem` then raises an error that says so.

<!-- btskip: does not run as written: Cannot remove stdlib class 'Integer' -->
```beamtalk
Counter removeFromSystem   // => nil  // Counter class removed; refuses if Counter has subclasses
Integer removeFromSystem   // => Error: cannot remove stdlib class
```

A protocol is different: it is edited in its source file for now. `removeFromSystem`
takes a protocol of your own out of the running system, and says which file still declares
it. Nothing is recorded, so a flush doesn't touch the file, and edits of the protocol that
weren't saved are dropped. `Workspace sync` loads the protocol again, and says so, for as
long as the file declares it.

A successful removal of a class also logs a durable `kind: #'remove-class'` ChangeEntry
(ADR 0113 Phase 1) — the same audit-trail-is-unconditional rule every other
in-memory mutation follows. Flushing that entry deletes the class's `.bt`
file, which is why it needs its own confirmation gesture — see
[Destructive flush — `flushIncludingDestructive` and `confirmDestructive`](#destructive-flush--flushincludingdestructive-and-confirmdestructive-adr-0113)
below.

For removing a single method while keeping the class, see
[`removeSelector:` / `removeSelector:ifAbsent:`](guide-live-code.md#removing-methods--removeselector-and-removeselectorifabsent-adr-0112)
above.

A pending (unflushed) `#'remove-class'` entry is revertable, same as any other
ChangeLog entry: `Workspace changes revert: anEntry` recompiles and reinstalls
the whole class from the entry's recorded prior source, reusing the same
install path `newClass:at:` uses (ADR 0113 Phase 3). Before reinstalling, the
runtime checks that nobody else changed the file; if it was edited externally
(another session, git, an editor) while the removal sat pending, `revert:`
raises a structured error instead of silently discarding the external edit —
the class stays removed and the original entry stays pending (BT-3213). Your
own unsaved edits of the class from before the removal are no external edit:
the class comes back with them, and they are pending again (BT-7156). Once
flushed — the `.bt` file actually deleted — the entry is pruned from the
active view and `revert:` has nothing left to act on; recovering a flushed
removal is git's job. The class's older unsaved edits go with it: they are no
longer pending, and `revert:` can't undo them. `removeSelector:`'s `#'remove-method'` entries are
revertable the same way (they re-install the removed method's recorded prior
body).

#### Renaming a class or method — `renameTo:`, `renameSelector:to:`, and `moveClass:to:` (ADR 0114)

`renameTo:` (class rename) and `renameSelector:to:` / `renameSelector:to:ifAbsent:`
(method rename) give a class or method a new identity in place — unlike
`removeFromSystem` + `newClass:at:`, which would lose instance identity,
in-place undo, and any automatic reference fixing. Both compute their
rewrite sites from the same xref infrastructure `SystemNavigation` exposes
above (`referencesTo:`, `sendersOf:`, `implementorsOf:`) rather than a new
query, follow `removeSelector:`'s established shape (sealed class-side
methods, return the receiver for chaining, raise a structured
`#beamtalk_error{}` — reusing `removeSelector:`'s `selector_not_found` kind —
on an absent source, paired with an `ifAbsent:` escape hatch), and — like
`removeFromSystem` — never touch disk on their own; the resulting entry
needs its own confirmed destructive flush (below) to reach disk.

<!-- btskip: syntax sketch, not a complete evaluable program -->
```beamtalk
sealed renameTo: aNewName :: Symbol -> Behaviour
sealed renameSelector: aSelector :: Symbol to: aNewSelector :: Symbol -> Behaviour
sealed renameSelector: aSelector :: Symbol to: aNewSelector :: Symbol
    ifAbsent: absentBlock :: Block(T) -> Behaviour | T
```

**Receiver and side**, for `renameSelector:to:`, mirrors `removeSelector:`:
`Counter renameSelector: #a to: #b` touches the instance-side table,
`Counter class renameSelector: #a to: #b` touches the class-side table.

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
Counter renameTo: #Accumulator
Counter renameSelector: #increment to: #incrementBy
Counter class renameSelector: #ofSize: to: #withCapacity:
```

Classes and protocols of the standard library can't be removed, renamed or moved.
`renameTo:` and `moveClass:to:` take only a class. Protocols and `type` aliases of your own
are renamed and moved in their source file for now: change it and load it again.

A live rename changes classes only. When a protocol or a `type` alias uses the class,
`renameTo:` is refused, and so is undoing a rename when one uses the new name; the error
names them. That includes an alias typed at the prompt: type it again without the class first.
Undoing a rename changes only what the rename changed. When other code uses the
new name too, whether it began to since the rename or did so before, the undo is refused and
names that code. If that code means this class, rename the class back instead, which changes
it too. If not, take the name out of it first.

A collision with an existing name is refused, loudly, the same way
`removeFromSystem` refuses a name it can't act on:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
Counter renameTo: #Accumulator
// => Error: cannot rename Counter to Accumulator — Accumulator already exists

Counter renameSelector: #increment to: #decrement
// => Error: Counter already defines #decrement locally — refusing to overwrite

Counter renameSelector: #bogus to: #anything
// => Error: selector_not_found

Counter renameSelector: #bogus to: #anything ifAbsent: ["not found"]
// => "not found"
```

The new name is checked again once the rename holds its locks, so a class
another session loads under that name while the rename waits is refused
rather than overwritten (BT-5829). Reverting a `rename-class` entry likewise
refuses when a class already has the name it would restore.

**A rename is complete or refused.** A class with a source is compiled again under its new name,
also when it has no file because it was typed at the prompt. A class made with
`Object classBuilder` has no source, and its definition moves to the new name as it is. When a
compiled class's source isn't available, `renameTo:` raises an error and nothing changes. Undoing
a rename follows the same rule: it is refused when the class was redefined the other way since.

**ClassBuilder replaces the source too.** When `Object classBuilder … register` redefines a class
that was loaded or typed, that class no longer has a source: `Counter >> increment => …` is then
refused, since patching the old source would undo the redefinition. Load the file again to go
back to it.

**The old name is free after a rename.** A new class under it shares no code with the renamed
one: load a file that defines `Counter` after `Counter renameTo: #Accumulator`, and there are
two classes, each with its own methods, actors and unsaved edits. This is so in either order,
after a flush and after a restart. Two things made before the rename still go by the old name:

- a value (an instance of a `Value` class) holds the name of its class: what it answers is not
  defined until there is a new `Counter`, and then it is one;
- an actor goes on running, belongs to the renamed class and is removed and updated with it
  (also when the class is loaded again, from any file),
  but a reference to it from before the rename answers the old name to `class`.

**No class is its own superclass.** A definition or a rename that would put a class below itself
is refused with an error, and nothing changes. This counts the old name of a renamed class: after
`Counter renameTo: #Tally`, `Counter subclass: Tally` names `Tally` itself.

**A class that its file no longer defines stays.** When you change `Counter` to `Tally` in
`counter.bt` and load the file, `Tally` is new and `Counter` is still there, unchanged. The load
warns: `Counter is no longer defined in src/counter.bt; it stays in this workspace until you
remove it (Counter removeFromSystem)`. To keep the actors, use `renameTo:` instead.

`renameSelector:to:` renames the definition and every `self`/`super` send it
can prove reaches it, or nothing. When one of those sends cannot be rewritten
the rename is refused before anything changes, rather than leaving that send
on the old selector to raise `does_not_understand` (BT-5819, BT-5832). That
happens when the send is in source the rename cannot rewrite: a default method
of a protocol the class `uses:`, or a live patch not yet in the class's tracked
source. It also happens when the compiler cannot answer, and with no compiler
the refusal is `no_workspace`. Update that send first, then rename.

**`renameTo:` rewrites every in-project reference it can find, immediately, in
memory** — constructor/message sends, type annotations (including generic
parameters like `List(Counter)`), superclass declarations, the types and default
values of fields, and same-file `>>` declarations. `referencesTo:` finds those in
methods, and the compiler those in class declarations. A class live-patched via `>>` since its last full compile is a
real, accepted residual-risk gap here (`referencesTo:`'s reference-indexing
channel is unconditionally empty for live patches), the same category of
accepted risk `removeSelector:`'s dangling senders already carry, just
concretely named.

A protocol or a `type` alias that uses the class refuses the rename, and the error names
it: a live rename changes classes only. Rename the class in the files then, for example
with the editor's Rename Symbol, and run `Workspace sync`.

The reference positions come from the compiler's syntax tree, not from a text
match, so the class's name inside a string literal, a `//` or `///` comment, or
a `#Counter` symbol is left as written. A symbol is data, and it may name
anything, so a class rename never rewrites it; the language server's rename
behaves the same way. `renameSelector:to:` likewise rewrites only the sends the
compiler finds, never a selector named in a string, comment or symbol. Both
runtime renames and the language server's rename run the cases in
`runtime/apps/beamtalk_runtime/test/fixtures/rename_references_conformance.json`.

**`renameSelector:to:` auto-rewrites only structurally-safe `self`/`super`
sends — not every textual sender `sendersOf:` finds.** `sendersOf: #sel`
returns every send of that selector name anywhere in the project, regardless
of which class's implementation the sender actually meant to call —
auto-rewriting all of them would risk silently corrupting unrelated, working
code that happens to share a selector name. `renameSelector:to:` therefore
splits the results into two tiers, reported on the resulting ChangeEntry:

- **Confirmed (`sites`, rewritten):** the definition itself, plus every
  `self`/`super` send whose owner is the renamed class or a transitive
  subclass — **only when no class in that subclass tree also implements the
  same selector on the same side** (an override anywhere in the hierarchy
  means a `self`/`super` send could be intercepted before reaching this
  class's implementation, so none of that selector's `self`/`super` sites are
  safe to auto-rewrite, not even ones on the class itself).
- **Candidate (`candidate_sites`, reported for review, never auto-rewritten):**
  every send through an arbitrary-expression receiver, every FFI call site,
  every field whose default value sends the selector (`self` and `super` have no
  meaning there, so its receiver is always another object),
  every `self`/`super` send whose owner falls outside the renamed class's
  hierarchy, and — when the selector is overridden anywhere in the subclass
  tree — every `self`/`super` send for that selector regardless of owner.

`candidate_sites` is exactly `removeSelector:`'s dangling-sender risk made
visible rather than silent: nothing there is rewritten or written by flush,
but a caller inspecting the returned `ChangeEntry` (`Workspace changes` —
below) sees both counts and can patch the review list manually via
`compile:source:`, the same way any other live patch is made.

**`Workspace moveClass: aClass to: aNewPath`** relocates a class's `.bt` file
without changing its name — the pure file-move counterpart to `renameTo:`,
useful when only where a class lives on disk should change:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
Workspace moveClass: Counter to: "src/math/counter.bt"
```

**Refusal is decided per primitive**, by whether the in-memory effect alone
is safe against a class the project doesn't own the *callers* of:

| Primitive | Stdlib | Dynamic (`ClassBuilder`) | Dependency |
|---|---|---|---|
| `renameTo:` | Refuses | Allowed, not flushable | Refuses |
| `renameSelector:to:` | Refuses (no stored source) | Refuses (no stored source) | Refuses (no stored source) |

`renameTo:` refuses a stdlib or dependency class outright — the xref index
only covers in-project source, so its site-discovery can never be complete
for a class whose callers might live outside the project.
`renameSelector:to:` needs the class's stored source, so a stdlib, dependency or `ClassBuilder` class is refused with "Class source not available".

A successful rename logs a durable `kind: #'rename-class'` /
`#'rename-method'` ChangeEntry — the same audit-trail-is-unconditional rule
`removeFromSystem` follows — carrying the multi-file `sites` list flush will
apply and (for `rename-method`) the `candidate_sites` review list above. Both
kinds join `removeFromSystem` in Tier 2 (below): flushing rewrites every
confirmed site across however many files it spans (a class rename also moves
the `.bt` file itself), which is why it needs its own confirmation gesture.
Like a pending class removal, a pending rename entry is revertable —
`Workspace changes revert: anEntry` splices every one of the entry's own
recorded `sites` back to its own prior body, at its own recorded location,
rather than re-running `renameTo:`/`renameSelector:to:` (which would
re-compute site discovery against post-rename state and could disagree with
what the original rename actually touched).

#### Destructive flush — `flushIncludingDestructive` and `confirmDestructive` (ADR 0113)

Every flushable ChangeEntry classifies into one of two tiers:

| Tier | Entries | File survives? | Gate |
|------|---------|-----------------|------|
| 1 | patches, `newClass:at:`, `removeSelector:` (`#'remove-method'`) | Yes — excising a recorded span leaves the file in place, mechanically identical to a patch | None — `Workspace flush` applies it directly |
| 2 | `removeFromSystem` (`#'remove-class'`), `renameTo:` / `Workspace moveClass:to:` (`#'rename-class'`), `renameSelector:to:` (`#'rename-method'`) | No — a class removal deletes the `.bt` file; a rename rewrites one or more files (a class rename also moves the file itself) | Explicit `confirmDestructive` |

`Workspace flush` (no argument) applies only Tier 1. A pending Tier 2 entry is
left pending and reported in the summary's `#skipped` field
(`#{#seq, #class, #reason => "destructive"}`), distinct from a conflict:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
Counter removeFromSystem                          // memory step: unconditional, as above
Workspace flush
=> _   // FlushResult with skipped: #(#{#reason => "destructive", ...})
       // Counter.bt is untouched; the removal stays pending.
```

An edit made after a pending rename waits for it. After
`Counter renameSelector: #a to: #b`, or `renameTo:` and `moveClass:to:`, a
plain `Workspace flush` lists a later edit that builds on the rename under
`skipped`, with the reason `made after the rename of …`.
`Workspace flushIncludingDestructive` writes the rename and the edit, in the
order they were made. `revert:` goes back the same way: undo the edit first,
then the rename.

Reaching Tier 2 always requires an explicit gesture — never a workspace
setting or environment variable:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
Workspace flushIncludingDestructive               // unscoped: applies every pending
                                                    //   Tier 1 + Tier 2 entry
Workspace flush: Counter confirmDestructive: true  // scoped to one class
Workspace changes flushKinds: #( #'remove-class' ) confirmDestructive: true
                                                    // scoped to one kind
```

`flushIncludingDestructive` is a bare unary selector rather than a keyword
message — once the call is unscoped there is no class/kind/file argument left
to attach a `confirmDestructive:` keyword to. The scoped two-keyword forms
(`flush:confirmDestructive:`, `flushKinds:confirmDestructive:`) compose
`confirmDestructive` as one more independent filter dimension on top of the
existing `flush:` / `flushKinds:` mechanisms, the same way `flushKinds:`
already composes entry-kind and author-kind filters.

`autoflush: true` never implies `confirmDestructive: true` — Tier 1 still
autoflushes immediately; a class removal always needs its own, separate
confirmation regardless of the `autoflush` setting. Class-removal deletion is
staged (same-filesystem rename, then unlink) so a crash between the two steps
leaves a recoverable file, never a partial or silent loss; a re-flush finishes
the delete. See [ADR 0113](ADR/0113-destructive-workspace-operations.md) for
the full design, including the external-edit conflict table and delete
atomicity — and [ADR 0114](ADR/0114-class-and-method-rename.md) for how
`renameTo:`/`renameSelector:to:` extend this same tier and gate to genuinely
multi-file staging.

**Editor integration (LSP):** flush uses typed `workspace/applyEdit` resource
operations for structural file changes: a `Workspace newClass:at:` flush emits
a `CreateFile` operation (BT-3212), and a `remove-class` Tier 2 destructive
flush emits a `DeleteFile` operation (BT-3209), so the editor can distinguish
file creation and deletion from ordinary content edits. Both fire regardless of
whether the file was open in the editor. A `rename-method` flush emits a
`TextDocumentEdit` per confirmed site (BT-3275); a `rename-class` flush emits
whole-document `TextEdit`s (through the `changes` map) for cross-file reference
rewrites and a custom
`beamtalk-lsp/documentMoved` notification (`{oldUri, newUri}`) for the moved
declaration file — replacing the `RenameFile` op that silently no-ops in VS
Code when the old path is already gone (BT-3285). Ordinary method patches
continue to use the generic `TextEdit` shape. Ordinary patches, `rename-class`
reference rewrites and `rename-method` sites are all gated on the file being open.

### `Program` — This running program (ADR 0099 §2)

`Program` names the running program in every execution context. Besides
`commandName` and `exit` / `exit:`, `Program package` returns the program's
root `Package` (`Package named: <root package>`), so a program can reach its own
manifest facts without hard-coding its name:

<!-- btskip: does not run as written: This program has no root package -->
```beamtalk
Program package version
```

Every launcher records the root package as the `beamtalk_runtime` app-env key
`root_package` from the Rust-parsed `beamtalk.toml` (`beamtalk repl`,
`beamtalk run` script and service modes, `beamtalk workspace create`, the
escript bootstrap; `beamtalk release` writes it into `sys.config`) and loads the
package's `.app`. It never returns `nil`; it raises a structured error instead:

| Kind | When |
|------|------|
| `no_program_package` | No project (bare `beamtalk repl`) |
| `ambiguous_program_package` | `beamtalk test` runs several packages at once (a single package under test is the root) |
| `package_not_loaded` | The root package's `.app` is not on the code path (run `beamtalk build`) |

`Package classes` reads the `classes` list of the package's `.app`, which
`beamtalk build` writes. A workspace `sync` (`load-project`, `Workspace sync`,
`:sync`) refreshes that in-memory list from the live class registry, so a class
added to the project's `src/` appears in `Package classes` after the sync
without a rebuild. A class defined only by evaluating source in the REPL is
listed once it is synced from a file; the `.app` file on disk is only rewritten
by `beamtalk build`.

#### `Program exit:` / `System halt:` (ADR 0099 §3, BT-3634)

`Program exit: N` triggers a graceful shutdown (`init:stop(N)`) when the program
owns the node. `System halt: N` is an immediate stop that flushes Logger handlers
first.

| Context | `Program exit: N` | `System halt: N` |
|---------|-------------------|-------------------|
| `beamtalk run` (script) | Stops with exit status `N` | Immediate halt with status `N` |
| `beamtalk run .` while the service starts | Stops with exit status `N` | Raises `unsupported` |
| Running `beamtalk run .` service | As in a workspace: ends only the session; an actor raises `program_exit_outside_entry` | Raises `unsupported` |
| Release `foreground` / `eval` | Stops with exit status `N` | Immediate halt with status `N` |
| Escript | Stops with exit status `N` | Immediate halt with status `N` |
| Actor in a node-owning context | Stops the node gracefully | Immediate halt |
| Workspace (actor send) | Raises `program_exit_outside_entry` | Raises `unsupported` |
| `beamtalk test` | Raises `#program_exit` with `status` | Raises `unsupported` |
| Release console REPL | Ends this session; the release node keeps running | Allowed (the release owns the node) |

While a service starts, `Program exit: N` on the start's own call chain (the
root supervisor's and its children's `childSpecs` and `initialize`) is a
deliberate end: `beamtalk run .` prints the errors logged during the start
(`Logger error:`) and exits `N`. With status `0` it prints one line, since the
service is not running. An error that stops the start is reported the same way,
as a crash, with exit status `1`. A `Program exit:` from an actor is not on
that call chain.

### `SystemNavigation` — Cross-class code queries

`SystemNavigation` provides Smalltalk-style live-image queries over the loaded
class registry. It is a stateless class-side facade (ADR 0129): every query is a
`class sealed` method sent to the class itself — there is no instance to
construct, and `SystemNavigation new` is a compile error. The class is a plain
value, so `nav := SystemNavigation` and `nav actorClasses` work too.

| Method | Returns | Description |
|--------|---------|-------------|
| `allClasses` | `List(Behaviour)` | All registered classes (class objects) |
| `actorClasses` | `List(Behaviour)` | Classes whose superclass chain includes `Actor`, sorted alphabetically |
| `dnuHandlers` | `List(Behaviour)` | Classes that locally override `doesNotUnderstand:args:`, sorted alphabetically |
| `implementorsOf: #sel` | `List(Behaviour)` | Classes that define the given selector |
| `sendersOf: #sel` | `List(Dictionary)` | `#{#class, #selector, #line}` for every method body that sends `#sel` |
| `messagesSentBy: aMethod` | `List(Dictionary)` | `#{#selector, #line}` for every message send in `aMethod`'s body — the outgoing-call dual of `sendersOf:`. `aMethod` must be a `CompiledMethod` (e.g. `Counter >> #increment`). Excludes Erlang FFI sends |
| `referencesTo: aClass` | `List(Dictionary)` | `#{#class, #selector, #line}` for every method body that references the class name |
| `announcementsSentBy: aClass` | `List(Behaviour)` | Distinct `Announcement` subclasses that `aClass` statically emits via `announce:` / `announceAndWait:` / `announceAndWait:timeout:`, sorted by name — the publisher-side dual of `AnnouncementNavigation`. Advisory: only constructor-call arguments (`announce: (PriceChanged newPrice: 42)`) resolve; `Dynamic`/indirect arguments are skipped |
| `announcementSitesSentBy: aClass` | `List(Dictionary)` | `#{#class, #selector, #line, #announcementClass}` for every resolvable announcement emission within `aClass` — the site-level form of `announcementsSentBy:` |
| `ffiSitesFor: aSpec` | `List(Dictionary)` | `#{#class, #selector, #line}` for every method body that calls Erlang `module:function` (optionally arity-qualified, e.g. `"lists:reverse/1"`) |
| `fieldReadersOf: #slot in: aClass` | `List(Dictionary)` | `#{#class, #selector, #line}` for every method that reads field/class var `#slot` while scanning `aClass` + subclasses on instance and class sides |
| `fieldWritersOf: #slot in: aClass` | `List(Dictionary)` | `#{#class, #selector, #line}` for every method that writes field/class var `#slot` while scanning `aClass` + subclasses on instance and class sides |
| `methodsMatching: aRegex` | `List(Dictionary)` | `#{#class, #selector}` for every method whose source matches the regex |
| `selectorsMatching: pattern` | `List(Symbol)` | Selectors matching a case-insensitive substring (e.g., `"print"`) |
| `classesInPackage: aPackage` | `List(Behaviour)` | Class objects belonging to package `aPackage` (Symbol or String; ADR 0070) |
| `subclassesOf: aClass in: aPackage` | `List(Behaviour)` | Subclasses of `aClass` that live in package `aPackage` (`allSubclasses` filtered by package) |

Body-based queries (`sendersOf:`, `referencesTo:`, `ffiSitesFor:`,
`methodsMatching:`, `announcementsSentBy:`, `announcementSitesSentBy:`, and the
selector audits on `SelectorAudit`) scan instance-side and class-side method bodies.
They don't list uses in a class declaration: its superclass, or the type or default
value of a field (`field: made = Counter new`).
`fieldReadersOf:in:` and `fieldWritersOf:in:` scan `aClass` + subclasses on
instance/class sides. Each result's `#class` field is the class object for an
instance-side hit and the metaclass object (`Counter class`) for a class-side
hit.

`announcementsSentBy:` is a deliberately *advisory* static analysis of a dynamic
language — the publisher-side dual of `AnnouncementNavigation`'s runtime
subscription queries. It resolves an `announce:` argument to its `Announcement`
subclass only when the argument is a constructor call on a bare class reference
(`announce: (PriceChanged newPrice: 42)` or `announce: PriceChanged new`). A
`Dynamic`-typed or indirect argument (`announce: someVar`, `perform:`-style
dispatch) is unresolvable by construction and is silently skipped, so the result
is discoverability, never a sound or exhaustive emission contract.

<!-- btskip: example output is illustrative and differs from a live run (e.g. `#(Object, Integer, String, ...` vs `#(Array, Bag, Binary, Bindings`) -->
```beamtalk
nav := SystemNavigation

nav implementorsOf: #printString
// => #(Object, Integer, String, ...)

nav sendersOf: #increment
// => #(#{#class => CounterTest, #selector => #testIncrement, #line => 12}, ...)

nav referencesTo: Counter
// => #(#{#class => CounterTest, #selector => #setUp, #line => 5}, ...)

nav methodsMatching: (Regex from: "printString") unwrap
// => #(#{#class => Object, #selector => #printString}, ...)

nav selectorsMatching: "print"
// => #(#printString, #printOn:, ...)

nav messagesSentBy: (Counter >> #increment)
// => #(#{#selector => #+, #line => 2}, ...)

nav announcementsSentBy: PriceTracker
// => #(PriceChanged, ...)  (distinct Announcement subclasses PriceTracker emits)

nav announcementSitesSentBy: PriceTracker
// => #(#{#class => PriceTracker, #selector => #notify, #line => 4, #announcementClass => PriceChanged}, ...)

SelectorAudit unimplementedSelectors
// => #()  (empty = no typos in the loaded registry)

SelectorAudit unusedSelectors
// => #(#{#class => MyLib, #selector => #helperNoOneCalls}, ...)

nav actorClasses
// => #(Actor, ClassBuilder, MyActor, ...)

nav dnuHandlers
// => #(ErlangModule, ProtoObject, TimeoutProxy, ...)

nav classesInPackage: #stdlib
// => #(Actor, Array, ...)

nav subclassesOf: Number in: #stdlib
// => #(Character, Float, Integer)

nav fieldReadersOf: #value in: Counter
// => #(#{#class => Counter, #selector => #getValue, #line => 5}, ...)

nav fieldWritersOf: #value in: Counter
// => #(#{#class => Counter, #selector => #increment, #line => 3}, ...)

nav ffiSitesFor: "lists:reverse"
// => #(#{#class => MyList, #selector => #reversed, #line => 7}, ...)
```

### `SelectorAudit` — System-wide selector audits

`SelectorAudit` holds the two audits that read the whole class registry for
selector mismatches. Like `SystemNavigation` it is a stateless class-side
facade (ADR 0129): send the query to the class, there is no instance. They
moved here from `SystemNavigation` (BT-6268), which no longer answers them.

| Method | Returns | Description |
|--------|---------|-------------|
| `unimplementedSelectors` | `List(Dictionary)` | Selectors sent but defined nowhere — a typo-finder lint. Each row is `#{#selector, #sites}`, with `#{#class, #selector, #line}` sites |
| `unusedSelectors` | `List(Dictionary)` | Selectors defined but sent nowhere — dead-method candidates. Each row is `#{#class, #selector}` |

The examples above show both queries.

### Sessions and binding layers (ADR 0081)

A free identifier in a REPL expression (`x`, `answer`, `Counter`) resolves through
**three tiers**, in this order:

| Tier | Owner | Source | Accessor |
|------|-------|--------|----------|
| 1. **Session locals** | the session (per connection) | `x := 42` typed in the shell | `Session current bindings` |
| 2. **Workspace bindings** | the workspace (shared) | `Workspace bind: v as: #name` entries | `Workspace bindings` |
| 3. **Class registry** | the runtime | every loaded class (`Counter`, `Integer`, `Transcript`, `Beamtalk`, `Workspace`) | `Beamtalk allClasses` |

An earlier tier **shadows** a later one: a local named `answer` hides a workspace
binding of the same name. A name found in no tier raises
`undefined_variable`.

Only tiers 1 and 2 are REPL-specific. Method bodies and batch-compiled code (a
`.bt` file under `beamtalk run`, `beamtalk test` or a release) use **only the class
registry**, so `Transcript`, `Beamtalk`, `Workspace` and `SystemNavigation` resolve
there exactly as `Integer` does. They are classes, not entries in a binding layer,
so `Workspace bindings` does not list them.

#### `Session` — a first-class session value

`Session` is a factory, mirroring `Date today` / `Smalltalk current`: two
class-side methods return a session *value* you then message. There is **no**
class-side operation mirror (no `Session bindings`). Workspace-wide bindings are
workspace state, reached via `Workspace bindings`.

| Class method | Returns | Description |
|--------------|---------|-------------|
| `Session current` | `Session` or `nil` | The calling process's session; `nil` outside a REPL eval (compiled code has no session) |
| `Session withId: anId` | `Session` or `nil` | Look up a session by its protocol id; `nil` if unknown or no longer alive |

| Instance method | Returns | Description |
|-----------------|---------|-------------|
| `bindings` | `BindingsView` | Live view of this session's locals (the `x := 42` layer) |
| `resolve: #name` | `Object` | Resolve a name the way bare-name lookup does (locals → workspace bindings → classes). Shares the one resolver with bare-name lookup, so it raises `undefined_variable` for a name that resolves nowhere — exactly as typing the bare name would |
| `clear` | `nil` | Clear this session's locals (workspace bindings remain) |
| `id` | `String` | Stable session identifier (matches the protocol session id) |

<!-- btskip: example output is illustrative and differs from a live run (e.g. `#(#x)` vs `#(_b, w, points, numbers, gree`) -->
```beamtalk
x := 42
// => 42

Session current bindings keys
// => #(#x)

Session current bindings at: #x
// => 42

Session current resolve: #Transcript
// => Transcript  // the class, from the class registry

Session current resolve: #notDefinedAnywhere
// => Error: Undefined variable: notDefinedAnywhere

Session current clear
// => nil
```

Outside a REPL eval (e.g. in a `.bt` file run via `beamtalk run`), `Session
current` returns `nil`. Guard with `ifNotNil:` rather than a predicate:

```beamtalk
Session current ifNotNil: [:s | s clear]
```

#### `BindingsView` — a live, write-through Dictionary view

Both `Session current bindings` and `Workspace bindings` return a `BindingsView`:
a small Dictionary-protocol value (`at:`, `at:put:`, `removeKey:`,
`includesKey:`, `keys`, `values`, `size`, `do:`) backed by live state. `at:put:`
returns the value put; `removeKey:` returns `nil`.

```beamtalk
// Session-local write — DEFERRED to end of eval, visible on the NEXT line:
Session current bindings at: #y put: 99
// => 99
y
// => 99

// Workspace-binding write — SYNCHRONOUS (routes through bind:as:),
// visible immediately on the next line:
Workspace bindings at: #answer put: 42
// => 42
answer
// => 42
```

**One documented asymmetry under the shared type:** session-local writes are
deferred to the end of the current eval (the eval worker holds a state
snapshot), so a same-expression read-back sees the *old* value; workspace-binding
writes hit shared ETS immediately. `bind:as:` and `Workspace bindings at:put:` refuse
to shadow any registered class name (`name_conflict`), whether the class comes from the
stdlib, the project or a dependency. A class defined *after* a binding of the same name
wins instead: the stale binding is removed (and a warning logged) so the class is never
hidden:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
Workspace bindings at: #Workspace put: nil
// => Error: Workspace is a class name and cannot be shadowed by a binding
```

#### Cross-session access (read-only)

`Session withId:` returns another session by id — used by tooling (LSP, VS Code)
to read the user's session from a separate completion session. Cross-session
**reads** are allowed; **writes** raise `cross_session_mutation_unsupported`:

<!-- btskip: example output is illustrative and differs from a live run (e.g. `cross-session READ, allowed` vs `#()`) -->
```beamtalk
// Pick a session that is NOT this one — session ordering is not guaranteed, so
// `sessions first` could be the current session, where a write would succeed
// (self-session) rather than raise. Tooling normally already knows the target id.
myId    := Session current id
otherId := (Workspace sessions collect: [:s | s id]) detect: [:each | each /= myId]
other   := Session withId: otherId

other bindings keys          // => cross-session READ, allowed
other bindings at: #x put: 9 // => Error: Cannot mutate another session's bindings
```

### REPL shortcuts (`:` commands) are thin wrappers

The REPL `:` commands are convenience aliases that desugar to the native message sends:

| REPL shortcut | Beamtalk native equivalent |
|---------------|---------------------------|
| `:sync` | `Workspace sync` |
| `:unload Counter` | *(removes the class; no single message-send form)* |
| `:test` | `Workspace test` |
| `:test CounterTest` | `Workspace test: CounterTest` |
| `:help Counter` | `Beamtalk help: Counter` |
| `:help Counter increment` | `Beamtalk help: Counter selector: #increment` |
| `:changes` | `Workspace changes` |
| `:dirty` | `Workspace changes dirtyMethods` |
| `:flush` | the `flush` operation (same effect as `Workspace flush`) |
| `:flush Counter` | the `flush` operation scoped to a class (`Workspace flush: Counter`) |
| `:flush #'new-class'` | the `flush` operation scoped to an entry kind (`Workspace flush: #'new-class'`) |
| `:flush #increment` | the `flush` operation scoped to a method selector (`Workspace flush: #increment`) |
| `:flush Counter>>#increment` | the `flush` operation scoped to one method of one class |
| `:flush #{ #file => "path" }` | the `flush` operation scoped to a file (`Workspace flush: #{ #file => "path" }`) |

The native forms work from compiled code, scripts, and actor methods — not just
the REPL.
