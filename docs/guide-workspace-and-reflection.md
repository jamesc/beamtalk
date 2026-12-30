<!-- btfixture: learning/fixtures/counter.bt -->

# Workspace and Reflection

Part of the [language guide](beamtalk-language-features.md): `Beamtalk`, `Workspace`, `Program`, code queries and sessions.

| You want | Use | Works without a workspace? |
|---|---|---|
| the loaded classes, and help on them | [`Beamtalk`](#beamtalk) | yes |
| to load, test and save code, or to share a value between sessions | [`Workspace`](#workspace) | no, only `isAvailable` |
| to remove, rename or move a class | [`removeFromSystem`, `renameTo:`, `moveClass:to:`](#removing-and-renaming-classes) | |
| senders, implementors and references | [`SystemNavigation`](#systemnavigation) | yes |
| to find typos and dead methods | [`SelectorAudit`](#selectoraudit) | yes |
| to print from a program, or read its input | [`Console`](#console) | yes |
| to print in the REPL | [`Transcript`](#transcript) | yes, but not `recent` and `clear` |
| the program's own package, or to end it | [`Program`](#program) | yes |
| the actors and supervisors that run on a node | [`Node`](#node) | yes |
| the variables of the REPL | [`Session`](#sessions-and-names-in-the-repl) | no |
| the log level and debug output | [`Logger`](#logging-control) | yes |

These are classes. Send the message to the class itself, there is no instance and no `new` (a compile error). They mean the same in the REPL, `beamtalk run`, `beamtalk test` and releases.

## Beamtalk

```beamtalk
Beamtalk version
// => "_"

Beamtalk allClasses includes: Integer
// => true

Beamtalk classNamed: #Counter
// => Counter

Beamtalk help: Integer
// => "== Integer < Number ==\n_"

Beamtalk help: Integer selector: #+
// => "== Integer >> + ==\n_"
```

| Method | Returns | Description |
|--------|---------|-------------|
| `version` | `String` | version of Beamtalk |
| `allClasses` | `List(Class)` | all registered classes |
| `classNamed: #Name` | `Class` or `nil` | a class by its name, a Symbol or String |
| `help: aClass` | `String` | name, superclass and methods. Takes a class, Symbol or String |
| `help: aClass selector: #sel` | `String` | help on one method |
| `erlangHelp: "module"` | `String` | types and docs of an Erlang module |
| `erlangHelp: "module" selector: #fun` | `String` | one function of it |
| `releaseInfo` | `Dictionary` | the release that this node runs; `#{#release => nil}` if it is none |
| `shapeManifest` | `Dictionary` | for each class of the project its `#version`, `#fields` and `#migrations` |
| `codeMark`, `codeChangedSince: mark` | `CodeMark`, `Boolean` | whether code was loaded since the mark |

`aClass beamModuleName` answers the BEAM module of a class, or `nil`. It is for tools; the compiler chooses the name.

### Has Code Been Reloaded?

Code that has been replaced twice is purged: a process that still runs it is ended, and a block made by it raises `badfun`. A long-running program that holds processes or blocks can ask whether a reload may be the reason:

```beamtalk
mark := Beamtalk codeMark
Beamtalk codeChangedSince: mark
// => false
Object subclass: MarkProbe
Beamtalk codeChangedSince: mark
// => true
```

- Take the mark no later than you start the process or get the block, and keep it as long as you hold that. A new mark at each step can miss a reload.
- It changes before the load answers, for every load and removal of a class, also through `code:load_file` or a release upgrade, and for a native Erlang module that `Workspace` loads or removes. A native module loaded in another way doesn't change it. A reloaded protocol changes it only through the classes that use it.
- It may answer `true` although nothing that you use has changed, and always does for a mark taken during a load. A mark means nothing on another node or after a restart.

### Logging Control

| Method | Returns | Description |
|--------|---------|-------------|
| `Logger logLevel`, `logLevel: level` | `LogLevel \| #all \| #none` | read or set the primary log level |
| `Logger logFormat`, `logFormat: format` | `LogFormat` | read or set the output format |
| `Logger debugTargets`, `activeDebugTargets` | `List(Symbol)` | the targets that exist, and those that are on |
| `Logger enableDebug: target`, `disableDebug: target` | `Nil` | debug output for one target; see [Debug targets](beamtalk-tooling.md) |
| `Logger disableAllDebug` | `Nil` | turn it all off |
| `Logger addFile: name path: path`, `removeFile: name`, `logFiles` | `Result(Nil, Error)`, `Nil`, `Dictionary(Symbol, String)` | [log files of your own](guide-observability.md#log-files-of-your-own) |

The messages that set something answer `nil`.

## Workspace

Every message raises `no_workspace` where no workspace runs, as in `beamtalk test`. `Workspace isAvailable` asks without raising. It works under `beamtalk run`, `workspace` and `release`.

```beamtalk
Workspace isAvailable                     // => true
Workspace bind: 42 as: #answer            // => nil
answer                                    // => 42
Workspace unbind: #answer                 // => nil
```

| Method | Returns | Description |
|--------|---------|-------------|
| **Loading** | | [Loading Code](guide-live-code.md#loading-code) |
| `load: "path"` | `List(Behaviour)` | compile and load one `.bt` file; a directory raises `eisdir` |
| `sync` | `Dictionary` | compile the changed files of the project |
| `newClass: source at: path` | `List(Behaviour)` | [a new class with its file](guide-live-code.md#creating-a-class-with-its-file) |
| `moveClass: AClass to: "path"` | `Behaviour` | [move a class to another file](#moving-a-class) |
| `classes`, `testClasses` | `List(Behaviour)` | loaded classes that have a source file; those that inherit from `TestCase` |
| `dependencies` | `Dictionary(String, Package)` | the direct dependencies |
| **Testing** | | |
| `test`, `test: AClass` | `TestResult` | run all loaded test classes except the samples in `test/fixtures/`, or one: `(Workspace test: CounterTest) failed` |
| `recheckImage` | `Dictionary` | [check all classes again](guide-live-code.md#re-checking-callers) |
| **Saving** | | [Saving Live Edits](guide-live-code.md#saving-live-edits) |
| `changes` | `ChangeLog` | the edits that aren't in the files yet |
| `flush`, `flush: filter` | `FlushResult` | write them: all, or those of a class, a kind, a method or `#{#file => path}` |
| `flushIncludingDestructive`, `flush: filter confirmDestructive: true` | `FlushResult` | [also removals and renames](#flushing-removals-and-renames) |
| `autoflush`, `autoflush: enabled` | `Boolean` | [write every edit at once](guide-live-code.md#autoflush); default `false` |
| **Shared names and sessions** | | [Sessions](#sessions-and-names-in-the-repl) |
| `bind: value as: #Name` | `Nil` | a name for all REPL sessions; the name of a class raises `name_conflict` |
| `unbind: #Name` | `Nil` | remove it; raises if there is none |
| `bindings` | `BindingsView` | these names, as a live view |
| `currentSession`, `sessions` | `Session` or `nil`, `List(Session)` | the same as `Session current`; all live sessions |
| **Supervisors** | | |
| `startSupervisor: AClass`, `stopSupervisor: AClass` | `Supervisor`, `Nil` | start one below the workspace's supervisor, or stop it |

## Removing and Renaming Classes

`Counter reload` compiles a class again from `Counter sourceFile`. That is `nil` for a class of the standard library and for one typed or built at runtime, and `reload` then raises an error. An actor finishes its current message on the old code. See [Changing Running Code](guide-live-code.md).

### removeFromSystem

```beamtalk
Actor subclass: Scratch
  ping => #pong

Object subclass: Bench
  class run => Scratch spawn ping
```

```beamtalk
Scratch removeFromSystem    // => nil
Beamtalk classNamed: #Scratch   // => nil
Integer removeFromSystem    // => ERROR: Cannot remove stdlib class
```

It stops the class's actors and what its constructors made, and unloads the code. The `.bt` file is deleted only by a [destructive flush](#flushing-removals-and-renames). To remove one method, use [`removeSelector:`](guide-live-code.md#removing-methods).

**It is refused,** and nothing is stopped or removed:

- for a class of the standard library, and for a class with subclasses;
- while a supervisor has a child of the class, at any depth, also a `transient` child that has ended normally. The error names the supervisor and the child. Remove the child first (`terminateChild:`, then `deleteChild:`).

**It can fail later:**

- It waits 5 seconds for a constructor of the class that is still running, then raises `timeout`. The class stays, but its unsupervised actors have been stopped. Try again when the constructor has ended.
- If a process still runs a method of the class, the class is removed and logged, but its code can't be unloaded. The error says so.

**Undoing it.** `Workspace changes revert: anEntry` brings the class back from its recorded source, with your own unsaved edits from before the removal. It raises an error, and the class stays removed, when somebody has changed the file meanwhile, and for a class that never had a file. After the flush has deleted the file, use git; the older unsaved edits of the class are gone too.

**A protocol** of your own is taken out of the running system only. Nothing is logged, a flush doesn't touch its file, and unsaved edits of it are dropped. The message says which file still declares it, and `Workspace sync` loads it again as long as that is so.

### renameTo:

```beamtalk
Actor subclass: Tally
  state: value = 0
  increment => self.value := self.value + 1
  twice => self increment; increment

Object subclass: Shop
  class open => Tally spawn
```

```beamtalk
Tally renameTo: #Total            // => Total
(Shop class >> #open) source      // => "class open => Total spawn"
Tally spawn                       // => ERROR: Tally was renamed to Total
Total renameTo: #Counter          // => ERROR: Counter already exists
```

A rename changes memory at once, and the files with a [destructive flush](#flushing-removals-and-renames). The actors go on running.

- **Rewritten:** every reference in the project that the compiler finds: sends, type annotations (`List(Tally)`), superclasses, types and defaults of fields, and `>>` definitions. A class that was patched live since it was last compiled may be missed.
- **Not rewritten:** the name in a string, a comment or a symbol such as `#Tally`.
- **Refused:** a name that a class has already, also if another session loads it meanwhile; a class of the standard library or of a dependency; a class whose source isn't available (one made with `Object classBuilder` can be renamed); and a rename that would put a class below itself. The old name of a renamed class counts as that class here, also in a definition: after this rename, `Tally subclass: Total` is refused.
- **Protocols and `type` aliases** can't be renamed or moved live. Change the file and load it. When one of them uses the class, `renameTo:` is refused and the error names it, also for an alias typed at the prompt: type that again without the class. For the others rename the class in the files, for example with Rename Symbol in the editor, and run `Workspace sync`.

**After the rename the old name is free.** A new class `Tally` shares nothing with `Total`: each has its own methods, actors and unsaved edits. Two things from before still go by the old name:

- a value holds the name of its class. What it answers isn't defined until there is a new `Tally`, and then it is one of those;
- an actor belongs to the renamed class, and is updated and removed with it, but an old reference to it answers the old name to `class`.

What a class object does after a rename: [Class Objects After a Removal or Rename](guide-live-code.md#class-objects-after-a-removal-or-rename).

**Changing the name in the file isn't a rename.** Load a `counter.bt` that now defines `Tally`, and there are both classes. The load warns: `Counter is no longer defined in src/counter.bt; it stays in this workspace until you remove it (Counter removeFromSystem)`. To keep the actors, use `renameTo:`.

**When `Object classBuilder … register` redefines a class** that was loaded or typed, the class has no source any more, and `Counter >> increment => …` is refused. Load the file again to go back to it.

### renameSelector:to:

```beamtalk
Total renameSelector: #increment to: #bump     // => Total
(Total >> #twice) source                       // => "twice => self bump; bump"

Total renameSelector: #bump to: #twice         // => ERROR: Total already defines #twice locally
Total renameSelector: #bogus to: #other        // => ERROR: Total does not define #bogus locally
Total renameSelector: #bogus to: #other ifAbsent: ["not found"]
// => "not found"
```

`Total class renameSelector:to:` renames a class method. Both answer the receiver.

- **Rewritten:** the method, every override of it in the subclasses, and the `self` and `super` sends in these classes. In an actor that includes the messages of `self after:`, `self watch:then:` and `self ask:then:`.
- **Not rewritten:** sends to any other receiver (`c increment`), Erlang calls, and sends in the default value of a field. They may mean another class. Find them with `SystemNavigation sendersOf: #increment` and patch them. Strings, comments and symbols are left alone too.
- **Refused before anything changes:**
  - when the method overrides one of a superclass (rename it there), or a superclass or subclass has the new selector already;
  - when an override is in the standard library or a dependency;
  - when a trait provides the method (rename it on the trait);
  - when a `self` or `super` send can't be rewritten, because it is in a default method of a protocol that the class `uses:`, or in a live patch that isn't in the class's recorded source. Change that send first;
  - when the new selector takes another shape (unary, binary, keyword) or another number of arguments;
  - when the class has no recorded source, as in the standard library or from `ClassBuilder` (`Class source not available`). A class of a dependency has none until you have changed a method of it live. Then the rename works, in memory only: it is never flushed;
  - when there is no compiler (`no_workspace`).

### Moving a Class

`Workspace moveClass: Counter to: "src/math/counter.bt"` changes the file and not the name. It too needs a destructive flush. Classes of the standard library can't be moved.

### Undoing a Rename

`Workspace changes revert: anEntry` changes back what the rename changed, and nothing else. Undo later edits that build on the rename first. It is refused when

- another class has the old name again;
- a protocol or a `type` alias uses the new name;
- other code uses the new name as well. The error names that code. If it means this class, rename the class back with `renameTo:`; if not, take the name out of it first;
- the class was redefined since with `ClassBuilder` instead of source, or the other way round.

### Flushing Removals and Renames

A plain `Workspace flush` writes only edits that leave the file in place: patches, new classes and removed methods. What deletes a file or rewrites several needs your confirmation:

| Edit | Kind | What the flush does |
|------|------|---------|
| `removeFromSystem` | `#'remove-class'` | deletes the `.bt` file |
| `renameTo:`, `moveClass:to:` | `#'rename-class'` | moves the file, rewrites the references |
| `renameSelector:to:` | `#'rename-method'` | rewrites the definition and the sends, in all files |

```beamtalk
Workspace flushIncludingDestructive                // everything
Workspace flush: Counter confirmDestructive: true  // one class
Workspace changes flushKinds: #(#'remove-class') confirmDestructive: true  // one kind
```

- Without the confirmation they stay pending, and are listed under `skipped` with the reason `"destructive"`.
- **An edit made after a rename waits for it.** A plain flush skips it with `made after the rename of …`. `flushIncludingDestructive` writes both, in order.
- **A rename and other pending edits of the same file** can stop each other. The flush then writes nothing and lists a conflict, whose `#detail` says what to flush first.
- `autoflush` never confirms them.
- If the node crashes while a file is being deleted, the file can be recovered; flush again to finish.
- **In an editor** (LSP), created and deleted files arrive as such, whether or not they are open. A moved file arrives as the notification `beamtalk-lsp/documentMoved` (`{oldUri, newUri}`). Other changes are sent for open files only.

Design: [ADR 0113](ADR/0113-destructive-workspace-operations.md), [ADR 0114](ADR/0114-class-and-method-rename.md).

## SystemNavigation

```beamtalk
Object subclass: Demo
  class run =>
    c := Counter spawn
    c incrementBy: 2
    c getValue
  class backwards => Erlang lists reverse: #(1, 2)
```

```beamtalk
nav := SystemNavigation
nav implementorsOf: #getValue
// => #(Counter)
nav sendersOf: #incrementBy:
// => #(#{#class => Demo class, #line => 3, #selector => #run})
nav referencesTo: Counter
// => #(#{#class => Demo class, #line => 2, #selector => #run})
nav messagesSentBy: (Counter >> #incrementBy:)
// => #(#{#line => 1, #selector => #+})
nav ffiSitesFor: "lists:reverse/1"
// => #(#{#class => Demo class, #line => 1, #selector => #backwards})
nav subclassesOf: Number in: #stdlib
// => #(Character, Float, Integer)
```

A **site** is a Dictionary with `#class`, `#selector` and `#line`, the line within the method. `#class` is `Counter` for an instance method and `Counter class` for a class method.

| Method | Answers |
|--------|---------|
| `allClasses` | all registered classes |
| `actorClasses` | the classes below `Actor`, sorted |
| `subclassesOf: aClass in: aPackage` | all subclasses of `aClass` in a package |
| `classesInPackage: aPackage` | the classes of a package, given as Symbol or String |
| `isRemoved: aClass` | whether no class has this name any more |
| `implementorsOf: #sel` | the classes that define the selector |
| `sendersOf: #sel` | the sites that send it |
| `messagesSentBy: aMethod` | the `#selector` and `#line` of each send in a `CompiledMethod` (`Counter >> #increment`), without Erlang calls |
| `referencesTo: aClass` | the sites that name the class |
| `fieldReadersOf: #slot in: aClass` | the sites that read the field, in `aClass` and its subclasses, on both sides |
| `fieldWritersOf: #slot in: aClass` | the same for writes |
| `ffiSitesFor: "mod:fun"` | the sites that call the Erlang function; `"mod:fun/1"` for one arity |
| `methodsMatching: aRegex` | `#class` and `#selector` of each method whose source matches |
| `selectorsMatching: "print"` | the selectors that contain the text, in any case |
| `dnuHandlers` | the classes that override `doesNotUnderstand:args:`, sorted |
| `announcementsSentBy: aClass` | the `Announcement` classes that `aClass` announces, sorted |
| `announcementSitesSentBy: aClass` | the same as sites, with `#announcementClass` |

- Queries over method bodies look at instance and class methods. They don't list uses in a class declaration: the superclass, or the type or default of a field (`field: made = Counter new`).
- **`announcementsSentBy:` is a hint, not a complete list.** It finds `announce:`, `announceAndWait:` and `announceAndWait:timeout:` with a constructor call as argument, such as `announce: (PriceChanged newPrice: 42)`. A variable or a `perform:` is skipped. For who listens, see [`AnnouncementNavigation`](guide-observability.md).

### SelectorAudit

Two checks over all loaded classes:

| Method | Answers |
|--------|---------|
| `unimplementedSelectors` | selectors that are sent and defined nowhere, so probably typos: `#{#selector, #sites}` each |
| `unusedSelectors` | methods that nobody sends, so perhaps dead: `#{#class, #selector}` each |

```beamtalk
SelectorAudit unusedSelectors detect: [:row | (row at: #selector) == #backwards]
// => #{#class => Demo class, #selector => #backwards}
```

## Console

`Console` is the standard input and output of the program. Text is UTF-8 everywhere, whatever the locale.

```beamtalk
esc := (Character value: 27) asString
bold := [:text | Console isTerminal ifTrue: [esc ++ "[1m" ++ text ++ esc ++ "[0m"] ifFalse: [text]]
Console printLine: (bold value: "done")
```

| Method | What it does |
|---|---|
| `print:`, `printLine:` | write text to stdout |
| `writeBytes: aBinary` | write bytes to stdout, unchanged |
| `readLine` | one line of stdin without its newline, or `nil` at the end |
| `readAll` | all that is left on stdin, with its line endings, or `""` |
| `linesDo: [:line \| ...]` | the block with each line that is left |
| `isTerminal`, `isErrorTerminal`, `isInputTerminal` | whether stdout, stderr or stdin is a terminal, and no pipe or file |
| `columns` | the width of the terminal, or `nil` |

### Reading Input

- **For a filter or parser use `readAll`:** it is several times faster than joining `readLine` answers, and may follow them.
- **`linesDo:`** gives each line from a pipe or terminal as soon as it arrives (`tail -f log | program`). From a file (`program < file`) it reads a megabyte at a time, several times faster than `readLine`, but not on Windows. The block may call `readLine` itself. After an early exit from the block (`^`, an exception) the same process can go on with the next line.
- **Without input** `readLine` answers `nil`, `readAll` `""`, and `linesDo:` runs no block: in the REPL, in `beamtalk test`, in a release started with `foreground`, and in a program started with `< /dev/null`, `< NUL` or by a scheduler. On Windows start an escript by its `.cmd` file for that: with `escript name < NUL`, what it prints after the first read is lost.
- **Invalid UTF-8 on stdin isn't detected:** the line is read as Latin-1, so the byte `0xFF` becomes `ÿ`. If input may not be UTF-8, read bytes from a file (`File readBinary:`) or a socket. Then `Binary asString` answers an error `Result` that names the bad offset, and `asStringLossy` puts U+FFFD for each invalid sequence.

### Terminals

Use `isTerminal` and the like to write colours for a person only, and to ask only when somebody can answer. They are right under `beamtalk run`, in an escript and in a release (with `foreground`, stdin is empty and `isInputTerminal` answers `false`). In the REPL and under `beamtalk run --connect` the code runs in the workspace's node, which can't know your terminal: they answer `false`, and `columns` answers `nil`.

### Writing Bytes

```beamtalk
Console writeBytes: (Binary fromBytes: #(104, 105, 10))
// => nil
```

- Use it for an image, gzip data or a binary protocol. `print:` can't write a `Binary` that isn't valid UTF-8. A `String` is written as UTF-8; anything else raises `type_error`. There is no such method for stderr.
- Calls from several processes take turns, so an output that never answers blocks them all.
- Text that another process prints during the write may come out as Latin-1, or fail with `io_error`.
- In the REPL, bytes above 0x7F aren't written unchanged.

### Arguments, Environment and File Names

They are UTF-8 too, also with `LC_ALL=C`, in a container, cron or ssh. Bytes that aren't valid UTF-8:

| Where | What happens |
|---|---|
| program argument | the program ends with `invalid_argument` and exit status 1 before `main:` runs; `beamtalk run` refuses it with status 2 |
| environment variable | read as Latin-1: the bytes `61 ff` answer `"aÿ"` |
| file name | `File listDirectory:` and `readLink:` answer an error `Result` with the raw bytes, never a shortened list |
| current directory | Erlang fails to start, prints an error report and doesn't exit |

### Files

- `File readBinary:` and `writeBinary:` move bytes unchanged. `File readAll:` answers an error `Result` for invalid UTF-8. `Binary split:` cuts bytes without decoding them.
- **Links:** `isFile:` and `isDirectory:` follow symbolic links. `isSymlink:`, `readLink:`, `entryType:` and `info:` look at the link itself; `info:` answers a `FileInfo` with `type`, `size`, `isExecutable`, `mode`, `inode` and `device`. `makeLink:to:` (hard) and `makeSymlink:to:` take the new name first.
- `delete:`, `deleteAll:` and `rename:to:` act on the link and not its target, unless the path ends with `/`: `deleteAll: "link/"` deletes what is in the target.

### Windows

The output is UTF-8, but an old console may show it wrongly. Run `chcp 65001` first or use Windows Terminal. Windows PowerShell 5.1 needs `[Console]::OutputEncoding = [Text.UTF8Encoding]::new()` before `beamtalk run`; PowerShell 7 needs nothing.

## Transcript

`Transcript` is the shared log of the REPL. In a program use `Logger` for diagnostics and `Console` for output.

```beamtalk
Transcript showCr: "Hello"
Transcript show: "a"; cr; show: "b"
Transcript recent
```

| Message | In an interactive workspace | Elsewhere (`run`, `test`, releases) |
|----------|-----------------------------|-------------------------------------|
| `show: value` | adds the text of the value | one line in the log |
| `cr` | adds a newline | nothing |
| `showCr: value` | `show:`, then `cr` | one line in the log |
| `recent` | the lines so far, `List(String)` | raises `no_workspace` |
| `clear` | empties it | raises `no_workspace` |

`show:` and `showCr:` also exist on every object. There is no `showLine:`.

Outside a workspace:

- Each send is a `Logger` event of level `notice` in the domain `[beamtalk, user, transcript]`, printed as plain text. So two `show:` sends make two lines. Configure `Logger` to silence or redirect it.
- Each send has written to stdout before it returns. No line is lost, the order with `Console` output is kept, and a slow reader slows the program down.
- A process started from another node, such as by `bin/<name> rpc`, prints here and on that node as well. It doesn't wait for that node. Logger settings on the printing node cover both copies.

## Program

```beamtalk
Program rootSupervisor     // => nil
[Program package] on: Error do: [:e | e kind]
// => #no_program_package
```

- `Program package` answers the [`Package`](beamtalk-packages.md) of the running program, so `Program package version` works without its name. `(Package named: "my_app") supervisorClass` is the supervisor class that it declares, or `nil`; `repository` is the address of its source in `beamtalk.toml`, or `nil`.
- `Program rootSupervisor` is the running root supervisor, or `nil`.
- `Program commandName` is the file name of an escript, and `"beamtalk"` under `beamtalk run`.
- `Program exit` and `exit: status` end the program.

`Program package` never answers `nil`. It raises:

| Kind | When |
|------|------|
| `no_program_package` | there is no project, as in a bare `beamtalk repl` |
| `ambiguous_program_package` | `beamtalk test` runs several packages at once |
| `package_not_loaded` | the package isn't built: run `beamtalk build` |

`Package classes` is the list that `beamtalk build` wrote. `Workspace sync` brings it up to date in memory, so a class added in `src/` appears without a build. A class typed in the REPL appears once it is synced from a file.

### Ending the Program

`Program exit: N` shuts down in order. `System halt: N` stops at once, after writing out the log.

| Context | `Program exit: N` | `System halt: N` |
|---------|-------------------|-------------------|
| `beamtalk run` script, escript, release `foreground` or `eval` | ends with status `N` | ends with status `N` |
| an actor in one of these | ends the node in order | ends at once |
| a service while it starts, with `beamtalk run .` | ends with status `N` | raises `unsupported` |
| a service while it starts, in a release | ends with status `N` | ends with status `N` |
| `beamtalk run .` when the service runs, and a workspace | ends only the session; in an actor raises `program_exit_outside_entry` | raises `unsupported` |
| `beamtalk test` | raises `program_exit` with `status` | raises `unsupported` |
| REPL on a release's console | ends this session; the node goes on | allowed |

**While a service starts,** `Program exit: N` ends the program with `N`, with `beamtalk run .` and in a release. You can send it from:

- the `childSpecs` and other settings of the root supervisor and of the supervisors below it
- the `initialize` of the root supervisor
- the `initialize` of an actor that they start, or that is spawned by a message they send and wait for

`beamtalk run .` prints the errors that were logged with `Logger error:`; for status 0 it prints one line, since the service isn't running. An error that stops the start is reported in the same way, as a crash with status 1. In a workspace that is open already, only the start fails and the workspace goes on. The exit does not end the start from an actor's message handler, from a step that its `initialize` queued with `continueWith:`, or from the `initialize` of an actor that the start doesn't wait for, such as one that such a step spawns: there `Program exit: N` raises `program_exit_outside_entry`. In a release it ends the program with `N` at once, and children that run already get no `terminate:`.

## Node

What runs on a node is asked of [`Node`](guide-distribution.md), here with `Node current`. It works everywhere, also in `beamtalk test`.

```beamtalk
Counter spawn
(Node current actorsOf: Counter) unwrap size   // => 1
Node connected                                 // => #()
```

| Method | Returns | Description |
|--------|---------|-------------|
| `aNode actors` | `Result(List(Actor), Error)` | every live actor |
| `aNode actorsOf: AClass` | `Result(List(Actor), Error)` | those of a class or its subclasses |
| `aNode actorAt: pidStr` | `Result(Actor \| Nil, Error)` | the live actor with this pid string |
| `aNode processes` | `Result(SupervisionTree, Error)` | the supervision tree, `default` scope |
| `aNode supervisors` | `Result(List(Supervisor), Error)` | the application's root supervisor and those attached to the workspace |
| `aNode shapeSkew` | `Result(Integer, Error)` | how many classes have another shape version than on this node |
| `Node connected` | `List(Node)` | the visible connected nodes |

- Every message to a node answers a `Result`, also for `Node current`. A node that can't be asked gives an error and raises nothing: `node_down`, `timeout`, `resource_error`, `insecure_distribution` or `remote_code_mismatch`.
- For actors with a [name](guide-actors.md) use `Actor allRegistered` or `Actor allRegisteredOn: aNode`.

## Sessions and Names in the REPL

A name in a REPL expression is looked up in this order, and the first one found hides the others:

| | Names | Belongs to | Seen with |
|------|--------|-------|----------|
| 1 | local variables, `x := 42` | the session | `Session current bindings` |
| 2 | workspace bindings, `Workspace bind: v as: #name` | the workspace, all sessions | `Workspace bindings` |
| 3 | classes | the node | `Beamtalk allClasses` |

A name found nowhere raises `undefined_variable`. Compiled code, in a method or a `.bt` file, sees **only classes** of these three.

```beamtalk
x := 42
Session current bindings at: #x                // => 42
Session current resolve: #Transcript           // => Transcript
Session current resolve: #notDefinedAnywhere   // => ERROR: Undefined variable: notDefinedAnywhere
Session current clear                          // => nil
Session current bindings includesKey: #x       // => false
```

| Method | Returns | Description |
|--------|---------|-------------|
| `Session current` | `Session` or `nil` | the session of this process; `nil` outside the REPL |
| `Session withId: anId` | `Session` or `nil` | another session; `nil` if it has ended |
| `aSession bindings` | `BindingsView` | its local variables |
| `aSession resolve: #name` | `Object` | what the name means there, by the three steps |
| `aSession clear` | `nil` | forget its local variables |
| `aSession id` | `String` | its id in the protocol |

In code that may run outside the REPL:

```beamtalk
Session current ifNotNil: [:s | s clear]
```

### BindingsView

`Session current bindings` and `Workspace bindings` answer a live view with `at:`, `at:put:`, `removeKey:`, `includesKey:`, `keys`, `values`, `size` and `do:`. `at:put:` answers the value and `removeKey:` answers `nil`.

```beamtalk
Session current bindings at: #y put: 99
// => 99
y
// => 99
Workspace bindings at: #answer put: 42
// => 42
answer
// => 42
Workspace bindings at: #Workspace put: nil
// => ERROR: Workspace is a class name and cannot be shadowed by a binding
```

- **A session variable is written at the end of the expression.** Its new value is there from the next line on. A workspace binding is written at once.
- A binding can't have the name of a class (`name_conflict`). A class that is defined later under the name of a binding wins: the binding is removed and a warning is logged.
- **Another session's variables can be read, not written.** `(Session withId: otherId) bindings at: #x put: 9` raises `cross_session_mutation_unsupported`. `Workspace sessions` lists the sessions in no fixed order, so compare `id` to find another one.

## REPL Commands

Each command stands for a message that also works in scripts and actors:

| Command | Message |
|---------------|---------------------------|
| `:sync` | `Workspace sync` |
| `:unload Counter` | removes the class |
| `:test`, `:test CounterTest` | `Workspace test`, `Workspace test: CounterTest` |
| `:help Counter`, `:help Counter increment` | `Beamtalk help: Counter`, `Beamtalk help: Counter selector: #increment` |
| `:changes`, `:dirty` | `Workspace changes`, `Workspace changes dirtyMethods` |
| `:flush` | `Workspace flush` |
| `:flush Counter` | `Workspace flush: Counter` |
| `:flush #'new-class'` | `Workspace flush: #'new-class'` |
| `:flush #increment` | `Workspace flush: #increment` |
| `:flush Counter>>#increment` | one method of one class; no single message |
| `:flush #{ #file => "path" }` | `Workspace flush: #{ #file => "path" }` |
| `:flush-destructive`, `:flush-destructive Counter` | `Workspace flushIncludingDestructive`, `Workspace flush: Counter confirmDestructive: true`; asks first |

More commands: [tooling guide](beamtalk-tooling.md#changelog-and-flush-adr-0082).
