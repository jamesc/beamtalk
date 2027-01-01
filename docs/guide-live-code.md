# Changing Running Code

Part of the [language guide](beamtalk-language-features.md): loading, live patching, saving edits, re-checking and shape versions.

| You want | Use |
|---|---|
| to load a file, or all changed files of the project | `Workspace load: "src/counter.bt"`, `Workspace sync` |
| to load a class again from its file | `Counter reload` |
| to change one method in memory | `Counter >> increment => ...`, `Counter compile: #increment source: "..."` |
| to try a method without keeping it | `Counter tryCompile: #doubled source: "..."` |
| to see what isn't in the files yet, and to write it | `Workspace changes`, `Workspace flush` |
| to undo an edit | `Workspace changes revert: anEntry` |
| to remove a method | `Counter removeSelector: #increment` |
| to remove, rename or move a class, or rename a method | [Workspace and Reflection](guide-workspace-and-reflection.md#removefromsystem) |
| to know which callers an edit breaks | [re-checking](#re-checking-callers), which runs by itself |
| to carry the state of running actors to a new shape | [`shapeVersion:` and `migrateFromVN:`](#shape-versions) |

## Loading Code

- `Workspace load: "src/counter.bt"` compiles and loads one file, and answers the classes, `#(Counter)`. A directory raises an error. It works from compiled code and MCP too.
- `Workspace sync` compiles every changed file of the project. It needs a `beamtalk.toml`. The REPL shortcut is `:sync`.
- `Counter reload` compiles the class again from its source file and answers `Counter`.

There is no `:load` command. The loaded classes are there at once, and running actors use the new code from their next message.

`Workspace sync` can run while actors work. It compiles all changed files first, then loads them, new classes before those that use them, and removes the classes whose files are gone at the very end. So when you rename a class in its file, or move code to a new one, an actor that sends to it during the sync gets the old class or the new one, never an error that the class is missing. A method that has begun ends with the code that it began with.

- If a file can't be loaded, nothing is removed. The sync's warning names what stays, and the next sync goes on from there.
- A class also stays while something still needs it: an actor of it, an object of it that an actor has, or a method that began before the sync. The warning names the user, and each later sync tries again.
- An actor that goes on in the old module of a class that moved can need any other class, so while it runs, nothing that is gone is removed. Start it again to have the next sync do that. A block of the old module that a table still has does the same until it is taken out.

Each of the three shows the warnings and hints of the files it compiles, as `beamtalk build` does, with file and line. An unchanged file isn't compiled again, so its warnings aren't repeated.

More about `Workspace`: [Workspace and Reflection](guide-workspace-and-reflection.md#workspace).

## Live Patching

```beamtalk
Actor subclass: Counter
  state: value = 0
  increment => self.value := self.value + 1
  getValue => self.value

// Replace one method: running instances use it from their next message
Counter >> increment =>
  Logger info: "incrementing"
  self.value := self.value + 1

// Define the class again to add state
Actor subclass: Counter
  state: value = 0
  state: lastModified = nil
  increment =>
    self.value := self.value + 1
    self.lastModified := DateTime now
  getValue => self.value
```

`Counter class >>` does the same for a class method, existing or new:

```beamtalk
Object subclass: Registry
  class current => nil

Registry class >> current => "live"
Registry current        // => "live"

Registry class >> reset => 0
Registry reset          // => 0
```

- **The class needs source:** typed at the prompt or loaded from a file. A class made with `ClassBuilder` has none; give it its class methods with `classMethods:` or `addClassMethod:body:`. Methods of the standard library are read-only.
- **Doc comments stay.** A method keeps its `///` comment and its `@expect` when the new text has none, in the running class (`:help`) and in the file. A comment in the new text replaces the old one: write it inside the source String, or on lines of its own before `Counter >> increment => ...`. To delete a doc comment, edit the file.
- **`//` comments** inside the method are saved with it: in its header, in its body and after its last statement. One above the header isn't part of the method. The save leaves it out and warns, unless the comment is there in the file already.

### Changing a Class Definition

For a class that has a source file, type only the header and the `state:` or `field:` lines. That changes the definition and keeps the methods. The answer is `Counter redefined, 3 methods kept`, and names what the new definition leaves out, such as `internal` or the default of a field.

- The change is logged like a method patch: `flush` writes the header and the fields and nothing else, and `revert:` brings the old definition back.
- If the class doesn't compile with the new definition, nothing changes. Methods that no longer fit the fields give warnings.
- `flush` can't write the change, and the answer warns about it, when the file declares a field below a method, or when the definition in the file is not one that the class has had, because the file was edited. In the second case load the file and repeat the change.
- A text that also defines methods, and any definition of a class without a source file, replaces the whole class. A flush doesn't write that to the file, and the answer says so.
- Expressions may follow the definition in the same text; the answer then comes as a warning. An expression before a definition is an error, and nothing of the text runs. So is an expression after a protocol or a `Foo >> bar` definition in a text without a class definition.

### Class Objects After a Removal or Rename

A class object holds the class's name and nothing else. `Foo` in code is that object, a constant.

- **Every message goes to the class that has the name now.** An object kept from before a reload, or before the class was removed and defined again, is `==` to a new one, has the same `hash` and reaches the new class. This holds for reads, edits and `new` alike.
- **When no class has the name,** a message raises `class_not_found`. The `ifAbsent:` block of an edit doesn't run then: it is for a missing selector. `liveName` answers `nil`. A read that was under way when the class was removed answers `[]`, `false` or `nil` (`Counter class superclass` answers `Class`).
- **It doesn't follow a rename.** After `Foo renameTo: #Bar`, every message to `Foo` raises `class_not_found` with the hint `Foo was renamed to Bar`. Use `Bar`, or the class that `renameTo:` answers. A message already on its way is still answered. The old object is never `==` to `Bar`; it stands for a new `Foo` once there is one.
- **A file says the old name until the rename is flushed.** A class loaded from a file that says `Foo subclass: Baz` becomes a subclass of `Bar`, and stays one when a new `Foo` is defined. The next flush writes `Bar` in the file. If the pending renames don't do that, `Workspace changes` lists the new definition of `Baz` as an unsaved edit. A subclass defined while the rename runs also ends up below `Bar`.

Using the name alone doesn't need the class. In compiled code, without a class `Foo`:

| Code | Result |
|---|---|
| `x := Foo`, `Foo == Foo`, `Foo hash`, `Foo class` | answer |
| `x class == Foo` | `false`, also after a rename |
| any other message to `Foo`, or one that works on it: `x isKindOf: Foo`, `Bar inheritsFrom: Foo`, `Beamtalk help: Foo`, `supervisor which: Foo`, `[…] on: Foo do: […]` (before the block runs) | raises `class_not_found` |
| `SystemNavigation isRemoved: Foo` | tells whether the class is gone |
| `Logger disableDebug: Foo` | turns its debug target off |
| `Workspace flush: Foo` | flushes the edits it left; raises if there are none |

The compiler warns ``No class is called `Foo`.`` At the REPL prompt a name is looked up first, so each of these raises `class_not_found` there. Instead, use `Logger disableAllDebug`, and `:flush Foo` or `Workspace flush: #Foo`. Those only report the removal as skipped; `:flush-destructive Foo` or `Workspace flush: #Foo confirmDestructive: true` applies it too. A rename is recorded under the new name: `:flush-destructive Bar`.

### Compiled Callers That Keep the Old Class

A patch, `removeSelector:` and an ordinary reload reach every caller at once. When the receiver's type is a `Value` or `Object` class that you wrote (`p :: Point`, or `self` in its methods), the compiled caller names the module of the class. It then has to be compiled again after these rare changes:

- The class is defined again in the REPL and lands in a different module: the caller keeps reaching the old one.
- `removeFromSystem`: the caller raises a raw `undef` instead of `does_not_understand`.
- The class gets another superclass that changes how it is dispatched, for example into the `Exception` family: the caller still uses the old way.

Actors, abstract classes, supervisors, exceptions and classes of the standard library aren't affected.

## Saving Live Edits

A patch changes memory. The `.bt` file changes when you flush. In between, every edit is in the **ChangeLog** of the workspace: what is unsaved, what can be undone, and who did it.

```beamtalk
Counter >> increment => self.value := self.value + 2
Workspace changes notEmpty             // => true
(Workspace changes dirtyMethods at: #Counter) includes: #increment  // => true
(Workspace changes activeEntries last) diff
// => "- increment =>_"

Workspace changes revert: Workspace changes activeEntries last
// => Counter
```

`Workspace flush` writes each changed method back to its place in the file. In a project, after two edits:

```text
> Workspace flush
FlushResult(conflicts: #(), files: #("/home/me/shop/src/counter.bt"), flushed: 2, newClasses: 0, removedClasses: 0, skipped: #())
> Workspace changes isEmpty
true
```

### Layout

Code that you save is laid out as `beamtalk fmt` does it, at the project's `line-length`: methods, new classes and definitions. So the browser, `Workspace changes` and the file show the same text.

- **A formatted file stays formatted.** `beamtalk fmt-check` finds nothing in it after a flush. That can move what stands around an edit: a new class method goes before the instance methods, and a removed method takes a blank line with it.
- **A file that wasn't formatted before** changes only where you edited. Run `beamtalk fmt` to format the rest.
- **A comment that `fmt` has no place for**, such as one inside a string interpolation, isn't lost. The method, class or definition is saved as you typed it, and a warning names the comment. [Comment positions](beamtalk-tooling.md) lists the places that `fmt` supports.

### Ways to Patch

| Message | Kept? | For |
|---|---|---|
| `aClass >> sel => body` | yes | people at the REPL |
| `aClass compile: #sel source: "sel => body"` | yes | tools: the source is a String, so nothing has to be escaped. MCP `save_method`, "Save" in the browser |
| `aClass tryCompile: #sel source: "sel => body"` | no: never flushed, gone after a restart of the workspace | a trial. MCP `try_method` |
| `Workspace newClass: source at: path` | yes | a new class with its file. MCP `save_class`, LSP `beamtalk.saveClass`, "New File" in the browser |

The first two do the same. The side follows the receiver: `Counter class compile: #sel source: "..."` makes a class method, and so for `tryCompile:source:`. To keep a trial, send `compile:source:` with the same text:

```beamtalk
Counter tryCompile: #doubled source: "doubled => self.value * 2"  // => Counter
Counter spawn doubled                                             // => 0
Counter compile: #doubled source: "doubled => self.value * 2"     // => Counter
```

Every edit that succeeds is logged, also trials and patches of a dependency's class.

### Creating a Class with Its File

`Workspace newClass: "Object subclass: Greeter ..." at: "src/greeter.bt"` compiles and installs the class and answers `#(Greeter)`. The flush writes the file. Edits that you make before that flush are written with it.

It raises an error if the file exists already, if the path is outside the project tree, if the name of the class doesn't match the file name, or if a class of that name is loaded.

### Flushing

```beamtalk
Workspace flush                                   // everything that can be written
Workspace flush: Counter                          // one class, also edits from before it was renamed to Counter
Workspace flush: #increment                       // one method, in every class
Workspace flush: #'new-class'                     // one kind of edit
Workspace flush: #{ #file => "src/counter.bt" }   // one file
Workspace changes flushKinds: #(#agent)           // only what an agent did
Workspace changes flushKinds: #(#agent, #'new-class')  // both must hold
```

The answer is a `FlushResult`, with `flushed`, `files`, `newClasses`, `removedClasses`, `conflicts` and `skipped`.

`skipped` lists edits that are still only in memory, each with its `#reason`:

| `#reason` | Meaning |
|---|---|
| `"destructive"` | the removal or rename of a class, or the rename of a method: it needs a [destructive flush](guide-workspace-and-reflection.md#flushing-removals-and-renames) |
| `"made after the rename of …"` | the edit waits for that rename |
| `"not flushable (…)"` | there is no file to write to, see below |
| `"new class not flushed"` | a filter picked an edit of a new class, but not the class |

**Flushable** is an edit whose class has a source file inside the project's source tree:

| Class | Live edit | Flush |
|---|---|---|
| of your project | yes | writes it |
| of a dependency | yes | never writes it. Loading the file of the class replaces the edit, and the load says so |
| typed at the prompt | yes | no file: `"not flushable (dynamic)"` |
| made with `ClassBuilder` | raises an error; only a class method can be removed | |
| of the standard library | raises an error | |

A flush and an edit never run at the same time: the later one waits. That is short: 200 changed methods in 50 files take about 60 ms, and each renamed class adds about 57 ms or more.

### When the File Has Changed Too

If somebody edited the file, or `git pull` did, the flush lists the edits under `conflicts`, each with its `#file`, `#reason` (such as `"external_edit"`) and `#detail`. They stay pending, and as a rule nothing else is written either. The exception is an edit whose file is gone: it is listed and the other files are written, unless the flush also removes a class or renames something in that file.

Then choose:

- Open the file, bring the two together by hand, and flush again.
- `Workspace changes revert: anEntry` undoes one edit in memory. `revertAll: entries` undoes several in one step, for example all that an agent made, and answers how many it `#reverted` and which are `#left`.
- `Workspace changes clear` forgets all pending entries. The patches stay in memory until the workspace restarts.

### Autoflush

```beamtalk
Workspace autoflush       // => false
Workspace autoflush: true // => true
Workspace autoflush: false // => false
```

With `true`, every edit that can be flushed is written at once. The setting outlives a restart of the workspace.

- **It is best effort.** When the write fails, for example because the file has changed, the patch itself still succeeds, the edit stays pending, and the log says `Autoflush reported conflicts — pending entries remain in the log`.
- Trials with `tryCompile:source:`, class removals and renames are never autoflushed.
- **It waits for edits made without `save` access,** such as an agent's on `beamtalk-mcp --access read,change`, because a flush writes everything that is pending. Your own edits wait too. It goes on, with all that waited, once that edit is saved (`Workspace flush`), undone (`revert:`) or replaced by your own edit of the same method. Your edit of a class's definition or comment, or of a file that isn't code, on top of such an edit contains that one, so it waits as well.
- On such a connection, `Workspace flush` and `Workspace autoflush: true` raise `permission_denied`. That prevents accidents. It is no protection from code that means to write files.

### The ChangeLog

`Workspace changes` answers what differs from the files, not all that you touched. It has one entry per method with a net change.

| Method | Answers | What it does |
|--------|---------|-------------|
| `size`, `isEmpty`, `notEmpty`, `do:` | as for a collection | look at the active entries |
| `activeEntries` | `List(ChangeEntry)` | the latest entry of each method or class that still differs from its file |
| `allEntries` | `List(ChangeEntry)` | every entry ever logged |
| `select: block` | `List(ChangeEntry)` | filters **all** entries, not only the active ones |
| `dirtyMethods` | `Dictionary` | class name to a Set of selectors |
| `revert: anEntry` | the class, or `nil` for a new class | undoes the latest active change of that method or class: installs the old text (itself an edit), removes what was added, or restores what was removed, renamed or redefined. Undoing a trial brings back the unsaved edit below it |
| `revertAll: entries` | `Dictionary` | undoes several |
| `clear` | `ChangeLog` | forgets every pending entry; memory keeps the patches until the restart |
| `flushKinds: kinds` | `FlushResult` | flushes by kind and author |

The kinds are `#instance`, `#class`, `#'new-class'`, `#'class-def'`, `#'remove-method'`, `#'remove-class'`, `#'rename-class'` and `#'rename-method'`; the authors are `#human` and `#agent`.

- **An entry** answers `className`, `selector`, `kind`, `side`, `intent` (`#durable` or `#ephemeral`), `isFlushable`, `authorKind`, `sourceFile`, `loggedAt`, `diff` (from the file to memory, lines with `- ` and `+ `) and `turn` (the question to the IDE's agent that it was made for, or `nil`). If `isFile` is `true`, the entry is the change of a file that isn't code, such as `README.md`: `sourceFile` names it, and `className` is `nil`.
- **Not active are:** an older entry for the same method (`isShadowed`), one that equals the file again (`isClean`), and one from before the last restart (`isOrphan`), whose code is gone from memory. Find them with `select:`.
- **Loading a file** retires the edits of its classes that have nothing left to write: undone ones, and those that the file has already. Edits that a flush can still write are kept, and so are renames. If you added a method live and the file has got one of that name since, a flush reports an external edit when the two texts differ.
- **On disk:** the texts are plain `.bt` files in `<workspace>/changes/sources/`, the rest is in `<workspace>/changes/changes.jsonl`. `diff` and `beamtalk fmt` work on them.

All of this is also there as [REPL commands](guide-workspace-and-reflection.md#repl-commands), MCP tools, editor commands and browser actions: see the [tooling guide](beamtalk-tooling.md#changelog-and-flush-adr-0082). Design: [ADR 0082](ADR/0082-method-level-edit-save-and-changelog.md).

## Removing Methods

```beamtalk
Value subclass: Base
  describe => "base"

Base subclass: Leaf
  describe => "leaf"

Leaf new describe           // => "leaf"
Leaf removeSelector: #describe
Leaf new describe           // => "base"
```

`Leaf class removeSelector: #sel` removes a class method, also one given to `ClassBuilder classMethods:`. Both answer the receiver, so removals can be cascaded. The removal is logged like a patch, and `flush` takes the method out of the file.

Only a method that the class itself defines can be removed. For any other selector, also an inherited one, the bare form raises `selector_not_found` and `ifAbsent:` runs its block in the caller's process and answers its value:

```beamtalk
[Counter removeSelector: #bogus] on: Error do: [:e | e kind]
// => #selector_not_found

Counter removeSelector: #bogus ifAbsent: ["not found"]
// => "not found"

Counter includesSelector: #printString    // => false
Counter removeSelector: #printString  // => ERROR: selector_not_found
```

A class without recorded source, as in the standard library, raises `runtime_error` and keeps its method:

```beamtalk
[Integer removeSelector: #printString] on: Error do: [:e | e kind]
// => #runtime_error
Integer includesSelector: #printString   // => true
```

Methods that still send the removed selector are reported by the re-check below. Nothing rewrites them. Design: [ADR 0112](ADR/0112-method-level-removal-language-primitive.md).

## Re-Checking Callers

After every patch, class definition or load, the type checker runs again over the known callers of what changed. At the prompt it looks like this:

```text
> Meter >> getCount -> String => self.count printString
⚠ reload check: Meter>>getCount signature changed; 1 caller re-checked, 1 stale
   Dashboard>>show: (line 1): String has no `+`.
> Meter removeSelector: #reset
ℹ reload check: Meter>>reset was removed; 1 caller re-checked, 1 stale
   Panel>>onClick (line 1): Meter has no `reset`.
```

- **It informs and never blocks.** The new code is in place already. The findings show in the REPL, the editor and the workspace; they aren't saved, and never fail a build.
- **A caller that still fits stays silent,** and is only in the count.
- **Findings clear themselves.** Each re-check of a caller replaces its findings about the changed class, so fixing the method that is called is enough.
- A changed `state:` or `field:` re-checks the `spawnWith:` and `new:` calls and the callers of the accessors.
- **It isn't complete.** It looks at direct callers only, at a limited number of them ("N more not checked"), and doesn't see calls that go through a proxy. A call whose receiver type is unknown is checked too, and reported only if the checker finds something.

Two checks on request:

```beamtalk
typed Actor subclass: Meter
  state: count :: Integer = 0
  getCount -> Integer => self.count

typed Object subclass: Dashboard
  class show: meter :: Meter -> Integer => meter getCount + 1
```

```beamtalk
// Before you save: what would become stale? Installs and logs nothing.
report := Meter precheckCompile: #getCount source: "getCount -> String => self.count printString"
(report at: #findings) first at: #message   // => "String has no `+`."

// Every loaded class that has source; also `:recheck image`
Workspace recheckImage at: #stale           // => 0
```

`recheckImage` answers `#checked`, `#stale` and `#findings`. Design: [ADR 0105](ADR/0105-live-image-recheck-on-reload.md).

## Shape Versions

When a class is loaded with other fields, its running actors keep the fields that have the same name, get the defaults of new ones and lose removed ones. That needs no work from you. For a **renamed** field, a **new type** or a field **computed** from others, say how the old state becomes the new one:

```beamtalk
Actor subclass: Cart
  shapeVersion: 2
  state: items :: List = #()
  state: total :: Integer = 0

  /// Version 1 had only `items`.
  class migrateFromV1: old :: Dictionary(Symbol, Dynamic) -> Dictionary =>
    old at: #total put: (old at: #items) sum

  add: n :: Integer => self.items := self.items add: n
  getTotal => self.total
```

```beamtalk
Cart shapeVersion       // => 2
Counter shapeVersion    // => 1

Cart migrateShape: #{#items => #(3, 4)} from: 1
// => #{#items => #(3, 4), #total => 7}
```

`migrateShape:from:` does what a reload does, without an actor, so you can test a migration first. For the current version it changes nothing that fits already.

### Declaring a Version

- `shapeVersion:` is a line of the class header, before any `state:` or `field:`. Its argument is a positive integer literal, and it may be there once. Without it the version is 1.
- **It isn't inherited.** Versions and migrations belong to the concrete class and cover all its fields, inherited ones too. To use an ancestor's step, call it: `Base migrateFromV1: old`.
- Raise it when you rename, retype or derive a field, and when a slot becomes [`late`](guide-types.md#late-slots) or stops being so. A reload that drops or retypes a field, or changes `late`, without a new version is reported.
- A `native:` class can't have `shapeVersion:` or `migrateFromVN:`. Both are compile errors.

### Writing a Migration

`class migrateFromVN: old` gets the fields of version *N* as a `Dictionary` and answers those of version *N+1*. It works for a `Value` too:

```beamtalk
Value subclass: Money
  shapeVersion: 2
  field: amount :: Float = 0.0
  field: currency :: Symbol = #USD

  class migrateFromV1: old :: Dictionary(Symbol, Dynamic) -> Dictionary =>
    (old at: #amount put: (old at: #cents) / 100.0) removeKey: #cents
```

```beamtalk
Money migrateShape: #{#cents => 1250} from: 1
// => #{#amount => 12.5, #currency => #USD}
```

- It is a class method with exactly one parameter, and *N* is a positive integer. A return type, if you write one, must be `Dictionary`.
- For *N* at or above `shapeVersion` the compiler warns that the method is unreachable.
- **A step may be missing.** It then changes nothing. The fields are matched with the declaration once, after the last step. So a method gets what the methods before it left, and a field that came in a step without a method may be missing: read it with `at:ifAbsent:` or check `includesKey:`.
- It may send ordinary messages, but has no actor and no class state. Use a class method for a constant (`self taxRate`).
- It must not send a message to another instance that is being upgraded and wait for the answer: see [Busy Actors](#busy-actors).

### What Happens to the Fields

From version *V* to the current version, every `migrateFromVK:` that exists runs, in order. Then the result is matched with the declared fields:

| Field | Result |
|---|---|
| declared and in the dictionary | kept |
| declared, missing, with a default | the default |
| declared, missing, without a default | `nil`; in a `typed` class the migration fails |
| declared `late`, missing | stays unset, also in a `typed` class |
| not declared | dropped, with a warning |

Going back to a lower version does only this matching. There are no methods for a downgrade.

### When a Migration Fails

The actor is **suspended**. It isn't killed, and it doesn't go on with state of the wrong shape:

```beamtalk
Actor subclass: Basket
  state: items :: List = #()
  add: n :: Integer => self.items := self.items add: n
```

```beamtalk
basket := Basket spawn
basket add: 3
```

```beamtalk
// The migration has a mistake: #item instead of #items
Actor subclass: Basket
  shapeVersion: 2
  state: items :: List = #()
  state: total :: Integer = 0
  class migrateFromV1: old :: Dictionary(Symbol, Dynamic) -> Dictionary =>
    old at: #total put: (old at: #item) sum
  getTotal => self.total
```

```beamtalk
[basket perform: #getTotal withArguments: #() timeout: 200] on: Error do: [:e | e kind]
// => #timeout

Erlang maps get: #items from: (Erlang sys get_state: basket pid)
// => #(3)
```

```beamtalk
// Fixed: the actor is upgraded and goes on
Actor subclass: Basket
  shapeVersion: 2
  state: items :: List = #()
  state: total :: Integer = 0
  class migrateFromV1: old :: Dictionary(Symbol, Dynamic) -> Dictionary =>
    old at: #total put: (old at: #items) sum
  getTotal => self.total
```

```beamtalk
basket getTotal   // => 3
```

- **A synchronous caller gets a `#timeout`** after its usual time, and the hint says why: `Basket <0.412.0> is suspended because its migration failed during a reload: … Fix it and reload Basket, or end the actor with 'kill'`. Finding the reason takes at most 0.2 seconds more. If the actor is on a node that can't be asked, or that runs an older version, the caller gets the general timeout error.
- **A cast (`!`) isn't told.** The message waits in the mailbox until the actor is upgraded.
- **Nothing is lost.** Fix the method and reload, as often as it takes. `inspect` is a message too and isn't answered; read the state with `sys:get_state`, as above, or with `observer` or `recon`.
- The reload itself succeeds and answers `Basket`. It reports an `instances_suspended` finding with `error` severity to the editor and the workspace log; its `pids` are the suspended actors. The prompt doesn't show it.
- A registered actor is shown by its name. The message of the error can quote field values, so for a class with `secretState` the hint and the finding name only the method, and the log only the class, the method and the kind of error.
- Actors are also suspended when their class, or a superclass, is defined again as something that is no actor, such as a `Value`. They go on when it is an actor again. The answer to the definition says how many there are, and the hint gives this reason.

### Busy Actors

A reload upgrades all instances of the class and its subclasses at the same time, at most 50 at once, and waits at most 5 seconds for all of them together.

- **An actor that is still in a method then** is reported in an `instances_busy` finding (`warning`): `migrated` is the number upgraded, `pids` are the busy ones. It finishes its method on the old code and is then upgraded, before any message that arrives after the reload.
- **Messages that were waiting already come first.** They run the new methods on the **old** state, so a method that reads a new field can fail. If that matters, reload while the actor has no backlog.
- **Migrations must not wait for each other.** The other instances are suspended meanwhile. Two that ask each other both fail and both stay suspended. With more than 50 instances a one-way wait can fail too. The error names this rule.
- **A removed method that an actor waits for** with `self after:`, `self watch:then:` or `self ask:then:` is reported in an `instances_waiting` finding (`warning`) with the selectors and the `pids`, and as a warning in the answer of the reload. The message will only be logged as an error when it comes.
- **When the node is at its process limit,** no instance is upgraded and none is suspended. An `instances_not_upgraded` finding (`error`) lists them. They run the new methods on their old state. An instance suspended by an earlier failure stays suspended. End some processes, flush unsaved edits of the class, and send `Counter reload`, which migrates even if the file hasn't changed; `:sync` doesn't. A class without a file is upgraded by defining it again.

Design: [ADR 0123](ADR/0123-versioned-state-migration.md).
