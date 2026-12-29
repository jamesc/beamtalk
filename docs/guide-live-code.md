# Changing Running Code

Part of the [language guide](beamtalk-language-features.md): loading, live patching, saving edits, re-checking and shape versions.

**On this page:** [Loading Code into the Workspace](#loading-code-into-the-workspace) · [Live Patching](#live-patching)

## Loading Code into the Workspace

Beamtalk source files are loaded into the live workspace via the `Workspace` class-side facade (there is no `:load` REPL command). Loaded classes are immediately available — existing actors pick up new code on next dispatch.

<!-- btskip: reads files that a checkout does not have -->
```beamtalk
// Load one file (works from compiled code and MCP too)
Workspace load: "examples/counter.bt"
// => #(Counter)

// Recompile every changed file of the project (needs beamtalk.toml);
// the REPL shortcut is `:sync`
Workspace sync

// Reload a specific class from its source file
Counter reload
// => Counter  (recompiled and hot-swapped)
```

`Workspace load:` takes a single file; a directory raises an error. Use `Workspace sync` to load a whole project.

Each of them shows the warnings and hints of the files it compiles, those that `beamtalk build` shows, with the file and the line. A file that did not change is not compiled again, so its warnings are not repeated.

See [Workspace and Reflection API](guide-workspace-and-reflection.md#workspace-and-reflection-api) for the full `Workspace` facade interface.

## Live Patching

Hot code reload via message sends — no dedicated `patch` syntax needed.

```beamtalk
// Canonical Counter (already running in the workspace)
Actor subclass: Counter
  state: value = 0
  increment => self.value := self.value + 1
  getValue => self.value

// Replace a single method — existing instances pick it up immediately
Counter >> increment =>
  Logger info: "incrementing"
  self.value := self.value + 1

// Redefine the class to add state — new instances get the updated shape
Actor subclass: Counter
  state: value = 0
  state: lastModified = nil
  increment =>
    self.value := self.value + 1
    self.lastModified := DateTime now
  getValue => self.value
```

Live patching works on the **class side** too (ADR 0084): `ClassName class >> sel
=> body` installs or replaces a class method on a registered class, and class-side
dispatch resolves the new method immediately.

```beamtalk
Object subclass: Registry
  class current => nil

// Live-edit the class method — subsequent class-side sends pick it up
Registry class >> current => "live"
Registry current        // => "live"

// Add a brand-new class-side selector
Registry class >> reset => 0
Registry reset          // => 0
```

> The `>>` live-edit path recompiles the class's recorded source, so it applies
> to classes defined in source (inline `Object subclass:` or files loaded with `Workspace load:`).
> Purely-programmatic `ClassBuilder` classes have no recorded source; supply their
> class methods up front via `classMethods:` / `addClassMethod:body:` instead.

**Typed sends and reload.** A send whose receiver has a static type naming a
`Value` or `Object` class, sealed or open (`p :: Point`, or `self` inside
`Point`'s own methods), compiles to a guarded direct call: when the receiver's
class tag is exactly `Point` it calls `Point`'s compiled module, and any other
receiver (a subclass instance, or a value the annotation lied about) takes the
ordinary dynamic send. A built-in receiver with its own representation
(`n :: Integer`, `xs :: List`, `d :: Dictionary`, and likewise `Float`,
`Symbol`, `True`, `False`, `UndefinedObject`, `Block`, `Tuple`, `Reference`,
`Port`) compiles to a direct call guarded by the same representation test the
dynamic send routes on (`is_integer`, `is_list`, a map with no class tag, …).
`String` and `Pid` receivers do the same for every selector except the few the
dynamic send answers outside their module, which stay dynamic: the byte-level
selectors `String` shares with `Binary` (`byteAt:`, `asHex`, …). The exact list is the
`special_selectors` of the `String` row in the routing fixture
(`tagged_map_routing_conformance.json`), which the runtime conformance tests
check against `beamtalk_primitive`. A method added to
`String` never moves any other selector: it is looked up inside `String`'s
module, so a typed call site sees it at once. `Binary`, `Boolean`,
`Bitstring` and `Character` receivers, abstract classes, `Object`, `Value`,
actors, and the supervisor and exception families always send
dynamically. The result is always what a dynamic send answers
([ADR 0025](ADR/0025-gradual-typing-and-protocols.md) amendment). Live patches
(`Point >> sel => …`), `removeSelector:` and a reload into the same
module all reach typed call sites at once, because they act inside that
module. Two development-time operations do not until the calling code is
recompiled, because the call site names the module the compiler saw:

- redefining the class in the REPL so that it lands in a *different* module:
  stale typed call sites keep reaching the old module;
- `removeFromSystem`: a stale typed call site raises a raw `undef` error
  instead of `does_not_understand`;
- redefining the class under a different superclass that changes how it is
  dispatched (for example, into the `Exception` family): stale typed call
  sites keep calling the class module's `dispatch/3` directly.

Built-in receivers have no such caveat: a stdlib class can be neither removed
nor redefined into another module, and a live patch of it acts inside its
module's `dispatch/3`.

### Saving live edits back to disk — `compile:source:`, ChangeLog, and `flush` (ADR 0082)

Live patches go into memory; they reach the `.bt` source file only when you
**flush**. Between the patch and the flush, every in-memory mutation is recorded
in the workspace **ChangeLog** — the pending-changes view, dirty-state tracker,
and undo store rolled into one ([ADR 0082](ADR/0082-method-level-edit-save-and-changelog.md)).

The model has three layers: in-memory class state (hot-reloaded BEAM), the
ChangeLog (per-workspace append-only log; persists across workspace restart),
and the `.bt` files on disk. Every successful live patch updates memory **and**
appends a ChangeEntry. `Workspace flush` walks pending entries and splices each
patched body back into its source file via byte-span replacement — no AST
re-print, no whole-file reformat — atomically (`<file>.tmp` + rename) with
external-edit conflict detection.

#### The patcher primitives

| Method | Intent | Logs? | Used by |
|--------|--------|-------|---------|
| `aClass >> sel => body` (parser sugar) | durable | yes | humans at the REPL |
| `aClass compile: #sel source: "body"` | durable | yes | MCP `save_method`, browser "Save", REPL editor |
| `aClass tryCompile: #sel source: "body"` | ephemeral (auto-prunes) | yes | MCP `try_method`, agent spikes |
| `Workspace newClass: source at: path` | durable, `kind: #'new-class'` | yes | MCP `save_class` and LSP `beamtalk.saveClass` (via the `save-class` op), browser "New File" |

`>>` and `compile:source:` are equivalent in effect — both install the new
method and append a durable ChangeEntry. The keyword form takes the body as a
**String value** so tools (MCP, LSP, browser editors) don't have to escape
quotes or multi-line bodies back into source. `tryCompile:source:` installs in
memory like `compile:source:` but tags the entry as ephemeral — successful
spikes are promoted by re-calling `compile:source:` with the same body. The
side follows the receiver, as with `removeSelector:`: `Counter compile: #sel
source: "..."` installs an instance-side method and `Counter class compile:
#sel source: "..."` a class-side one (the ChangeLog entry is tagged class side);
`tryCompile:source:` follows the same rule (BT-5165). Every
successful in-memory mutation logs unconditionally, including spikes and
patches against dependency classes (which are not flushable). The
audit trail is exhaustive on purpose.

A method keeps the `///` doc comment and the `@expect` above it when the new text has
none, in the running class (`:help`) and in the file. A comment in the new text replaces
the old one: write it inside the source String, or at the prompt on lines of its own
before `Counter >> increment => ...`. To delete a doc comment, edit the file.

`//` comments inside the method are saved with it: in its header, in its body and after
its last statement. A `//` comment above the header is not part of the method. The save
leaves it out and warns, unless the comment already stands there in the file.

#### Canonical patch → changes → flush round trip

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> Counter >> increment => self.value := self.value + 1
=> "Counter>>increment"             // memory patched
> Workspace changes notEmpty
=> true
> Workspace changes dirtyMethods
=> #{#Counter => Set(#increment)}   // per-class set of dirty selectors
> Workspace flush
=> _                                // FlushResult; quiet on success
> Workspace changes isEmpty
=> true                             // flushed entries drop out of the active view
```

`Workspace changes` returns a [`ChangeLog`](#changelog) object (see below).
`Workspace flush` returns a `FlushResult`, a value that answers `flushed`, `files`,
`newClasses`, `removedClasses`, `skipped` and `conflicts`. A non-empty
`conflicts` list means the listed entries remain pending and require manual
reconciliation; as a rule nothing else is written either. An edit whose file is gone
is the exception: it is listed, and the other files are written, unless the flush also
removes a class or renames something in that file. A non-empty `skipped` list names durable work that is still only
in memory, each entry with its `#reason`: `"destructive"` for a pending
destructive (Tier 2) entry — see
[Destructive flush](guide-workspace-and-reflection.md#destructive-flush--flushincludingdestructive-and-confirmdestructive-adr-0113)
below — `"made after the rename of …"` for an edit that waits for a pending rename,
`"not flushable (…)"` for an edit that has no file to go to (see
[Flushability](#flushability--what-flush-writes)), or `"new class not flushed"`
for an edit of a new class that a filter picked without the class itself.

A flush and an edit never run at the same time. An edit sent while a flush is running
waits, and the next flush writes it; a flush waits for the edits sent before it. That is
short: 200 changed methods in 50 files take about 60 ms, and each renamed class adds
about 57 ms or more, because it is compiled under its new path.

Edits made to a class from `newClass:at:` before its first flush are written with
it: the file gets the class as you last left it.

#### Targeted flush

```beamtalk
Workspace flush                                   // every durable + flushable entry
Workspace flush: Counter                          // entries targeting one class, also from before it was renamed to Counter
Workspace flush: #'new-class'                     // entries of one kind
Workspace flush: #{ #file => "src/counter.bt" }   // entries against one file
Workspace changes flushKinds: #(#agent)           // only agent-authored entries
Workspace changes flushKinds: #(#agent, #'new-class')  // both filters AND together
```

#### External-edit conflict — patch, edit on disk, flush

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> Counter >> increment => self.value := self.value + 2   // memory patched
=> "Counter>>increment"
// ... another editor (or `git pull`) modifies examples/getting-started/src/counter.bt on disk ...
> Workspace flush
=> _   // FlushResult with conflicts: #(#{#file => "examples/getting-started/src/counter.bt",
       //                                  #reason => "external_edit", ...})
       // The patch stays pending; memory is still ahead of disk.
```

When flush detects an external edit, the offending entries stay in the log and
the user picks the recovery path:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
Workspace changes clear                           // drop the pending ChangeLog entries
                                                  //   (already-installed patches stay in memory
                                                  //    until workspace restart — use `revert:` to
                                                  //    actually re-install the prior method body)
Workspace changes revert: anEntry                 // undo one change (e.g. re-install the prior body)
Workspace changes revertAll: entries              // undo several in one step, e.g. every edit an agent made
// or open the file, reconcile by hand, then:
Workspace flush                                   // retry once disk matches expectations
```

#### Ephemeral spike → promote → flush

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> Counter tryCompile: #doubled source: "doubled => self.value * 2"
=> Counter                          // memory patched, ChangeEntry logged as ephemeral
> (Counter spawn) doubled
=> 0                                // works — agent decides to keep it
> Counter compile: #doubled source: "doubled => self.value * 2"
=> Counter                          // promoted: durable ChangeEntry layered on top
> Workspace flush
=> _                                // disk gains the new method
```

The earlier ephemeral entry remains in the log for audit and is auto-pruned on
the next workspace restart.

#### Creating a brand-new class file

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> Workspace newClass: "Object subclass: Greeter\n  greet => ""hello""" at: "src/greeter.bt"
=> #(Greeter)                        // compiled and installed in memory
> Workspace flush
=> _                                // writes src/greeter.bt
```

`newClass:at:` raises a loud, specific error (no silent fallback) if `path`
already exists, lies outside the project tree, the declared class name does
not match the path basename (ADR 0040 one-class-per-file convention), or a
class of that name is already loaded.

#### Removing methods — `removeSelector:` and `removeSelector:ifAbsent:` (ADR 0112)

`removeSelector:` completes `Behaviour`'s patch/create/remove trio alongside
`compile:source:` and `newClass:at:`: it drops a method from the receiver's
own method table (instance-side) or the receiver's metaclass's method table
(class-side), then logs a durable `kind: #'remove-method'` ChangeEntry —
exactly the ChangeLog participation a patch gets, just deleting text instead
of replacing it.

<!-- btskip: syntax sketch, not a complete evaluable program -->
```beamtalk
sealed removeSelector: aSelector :: Symbol -> Behaviour
sealed removeSelector: aSelector :: Symbol ifAbsent: absentBlock :: Block(T) -> Behaviour | T
```

<!-- btskip: does not run as written: Counter does not define #ofSize: locally -->
```beamtalk
Counter removeSelector: #increment          // instance-side: touches instance_methods
Counter class removeSelector: #ofSize:      // class-side: touches class_methods
```

**Receiver side follows the existing `Counter` vs `Counter class` convention**
already used to pick a side for live `>>` definitions — there is no
boolean parameter. Both forms return the receiver (`Behaviour`) on success, so
removals chain the same way patches do: `Counter removeSelector: #a; removeSelector: #b`.

**A class object stands for its class name** (BT-6443, BT-6468, BT-6479). Every edit
(`removeSelector:`, `removeSelector:ifAbsent:`, `renameSelector:to:`,
`renameSelector:to:ifAbsent:`, `compile:source:`, `tryCompile:source:`, `renameTo:`)
acts on the class that holds the name *now*, so a class object kept across a
removal and redefinition edits the new class. When no class holds the name, the
edit raises a structured `class_not_found` naming it, never `noproc`, and the
`ifAbsent:` block does not run (it is for an absent *selector*, not an absent
class). Reads through a class object (`name`, `superclass`, `allSuperclasses`,
`subclasses`, `allSubclasses`, `methods`, `allMethods`, `localMethods`,
`includesSelector:`, `instVarNames`, `doc`, `sourceFile`, ...) answer for the class that
holds the name. A read already under way when the class is removed answers `[]` / `false` /
`nil` (`Counter class superclass` answers `Class`, as for a root class); a message sent after
the removal is covered below.
`shapeVersion` needs the class itself and raises `class_not_found` when none holds the name.
A class object holds its name and nothing else ([ADR 0167](ADR/0167-remove-the-per-class-process.md) §2),
so an object kept from before a reload or a removal and redefinition is `==` to a
fresh one and has the same `hash`.

A message sent through a class object after its class has been removed (one held in a
variable, or in a list from an earlier `allSubclasses`) raises `class_not_found` naming the
class, or reaches the new class once the name is defined again; `liveName` answers `nil`.

**A class object does not follow a rename** (BT-6712). After `Foo renameTo: #Bar` no class is
called `Foo`, so every message to `Foo` raises `class_not_found`, whether the code says `Foo` or
uses a class object kept from before; the error's hint says `Foo was renamed to Bar`. This holds
for reads (`name`, `methods`), edits and `new` alike, and `liveName` answers `nil`. Use `Bar`, or
the class that `renameTo:` answers. A message already on its way when the rename happens is still
answered. When a new class `Foo` is defined later, the kept object stands for that class and is
`==` to it. The kept object is never `==` to `Bar`.

A file keeps the old name until the rename is flushed. A class loaded from a file that says
`Foo subclass: Baz` after the rename is a subclass of `Bar`, and stays one when a new class `Foo`
is defined and `Baz` is edited. The next flush writes `Bar` in the file. If the pending
renames don't do that, `Workspace changes` lists the new definition of `Baz` as an unsaved edit.

**A class's name in code is that same object** (BT-6713), a constant: using it looks nothing up. So
`Foo` where no class `Foo` exists is not an error by itself: `x := Foo`, `Foo == Foo`, `Foo hash`
and `Foo class` answer. What needs the class raises `class_not_found`: every message sent to it,
and a message that takes it as an argument and works on it, such as `x isKindOf: Foo`,
`Bar inheritsFrom: Foo`, `Beamtalk help: Foo`, `supervisor which: Foo` and `[…] on: Foo do: […]`
(checked before the block runs). Three messages also work for a class that is gone:
`SystemNavigation isRemoved: Foo` asks just that, `Logger disableDebug: Foo` turns its debug target
off, and `Workspace flush: Foo` flushes the entries it left in the ChangeLog (without any, it
raises). At the REPL prompt a name is looked up first, wherever it stands, so `Foo` alone still
raises `class_not_found` there, and so do these three messages. To flush the entries of a class that
is gone, type `:flush Foo` or `Workspace flush: #Foo`. These only report its removal as
skipped; `:flush-destructive Foo` or `Workspace flush: #Foo confirmDestructive: true` applies that
too. A rename is recorded under the new name: after `Foo renameTo: #Bar`, `:flush-destructive Bar`
applies it. `Logger disableAllDebug` turns its debug target off, with all others.

A comparison sends nothing to `Foo`: `x class == Foo` answers `false` when no class `Foo` exists,
also when `Foo` has been renamed. The compiler warns ``Unresolved class `Foo` `` about such a name.

A subclass that is defined while its superclass is being renamed becomes a subclass of the renamed class.

Because dispatch always walks the class chain live (ADR 0032 — no flattened
method-table cache), removing an overriding method instantly re-exposes
whatever the superclass defines, with no restart and no cache to invalidate:

```beamtalk
Value subclass: Base
  describe => "base"

Base subclass: Counter
  describe => "counter"

Counter new describe           // => "counter"
Counter removeSelector: #describe
Counter new describe           // => "base"  // no restart needed
```

`removeSelector:` removes a method defined on the receiving class itself,
including one added by a live `>>` patch or folded in from a same-file `>>`;
there is no separate extension layer to remove from (ADR 0152).

On the class side, `removeSelector:` also removes a runtime class-method fun
(ADR 0084), such as a `ClassBuilder` `classMethods:` fun. It checks the runtime
fun first, then the compiled class method: the order dispatch resolves them.
Removing the fun drops the selector, so the send falls through to an inherited
method or `does_not_understand`. A static send compiled while the fun was
installed takes the change on its next call. `X class includesSelector: #sel`
answers `true` while such a fun is installed (BT-4438). Erlang code cannot
install a bare fun as a class method any more (BT-6239); to add or replace a
method on a running class, send `compile:source:` through the executor.

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
Counter answer                          // => #fromBuilderFun
Counter class removeSelector: #answer
Counter answer                          // raises does_not_understand
```

**The bare form raises; `removeSelector:ifAbsent:` is the paired escape
hatch** — mirroring `Dictionary>>at:ifAbsent:` and Pharo's own
`removeSelector:`/`removeSelector:ifAbsent:` pairing. A selector that is
absent locally — never defined, already removed, or only *inherited* — raises
a structured error with kind `selector_not_found`, deliberately distinct from
`does_not_understand` (the message `removeSelector:` itself was understood
and executed; only its argument had nothing to act on):

```beamtalk
[Counter removeSelector: #bogus] on: Error do: [:e | e kind]
// => #selector_not_found

Counter removeSelector: #bogus ifAbsent: ["not found"]
// => "not found"

// #printString is inherited from Object, not local to Counter, so it still
// raises — includesSelector: distinguishes "responds to" from "defines locally".
Counter includesSelector: #printString    // => false
Counter removeSelector: #printString  // => ERROR: selector_not_found
```

`removeSelector:ifAbsent:`'s block runs only on absence and its value is
returned instead of the receiver.

> **Process semantics note.** Like every `Behaviour` tower primitive,
> `removeSelector:ifAbsent:` runs in the *caller's* process (the Class →
> Behaviour chain-walk fallthrough), and so does the `absentBlock`; see
> [Passing Blocks Through Class Methods](guide-actors.md#passing-blocks-through-class-methods).

**`removeSelector:` needs the class's recorded source.** On a stdlib class (or
any class with no recorded source) it raises `runtime_error` ("Class source not
available …") and removes nothing, like `compile:source:` on a stdlib class
(see [Flushability](#flushability--what-flush-writes) below):

```beamtalk
[Integer removeSelector: #printString] on: Error do: [:e | e kind]
// => #runtime_error
Integer includesSelector: #printString   // => true
```

See [ADR 0112](ADR/0112-method-level-removal-language-primitive.md) for the
full design, including dangling-sender risk,
and the `side` field's role in the ChangeLog schema.

#### `autoflush`

For users who want write-through editor semantics, flip a single workspace
setting:

```beamtalk
Workspace autoflush       // => false  // default
Workspace autoflush: true // => true  // every successful durable patch flushes immediately
```

Autoflush persists across workspace restarts. It is **best-effort**, not
transactional — a flush failure under autoflush (external-edit conflict, write
write error) leaves memory ahead of disk and the entry pending in the log. The BEAM
module install is not rolled back because live actors may hold references to
the new closures. The failure is only logged (`Autoflush reported conflicts —
pending entries remain in the log`); the patch call itself still succeeds.

Ephemeral patches via `tryCompile:source:` are never autoflushed.

Autoflush waits while an edit is pending that was made on a connection without
`save` access, such as an agent's on `beamtalk-mcp --access read,change`: a flush
writes everything that is pending, so it would write that edit too. Your own edits
wait with it. Once it is saved (`Workspace flush`), undone
(`Workspace changes revert: anEntry`) or replaced by your own edit of the same
method, the next edit is written at once again, with all that waited. On such a
connection, `Workspace flush` and `Workspace autoflush: true` raise
`permission_denied`. That prevents accidents; it is no protection from code that
means to write files, since evaluated code can write them itself.

#### Changing a class definition

A definition without methods (the header and the `state:` or `field:` lines) typed
for a class that has a source file changes that much of the class and keeps its
methods. The answer is `Counter redefined, 3 methods kept`, and it names what the new
definition leaves out, such as `internal` or the default value of a field. Expressions
may follow the definition in the same text; the answer then comes as a warning. A text
with an expression before a definition is an error, and nothing of it runs. So is one
without a class definition that has an expression after a protocol or a `Foo >> bar`
method definition. The change
is logged like a method patch: `flush` writes the header and fields into the file and
nothing else, and `revert:` brings the old definition back. If the class does not
compile with the new definition, nothing changes; methods that no longer fit the new
fields give warnings.

`flush` does not write the change, and the answer warns about it, when the file
declares a field below a method, or when the definition in the file is not one the
class has had (the file was edited since it was loaded). In the second case, load the
file and repeat the change.

A text that also defines methods, and any definition of a class without a source
file, replace the whole class.

#### Flushability — what `flush` writes

A class is **flushable** iff its `sourceFile` is non-nil **and** lies inside the
current project's source tree. `Workspace flush` writes only entries where
`intent = durable AND flushable = true`. Other entries are reported: under
`#conflicts` for external-edit / target-exists errors, or, for a durable edit
that cannot be written, under `#skipped` with the reason in brackets
(`"not flushable (dynamic)"`):

- **Stdlib classes** (`Integer`, `String`, ...) — read-only in the workspace.
  `compile:source:`, `tryCompile:source:` and `>>` on a stdlib class raise
  ("built-in methods are read-only in the workspace"); nothing is installed or
  logged.
- **Dependency classes** — `sourceFile` outside the project tree. Same shape.
  Flush never writes into the dependency cache (reproducible-build guarantee).
- **Dynamic classes** ([ADR 0038](ADR/0038-subclass-classbuilder-protocol.md)
  `ClassBuilder`) — `sourceFile = nil`. Same shape.

#### ChangeLog

`Workspace changes` returns a `ChangeLog` object (analogous to Pharo's
`Smalltalk changes`). All pending-state queries live on this object, not on the
`Workspace` facade itself.

| Method | Returns | Description |
|--------|---------|-------------|
| `size` | `Integer` | Active (live, re-appliable) entries |
| `isEmpty` / `notEmpty` | `Boolean` | "Is anything dirty?" is `Workspace changes notEmpty` |
| `do: block` | `Nil` | Iterate active entries |
| `select: block` | `List` | Filter **all** entries (reaches orphans, prior-epoch, and shadowed entries too) |
| `dirtyMethods` | `Dictionary` | `#{Class => Set(selectors)}` for the active set |
| `revert: anEntry` | class, or `nil` for a new class | Undo the most recent active change to that entry's method or class: re-install the prior body (itself a durable patch), remove what was added, or restore what was removed, renamed or redefined. Undoing a `tryCompile:source:` throws the trial away: a saved edit under it that is not flushed yet comes back and stays pending |
| `clear` | `ChangeLog` | Discard every pending entry without writing to disk (memory keeps the patches until restart) |
| `flushKinds: kinds` | `FlushResult` | Flush only entries matching a Set of `#instance` / `#class` / `#'new-class'` / `#'remove-method'` / `#'remove-class'` / `#'rename-class'` / `#'rename-method'` / `#'class-def'` / `#human` / `#agent` symbols (both dimensions AND together) |
| `allEntries` | `List(ChangeEntry)` | Every logged entry, including prior-epoch, orphan, shadowed, and clean entries |
| `activeEntries` | `List(ChangeEntry)` | The default view: current-epoch, non-orphaned entries, collapsed to the latest entry per `(class, selector)` and filtered to those still differing from disk — one row per method that has a net change |

Each `ChangeEntry` carries the patch's body, prior body, byte span, class,
selector, intent (`durable` / `ephemeral`), flushable flag, `authorKind`
(`#human` / `#agent`), source-file reference, and `turn`: the id of the question
to the IDE's agent that the patch was made for, or `nil`. `loggedAt` is when it was logged. Bodies are stored as plain
`.bt` files under `<workspace>/changes/sources/`; metadata lives in
`<workspace>/changes/changes.jsonl`. `cat`, `less`, `diff`, and `beamtalk fmt` all
work on the source files directly.

Repeated patches to one method — or a patch followed by a `revert:`, which is
itself a patch (ADR 0082 "Undo") — append multiple entries for the same
`(class, selector)`. The default view keeps only the latest (the one
`Workspace flush` would apply) and marks the rest *shadowed*; `e isShadowed`
identifies them, and `select:` still reaches them for audit.

The latest entry is also compared against the current on-disk body: if it
matches (the method was reverted back to its on-disk state) the entry is *clean*
(`e isClean`) and drops out of the default view — there is no net change to
flush. Each entry that *does* differ carries `e diff`, the net on-disk→in-memory
unified diff (lines prefixed `  ` / `- ` / `+ `). So `Workspace changes` answers
"what differs from disk", not "everything I touched this session"; the audit
trail of every entry stays in `allEntries` / `select:`.

An edit of a class whose file is outside the project, such as a dependency's, has no
file to be written to. Loading that file replaces the edit, so it drops out of
`Workspace changes` too, and the load says which edits it replaced. They stay in
`allEntries`. An edit that a flush can still write to a file of the project is kept, and
so is a rename.

Loading a file of the project also retires the edits of its classes that have nothing left
to write: one that was undone, and one that the file has already. They don't come back as
unsaved changes when the file changes later. If you added a method live and the file has got
a method of that name since, a flush reports an external edit when the two texts differ, and
has nothing to write when they are the same.

The ChangeLog persists across workspace restart. On restart, the workspace
assigns a fresh `epoch` and excludes prior-epoch entries from the active view
(their memory state is gone). The underlying audit log keeps them; reach them
via `Workspace changes select: [:e | e isOrphan]`.

#### REPL and tooling shortcuts

Every operation above is reachable via the REPL meta-commands, MCP tools, LSP
`executeCommand` handlers, and browser actions. These are all thin front-ends
over the Beamtalk language — see [REPL shortcuts](guide-workspace-and-reflection.md#repl-shortcuts--commands-are-thin-wrappers)
below and the [Tooling guide](beamtalk-tooling.md#changelog-and-flush-adr-0082)
for the surface tables.

### Live Re-Checking on Reload (ADR 0105)

A live edit doesn't just change the class being patched — it can invalidate
every existing caller in the image. Every save above (`>>`, class-body
redefinition, `Workspace load:`) triggers an **incremental re-check of known
dependents**: the compiler re-checks the callers `beamtalk_xref` (ADR 0087)
already knows about, using the same type checker that runs at compile time,
and publishes what it finds as live diagnostics — no rebuild, no manual
"find senders" required.

<!-- btskip: reads files that a checkout does not have -->
```beamtalk
Workspace load: "counter.bt"
counter := Counter spawn
counter getCount + 1          // => 1

// ... change `getCount -> Integer` to `getCount -> String`, save
// (a plain `Counter >> getCount -> String => ...` live patch) ...

⚠ reload check: Counter>>getCount signature changed;
   2 callers re-checked, 1 stale
   Dashboard>>refresh (line 14): `+` expects a number, `getCount` now returns String
```

Only genuinely-affected callers surface. If `StatsView>>render` also calls
`getCount` but only stringifies the result, it re-checks *clean* against the
new signature and stays silent — the header's "2 re-checked, 1 stale" is its
only trace.

A **removed** selector is a `does_not_understand` waiting to happen, reported
at `Hint` severity (ADR 0100 Rule 1 — a single closed-complete receiver):

```text
ℹ reload check: Counter>>reset was removed; 1 caller re-checked, 1 stale
   AdminPanel>>onClick (line 9): Counter does not understand 'reset'
   (Hint severity per ADR 0100 Rule 1 — single closed receiver)
```

A `state:`/`field:` slot added, removed, or retyped re-checks `spawnWith:`
and `new:` call sites and the changed slots' generated accessors the same way, under a
`shape_change` classification.

**Advisory, never blocking.** The reload already happened — a finding informs,
it never vetoes. Findings are workspace-session state (LSP diagnostics,
REPL/workspace-UI notices), never persisted, and never fail a build; they
disappear on workspace restart. **Clearing is by replacement**: every
re-check of a caller replaces *all* of its findings attributed to that
changed class with the fresh result — clean or different — so back-to-back
reloads of the same method never leave a stale finding sitting alongside a
current one (supersession), and a later reload that fixes the callee clears
the caller's finding with no edit to the caller at all.

Two related, on-demand operations round out the surface:

- **Pre-save advisory** — `aClass precheckCompile: #selector source: "..."`
  compiles a *pending* edit and reports would-be-stale dependents without
  installing it, so an editor can warn before you save. Never touches the
  live image, the ChangeLog, or the findings store.
- **`Workspace recheckImage`** (also `:recheck image`) — the "complete but
  unbounded" whole-image sweep kept out of the automatic per-reload trigger:
  re-checks every live class the workspace has a recorded source for and
  returns a `checked`/`stale`/`findings` report, on demand.

<!-- btskip: example output is illustrative and differs from a live run (e.g. `a Dictionary shaped like the r` vs `#{#capNote => #undefined, #che`) -->
```beamtalk
(Counter precheckCompile: #getCount source: "getCount -> String => self.value printString")
// => a Dictionary shaped like the reload_check report — findings without installing

Workspace recheckImage
// => _  (checked/stale summary across the whole live image)
```

The dependent lookup is keyed by selector *and* the receiver's inferred type
(ADR 0115): a candidate sender is dropped before it is ever re-checked when
its recorded receiver type could not dispatch to the changed class — an
unrelated class hierarchy, a protocol the changed class does not conform to,
or the wrong side (a `Counter class` receiver is a dependent of a change to
`Counter`'s class-side methods, never its instance-side ones).

Narrowing is permissive by construction: a send the compiler could not type
(`dynamic`), a send indexed by the runtime live-patch path (which has no
type-checker access and records `dynamic` unconditionally), a row compiled
before ADR 0115, and a receiver type that resolves to no loaded class or
protocol are all kept as candidates. Those still re-check and let
the checker's own type inference decide relevance — a `size` sender on an
unrelated class simply re-checks clean. Fan-out is capped per reload (with a
"N more not checked" note), now as a backstop over the narrowed pool rather
than over every syntactic sender of the selector; one level of fan-out only,
not transitive; and proxy-routed calls (ADR 0104 §4 forwarding) are invisible
to xref, so a proxy-wrapped caller can go unflagged — see
[ADR 0105](ADR/0105-live-image-recheck-on-reload.md) and
[ADR 0115](ADR/0115-xref-receiver-type-key.md) for the full mechanism,
severity rules, and accepted gaps.

### Shape Versioning (ADR 0123)

Reload's structural fallback (add a defaulted field, drop a removed one,
matching by name) handles additive changes for free — it always has. What it
cannot express is a **rename**, a **retype**, or a field **derived** from
others: dropping one field and adding another loses data instead of
transforming it. `shapeVersion:` and `migrateFromVN:` are the two additions
that let a class author say, in ordinary Beamtalk, how a live instance's
state gets from one shape to the next — the same problem hot reload,
persistence, and cross-node distribution all share, solved once.

#### `shapeVersion:` — declaring a version

A class declares its shape version with a **class-header clause**, on its
own line before any `state:`/`field:` lines — the same position
`handleScope:` occupies:

```beamtalk
Actor subclass: Cart
  shapeVersion: 2
  state: items :: List = #()
  state: total :: Integer = 0
```

- The argument is a **positive integer literal** — the compiler must read it
  without evaluating code.
- **Absent means `shapeVersion: 1`.** Every class that predates this feature
  is implicitly at version 1; nothing in an existing corpus needs to change.
- At most one `shapeVersion:` per class, and it is **not inherited**:
  versions and migration chains are per **concrete** class, over the
  flattened (inherited-fields-included) field set — because that is what an
  instance's actual state map holds. A subclass's chain is only the
  `migrateFromVN:` methods *it* defines; to reuse an ancestor's step, call it
  explicitly (`Base migrateFromV1: old`).
- `Cart shapeVersion` reads it back (`Behaviour >> shapeVersion`, sealed,
  defaults to `1` when undeclared):

```beamtalk
Cart shapeVersion
// => 2

Counter shapeVersion    // no shapeVersion: clause declared
// => 1
```

- `native:` classes cannot declare `shapeVersion:` (or `migrateFromVN:`) at
  all — they compile to a facade with no generated `init/1`/`code_change/3`
  to carry a version (ADR 0056); the compiler rejects it.

#### `class migrateFromVN:` — one method per step

A migration from shape *N* to shape *N+1* is a **class-side method**,
`migrateFromVN:`, taking the old fields as a `Dictionary` and returning the
new fields as a `Dictionary`:

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
Actor subclass: Cart
  shapeVersion: 2
  state: items :: List = #()
  state: total :: Integer = 0

  /// v1 had only `items`; v2 caches their sum.
  class migrateFromV1: old :: Dictionary(Symbol, Dynamic) -> Dictionary =>
    old at: #total put: (old at: #items) sum
```

A rename the structural fallback cannot express (it would drop `owner` and
default `ownerName` instead of carrying the value across):

```beamtalk
Actor subclass: Account
  shapeVersion: 3
  state: balance :: Integer = 0
  state: ownerName :: String = ""

  class migrateFromV2: old :: Dictionary -> Dictionary =>
    (old at: #ownerName put: (old at: #owner)) removeKey: #owner
```

A `Value`, retyping a field (integer cents → float amount) and adding one:

```beamtalk
Value subclass: Money
  shapeVersion: 2
  field: amount :: Float = 0.0
  field: currency :: Symbol = #USD

  class migrateFromV1: old :: Dictionary(Symbol, Dynamic) -> Dictionary =>
    (old at: #amount put: (old at: #cents) / 100.0) removeKey: #cents
```

Rules, all checked statically:

- Recognised only on the **class side**, with exactly one parameter; `N`
  must be a positive integer.
- A method with `N ≥ shapeVersion` is a **warning** — unreachable, since the
  chain never runs a step at or past the current version:

  ```beamtalk
  Actor subclass: Cart
    shapeVersion: 2
    class migrateFromV7: old => old
  // ⚠️ warning: `migrateFromV7:` is unreachable — Cart's shapeVersion is 2
  ```

- **Gaps are fine.** A missing step is a no-op on the dictionary — the
  structural fallback runs once, after the *whole* chain, against the final
  declared shape. Consequently a hook sees the **raw** dictionary left by the
  hooks before it, and a key introduced at an earlier un-hooked step may be
  absent: guard with `at:ifAbsent:` / `includesKey:` when reading such a key.
- **No class-side state.** A class has no state of its own (ADR 0153), so a
  migration has no class variable to read. Use a class method for a
  constant (`self taxRate`).

- The return type, when annotated, must be `Dictionary`.
- A declaration error is likewise static:

  <!-- btskip: syntax sketch, not a complete evaluable program -->
  ```beamtalk
  Actor subclass: Cart
    shapeVersion: "two"
  // ⛔ error: Expected a positive integer literal after 'shapeVersion:'

  Actor subclass: Cart
    shapeVersion: 2
    shapeVersion: 3
  // ⛔ error: duplicate shapeVersion: declaration (already 2)
  ```

**Ordinary sends are allowed inside a hook, so a migration is not pure** — it
just needs no process context (no live instance), which is
what makes it callable standalone at the REPL, before any instance depends
on it:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
Cart migrateFromV1: #{#items => #(3, 4)}
// => #{#items => #(3, 4), #total => 7}

Cart migrateShape: #{#items => #(3, 4)} from: 1     // whole chain + reconcile
// => #{#items => #(3, 4), #total => 7}
```

`migrateShape:from:` (sealed, `Behaviour >> migrateShape:from:`) runs the
**full** chain from a given version to the class's current `shapeVersion`,
then reconciles against the declared fields — the identical operation a
reload performs, exposed for standalone testing. It is idempotent at the
current version (`migrateShape:from:` with `aVersion = shapeVersion` runs
reconcile only, unchanged):

<!-- btskip: example output is illustrative and differs from a live run (e.g. `#{#items => #(3, 4), #total =>` vs `#{}`) -->
```beamtalk
Cart migrateShape: #{#items => #(3, 4), #total => 7} from: 2
// => #{#items => #(3, 4), #total => 7}     // already current — unchanged
```

#### Chain and reconcile semantics

For a reload (or any `migrateShape:from:` call) from version `V` to the
class's current `T`:

1. For each `K` in `V, V+1, …, T-1`: if a `migrateFromVK:` exists, apply it
   to the running dictionary; otherwise that step is a no-op.
2. **Reconcile** against the declared field list (the flattened one,
   inherited fields included). A declared field present in the dictionary is
   kept, whether or not it is `late` (see [`late` Slots](guide-types.md#late-slots-adr-0124));
   absent gets its declared default; absent with no default is `nil` on an
   untyped class and a **failure** on a `typed` one (a migration may not
   leave a typed slot unset, same rule ADR 0078 enforces after
   `initialize`) — **except** a declared-but-absent `late` field (ADR 0124
   §8), which is never defaulted or failed: it simply **stays absent** from
   the reconciled dictionary, on both a `typed` and an untyped class (`late`
   slots declare no default in the first place, so this check runs before
   the has-default/typed-no-default rules above, not as a fallback from
   them). An undeclared key is dropped with a warning.
3. Downgrading (`T < V`) runs reconcile only — `migrateToVN:` downgrade
   hooks are reserved, not defined.

Changing a slot between eager and `late` (or back) is a **shape change** —
it changes what an absent key means to the reconcile step above — and bumps
`shapeVersion:` the same way adding, removing, or retyping a slot does; the
reload-time tooling findings ([ADR 0123](ADR/0123-versioned-state-migration.md)
§4) flag a flip that lands without a version bump the same way they flag a
dropped or retyped field.

Every live actor's state map carries one internal key,
`'__shape_version__'`, written by `init/1` (absent means `1`) and updated to
the class's current version on a successful migration — never visible
through `fieldNames`, `printString`, the Inspector, or any other
reflection surface, exactly like every other internal key.

#### Suspend on failure, not resume-on-old-state or kill

If a `migrateFromVN:` hook raises, the actor is **left suspended** — not
resumed with its old-shaped state under the new code (which is what the
structural-only fallback used to do), and not killed:

<!-- btskip: does not run as written: Cart has no source file; stdlib classes cannot be reloaded -->
```beamtalk
Cart reload
// => Cart
```

The reload reports an `instances_suspended` finding with `error` severity (the suspended pids are in its `pids`):

```text
1 instance(s) of Cart suspended: Cart class >> migrateFromV1: raised Dictionary does not understand 'item' — fix the hook and reload again, or stop them via Node current actors
```

The suspended instance's state is intact and inspectable — but not through
an ordinary message send: `anActor inspect` (see
[Navigable Inspector](guide-generics-protocols-traits.md#navigable-inspector-adr-0095)) is itself a send, so
it lands in the actor's mailbox like any other and cannot be answered while
suspended. `sys:get_state`/`sys:get_status` are OTP **debug** messages, not
`gen_server` calls — they bypass the mailbox entirely, which is what makes a
suspended actor's state genuinely readable (via the Erlang FFI gateway, or
external tools — `observer`, `recon`). Fixing the hook and reloading again
**re-suspends idempotently** and, on success, resumes the actor at the new
shape:

<!-- btskip: does not run as written: Cart has no source file; stdlib classes cannot be reloaded -->
```beamtalk
Cart reload            // migrateFromV1: still raises
// => Cart
Erlang maps get: #items from: (Erlang sys get_state: cart pid)
// => #(3, 4)     // state survives, still v1-shaped — an ordinary send to
                   // `cart` would time out instead; `sys:get_state` bypasses
                   // the mailbox

// ... fix the hook, save ...

Cart reload             // migrateFromV1: now succeeds
// => Cart
cart getTotal            // now answers on the new shape
// => 7
```

A synchronous caller of the suspended actor waits out its timeout until the
author fixes the hook (or kills the instance) — the actor never silently
continues on a wrong-shaped map, and nothing is lost in the meantime. The
error is a `#timeout` like any other, and its hint says why there is no answer:

```text
Cart <0.412.0> is suspended because its migration failed during a reload: Cart class >> migrateFromV1: raised Dictionary does not understand 'item'. Fix it and reload Cart, or end the actor with 'kill'
```

Instances also stay suspended when their class is redefined as one that is no
actor, such as a `Value`, or when a superclass is: there is no code that could run
them. They go on when the class is an actor again. The reply to the redefinition
says how many there are, and the hint of the `#timeout` gives this reason.

A registered actor is shown by its name. What the hook raised can quote field
values, so for a class with `secretState` the hint and the finding name the hook
only, and the error log names the class, the hook and the kind of error. Finding the reason adds at most 0.2 seconds to a call that has already timed
out. If the actor is on a node that can't be asked, or that runs an older version,
the caller gets the general timeout error. A cast (`!`) has no waiting caller, so
it is not told: the message stays in the actor's mailbox until the actor is
upgraded.

#### Busy actors

A reload upgrades all live instances of the class and its subclasses in
parallel (at most 50 migrations at once) and waits at most 5 seconds for all of
them together. An actor still in one of its methods by then does not hold the
reload up. The reload reports it in an `instances_busy` finding with `warning`
severity: `migrated` is the number upgraded, `pids` are the ones still busy.

```text
2 instance(s) of Cart too busy to upgrade during the reload (98 upgraded) — each is upgraded as soon as it is free
```

Such an actor finishes its method on the old code and is then upgraded, before
it handles any message that arrived after the reload asked for the upgrade.
Messages that were already waiting in its mailbox come first: an Erlang process
takes them in order, and the request cannot jump the queue. They run the **new**
methods on the **old** state, so a method that reads a field added by the reload
can fail for them. If that matters, reload while the actor has no backlog.

An actor may wait for a message that it sent itself with `(self after: ms) look`, for
the end of another actor with `self watch: job then: #ended:reason:`, or for an answer with
`(self ask: agent then: #answered:) run: prompt` (ADR 0172). If the
reload removes that method from the class, the message will only be
logged as an error when it comes. The reload says so at once, in an `instances_waiting`
finding with `warning` severity that names the selectors; `pids` are the actors that wait.
The answer of the reload shows it as a warning too, so you see it in the REPL.

If the node is at its process limit, a reload may not be able to start the processes
that upgrade the instances. It then upgrades none of them, suspends none, and reports
them in an `instances_not_upgraded` finding with `error` severity. They keep answering,
with the new methods on their **old** state, so a method that reads a field added by the
reload can fail. An instance that an earlier failed migration suspended stays suspended.
To upgrade them, end some processes and send `Counter reload`: it runs the migration even
though the file has not changed. `:sync` does not, because it skips unchanged files.
`reload` loads the file's version, so flush unsaved edits of the class first
(`Workspace flush`). A class without a file is upgraded by defining it again.

The migration methods of these instances run at the same time, while the other
instances are suspended. A `migrateFromVN:` method must therefore not send a
message to another instance that is being upgraded and wait for its answer. Two
that wait for each other both fail, and both instances stay suspended. With more
than 50 instances a one-way wait can fail too, because the instance asked may
still be waiting for its turn. The error names this rule.

See
[ADR 0123](ADR/0123-versioned-state-migration.md) for the full design,
including the runtime-only versioned envelope (`pack/1`/`unpack/1`) that the
persistence and distribution ADRs will consume — not yet exposed as a
Beamtalk-callable method — and the reload-time tooling findings (§4).
