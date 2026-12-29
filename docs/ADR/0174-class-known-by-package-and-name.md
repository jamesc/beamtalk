# ADR 0174: A Class Is Known by Its Package and Its Name

## Status
Proposed (2026-12-29), BT-7389. Nothing is built.

If accepted, it amends [ADR 0070](0070-package-namespaces-and-dependencies.md): §3 (a project can allow a name that two packages define), §4 (completed for annotations and patterns) and §6 (an ambiguous name at the prompt). The rest of ADR 0070 stays, among them that a dependency's classes need no import. [ADR 0071](0071-class-visibility-internal-modifier.md) (`internal`) keeps its meaning.

What was tried and measured is in the [evidence](0174-class-known-by-package-and-name-evidence.md). An example marked *(today)* or *(trial)* was run; one marked *(proposed)* was not, because the part that would run it does not exist.

## Context

### The problem

A running system has one class per name. `liquid` (templates) and `ofs` each have a class `Scope`, so a project can't use both *(today)*:

```text
× Class 'Scope' is defined by more than one package in the dependency graph:
│   'liquid' (liquid@Scope, declared in liquid/src/liquid/scope.bt);
│   'ofs' (ofs@Scope, declared in ofs/src/resolved/scope.bt)
│   help: … Remove one of the dependencies ('liquid' or 'ofs'),
│   or ask the package author to rename the class.
```

The project need not name either class. The message offers two ways out: drop a package, or wait for an author.

There is a third, which it doesn't mention. The user copies one package, gives the class another name in the copy, and points `[overrides]` at it *(today; tried with the real packages)*:

```toml
[overrides]
liquid = { path = "../liquid_mine" }   # Scope is LiquidScope in here
```

That works at once and for any class. Its cost: the copy no longer gets updates by itself, every new version has to be merged by hand, and it counts only in the project being built, so a library can't do it for its users.

A name also isn't safe to choose for the author of a package: no one can know which names other packages use.

### Where the rule comes from

The compiler is not the reason. ADR 0070 has `package@Class`, and the BEAM module already carries the package: `bt@liquid@liquid@scope`, `bt@ofs@resolved@scope`. The reason is that everything else in a running system knows a class by its short name: the registry, the superclass link, the tag in each value, actor references, protocols, stored shapes, the ChangeLog, the tools. If two modules register `Scope`, the last one wins.

The compiler does the same inside: its class hierarchy is a map from short name to class, and types carry no package. Six bugs came from it. A dependency's class silently replaced the project's (BT-5786), two dependencies clashed unseen (BT-5800), `json@Ctr` answered with another package's class (BT-7121), a new class under an old name replaced a renamed one's code (BT-7106), a direct call went to the wrong class (BT-4271), and compiling a dependency merged two classes of one name (BT-4375). All are fixed, each at its own place, so they show where the short name hurts, not that something is broken now.

### How much it matters today

Our nine packages have 703 classes in `src/`:

- **Three class names are used twice**: `Scope` (`liquid`, `ofs`), `DirectoryLock` and `LoadedCode` (`exdura`, `willow`), and one type alias, `RunEnd`. Only `Scope` stands in anybody's way now: `willow` uses `ofs` and would like `liquid`.
- **No class is `internal`.** Four methods are.
- 59 classes begin with the name of their package or product (`HTTPClient`, `H2Settings`, `ExduraClient`). Some would do so anyway.

So the need is real but small so far. All nine packages are ours, and one group of people chose the names. That won't hold once others publish packages.

### What a solution has to keep

Two rules of the owner:

1. **Hot loading always works**, in a workspace and in a release: a class is replaced, its running actors keep their state and stay its instances.
2. **Messages between actors are the basis**: a send must not cost more or go through something new.

And classes stay public by default, as befits a language like Smalltalk. Our own packages will mark their helper classes `internal` (BT-7390, begun in `liquid`); that is separate work.

This ADR adds an aim of its own: **a user can settle a clash alone, without waiting for a package's author.** It has a price, since it rules out everything that relies on authors choosing better names or marking more classes `internal`. Whether it is worth that is question 1 at the end.

## Decision

**A project can say that a package's classes are known by their full names.** One line in its `beamtalk.toml` settles a clash *(proposed)*:

```toml
[dependencies]
ofs = "0.4.0"
liquid = "0.2.0"

[names]
full = ["liquid"]
```

Every class of `liquid` is then `liquid@Scope`, `liquid@Template` and so on in the running system. All other packages stay as they are. Whether full names should become the rule for every package is left open: [see below](#full-names-for-every-package-later).

```beamtalk
// Without the line this doesn't build (today), although no Scope is named. With it, it does:
Object subclass: Page
  class render: text :: String with: data :: Dictionary =>
    (Liquid parse: text) unwrap render: data
  class countStages: s :: ofs@Scope -> Integer => s allStages size
```

This was run with the real `liquid`, `ofs` and `yaml`: `liquid` with full names, the other two unchanged *(trial; it can't resolve names, so the file said `liquid@Liquid` and plain `Scope`)*.

### 1. The full name is the identity

For a package in `full`, the running system knows each class, protocol and type alias by one symbol, `package@Name`. (Only classes were tried, not protocols and aliases.) It is one atom at every place where the short name is one, so a send looks up nothing new. In the trial only the compiler changed, by about 25 lines; the runtime took the longer names as they are:

```text
> Liquid who
"liquid scope"
> a := Ofs start
Actor(Scope, 0.927.0)
> Liquid isMine: a
false
```

The line covers a whole package, not one class, and nothing else changes a class's identity:

- **Not `internal`.** If `internal` alone gave a class a full name, adding the word would change its identity. Tried: an actor was running, its class changed its name in this way, and `:sync` followed. The actor kept its state, but `isKindOf:` its own class was then `false`.
- **Not a clash by itself.** Then adding a dependency would rename classes of running actors.

### 2. Put the line on the package you add

If a new package brings the clash and gets the full names, **no class that exists changes its identity**: no actor, no stored value and no other node knows the new classes yet. Tried in a workspace with a running actor of `ofs`'s `Scope` at count 1. `liquid` was added to `beamtalk.toml`, then `:sync`:

```text
> :sync
Reloaded 0 of 1 files (1 unchanged); dependencies reloaded: liquid
> a increment
2
> Ofs isMine: a
true
```

**Two kinds of clash are not so easy**, because every package in them is already in use: an update of one brings a name that another has, or the project adds a class of its own that a dependency has. In the second case the project can choose another name. In the first, a package in use has to be renamed as a whole, or the update has to wait. Values with the old tag `Scope`, in an actor's state or on disk, would then be taken for the *other* `Scope`. So:

- `:sync` refuses a change of `[names]` for a package that is loaded, and says that the workspace has to be restarted.
- `beamtalk release --upgrade-from` is an error if a short name of the old release belongs to another package in the new one. Otherwise it reports the rename and compares the shapes by the old names. Without that the check only said "Removed classes: Scope" and no longer saw a field that had changed its type *(trial)*.
- Values that are stored, and nodes that haven't been upgraded, have to be dealt with by hand. The documentation says so.

### 3. The error says what to do

*(proposed)*

```text
× Class 'Scope' is defined by more than one package in the dependency graph:
│   'liquid' (liquid@Scope), 'ofs' (ofs@Scope)
│   help: Give one of them full names, best the one you are adding. In beamtalk.toml:
│     [names]
│     full = ["liquid"]
```

It works for any package in the graph, also one that only another package uses. Only the project being built decides, as with `[overrides]`. A library that needs both packages has the line for its own build, and each of its users has to write it too. They get this message, not a riddle.

Between a class of the project and one of a dependency it works the same way, with the dependency in `full`. For a class in `test/` the error advises another name instead: a test shouldn't change what classes are called in production. Names of the standard library stay reserved.

### 4. What a plain name means

It depends on the package whose file it is in, and never on the project's `[names]`. Otherwise a line in a project could change what the source of a library means. In a file of package `p`, plain `Scope` is the first of:

1. the `Scope` of `p` itself;
2. the public `Scope` of a package that `p` declares;
3. the public `Scope` of a package that those depend on, with today's warning;
4. the standard library's;
5. what it is today when nothing is found: a warning, and a look-up when the code runs. That also finds a class without a package, from the prompt or `ClassBuilder`.

If 2 or 3 finds two, that is an error at the use, which lists both. Whoever wants one writes `ofs@Scope`. So `liquid` and `ofs` go on writing `Scope` for their own, and a project that uses both must say which it means, wherever it names one. For `willow`, with 41 such lines, adding `liquid` means changing those lines, or a line that sets a default for one's own files, which can be added later (ADR 0070 deferred it as `[aliases]`).

After a change of what a package can see, its files are compiled anew even if they didn't change. The cache of built dependencies has to take that into account.

**`package@Class` is accepted in annotations and type patterns** too (`x :: liquid@Scope`), as ADR 0070 §4 says; today it is refused there. In files, `package@Class >> method` stays removed (ADR 0152).

**No imports per file.** ADR 0070's reasons hold, and a clash doesn't need one.

**At the prompt**, an expression is read as a file of the project. The body of a method that is patched into a class is read as a file of that class's package: in `liquid@Scope >> who => …`, plain `Template` is `liquid`'s. An ambiguous name is an error there too, instead of ADR 0070 §6's "the one loaded first".

### 5. What a class says its name is

| | For `liquid`'s `Scope` with full names |
|---|---|
| `aClass name` | `#Scope` |
| `aClass fullName` (new) | `#'liquid@Scope'` |
| `printString`, errors, logs, the prompt, lists | `liquid@Scope` |
| `Beamtalk classNamed: #'liquid@Scope'` | the class |
| `Beamtalk classNamed: #Scope` | `ofs`'s, which has the short name. If none has it, the only one with that name; if several, an error that lists them |

**`fullName` answers `package@Name` for every class of a package**, also one that isn't in `full`, and `classNamed:` accepts that. So a name stored today is still right if the package gets a line later, or if full names come for all.

**`name` stays short because the author of a package can't know whether a user gives it full names.** With full names in `name`, 10 of `exdura`'s 876 tests failed, all because they compare `e class name` with a symbol like `#WaitTimeoutError`. Such code has to work either way.

The price is that `name` is no longer unique. The standard library uses it as a key in at least six places, and they have to change first: the default id of a supervisor's child, the cache of `JsonMapping` (which would otherwise encode one class with the other's mapping, without an error), `RetryPolicy`, the order of classes, `SystemNavigation`, and the look-up of a class's package. `printString` and several error texts are built from it as well. Code that stores a class's name should store `fullName`.

### 6. Native code

Native code that builds a value by hand writes the class's name into it. `yaml` has one such line, `#{'$beamtalk_class' => 'YamlMapping', …}`. If a package with such a line gets full names, it breaks without an error: 12 of `yaml`'s 191 tests failed, and 150 of 208 in `ofs`, which only uses `yaml` *(trial)*.

Only packages in `full` are concerned. For those, the build looks at the native code of the package and of every package that can see it. It refuses a `'$beamtalk_class'` tag or pattern, or a literal `class_named(…)`, with the short name of one of its classes, and names the line. The user can then give full names to the other package instead. The check reads the source, so it misses a name that is computed.

### 7. Hot loading

Run with two loaded packages that each have a `Scope` *(trial, with full names in the sources)*:

- **Reload of one.** A running actor's class gets a new shape version, a migration and a field, then `:sync`. The actor answers with the new code, keeps its count, has the migrated field and is still an instance of its class. The other `Scope` is untouched.
- **A patch at the prompt** changes only its own class, and the ChangeLog names it in full.
- **A release** with `include-compiler = true`: the same patch over `rpc`, and the actor's state is kept.
- **One supervisor** with both as children: one crashes and is restarted, the other keeps its state.

**One thing the trial couldn't show, and it has to be built.** A live patch in a release compiles a class from its stored source, in which `Liquid` is a plain name. A release has no `beamtalk.toml` to say what that means. So the release must carry `[names]` and what each package can see in its `.app` files, and the compiler has to read it there. Without that, a patch in such a release would silently mean another class. It must be tested on a machine that doesn't have the project.

### Cost at run time

None that could be measured. Three runs each, taken in turns, in nanoseconds:

| | short names | full names |
|---|--:|--:|
| Send to a value | 106–133 | 108–112 |
| Inherited method | 106–136 | 109–112 |
| Class-side send | 493–499 | 489–503 |
| `isKindOf:` | 145–146 | 143–147 |
| Send to an actor (`call`) | 2581–2781 | 2567–2745 |

Starting `ofs` with `yaml` (73 classes) takes 2384–2488 ms with short names and 2376–2442 ms with full ones, five runs each.

### Full names for every package: later

The issue's direction goes further: the full name is the identity of *every* class, and nobody writes a line. That is the better end state. Two packages would never clash, a library wouldn't pass a line on to its users, and there would be one kind of name. This ADR doesn't decide it, because changing the names of all classes that exist is a different matter from naming new ones:

- **A cluster during an upgrade.** Old nodes send and expect short names, and their code can't be changed any more.
- **Stored data** of every system has the short names. Once two classes share one, an old value doesn't say which it meant.
- **Native code** of every package with a tag stops working at once.
- **Moving a class to another package** changes its identity. Today it doesn't, so stored data stays readable.
- **The classes of the project** get full names too. Code compiled before a class exists finds it by its short name today, also one that was just typed at the prompt.

A decision needs a trial of these: an old and a new node in both directions, a roll-back, and a way to say what a class was called before. The step here takes nothing away from it. The compiler's part, `fullName`, the tools and the native check are the same, and it shows in real projects how full names feel.

## Prior Art

**Smalltalk.** Pharo and Squeak have one flat set of names, and packages use prefixes by custom. Squeak has a [proposal for environments](https://wiki.squeak.org/squeak/6219). GNU Smalltalk has [namespaces](https://raw.githubusercontent.com/gnu-smalltalk/smalltalk/master/doc/gst.texi) (`Smalltalk.Tasks.MyTask`), and an import is written per file. GemStone resolves a name through [a list of dictionaries](https://docs.gemtalksystems.com/GemStone64/3.7.x/GS64-ProgGuide-3.7/3-Symbols.htm) where the first match wins; that is what ADR 0070 rejected as silent shadowing. [Newspeak](https://bracha.org/newspeak-modules.pdf) has no global names at all: a module is given the classes it uses. That is the cleanest answer, and a different language.

**BEAM.** One module per name. Erlang can [report clashes](https://www.erlang.org/doc/apps/kernel/code.html) (`code:clash/0`) but not solve them. Elixir says that a library [should prefix its modules](https://elixir.hexdocs.pm/code-anti-patterns.html); [`alias`](https://elixir.hexdocs.pm/alias-require-and-import.html) shortens a name in a file, and `inspect` shows `Foo` for the atom `Elixir.Foo`. Gleam refuses two packages with the same module name. None of them lets a user fix a clash. Our modules already carry the package, so we are better placed than they are.

**Others.** In Java a class is its package and its name: [`getName` gives the full one and `getSimpleName` the short one](https://docs.oracle.com/en/java/javase/21/docs/api/java.base/java/lang/Class.html). An ambiguous name is an error only where it is used. We take both ideas, but leave `name` short, since programs use it so. Rust hides [the crate in the symbol](https://doc.rust-lang.org/rustc/symbol-mangling/v0.html), so two crates never clash, and lets the user [rename a dependency in the manifest](https://doc.rust-lang.org/cargo/reference/specifying-dependencies.html). `[names]` is close to that; it takes the package's name instead of a new one. Go names the import [in each file](https://go.dev/ref/spec). Ruby had no answer for 30 years and now tries [`Ruby::Box`](https://docs.ruby-lang.org/en/4.0/language/box_md.html).

Where a user can fix a clash, the full name is the identity and the short one is bound locally. This ADR does that for the packages that a project picks.

## User Impact

**Newcomer.** Meets it only on a clash, and then the error says which line to write. After that they see `liquid@Scope` in places where the package's documentation says `Scope`.

**Smalltalk developer.** No imports and no prefixes. But a class's name is no longer enough to know it by, and `Beamtalk classNamed: #Scope` answers one of two.

**Erlang/Elixir developer.** Modules keep their names. For a package in `full`, the tag of a value and of an actor reference is `'liquid@Scope'`, which matters to code that matches on it. `observer` and supervisor children show the full name.

**Operator.** Nothing changes for a system without the line. With it, logs say which `Scope`. The line on a package already in production is a rename and has to be planned as one.

**Package author.** Need not do anything, and can't prevent it. Code that compares `class name` works either way. Code that stores a name and looks it up again should use `fullName`.

**Tool developer.** Has to accept `@` in a class name, which MCP, the language server, the CLI and VS Code refuse today, and must not take `name` for a key.

## Steelman Analysis

**Do nothing.** *Operator:* "One name, one class. I can grep for it. You want a second kind of name for one clash in 703 classes." *Smalltalk developer:* "Pharo has lived with prefixes for decades, with thousands of packages." *Language designer:* "You have a clear error and `[overrides]`. Wait until someone complains twice." This is the strongest case, and it rests on there being few packages.

**`[rename]`.** *BEAM developer:* "A compile step, and that's it. `LiquidScope` is an ordinary name: no `@` in any tool, no `fullName`, no second meaning of `name`." It costs about two thirds.

**Full names for everybody, now.** *Language designer:* "You build two kinds of identity and explain both, to avoid one hard release. All packages are yours now. In two years there will be data and native code of others." *Library author:* "With your line, my users have to repair what I depend on."

**`internal` first.** *Library author:* "Most classes that clash are nobody else's business. Hide those, and there is nothing to choose."

**Imports per file.** *Python or Java developer:* "I want to see at the top of the file where `Scope` comes from."

**Where they disagree.** The first two say that this is too much for one clash, the third that it is too little for the direction. If packages by others are far away, the first is right. If they come soon, so is the third, and this ADR is its first half.

## Alternatives Considered

### Do nothing
Prefixes by custom, and `[overrides]` with a changed copy for a clash. Free, and the error could at least mention the copy. Not chosen because keeping up a fork by hand is a poor answer to "two packages use the same word". It is the right choice if the aim (settling a clash alone) isn't worth about 15 pull requests.

### Rename a class in `beamtalk.toml`
```toml
[rename]                         # not proposed
"liquid@Scope" = "LiquidScope"
```
The compiler builds `liquid` as if its author had written `LiquidScope`. Tried by hand with a changed copy: builds and runs.

For: nothing changes in the runtime or the tools, only one class gets another name, and one line is not much for one clash.
Against: a new name to invent for each clash, which is in no documentation. `class name` answers `#LiquidScope`, so code in the package that compares it breaks. Native tags, live patches in a release, `:sync` and `--upgrade-from` need the same care as here. Beyond the compiler's part, nothing of it remains if full names come for all. 6 to 9 pull requests, against 10 to 14 here.

### Let a command keep the copy
Today's way out is a copy with another name under `[overrides]`, and its only fault is the upkeep. A command could do that: copy the package, rename the class with the existing rename, write the line, and do it again on `deps update`.

For: no change to identity, runtime or tools; works for any class. Perhaps 2 to 4 pull requests. **It is the cheapest way to let a user settle a clash alone.** Not tried: whether the rename works without a workspace, and what it does with names in native code and strings.
Against: the invented name and the copy in each project, a merge that can fail, and it doesn't lead further.

### Full names for every package at once
What this ADR first proposed. A review found that it breaks a cluster during the upgrade and live patches in releases as it was written, and that it makes old data ambiguous exactly when two classes share a name. See [above](#full-names-for-every-package-later).

### `internal` classes only, or first
The issue's first idea. It doesn't help in the case that started this:
- `ofs`'s `Scope` is part of its public API (`Factory >> scopeOf:` answers one). With `internal` the package doesn't build: E0402 *(today)*.
- `liquid`'s `Scope` is in the signature of `AstNode >> render:`. 19 of its 22 classes would have to become `internal`, and a field would lose its element type *(today; `internal field:`, BT-7391, would give it back)*.
- The author has to do it, so the user waits, or makes a copy.
- It changes identities whenever a class becomes `internal` or public (§1).

`internal` stays useful: such a class of a package with full names never makes a plain name ambiguous for others. Is it a breaking change to make a class `internal`? Yes, for those who name it, as today.

An author easily forgets it. `beamtalk publish` could list the public classes, and those that are new since the last release: a list to read, not a warning. That is useful with or without this ADR, and belongs to BT-7390.

### Full names only where there is a clash, by itself
No line to write. But adding a dependency then renames classes whose actors are running and whose values are stored, and removing it does the reverse. That breaks hot loading.

### The module as the identity
It exists and is unique. But moving a file to another directory changes it, and nobody writes `bt@liquid@liquid@scope`.

### Imports per file
They settle a name in source, not the identity in a running system, so everything here would be needed as well.

## Consequences

### Positive
- A user settles a clash with one line, without a fork and without the author.
- Adding a package this way changes the identity of no class that exists.
- A project without a clash, and every package, stays as it is. Nothing has to be migrated.
- Most of the work is also the first half of full names for all.

### Negative
- **About 15 pull requests for one clash**, in the compiler, the runtime and all tools.
- **Two kinds of identity.** The same class of the same package is `Scope` in one project and `liquid@Scope` in another: in logs, in bug reports, in stored data. Two such projects can't exchange its values.
- **The line spreads.** Each user of a library that needs two clashing packages has to write it.
- **A project that adds a package has to change its own lines** that name the class both have. An update of a dependency can make a plain name ambiguous too, and then the build stops.
- **A clash between two packages already in use has no painless answer** (§2).
- **`class name` isn't unique any more.** A handler that compares it with a symbol also accepts another package's class. A package that looks up its own class with `classNamed: "Scope"` can get the other's, and a user can't fix that.
- **What `printString` answers depends on the project.** A package that compares it can break where its author doesn't see it.
- **`full` on a package with hand-written native tags doesn't work** until its author changes it. The user can choose the other package, unless both have some.
- Some generated names have a limit of 255 characters, with an existing way out for longer ones.

### Neutral
- A new class in the standard library can still clash with a package's.
- Classes made with `ClassBuilder` or loaded without a package keep their short names, and clash as today.

## Implementation

Counts come from reading the code and are rough.

**Step 0: useful whatever is decided** (3 small PRs)
- `package@Class` in annotations and type patterns.
- The clash error mentions `[overrides]` with a changed copy.
- One function that finds a class for a text, for `classNamed:`, `:help` and the tools. One of them drops the package today.

**Step 1: the compiler knows which class is meant** (L, 3–4 PRs). One pass after parsing applies §4 and gives each class name of a package in `full` its full name, for the build, the language server and the compiler in a workspace alike. With an empty `full` nothing changes. *Tests: `ci:core-diff` without a difference; the rules of §4 over generated package graphs; a package's source means the same whatever the project's `[names]` says.*

> **Exit.** `[rename]` could be built on this step instead, in 3 to 5 PRs.

**Step 2: names in the runtime** (M, 2–3 PRs). `name`, `fullName`, `classNamed:` and `class_named/1` as in §5, the places in the standard library, each one looked at, and the code that takes one text for both a class and its source (patches, ChangeLog). *Tests: two children of one supervisor and two JSON mappings, with one short name.*

**Step 3: tools** (M, 2–3 PRs). MCP, language server, CLI, VS Code and IDE accept a name with `@` and send `fullName`; `beamtalk doc` and BUnit as far as they key by name.

**Step 4: `[names]`** (L, 3–4 PRs), in one release and only after steps 1 to 3. The table, in the stamp by which a built dependency is judged fresh, for every package that can see one in `full`. The changed check for clashes on all surfaces (`docs/development/surface-parity.md`), the class names in `beamtalk.toml` itself (`[application] supervisor`), the native check, the refusal in `:sync`, `--upgrade-from` and `shapes.json` (class names and field types), and the names a release carries for live patches. *Tests: everything this ADR marks as trial, as permanent tests; protocols and aliases; a package that subclasses and conforms across the line; a live patch in a release on a machine without the project; `liquid` with `ofs`.*

Together 13 to 17, or 10 to 14 without step 0. For comparison, `[rename]` is step 1 and 3 to 5 more, and a command that keeps a copy 2 to 4. Full names for all would come on top of this, with at least the work on nodes, stored data and former names.

## Migration Path

Nothing changes without the line. `[names]` is an unknown table for an older Beamtalk, which refuses it in the project's own `beamtalk.toml`; a project that uses it should set `min-beamtalk`. In a dependency's `beamtalk.toml` it has no effect.

## Questions for the owner

1. **Are full names where the language should go, or is this only about settling a clash?** The recommendation holds for the first. If it is only the clash, a command that keeps a renamed copy does it for a quarter of the work, and with one clash so far, waiting is reasonable too. Step 0 is worth doing in each case.
2. **A line by the user (this), or full names for all as the next step?** The recommendation is the line first, and a trial with nodes and stored data before deciding the rest.
3. **Is it worth the work that a user can settle a clash alone**, instead of waiting for an author?
4. **`class name` stays `#Scope`, with `fullName` beside it, while `printString` shows `liquid@Scope`?**
5. **Is an ambiguous plain name an error in one's own files**, as recommended? `willow` would have to change 41 lines once. The alternative is that one package wins silently.

## References
- Issues: BT-7389 (this), BT-7390 (`internal` in our packages), BT-7391 (`internal field:`), BT-5786, BT-5800, BT-7121, BT-7106, BT-4271, BT-4375
- ADRs: [0070](0070-package-namespaces-and-dependencies.md) (packages), [0071](0071-class-visibility-internal-modifier.md) (`internal`), [0123](0123-versioned-state-migration.md) (shapes and migration), [0152](0152-remove-cross-file-extension-methods.md) (no methods from other files), [0125](0125-otp-releases-and-upgrade-compatibility.md) (releases), [0126](0126-distribution-location-transparent-actors.md) (nodes), [0158](0158-class-row-as-single-store-for-class-facts.md) and [0167](0167-remove-the-per-class-process.md) (what a class is at run time), [0171](0171-registry-pin-is-a-lower-bound.md) (`[overrides]`)
- [Evidence](0174-class-known-by-package-and-name-evidence.md), [Package management](../beamtalk-packages.md)
