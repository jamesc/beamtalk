# ADR 0174: A Class Is Known by Its Package and Its Name

## Status
Proposed (2026-12-29), BT-7389. Nothing is built.

If accepted, it amends [ADR 0070](0070-package-namespaces-and-dependencies.md): §3 (a name that two packages define stops being an error in itself), §4 (completed), §5 and §6 (the prompt), and it takes up the `[aliases]` that ADR 0070 deferred. ADR 0070's dependencies, its rule that a dependency's classes need no import, and its metadata stay. [ADR 0071](0071-class-visibility-internal-modifier.md) (`internal`) keeps its meaning.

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

The compiler is not the reason. ADR 0070 has `package@Class`, and the BEAM module already carries the package: `bt@liquid@scope`, `bt@ofs@scope`. The reason is that everything else in a running system knows a class by its short name: the registry, the superclass link, the tag in each value, actor references, protocols, stored shapes, the ChangeLog, the tools. If two modules register `Scope`, the last one wins.

The compiler does the same inside: its class hierarchy is a map from short name to class, and types carry no package. That has caused six bugs. A dependency's class silently replaced the project's (BT-5786), two dependencies clashed unseen (BT-5800), `json@Ctr` answered with another package's class (BT-7121), a new class under an old name replaced a renamed one's code (BT-7106), a direct call went to the wrong class (BT-4271), and compiling a dependency merged two classes of one name (BT-4375). All are fixed, each at its own place.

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

### 1. The full name is the identity, for every class of a package

**The running system knows a class by one symbol, `package@Class`: `liquid@Scope`.** The same goes for protocols and type aliases. It applies to every class that a package defines, public or `internal`, whether or not another one has its name.

Two kinds of class keep a plain name as their identity: those of the standard library, whose names stay reserved, and those that belong to no package (a script, a prompt outside a project).

The full name is one atom at every place where the short name is one today, so nothing new is looked up. The trial did this by letting the compiler read `liquid@Scope` as one name; the runtime was not changed at all. Two packages with a `Scope` then ran side by side *(trial)*:

```text
> Liquid who
"liquid scope"
> a := Ofs start
Actor(ofs@Scope, 0.958.0)
> Liquid isMine: a
false
```

Identity must not depend on anything that can change while the system runs:

- **Not on `internal`.** If only `internal` classes had full names, adding the word would change the class's identity. Tried: an actor of `ofs@Scope` was running, the source changed to the plain name, and `:sync` followed. The actor kept its state, but `isKindOf:` its own class was then `false`.
- **Not on whether there is a clash.** Adding a dependency would then rename classes of running actors and of stored data.

### 2. In source, a plain name means what the package sees

The compiler turns every plain name into a full one. In a file of package `p`, `Scope` is the first of:

1. an entry for `Scope` in `p`'s `[aliases]` (below);
2. the `Scope` of `p` itself;
3. the only public `Scope` among `p`'s declared dependencies;
4. the only public `Scope` among the dependencies of those, with today's warning;
5. the standard library's.

If step 3 or 4 finds two, that is an error **at the use**, and only there *(proposed; the first two lines exist today for a caller that knows no graph)*:

```text
error: Class name 'Scope' is exported by multiple dependencies
  --> src/page.bt:12:5
   = help: liquid@Scope, ofs@Scope. Write one of them, or say which you mean
           in beamtalk.toml:  [aliases]  Scope = "ofs@Scope"
```

So `liquid` and `ofs` each go on writing `Scope`, and a project that uses both writes nothing unless it uses that name itself:

```beamtalk
// before (today): does not build, although no Scope is named
Object subclass: Page
  class render: text :: String with: data :: Dictionary =>
    (Liquid parse: text) unwrap render: data
```
```beamtalk
// after (proposed): the same source builds. Where a Scope is meant, it says which:
Object subclass: Page
  class render: text :: String with: data :: Dictionary =>
    (Liquid parse: text) unwrap render: data
  class countStages: s :: ofs@Scope -> Integer => s allStages size
```

The second one ran in the trial with the real `liquid` and `ofs`, every name in the three packages written in full.

**`package@Class` is accepted wherever a class name is**, as ADR 0070 §4 says. Annotations (`x :: ofs@Scope`), type patterns and `>>` still refuse it *(today)*.

**`[aliases]`** gives a class a name of one's own in one package. It is read by the compiler only and never changes what the class is:

```toml
[aliases]                    # proposed
Scope = "ofs@Scope"          # what plain Scope means in this package
LiquidScope = "liquid@Scope"
```

This is for packages like `willow`, which names `ofs`'s `Scope` in 41 lines of 16 files. An alias may not hide a class of the package itself or of the standard library. It counts only in the package that has it.

**No imports per file.** ADR 0070's reasons hold: a list at the top of each file costs every reader and writer something, and the manifest and the editor know the answer already. What changes is that a clash no longer needs one either.

### 3. One name to know a class by, one to show, one to write

Three things are one string today and become three:

| | `liquid`'s `Scope` | Used by |
|---|---|---|
| **identity** | `#'liquid@Scope'` | registry, dispatch, tags, stored data, wire, tools' requests |
| **short name** | `#Scope` | `class name`, people |
| **source name** | `Scope`, `liquid@Scope` or an alias | the text that a rename or a save writes into a file of a given package |

*(All proposed.)*

- **`aClass name` stays the short name**, and **`aClass fullName`** is new. With full names in `name`, 10 of `exdura`'s 876 tests failed, all because they compare `e class name` with `#WaitTimeoutError`. Without, no program changes.
- **Text for people** (`printString`, error messages, lists, the prompt, the IDE) shows the short name, and the full one if another loaded class has the same short name. So nothing looks different until there are two.
- **Logs and crash reports always show the full name.** They are read later and elsewhere. Stack frames do so today (`liquid@Scope>>render:`).
- **`Beamtalk classNamed:`** takes a full name, or a short one if it belongs to one class. If it belongs to several, it raises an error that lists them. `exdura` stores names of activities and looks them up again, and what it has stored must stay readable. **Code that stores a name should store `fullName`.**

```text
> Beamtalk classNamed: #'ofs@Scope'      (trial)
ofs@Scope
> Beamtalk classNamed: #Scope            (proposed)
Error: 'Scope' is the name of 2 classes: liquid@Scope, ofs@Scope
```

### 4. At the prompt, in the IDE and over MCP

A plain name means what it means in the project's own source; the project is package `p` of §2. An ambiguous one is an error that lists the full names. That replaces ADR 0070 §6, where the prompt takes the class that was loaded first: the same text would mean different things in a file and at the prompt.

At the prompt **an `internal` class can be reached by its full name**, as it can in the trial. It is not a candidate for a plain one.

A class defined at the prompt of a project belongs to the project from the start: its identity is `app@Foo`, whether or not it is in the files yet. Today it has no package until it is saved, which under §1 would change its identity on saving. Outside a project it has none.

A tool that takes a class (17 parameters in MCP, the LSP commands, the IDE's addresses) accepts both forms and answers with both. A list shows the package where a name occurs twice.

### 5. What is still an error

| | Today | Then |
|---|---|---|
| Two dependencies define `Scope` | error | builds; an error only at an ambiguous plain use |
| The project and a dependency define `Scope` | error | builds; plain `Scope` is the project's |
| A package defines `Set` or another name of the standard library | error | error |
| Two packages of the same name | error | error |
| Naming another package's `internal` class | E0401 | E0401 |
| Two packages add the same method to one class | error | error; not touched by this ADR |

A new class in the standard library can therefore still break a package that has one of that name. Full names would make it possible to allow this, but a reader should be able to rely on what `Set` means. Not decided here.

### 6. Code and data that hold a class's name

**Native code of a package that builds a value by hand** has to write the full name. `yaml` has one such line, `#{'$beamtalk_class' => 'YamlMapping', …}`. It is the worst thing the trial found: with full names, 12 of `yaml`'s 191 tests failed, and so did 150 of 208 tests of `ofs`, which only uses `yaml`, with "top level must be a mapping". After that one line was changed, all passed. Nothing had warned.

So the build refuses it: a native module of a package that contains a `'$beamtalk_class'` tag whose name is a class of that package without its package is an error with the line and the fix. Better still is not to write the tag at all but to call Beamtalk to build the value. That works with today's version as well, so `yaml` can change first.

**Data from before the change.** Whatever reads a class name that was written by an older Beamtalk takes a short name if it belongs to one loaded class, and is an error otherwise. That concerns `shapes.json` of the last release, `Binary deserialize:`, stored actor state, messages from a node that hasn't been upgraded, and old lines of the ChangeLog. It isn't optional: without it, the check of a release against its predecessor reported only "Removed classes: Scope" and no longer saw that a field had changed its type *(trial)*, and a stored value with the old tag could not be read *(trial)*.

### What hot loading looks like

All of this was run with two loaded packages that each have a `Scope` *(trial)*:

- An `ofs@Scope` actor with count 1; its source gets `shapeVersion: 2`, a migration and a new field; `:sync`. The actor answers with the new code, its count goes on to 2, the new field is migrated, and it is still an instance of its class. `liquid`'s class was not touched.
- `ofs@Scope >> who => …` at the prompt changes that class only, and the ChangeLog says `ofs@Scope>>who`.
- A release with `include-compiler = true`: the same patch over `rpc`, with the same result, and the actor's state kept.
- One supervisor with both as children: they start, `which:` finds each, one crashes and is restarted, and the other keeps its state.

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

This ADR adds one table, from a short name to the classes that have it. It is read when a name is shown or looked up as text, not on a send. It isn't in these numbers.

## Prior Art

**Smalltalk.** Pharo and Squeak have one flat set of names, and packages use prefixes by custom. Squeak has a [proposal for environments](https://wiki.squeak.org/squeak/6219). GNU Smalltalk has [namespaces](https://raw.githubusercontent.com/gnu-smalltalk/smalltalk/master/doc/gst.texi) (`Smalltalk.Tasks.MyTask`), and an import is written per file. GemStone resolves a name through [a list of dictionaries](https://docs.gemtalksystems.com/GemStone64/3.7.x/GS64-ProgGuide-3.7/3-Symbols.htm) where the first match wins; that is what ADR 0070 rejected as silent shadowing. [Newspeak](https://bracha.org/newspeak-modules.pdf) has no global names at all: a module is given the classes it uses. That is the cleanest answer, and a different language.

**BEAM.** One module per name. Erlang can [report clashes](https://www.erlang.org/doc/apps/kernel/code.html) (`code:clash/0`) but not solve them. Elixir says that a library [should prefix its modules](https://elixir.hexdocs.pm/code-anti-patterns.html); [`alias`](https://elixir.hexdocs.pm/alias-require-and-import.html) shortens a name in a file, and `inspect` shows `Foo` for the atom `Elixir.Foo`. Gleam refuses two packages with the same module name. None of them lets a user fix a clash. Our modules already carry the package, so we are better placed than they are.

**Others.** In Java a class is its package and its name: [`getName` gives the full one and `getSimpleName` the short one](https://docs.oracle.com/en/java/javase/21/docs/api/java.base/java/lang/Class.html). An ambiguous name is an error only where it is used. We take both ideas, but leave `name` short, since programs use it so. Rust hides [the crate in the symbol](https://doc.rust-lang.org/rustc/symbol-mangling/v0.html), so two crates never clash, and lets the user [rename a dependency in the manifest](https://doc.rust-lang.org/cargo/reference/specifying-dependencies.html). `[aliases]` is close to that, per class. Go names the import [in each file](https://go.dev/ref/spec). Ruby had no answer for 30 years and now tries [`Ruby::Box`](https://docs.ruby-lang.org/en/4.0/language/box_md.html).

Where a user can fix a clash, the full name is the identity and the short one is bound locally. That is this ADR.

## User Impact

**Newcomer.** Sees nothing of it with one package. With two that clash, their project builds. If they write an ambiguous name, the error lists what to write. They may at some point ask why `name` and `fullName` differ.

**Smalltalk developer.** No imports and no prefixes are needed. They lose something: a class's name is no longer enough to know it by, and `Smalltalk at: #Scope` has an ambiguous form. A name can mean one class in one package and another elsewhere, which Pharo doesn't have.

**Erlang/Elixir developer.** `bt@liquid@scope` stays the module. The tag of a value and of an actor reference becomes `'liquid@Scope'`, so Erlang code that matches or builds those has to change. `observer` and supervisor children show the full name.

**Operator.** Logs become unambiguous. Log filters and alerts that look for a short class name have to change once. During the one upgrade that changes identities, old and new nodes run side by side and rely on the reading of old names in §6.

**Tool developer.** Gets an identity that can be relied on: "go to definition" takes the first class of a name today. Every request, address and cache that is keyed by a class name has to be looked at.

## Steelman Analysis

**Do nothing; names are the authors' business.** *Operator:* "One name, one class. I can grep for it. You want to touch the tag of every value in every running system for one clash in 703 classes." *Smalltalk developer:* "Pharo has lived with prefixes for decades, with thousands of packages." *Language designer:* "You have already paid for a clear error and for `[overrides]`. A rule everybody understands is worth more than one nobody needs yet." This is the strongest case. It rests on there being few packages.

**Rename in `beamtalk.toml`.** *Newcomer:* "One line, and my project builds. I needn't know what an identity is." *BEAM developer:* "It is a compile step. The runtime, the tools, stored data: nothing changes." *Operator:* "And it can't break a release that doesn't use it." It costs about a third of this ADR and lets the user settle a clash alone.

**`internal` first.** *Library author:* "Most classes that clash are nobody else's business. Hide those, and there is nothing to choose, neither for me nor for my users."

**Full names only where there is a clash.** *Newcomer:* "I never see an `@` unless I need one."

**Imports per file.** *Python or Java developer:* "I want to see at the top of the file where `Scope` comes from. With your rule I need an editor."

**Where they disagree.** The cheap ways push the cost onto the user with the clash; this one puts it on us, once, and on every package with native tags. If there will be few packages by others, the rename line is the better deal. If there will be many, every year of short names adds stored data, native code and tools that have to be changed later. The choice is really about that.

## Alternatives Considered

### Do nothing
Prefixes by custom, `[overrides]` with a changed copy for a clash. It costs nothing, and the error could at least mention the way out. Rejected as the end state because the user's only way is a fork, and because the bugs listed above had one cause that stays. It is the right choice if packages by others aren't expected soon.

### Rename a dependency's class in `beamtalk.toml`
```toml
[rename]                         # not proposed
"liquid@Scope" = "LiquidScope"
```
The compiler builds `liquid` as if its author had written `LiquidScope`. This was tried by hand with a changed copy under `[overrides]`: project and package build and run.

For: cheap; works for public classes; no change at run time, in tools or in stored data.
Against: every clash still stops a build until somebody writes the line. Only the project being built can decide, so a library that needs `liquid` and `ofs` passes the problem on to each of its users. The class has another name in each project, so its documentation, its error messages and its native code (`yaml`'s tag would break here in the same way) don't match. `classNamed:` with a stored name fails. And adding the line changes an identity, like any rename.

**It is the best rival, and it isn't lost by starting this ADR:** it needs the same first step (the compiler knows which class a plain name means). See the exit after step 1.

### `internal` classes only, or first
The issue's first idea. It doesn't help in the case that started this:
- `ofs`'s `Scope` is part of its public API (`Factory >> scopeOf:` answers one). With `internal` the package doesn't build: E0402 *(today)*.
- `liquid`'s `Scope` is in the signature of `AstNode >> render:`. 19 of its 22 classes would have to become `internal`, and a field would lose its element type *(today; `internal field:`, BT-7391, would give it back)*.
- The author has to do it, so the user waits, or makes the copy described above.
- As an intermediate step, it changes identities whenever a class becomes `internal` or public (§1).

`internal` stays useful with this ADR: such a class never makes a name ambiguous. The more helper classes our packages mark, the fewer plain names are ambiguous in step 4. And marking them can go on at any time, since it doesn't touch a class's identity.

An author easily forgets it. `beamtalk publish` could list the public classes, and those that are new since the last release: a list to read, not a warning. That is useful with or without this ADR, and belongs to BT-7390.

### Full names only where there is a clash
Nothing changes for a project without one. But adding a dependency then renames classes whose actors are running and whose values are stored, and removing it does the reverse. Breaks rule 1.

### The module as the identity (`bt@liquid@scope`)
It exists and is unique. But moving a file to another directory changes it, as does a class without a package that gets one. It is also not what anybody writes.

### Imports per file
They solve ambiguity in source, not the identity at run time, so everything in §1 and §6 is needed as well. See §2.

## Consequences

### Positive
- Two packages can use the same class name, and in most cases nobody has to do anything.
- A clash in one's own source is settled there, without the package's author.
- A new class in a dependency no longer stops a project that doesn't name it.
- Every place that knows a class agrees on what it is. The cause of the six bugs is gone.
- `internal` can be added and removed without effect on running actors.
- Logs say which package a class is from.

### Negative
- **It is a lot of work for one clash.** 17 to 22 pull requests by the count below, in the compiler, the runtime, the workspace and all tools.
- **Two names for a class have to be explained**, and `Scope` in a chat, a search or a bug report is no longer precise.
- **Published packages with hand-written tags stop building** until they are changed. Among ours that is `yaml` only, on which `ofs` and `willow` depend. A package by somebody else needs its author, or an override: for that one release the change does what it is meant to prevent.
- **A new class in a dependency can make a plain name ambiguous**, so an update can still break a build. Today it breaks in more cases.
- **What `printString` answers can depend on what else is loaded**, since it shows the full name only if there are two. A test that compares such text can break when a package is added.
- **Stored short names become a trap**: `classNamed: "Scope"` works until a second `Scope` is loaded, and then raises. The user cannot fix that in somebody else's package.
- One upgrade in which old and new names meet, on disk and between nodes. §6 is written for it, but it is not tried.
- Generated names get longer. Some have a limit of 255 characters, with an existing way out for longer ones.

### Neutral
- Renaming a package changes the identity of its classes. It already changes all module names.
- Names of supervisor children and in telemetry change from `Scope` to `liquid@Scope`.

## Implementation

Sizes as in our issues. The counts come from reading the code and are ±20%.

**Step 0: useful whatever is decided** (4 small PRs)
- `package@Class` in annotations, type patterns and `>>` (as ADR 0070 already says).
- The clash error mentions `[overrides]`.
- One function in the runtime that finds a class for a text, for `classNamed:`, `:help` and the tools. Today one of them drops the package.
- `yaml` builds its mapping through Beamtalk.

**Step 1: the compiler knows which class is meant** (L, 3–4 PRs). One pass after parsing gives each class name its full one, by the rules of §2, and semantic analysis and code generation use that (about 140 look-ups in the class hierarchy, 225 uses of a named type, 110 places that emit a class's name). One function decides which atom is emitted, and it still emits the short one. The check for clashes stays. *Tests: all suites unchanged; `ci:core-diff` with no difference; the rules of §2 over generated package graphs.*

> **Exit.** If the rest isn't wanted, `[rename]` can be built on this step in about 2 PRs.

**Step 2: identity, short name and source name are three things** (L, 3–4 PRs). One module in the runtime below all others answers short name, text for people and text for logs, and holds the table of short names (about 80 places that show a name; about 30 where the name is used as a key or put into source, most of them in rename and refactoring). `fullName`. Still no change in what programs see. *Tests: a class name with `@` in every function of that module; rename and refactoring with two packages.*

**Step 3: the full name is emitted** (L, 3–4 PRs, one release). `module_abi` goes up, so old modules are refused and rebuilt. `shapes.json` gets a new schema number. The reading of old names (§6), including between nodes ([ADR 0126](0126-distribution-location-transparent-actors.md)). The check of native code. The corpus of core classes and the port between runtime and compiler take full names. Clashes are still an error. *Tests: the trial of this ADR as permanent tests; an upgrade of a release and a cluster of an old and a new node; the nine packages.* `yaml` has to be released first.

**Step 4: the clash is allowed** (M, 1–2 PRs). The eager check becomes the one at the use, on all surfaces. `[aliases]`.

**Step 5: tools** (M–L, 3–4 PRs). MCP, language server, CLI, VS Code, IDE, `beamtalk doc` (one file per class name today), BUnit's grouping. Before step 4 is released, each must at least refuse an ambiguous name instead of taking the first.

Steps 1 and 2 don't change behaviour and can be merged one by one. Steps 3 and 4 can be in different releases.

## Migration Path

- **Beamtalk source** doesn't change. The trial rewrote 4230 uses of 180 classes in five packages by a script that only knew which package a plain name belongs to; that is the job of step 1. All 1727 tests of the five were run before and after. The differences were the native tag of `yaml` and `exdura`'s ten comparisons with `class name`.
- **`[aliases]`** in one's own `beamtalk.toml` is an unknown table for an older Beamtalk, so an error. In a dependency's it is only a warning, and the package would then not compile. A package that uses it, or that needs two packages with the same name, sets `min-beamtalk`. An older Beamtalk then refuses it with a clear message; without `min-beamtalk` it reports the clash as today.
- **Making a class `internal`** remains a breaking change for those who use it, as today. It isn't needed for this.
- **Releases** are upgraded by a restart ([ADR 0125](0125-otp-releases-and-upgrade-compatibility.md)), so no running actor crosses step 3. If upgrades without a restart come, one from before step 3 to after it isn't supported.
- **A workspace** has to be restarted once, as for any change of `module_abi`.

## Questions for the owner

1. **All of it, the rename line, or nothing for now?** This depends on whether a user should be able to settle a clash alone, and how much that is worth. The recommendation is steps 0 and 1, then the rest while all packages are ours: later there will be stored data and native code by others. The rename line is the fallback.
2. **What does `class name` answer?** Recommended: the short name, with `fullName` beside it.
3. **May text for people show the full name only if there are two?** The alternative is always short, and then "Expected Scope, got Scope" can happen.
4. **Does the project's own class win over a dependency's**, silently, as recommended? Or is a plain name then an error too?
5. **May the one release break packages with hand-written tags?** That is `yaml` among ours. The alternative is to accept both for one release, with a warning; then a value can carry a tag that isn't its class's name for that time.

## References
- Issues: BT-7389 (this), BT-7390 (`internal` in our packages), BT-7391 (`internal field:`), BT-5786, BT-5800, BT-7121, BT-7106, BT-4271, BT-4375
- ADRs: [0070](0070-package-namespaces-and-dependencies.md) (packages), [0071](0071-class-visibility-internal-modifier.md) (`internal`), [0123](0123-versioned-state-migration.md) (shapes and migration), [0125](0125-otp-releases-and-upgrade-compatibility.md) (releases), [0126](0126-distribution-location-transparent-actors.md) (nodes), [0158](0158-class-row-as-single-store-for-class-facts.md) and [0167](0167-remove-the-per-class-process.md) (what a class is at run time), [0171](0171-registry-pin-is-a-lower-bound.md) (`[overrides]`)
- [Evidence](0174-class-known-by-package-and-name-evidence.md), [Package management](../beamtalk-packages.md)
