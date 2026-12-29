# ADR 0174: A Class Is Known by Its Package and Its Name

## Status
Proposed (2026-12-29), BT-7389. Only step 0 of the [implementation](#implementation) is approved, by the owner on 2026-12-29, and under way (BT-7398). It is useful whatever becomes of the rest, and that yes doesn't accept the rest.

If accepted, it amends [ADR 0070](0070-package-namespaces-and-dependencies.md): §3 (two packages may define one name if at least one of them has full names), §4 (completed for annotations and patterns) and §6 (an ambiguous name at the prompt). It also brings `package@Class >> method`, which [ADR 0152](0152-remove-cross-file-extension-methods.md) removed, back for patches at the prompt. The rest of ADR 0070 stays, among them that a dependency's classes need no import. [ADR 0071](0071-class-visibility-internal-modifier.md) (`internal`) keeps its meaning.

What was tried and measured is in the [evidence](0174-class-known-by-package-and-name-evidence.md). An example marked *(today)* or *(trial)* was run; one marked *(proposed)* was not, because the part that would run it does not exist.

## Context

### The problem

A running system has one class per name. `liquid` (templates) 0.1.0 and `ofs` 0.1.0, both in the registry, each have a class `Scope`, so a project can't use both *(today)*:

```text
× Class 'Scope' is defined by more than one package in the dependency graph:
│   'liquid' (liquid@Scope, declared in liquid/src/liquid/scope.bt);
│   'ofs' (ofs@Scope, declared in ofs/src/resolved/scope.bt)
│   help: … Remove one of the dependencies ('liquid' or 'ofs'),
│   or ask the package author to rename the class.
```

The project need not name either class. The message offers two ways out: drop a package, or wait for an author. In this case the author was at hand: on the day this was written, `liquid`'s `main` put `Liquid` before the names of its helpers (bea67b7), and its next release won't clash.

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

**No clash stands in anyone's way right now.** Our 15 packages (14 in the registry, and `willow`) have 748 classes in `src/` on 2026-12-29:

- Two class names are used twice, `DirectoryLock` and `LoadedCode`, both in `exdura` and `willow`, which don't use each other. `Scope` was the third until `liquid` renamed it.
- 44 classes are `internal`, nearly all since this week: `liquid` 24, `ofs` 9, `agents` 5, `catalina` 4, `mint` and `oauth` 1 each.

So the need is a coming one. All these packages are ours, one group of people chose the names, and a clash was solved within hours. That won't hold once others publish packages.

### What a solution has to keep

Two rules of the owner:

1. **Hot loading always works**, in a workspace and in a release: a class is replaced, its running actors keep their state and stay its instances.
2. **Messages between actors are the basis**: a send must not cost more or go through something new.

And classes stay public by default, as befits a language like Smalltalk. Our own packages will mark their helper classes `internal` (BT-7390, begun in `liquid`); that is separate work.

This ADR adds an aim of its own: **a user can settle a clash alone, without waiting for a package's author.** It has a price, since it rules out everything that relies on authors choosing better names or marking more classes `internal`. Whether it is worth that is question 1 at the end.

## Decision

**A package can say that its classes are known by their full names, and new libraries do so from the start. For a package that doesn't, a project can say it** *(all proposed)*.

The package, in its own `beamtalk.toml`:

```toml
[package]
name = "liquid"
full-names = true
```

Every class of `liquid` is then `liquid@Scope`, `liquid@Template` and so on in every running system that has it. `beamtalk new` writes the line into a library, together with the `min-beamtalk` that knows it. It doesn't write it into an application (`--app`), on which nobody depends: there `Counter` stays `Counter`.

The project, for a package without that line:

```toml
[names]
full = ["ofs"]
```

Two packages clash only if both have short names. All packages that exist stay as they are. Whether they should all change is left open: [see below](#full-names-for-every-package-later).

**What to do now: step 0 only, which is under way (BT-7398).** The rest waits for a small trial of the riskiest part and for an occasion ([Implementation](#implementation)).

```beamtalk
// With 0.1.0 of both this doesn't build (today), although no Scope is named.
// It does if one of them has full names:
Object subclass: Page
  class render: text :: String with: data :: Dictionary =>
    (Liquid parse: text) unwrap render: data
  class countStages: s :: ofs@Scope -> Integer => s allStages size
```

This was run with the real `liquid` (before its rename), `ofs` and `yaml`: `liquid` with full names, the other two unchanged *(trial; it can't resolve names, so the file said `liquid@Liquid` and plain `Scope`)*.

### 1. The full name is the identity

For a package with full names, the running system knows each class, protocol and type alias by one symbol, `package@Name`. (Only classes were tried, not protocols and aliases.) It is one atom at every place where the short name is one, so a send looks up nothing new. In the trial only the compiler changed, by about 25 lines; the runtime took the longer names as they are:

```text
> Liquid who
"liquid scope"
> a := Ofs start
Actor(Scope, 0.927.0)
> Liquid isMine: a
false
```

It holds for a whole package, not for one class, and nothing else changes a class's identity:

- **Not `internal`.** If `internal` alone gave a class a full name, adding the word would change its identity. Tried: an actor was running, its class changed its name in this way, and `:sync` followed. The actor kept its state, but `isKindOf:` its own class was then `false`.
- **Not a clash by itself.** Then adding a dependency would rename classes of running actors.

### 2. When a package gets full names

**From birth, it costs nobody anything.** No class has ever had another name, the class has one identity in every project, and users write no line.

**A library that is taken out of an application** isn't new in this sense. `Counter` has running actors and stored values, and in the library it would be `counters@Counter`. Whoever does that with a system in production should delete the line that `beamtalk new` wrote. `:sync` and `--upgrade-from` say so when a short `Counter` goes and a `counters@Counter` comes. Likewise for an application that others begin to depend on.

**A package that is published already** changes the identity of all its classes if it adds the line. For its users that is a breaking change: a new series (ADR 0171), and for a system in production what is said below about packages in use. It can stay with short names for good.

**A project** can add `full` for a package with short names. It can't take full names away from a package that has them, so that these are the same everywhere. It is best put on the package that is being added. If a new package brings the clash and gets the full names, **no class that exists changes its identity**: no actor, no stored value and no other node knows the new classes yet. Tried in a workspace with a running actor of `ofs`'s `Scope` at count 1. `liquid` was added to `beamtalk.toml`, then `:sync`:

```text
> :sync
Reloaded 0 of 1 files (1 unchanged); dependencies reloaded: liquid
> a increment
2
> Ofs isMine: a
true
```

**Two kinds of clash are not so easy**, because every package in them is already in use: an update of one brings a name that another has, or the project adds a class of its own that a dependency has. In the second case the project can choose another name. In the first, a package in use has to be renamed as a whole, or the update has to wait. **The line then belongs on the package that newly brought the name, never on the one that had it.** If an update of `liquid` brings a `Scope` and `liquid` gets full names, old values of `ofs`'s `Scope` keep their meaning, and old values of `liquid`'s other classes can't be read. If `ofs` got them instead, its old values would be taken for `liquid`'s `Scope`, without an error. So:

- `:sync` refuses to give another identity to the classes of a package that is loaded, and says that the workspace has to be restarted. Everything else in the project still loads. Whether that agrees with "hot loading always works" is a question for the owner; the alternative is to go through all actors and values and rename their classes, which can't reach what is on disk.
- `beamtalk release --upgrade-from` is an error if a short name of the old release now belongs to another class, while the old class is still there under its full name. (A class that only moved from one package with short names to another is no error, as today.) Otherwise it reports the rename and compares the shapes by the old names. Without that the check only said "Removed classes: Scope" and no longer saw a field that had changed its type *(trial)*.
- Values that are stored have to be dealt with by hand. So do nodes that disagree: a node could compare names with its peer when they connect and log a warning, as it does for shapes (`NodeShapeSkew`).

### 3. The error says what to do

*(proposed)*

```text
× Class 'Scope' is defined by more than one package in the dependency graph:
│   'liquid' (liquid@Scope), 'ofs' (ofs@Scope)
│   help: Both have short names. Give one of them full names, best the one that is new
│   here, or that brought the name with an update. In beamtalk.toml:
│     [names]
│     full = ["liquid"]
```

It works for any package in the graph, also one that only another package uses. Only the project being built decides, as with `[overrides]`. A library that needs two packages with short names has the line for its own build, and each of its users has to write it too. They get this message, not a riddle. With packages that have full names from birth nobody has to.

Between a class of the project and one of a dependency it works the same way, with the dependency in `full`. A package may also name itself there, so that its author can run its tests as a user would have it. For a class in `test/` the error advises another name instead: a test shouldn't change what classes are called in production. Names of the standard library stay reserved.

### 4. What a plain name means

It depends on the package whose file it is in, and never on which packages have full names. Otherwise a line in a project could change what the source of a library means. In a file of package `p`, plain `Scope` is

1. `p`'s own `Scope`, if it has one, public or `internal`;
2. otherwise the one public `Scope` among all packages that `p` can see: those it declares, those they depend on (with today's warning, or today's error if `p` has `strict-deps = true`), and the standard library. **If there are two, that is an error at the use, which lists both**, also if `p` declares only one of them. With `strict-deps` the packages that `p` doesn't declare don't count, since `p` can't mean them;
3. otherwise E0401, if a package that `p` can see has an `internal` `Scope`;
4. otherwise what it is today: a warning, and a look-up when the code runs, of `p`'s own class with this name, which may have been added since, then of a class whose identity is exactly this name.

So nothing is hidden without a word. If a class of `p` has the name of a public class it can see, `p`'s own wins and its definition gets a warning that says whose it hides. An `internal` class of another package never stops or changes anything for `p`.

`liquid` and `ofs` go on writing `Scope` for their own, and a project that uses both must say which it means, wherever it names one: `ofs@Scope`. `willow` has 41 such lines. A default for one's own files could be added later; ADR 0070 deferred it as `[aliases]`.

Special cases:
- **`test/`**: a file in `src/` never means a class in `test/`. A file in `test/` sees `test/`, then `src/`, then the rest. A test class with the name of a class that the package can see stays an error, as today.
- **A method that comes from a protocol** (ADR 0127) is read as a file of the protocol's package, as today. One class can so contain methods of several packages.
- **A file outside any project** that is loaded into a workspace is read as a file of the workspace's project.

**The compiler works this out for every package, whichever names it has.** The result is a pair, package and name, and types and later phases carry that pair. Only code generation asks whether the package has full names and picks the atom. If a resolved plain name were only a string again, the next phase would have to guess, as today.

**Every compile therefore needs two things**: what the file's package can see, from that package's manifest, and which packages have full names, from the project that is being run. The second is missing today in more places than one. A patch at the prompt takes its scope from the nearest `beamtalk.toml` above the class's file (`compile_method.rs:413`). For a class of `liquid` that is `liquid`'s own, which knows nothing of the project's `[names]`. The patch of `liquid@Scope` would be compiled as `Scope` and replace `ofs`'s class. The trial didn't show it, as its sources had full names. The places are: `build`, `check`, `lint`, `test` and `run`, the build of a dependency, `:sync`, `reload` and `Workspace load:`, expressions and patches at the prompt, `compile:source:`, `newClass:at:`, rename and `Workspace changes revert:`, the MCP tools that save or lint, diagnostics and the language server, the doc tests, and a live patch in a release (§7). A list like this gets old, so there must be one way into the compiler that can't be called without the two.

After a change of what a package can see, its files are compiled anew even if they didn't change. The cache of built dependencies has to take that into account. In a workspace that also holds for a class that is added, renamed or removed: the files that use its plain name are compiled again. In a release, code that is loaded keeps the class it was compiled with.

**`package@Class` is accepted in annotations and type patterns** too (`x :: liquid@Scope`), as ADR 0070 §4 says; today it is refused there. `package@Class >> method` was removed by ADR 0152 and stays an error in files. At the prompt it has to come back, or one of two classes with the same name couldn't be patched. (The trial had it only because it read the full name as one word.)

**No imports per file.** ADR 0070's reasons hold, and a clash doesn't need one.

**At the prompt**, plain names are read as in a file of the project, with three differences:
- What was defined in this session comes first, classes and type aliases, as today.
- An `internal` class of another package can be named, as today: looking is allowed (ADR 0071).
- The body of a method that is patched into a class is read as a file of that class's package. In `liquid@Scope >> who => …`, plain `Template` is `liquid`'s.

**A class defined at the prompt of a project** is the project's. If the project has one of that name, it is that class which gets the new definition, under its own identity; that matters in the workspace of a library with full names. Today the definition replaces a dependency's class of the same name. If that class has a full name, both exist from then on.

### 5. What a class says its name is

| | For `liquid`'s `Scope` with full names |
|---|---|
| `aClass name` | `#Scope` |
| `aClass fullName` (new) | `#'liquid@Scope'` |
| `printString`, errors, logs, the prompt, lists | `liquid@Scope` |
| `Beamtalk classNamed: #'liquid@Scope'` | the class |
| `Beamtalk classNamed: #Scope` | the class whose identity is exactly `#Scope`, so `ofs`'s. If there is none, `nil`, as today; the prompt adds which full names there are |

**`fullName` answers `package@Name` for every class of a package**, also one that isn't in `full`, and `classNamed:` accepts that. For the standard library it is `stdlib@Name`, and for a class without a package the plain name, so whatever `fullName` answers can be looked up. It never picks "the only one with that name", because its answer would then change when a package is added. `class_named/1` for native code and the look-up of rule 4 do the same. So a name stored today is still right if the package gets a line later, or if full names come for all.

**`name` stays short because the author of a package can't know whether a user gives it full names.** With full names in `name`, 10 of `exdura`'s 876 tests failed, all because they compare `e class name` with a symbol like `#WaitTimeoutError`. Such code has to work either way.

The price is that `name` is no longer unique. The standard library uses it as a key in at least six places, and they have to change first: the default id of a supervisor's child, the cache of `JsonMapping` (which would otherwise encode one class with the other's mapping, without an error), `RetryPolicy`, the order of classes, `SystemNavigation`, and the look-up of a class's package. `printString` and several error texts are built from it as well. 

**The principle: what is shown or compared by a person may be `name`; what identifies a class is `fullName`.**

| Place that takes or gives a class's name | Then |
|---|---|
| Stored by a program (activities in `exdura`) | `fullName`, to be changed by its author |
| Default id of a supervisor's child, cache keys, order of classes | `fullName` |
| `className` in `ClassLoaded`, `ClassRemoved`, `ChangeEntry`, `NodeShapeSkew` and other events | `fullName` |
| `RetryPolicy nonRetryableErrors:` | accepts both; a short name matches every class that has it |
| `conformsTo: #P`, `usesProtocol: #P` | as `classNamed:`; and an unknown protocol answers `false` without a word today; the prompt should say so |
| `ClassBuilder name:` | short names only; `@` is refused |
| `[application] supervisor` in `beamtalk.toml` | read as a plain name in a file of the project |

Such a stored `fullName` has a price of its own: moving a class to another package breaks it, which a short name survives.

### 6. Native code

Native code that builds a value by hand writes the class's name into it. `yaml` has one such line, `#{'$beamtalk_class' => 'YamlMapping', …}`. If a package with such a line gets full names, it breaks without an error: 12 of `yaml`'s 191 tests failed, and 150 of 208 in `ofs`, which only uses `yaml` *(trial)*.

Only packages with full names are concerned. In the 15 packages, native code names a Beamtalk class in three ways:

| | Where |
|---|---|
| a tag, `'$beamtalk_class' => 'X'` or `:=` | `yaml` (1), `announcements` (2) |
| a look-up, `class_named('X')`, also through a function of its own | `oauth`: `OAuthServer`, `OAuthError`, and `HTTPClient` **of another package** |
| the class of an error for display, `beamtalk_error:new(Kind, 'Yaml')` | `yaml`, `ofs`; harmless, but shows the short name |

So the build looks at the native code of a package with full names *and* of every package that can see it, for any atom that equals one of its class names. In a tag or in `class_named(…)` that is an error with the line. Elsewhere, apart from errors for display, it is a warning, because it may be a coincidence (`'Connection'` in an HTTP header) or an argument that ends in a look-up (`oauth`'s `send_class('OAuthError', …)`). A name that is computed is missed.

This limits what a project can do alone: with `oauth` in the graph, `http` can't be in `full` until `oauth` changes. The user can then choose the other package, but only without harm if that is the one being added. If the package with the native code is the new one, the other is in use, and §2 applies: there is no painless way until the author changes the code.

### 7. Hot loading

Run with two loaded packages that each have a `Scope` *(trial, with full names in the sources)*:

- **Reload of one.** A running actor's class gets a new shape version, a migration and a field, then `:sync`. The actor answers with the new code, keeps its count, has the migrated field and is still an instance of its class. The other `Scope` is untouched.
- **A patch at the prompt** changes only its own class, and the ChangeLog names it in full.
- **A release** with `include-compiler = true`: the same patch over `rpc`, and the actor's state is kept.
- **One supervisor** with both as children: one crashes and is restarted, the other keeps its state.

**One thing the trial couldn't show, and it has to be built.** A live patch in a release compiles a class from its stored source, in which `Liquid` is a plain name. A release has no `beamtalk.toml` to say what that means. So the release must carry, in its `.app` files, which packages have full names and what each package can see, and the compiler has to read it there. Without that, a patch in such a release would silently mean another class. It must be tested on a machine that doesn't have the project.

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

The issue's direction goes further: the full name is the identity of *every* class, and nobody writes a line. That is the better end state. Two packages would never clash, a library wouldn't pass a line on to its users, and there would be one kind of name. With this ADR it comes about by itself for libraries that begin later. This ADR doesn't decide it, because changing the names of all classes that exist is a different matter from naming new ones:

- **A cluster during an upgrade.** Old nodes send and expect short names, and their code can't be changed any more.
- **Stored data** of every system has the short names. Once two classes share one, an old value doesn't say which it meant.
- **Native code** of every package with a tag stops working at once.
- **Moving a class to another package** changes its identity. Today it doesn't, so stored data stays readable.
- **The classes of the project** get full names too. Code compiled before a class exists finds it by its short name today, also one that was just typed at the prompt.

A decision needs a trial of these: an old and a new node in both directions, a roll-back, and a way to say what a class was called before. The step here takes nothing away from it. The compiler's part, `fullName`, the tools and the native check are the same. What would still have to change are the names in the systems and data that exist, the classes of applications, and what an application's stored data says.

## Prior Art

**Smalltalk.** Pharo and Squeak have one flat set of names, and packages use prefixes by custom. Squeak has a [proposal for environments](https://wiki.squeak.org/squeak/6219). GNU Smalltalk has [namespaces](https://raw.githubusercontent.com/gnu-smalltalk/smalltalk/master/doc/gst.texi) (`Smalltalk.Tasks.MyTask`), and an import is written per file. GemStone resolves a name through [a list of dictionaries](https://docs.gemtalksystems.com/GemStone64/3.7.x/GS64-ProgGuide-3.7/3-Symbols.htm) where the first match wins; that is what ADR 0070 rejected as silent shadowing. [Newspeak](https://bracha.org/newspeak-modules.pdf) has no global names at all: a module is given the classes it uses. That is the cleanest answer, and a different language.

**BEAM.** One module per name. Erlang can [report clashes](https://www.erlang.org/doc/apps/kernel/code.html) (`code:clash/0`) but not solve them. Elixir says that a library [should prefix its modules](https://elixir.hexdocs.pm/code-anti-patterns.html); [`alias`](https://elixir.hexdocs.pm/alias-require-and-import.html) shortens a name in a file, and `inspect` shows `Foo` for the atom `Elixir.Foo`. Gleam refuses two packages with the same module name. None of them lets a user fix a clash. Our modules already carry the package, so we are better placed than they are.

**Others.** In Java a class is its package and its name: [`getName` gives the full one and `getSimpleName` the short one](https://docs.oracle.com/en/java/javase/21/docs/api/java.base/java/lang/Class.html). An ambiguous name is an error only where it is used. We take both ideas, but leave `name` short, since programs use it so. Rust hides [the crate in the symbol](https://doc.rust-lang.org/rustc/symbol-mangling/v0.html), so two crates never clash, and lets the user [rename a dependency in the manifest](https://doc.rust-lang.org/cargo/reference/specifying-dependencies.html). `[names]` is close to that; it takes the package's name instead of a new one. `full-names` is Rust's first idea, made visible. Go names the import [in each file](https://go.dev/ref/spec). Ruby had no answer for 30 years and now tries [`Ruby::Box`](https://docs.ruby-lang.org/en/4.0/language/box_md.html).

Where a user can fix a clash, the full name is the identity and the short one is bound locally. This ADR does that for new libraries, and for the packages that a project picks.

## User Impact

**Newcomer.** In an application, one's own classes look as they do now. Classes of a newer library show as `liquid@Scope` at the prompt, which also says where they come from. On a clash of two older packages the error says which line to write.

**Smalltalk developer.** No imports and no prefixes. But a class's name is no longer enough to know it by, and `Beamtalk classNamed: #Scope` answers one of two.

**Erlang/Elixir developer.** Modules keep their names. For a package with full names, the tag of a value and of an actor reference is `'liquid@Scope'`, which matters to code that matches on it. `observer` and supervisor children show the full name.

**Operator.** Nothing changes for a system without the line. With it, logs say which `Scope`. The line on a package already in production is a rename and has to be planned as one.

**Package author.** With a new library: finds the line in `beamtalk.toml` and need not think about other packages' names. With an existing one: need not do anything, and can't prevent that a project gives it full names. Code that compares `class name` works either way. Code that stores a name and looks it up again should use `fullName`.

**Tool developer.** Has to accept `@` in a class name, which MCP, the language server, the CLI and VS Code refuse today, and must not take `name` for a key.

## Steelman Analysis

**Do nothing.** *Operator:* "One name, one class. I can grep for it. You want a second kind of name for one clash in 703 classes." *Smalltalk developer:* "Pharo has lived with prefixes for decades, with thousands of packages." *Language designer:* "You have a clear error and `[overrides]`. Wait until someone complains twice." This is the strongest case, and it rests on there being few packages.

**`[rename]`.** *BEAM developer:* "A compile step, and that's it. `LiquidScope` is an ordinary name: no `@` in any tool, no `fullName`, no second meaning of `name`." It costs about two thirds.

**Full names for everybody, now.** *Language designer:* "You build two kinds of identity and explain both, to avoid one hard release. All packages are yours now. In two years there will be data and native code of others." *Library author:* "And my older library stays the odd one."

**Only the project's line.** *Smalltalk developer:* "`Counter` should be called `Counter`. Let those who have a clash see an `@`, and nobody else."

**`internal` first.** *Library author:* "Most classes that clash are nobody else's business. Hide those, and there is nothing to choose."

**Imports per file.** *Python or Java developer:* "I want to see at the top of the file where `Scope` comes from."

**Where they disagree.** The first two say that this is too much for a clash that is gone already, the third that it is too little for the direction. If packages by others are far away, the first is right. If they come soon, a library that begins today should have full names, and each month of waiting adds one that hasn't.

## Alternatives Considered

### Do nothing
Prefixes by custom, and `[overrides]` with a changed copy for a clash. Free, and the error could at least mention the copy. Not chosen because keeping up a fork by hand is a poor answer to "two packages use the same word". It is the right choice if the aim (settling a clash alone) isn't worth about 15 pull requests.

### Only the project decides
The previous version of this ADR: `[names]` in the project, nothing in the package. Smaller, but the same class is then `Scope` in one project and `liquid@Scope` in another, each user of a library has to repeat the line, and every new package goes on adding short names. The project's line is still needed, for two packages that exist.

### Full names for each package that is new *to a project*
The tool gives full names to whatever is added, and writes those that stay short into a list. Every system avoids clashes from now on, whatever the authors do. But a class again has two identities, by when a project added the package. Its author can't say what it is called, and every native tag of every older package breaks on the day it is added somewhere. The package's own line has none of that.

### Rename a class in `beamtalk.toml`
```toml
[rename]                         # not proposed
"liquid@Scope" = "LiquidScope"
```
The compiler builds `liquid` as if its author had written `LiquidScope`. Tried by hand with a changed copy: builds and runs.

For: nothing changes in the runtime or the tools, only one class gets another name, and one line is not much for one clash.
Against: a new name to invent for each clash, which is in no documentation. `class name` answers `#LiquidScope`, so code in the package that compares it breaks. Native tags, live patches in a release, `:sync` and `--upgrade-from` need the same care as here. Beyond the compiler's part, nothing of it remains if full names come for all. 6 to 9 pull requests, against 10 to 14 here.

### Let a command keep the copy
Today's way out is a copy with another name under `[overrides]`, and its only fault is the upkeep. A command could do that: copy the package, rename the class with the existing rename (ADR 0114), write the line, and do it again on `deps update`.

For: no change to identity, runtime or tools; works for any class. Perhaps 2 to 4 pull requests. **It is the cheapest way to let a user settle a clash alone.** Not tried: whether the rename works without a workspace, and what it does with names in native code and strings.
Against: the invented name and the copy in each project, a merge that can fail, and it doesn't lead further.

### Full names for every package at once
What this ADR first proposed. A review found that it breaks a cluster during the upgrade and live patches in releases as it was written, and that it makes old data ambiguous exactly when two classes share a name. See [above](#full-names-for-every-package-later).

### `internal` classes only, or first
The issue's first idea. It didn't help in the case that started this (`liquid` renamed the class instead):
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
- Libraries that begin with full names never clash, with each other or with older ones. Neither author nor user has to do anything, and their classes have one identity everywhere.
- A clash of two older packages is settled by the user with one line, without a fork and without the author.
- Adding a package this way changes the identity of no class that exists.
- Everything that exists stays as it is. Nothing has to be migrated.
- The work in the compiler, `fullName` and the tools is also what full names for all would need.

### Negative
- **About 15 pull requests, and no clash today that needs them**, in the compiler, the runtime and all tools.
- **Two kinds of packages**, for as long as those with short names live. One has to look, or know, whether a class is `Scope` or `ofs@Scope`.
- **With the project's line, two identities for one class**: `Scope` in one project and `ofs@Scope` in another, in logs, bug reports and stored data. Two such projects can't exchange its values. And each user of a library that needs two older packages has to write it.
- **More `@` to read.** Everything from a newer library shows with its package.
- **A package can't be split or moved freely.** A class that moves to another package gets another identity, and stored data doesn't follow.
- **A project that adds a package has to change its own lines** that name the class both have. An update of a dependency can make a plain name ambiguous too, and then the build stops.
- **A clash between two packages already in use has no painless answer** (§2).
- **`class name` isn't unique any more.** A handler that compares it with a symbol also accepts another package's class. A package that looks up its own class with `classNamed: "Scope"` can get the other's, and a user can't fix that.
- **What `printString` answers depends on the project.** A package that compares it can break where its author doesn't see it.
- **`full` on a package whose classes are named in native code doesn't work** until that code changes, also if it is in a third package (`http` and `oauth`). If that is the package being added, there is no painless way for the user (§2).
- Some generated names have a limit of 255 characters, with an existing way out for longer ones.

### Neutral
- A new class in the standard library can still clash with a package's.
- Classes made with `ClassBuilder` or loaded without a package keep their short names, and clash as today.

## Implementation

Counts come from reading the code and are rough.

**Step 0: useful whatever is decided; approved and under way, BT-7398** (3 small PRs)
- `package@Class` in annotations and type patterns.
- The clash error mentions `[overrides]` with a changed copy.
- One function that finds a class for a text, for `classNamed:`, `:help` and the tools. One of them drops the package today.

**The rest waits for an occasion**: the first package by somebody else, or a clash that can't be settled by a rename. Waiting has a price: libraries begun meanwhile have short names. Then, before step 1:

**A throwaway trial of the riskiest part.** The rules of §4 are the part of this ADR that changed most in review, so they stay open until this trial. Otherwise the first real program with plain names would run only after about ten pull requests. It has to show that
- the rules of §4, applied to the unchanged sources of five packages, give the same Core Erlang as the sources that were rewritten for this ADR;
- a patch of `liquid@Scope` beside `ofs`'s changes the right class, in a workspace and in a release on a machine without the project;
- protocols and type aliases work like classes, and a method from a protocol of another package keeps its meaning.

**Step 1: the compiler knows which class is meant** (L, 3–4 PRs). One pass after parsing gives each class name its package by §4, for every package, and semantic analysis and types carry the pair. Code generation still emits the short name. All the places listed in §4 pass both inputs. `package@Class >>` at the prompt. *Tests: `ci:core-diff` without a difference; the rules of §4 over generated package graphs, `internal` included; a package's source means the same whichever packages have full names.*

> **Exit.** `[rename]` could be built on this step instead, in 3 to 5 PRs.

**Step 2: names in the runtime** (M, 2–3 PRs). `name`, `fullName`, `classNamed:` and `class_named/1` as in §5, the places in the standard library, each one looked at, and the code that takes one text for both a class and its source (patches, ChangeLog). *Tests: two children of one supervisor and two JSON mappings, with one short name.*

**Step 3: tools** (M, 2–3 PRs). All 15 checks in MCP go through one function, `is_valid_class_name`, as do those of the language server and the CLI, so accepting `@` is one small PR (VS Code has a check of its own). The rest is what they send and key by: the IDE's addresses and drafts, "go to definition", `beamtalk doc`, BUnit.

**Step 4: `full-names` and `[names]`** (L, 3–4 PRs), in one release and only after steps 1 to 3. Both lines, and `beamtalk new`. They go into the stamp by which a built dependency is judged fresh, for every package that can see one with full names. The changed check for clashes on all surfaces (`docs/development/surface-parity.md`), the class names in `beamtalk.toml` itself (`[application] supervisor`), the native check, the refusal in `:sync`, `--upgrade-from` and `shapes.json` (class names and field types), and the names a release carries for live patches. *Tests: everything this ADR marks as trial, as permanent tests; protocols and aliases; a package that subclasses and conforms across the line; a live patch in a release on a machine without the project; `liquid` 0.1.0 with `ofs` 0.1.0.*

Together 13 to 17, or 10 to 14 without step 0. For comparison, `[rename]` is step 1 and 3 to 5 more, and a command that keeps a copy 2 to 4. Full names for all would come on top of this, with at least the work on nodes, stored data and former names.

## Migration Path

Nothing changes without one of the lines.

- **`full-names` in a dependency** is an unknown key for an older Beamtalk. It would ignore it with a warning and build the package with short names, so with another identity. A package with the line must therefore set `min-beamtalk`, which an older one obeys unless `BEAMTALK_ALLOW_OLDER_TOOLCHAIN` is set. The line without `min-beamtalk` is an error in every build, not only in `publish`, since a package can come from git or a path.
- **`[names]`** in the project's own `beamtalk.toml` is an unknown table for an older Beamtalk and an error there. In a dependency's it has no effect.
- **An existing library** that wants full names takes a new series and says in its notes that stored data and running systems are concerned.

## Questions for the owner

1. **Accept the direction, with nothing built beyond step 0 for now?** That is the recommendation. The rest waits for the first package by somebody else, or a clash that a rename can't settle, and begins with the throwaway trial. An equal choice, if this is only about settling a clash and not about where the language should go: step 0 and a command that keeps a renamed copy, 2 to 4 pull requests more, and none of the rest.
2. **Who decides?** Recommended: the package, with `beamtalk new` writing the line into libraries, and the project's line for older packages. The others: only the project, or full names for all at once.
3. **Is it worth the work that a user can settle a clash alone**, instead of waiting for an author?
4. **May `:sync` refuse a change of a loaded package's names** and ask for a restart of the workspace? It is the one thing here that hot loading doesn't do.
5. **`class name` stays `#Scope`, with `fullName` beside it, while `printString` shows `liquid@Scope`?**
6. **Is an ambiguous plain name an error in one's own files, and does one's own class win over a dependency's with a warning**, as recommended? `willow` would have to change 41 lines once if it had both. The alternative is that one package wins silently.

## References
- Issues: BT-7389 (this), BT-7390 (`internal` in our packages), BT-7391 (`internal field:`), BT-7398 (step 0), BT-5786, BT-5800, BT-7121, BT-7106, BT-4271, BT-4375
- ADRs: [0070](0070-package-namespaces-and-dependencies.md) (packages), [0071](0071-class-visibility-internal-modifier.md) (`internal`), [0123](0123-versioned-state-migration.md) (shapes and migration), [0152](0152-remove-cross-file-extension-methods.md) (no methods from other files), [0114](0114-class-and-method-rename.md) (rename), [0125](0125-otp-releases-and-upgrade-compatibility.md) (releases), [0126](0126-distribution-location-transparent-actors.md) (nodes), [0158](0158-class-row-as-single-store-for-class-facts.md) and [0167](0167-remove-the-per-class-process.md) (what a class is at run time), [0171](0171-registry-pin-is-a-lower-bound.md) (`[overrides]`)
- [Evidence](0174-class-known-by-package-and-name-evidence.md), [Package management](../beamtalk-packages.md)
