# ADR 0174 Evidence: Two Packages with a Class of the Same Name

What was tried, measured and only read for [ADR 0174](0174-class-known-by-package-and-name.md). The trials, counts and measurements are a snapshot of 2026-12-29 that is not kept up to date. Four sections belong to the decision and change with the ADR: [special cases of plain names](#plain-names-special-cases), [places that compile](#places-that-compile), [places that take or give a name](#places-that-take-or-give-a-name) and [tests for each step](#tests-for-each-step). None of the trial's code is in the repository.

## Setup

- **"Today"** is the installed Beamtalk 0.12.0-edge+4a7f856.
- **"Trial"** is `main` at 7159915 with a throwaway change of about 25 lines in `beamtalk-core` and none in the runtime. The lexer reads `liquid@Scope` as one name, the parser's checks for a capital letter look at the part after `@`, and so does the check of the file name. Everything behind the parser then takes the full name for the class's name, and the emitted atom is `'liquid@Scope'`.
- **What the trial leaves out:** turning a plain name into a full one. The sources were written with full names, by hand or by a script.
- OTP 28, Linux, a shared cloud machine with 4 virtual CPUs.
- The packages are at their `main` of the morning of 2026-12-29 (`liquid` 35fca1a). Later that day `liquid` renamed its helpers (bea67b7), and `Scope` no longer clashes there. The published 0.1.0 has it.

## All 15 packages, later on 2026-12-29

A second count, of the 14 packages in the registry and `willow`, each at its `main`: 748 classes. `DirectoryLock` and `LoadedCode` (`exdura`, `willow`) are the only names used twice. `internal`: liquid 24 of 28, ofs 9, agents 5, catalina 4, mint 1, oauth 1.

Native code (`.erl`) that names a class of a package: a tag in `yaml_native.erl:1419` and `announcements_recording_announcer.erl:33,43`; look-ups in `oauth_provider_worker.erl:471,480` (through its own `send_class`) and `:730` (`HTTPClient`, of `http`); the class of an error for display in `yaml_native.erl` and `ofs_native.erl:133`.

## Six bugs

They came from the short name as the key, and all are fixed: a dependency's class silently replaced the project's (BT-5786), two dependencies clashed unseen (BT-5800), `json@Ctr` answered with another package's class (BT-7121), a new class under an old name replaced a renamed one's code (BT-7106), a direct call went to the wrong class (BT-4271), and compiling a dependency merged two classes of one name (BT-4375).

## Plain names: special cases

Part of the proposed rules (ADR, §4), and open like them until the trial.

- **`test/`**: a file in `src/` never means a class in `test/`. A file in `test/` sees `test/`, then `src/`, then the rest. A test class with the name of a class that the package can see stays an error, as today.
- **A method that comes from a protocol** (ADR 0127) is read as a file of the protocol's package, as today. One class can so contain methods of several packages.
- **A file outside any project** that is loaded into a workspace is read as a file of the workspace's project.

## Places that compile

Each needs what the file's package can see and which packages have full names. They are: `build`, `check`, `lint`, `test` and `run`, the build of a dependency, `:sync`, `reload` and `Workspace load:`, expressions and patches at the prompt, `compile:source:`, `newClass:at:`, rename and `Workspace changes revert:`, the MCP tools that save or lint, diagnostics and the language server, the doc tests, and a live patch in a release (§7).

## Native code

How native code in the 15 packages names a Beamtalk class:

| | Where |
|---|---|
| a tag, `'$beamtalk_class' => 'X'` or `:=` | `yaml` (1), `announcements` (2) |
| a look-up, `class_named('X')`, also through a function of its own | `oauth`: `OAuthServer`, `OAuthError`, and `HTTPClient` **of another package** |
| the class of an error for display, `beamtalk_error:new(Kind, 'Yaml')` | `yaml`, `ofs`; harmless, but shows the short name |

## Places that take or give a name

Proposed with §5 of the ADR:

| Place that takes or gives a class's name | Then |
|---|---|
| Stored by a program (activities in `exdura`) | `fullName`, to be changed by its author |
| Default id of a supervisor's child, cache keys, order of classes | the identity: short for a package with short names, so unchanged there |
| `className` in `ClassLoaded`, `ClassRemoved`, `ChangeEntry`, `NodeShapeSkew` and other events | the identity, likewise |
| `RetryPolicy nonRetryableErrors:` | accepts both; a short name matches every class that has it |
| `conformsTo: #P`, `usesProtocol: #P` | as `classNamed:`; and an unknown protocol answers `false` without a word today; the prompt should say so |
| `ClassBuilder name:` | short names only; `@` is refused |
| `[application] supervisor` in `beamtalk.toml` | read as a plain name in a file of the project |

## Tests for each step

- **Step 1:** `ci:core-diff` without a difference; the rules of §4 over generated package graphs, `internal` included; a package's source means the same whichever packages have full names.
- **Step 2:** two children of one supervisor and two JSON mappings, with one short name.
- **Step 4:** everything this ADR marks as trial, as permanent tests; protocols and aliases; a package that subclasses and conforms across the line; `:sync` and `--upgrade-from` refuse each change of identity (the names of a package, a class that moves in, one that moves out), and running actors go on, also after a `reload`, a `Workspace load:` and a patch that follow a refused sync; a live patch in a release on a machine without the project; `liquid` 0.1.0 with `ofs` 0.1.0.

## Prior art

**Smalltalk.** Pharo and Squeak have one flat set of names, and packages use prefixes by custom. Squeak has a [proposal for environments](https://wiki.squeak.org/squeak/6219). GNU Smalltalk has [namespaces](https://raw.githubusercontent.com/gnu-smalltalk/smalltalk/master/doc/gst.texi) (`Smalltalk.Tasks.MyTask`), and an import is written per file. GemStone resolves a name through [a list of dictionaries](https://docs.gemtalksystems.com/GemStone64/3.7.x/GS64-ProgGuide-3.7/3-Symbols.htm) where the first match wins; that is what ADR 0070 rejected as silent shadowing. [Newspeak](https://bracha.org/newspeak-modules.pdf) has no global names at all: a module is given the classes it uses. That is the cleanest answer, and a different language.

**BEAM.** One module per name. Erlang can [report clashes](https://www.erlang.org/doc/apps/kernel/code.html) (`code:clash/0`) but not solve them. Elixir says that a library [should prefix its modules](https://elixir.hexdocs.pm/code-anti-patterns.html); [`alias`](https://elixir.hexdocs.pm/alias-require-and-import.html) shortens a name in a file, and `inspect` shows `Foo` for the atom `Elixir.Foo`. Gleam refuses two packages with the same module name. None of them lets a user fix a clash. Our modules already carry the package, so we are better placed than they are.

**Others.** In Java a class is its package and its name: [`getName` gives the full one and `getSimpleName` the short one](https://docs.oracle.com/en/java/javase/21/docs/api/java.base/java/lang/Class.html). An ambiguous name is an error only where it is used. We take both ideas, but leave `name` short, since programs use it so. Rust hides [the crate in the symbol](https://doc.rust-lang.org/rustc/symbol-mangling/v0.html), so two crates never clash, and lets the user [rename a dependency in the manifest](https://doc.rust-lang.org/cargo/reference/specifying-dependencies.html). `[names]` is close to that; it takes the package's name instead of a new one. `full-names` is Rust's first idea, made visible. Go names the import [in each file](https://go.dev/ref/spec). Ruby had no answer for 30 years and now tries [`Ruby::Box`](https://docs.ruby-lang.org/en/4.0/language/box_md.html).

## The nine packages of the trial

Classes in `src/`. "Named after it" counts classes that begin with the name of their package or product (`HTTP`, `H2`, `Exdura`, `Factory` and so on).

| Package | Classes | `internal` | Named after it |
|---|--:|--:|--:|
| agents | 17 | 0 | 2 |
| buccaneer | 63 | 0 (4 methods) | 18 |
| catalina | 21 | 0 | 3 |
| exdura | 64 | 0 | 6 |
| http | 19 | 0 | 15 |
| liquid | 22 | 0 | 2 |
| ofs | 71 | 0 | 2 |
| willow | 424 | 0 | 9 |
| yaml | 2 | 0 | 2 |
| **Together** | **703** | **0** | **59** |

Names in two packages: `Scope` (`liquid`, `ofs`), `DirectoryLock` and `LoadedCode` (`exdura`, `willow`), and the type alias `RunEnd` (`exdura`, `willow`). `willow` does not depend on `exdura`.

At the commit used here `liquid` had no prefixes yet: `AstNode`, `Parser`, `Lexer`, `Token`, `Scope`.

`willow` names `ofs`'s `Scope` in 41 lines of 16 files, `src/` and `test/` together, not counting comment lines (`grep -w Scope`).

Class names as data: `class name` occurs in 46 lines of `src/` (`willow` 30, `exdura` 9, `ofs` 4, `agents` 3). `classNamed:` occurs in 4, all in `exdura`, which stores the names of activities. 

## Tried with today's version

| | Result |
|---|---|
| A project with `liquid` and `ofs` | the clash error, as quoted in the ADR |
| `internal` on `liquid`'s `Scope` | E0402, "appears in public signature of 'AstNode >> render:'". `check` passes with 19 of 22 classes `internal` and one field's type `List(AstNode)` made `List` |
| `internal` on `ofs`'s `Scope` | E0402 for a field of `Factory` and for `Factory >> scopeOf:` |
| `[overrides]` with a copy of `liquid` whose class is `LiquidScope` | builds and runs |

## Tried with the trial version

Three small packages: `liquid` and `ofs`, each with an `internal` `Scope`, and an `app` that depends on both.

**Side by side.** Both load, and so does a third `Scope` of the app itself. Sends, `isKindOf:` and type patterns tell them apart, and both work as keys of a Dictionary. `Beamtalk classNamed: #'ofs@Scope'` finds the class and `#Scope` answers `nil`. `liquid@Scope new` works at the prompt although the class is `internal`; the same in a file of `app` is E0401. A wrong argument warns "expects liquid@Scope, got Scope".

**Reload.** With an actor of `ofs@Scope` at count 1, the source got `shapeVersion: 2`, `migrateFromV1:` and a new field. After `:sync` the same actor answers with the new code, counts on to 2, has the migrated field, and `isKindOf:` its class is `true`. `>>` on one of the two classes changes only that one. The ChangeLog has `liquid@Scope>>who` and `ofs@Scope>>who`.

**A change of identity.** The source of `ofs` was changed from `ofs@Scope` to `Scope` under a running actor, then `:sync`. State is kept, `a class` still says `ofs@Scope`, and `isKindOf:` its class is `false`.

**A release** with `include-compiler = true` and the actor under a supervisor: starts; a live patch over `rpc` changes `ofs@Scope` only; the actor's state is kept. `shapes.json` has both classes.

**An upgrade check** (`--upgrade-from`) with a field that changed its type and no new shape version. Old and new release with the same names: "field `extra` retyped (String → Integer)". Old with `Scope`, new with `ofs@Scope`: "Removed classes: Scope", and nothing about the field.

**One supervisor** with both classes as children, both actors:

```text
> sup children
#(Actor(liquid@Scope, 0.953.0), Actor(ofs@Scope, 0.954.0))
> sup which: Ofs scopeClass
Result ok: Actor(ofs@Scope, 0.954.0)
```

After a crash of the first it was restarted, and the second kept its count. The log has the ids `liquid@Scope` and `ofs@Scope`.

**A stored value** (`Binary serialize:`) with the tag `Pair`, read where only `liquid@Pair` exists: "Binary data is invalid or contains unknown atoms".

**A class defined at the prompt** of a project has no package (`Foo class packageName` is `nil`). One made with `Workspace newClass:at:` has the project's.

### Real packages

A script rewrote 180 classes and 4230 uses of them in five packages to full names, and `beamtalk test` was run before and after, both with the trial version:

| Package | Before | After | After one more change |
|---|--:|--:|---|
| liquid | 248 of 248 | 248 of 248 | |
| catalina | 201 of 204, 3 skipped | the same | |
| yaml | 191 of 191 | 179 | 191, with the tag in `yaml_native.erl:1419` changed |
| ofs | 208 of 208 | 58 | 208, with the same change |
| exdura | 876 of 876 | 866 | the 10 compare `class name` with a symbol such as `#WaitTimeoutError` |

`exdura` used the published `http` with short names, so both kinds were in one system. It also names its supervisor in `beamtalk.toml`; with the short name there the build stopped with "Cannot find compiled module for supervisor class", so the manifest has to go through the same rule as the source.

**The case that started this.** A project with the rewritten `liquid`, `ofs` and `yaml` and the class `Page` of the ADR (`liquid@Liquid` for `Liquid`): `Page render:with:` answers `Result ok: "Hello Ada"`, and `Page countStages: ofs@Scope new` answers 0.

### Full names for one package only

**The same project, with `liquid` alone rewritten.** `ofs` and `yaml` are their unchanged sources, and `Page` says `liquid@Liquid` and plain `Scope`. Same answers. The 208 tests of `ofs` pass.

**Adding a package to a running workspace.** Small packages again; `ofs` has the short name and `liquid` the full one. The workspace runs with `ofs` only, and an actor of its `Scope` is at count 1. A line for `liquid` is added to `beamtalk.toml`, then `:sync`: "Reloaded 0 of 1 files (1 unchanged); dependencies reloaded: liquid". `liquid@Scope new` works; the actor counts on to 2, its class is `Scope`, and `isKindOf:` that class is `true`.

### Measurements

A package with a value, its superclass and an actor, built with `--optimize`, in two copies that differ only in the names. Receivers come through an untyped method, so that sends are dynamic. Best of five loops of 300 000 (20 000 for the actor), in ns per iteration, loop included. The two copies in turns:

| | short 1 | full 1 | short 2 | full 2 | short 3 | full 3 |
|---|--:|--:|--:|--:|--:|--:|
| Send | 107.8 | 109.0 | 106.0 | 107.8 | 133.1 | 112.1 |
| Inherited | 108.8 | 109.2 | 106.1 | 110.9 | 135.5 | 111.6 |
| `new` | 53.1 | 53.3 | 52.4 | 53.2 | 52.8 | 54.0 |
| Class-side send | 495.3 | 489.0 | 499.3 | 493.6 | 492.5 | 502.5 |
| `isKindOf:` | 144.8 | 144.6 | 146.1 | 143.3 | 144.7 | 147.1 |
| Type pattern | 42.0 | 40.8 | 40.9 | 40.7 | 41.1 | 41.2 |
| Send to an actor | 2781 | 2729 | 2581 | 2567 | 2757 | 2745 |

Start: the whole command `beamtalk run Probe run` in `ofs` with `yaml`, already built, five times in turns. Short: 2384, 2467, 2488, 2451, 2385 ms. Full: 2442, 2413, 2376, 2423, 2425 ms.

## Only read, not tried

- The rules by which a plain name is resolved, `[names]`, and `fullName` with a short `name`. They don't exist. In the trial `name` was the full name, so it doesn't show what breaks when two classes answer the same `name`.
- A live patch, in a workspace or a release, whose source has plain names of a package with full names.
- Two nodes, one with old and one with new names, and any reading of old names.
- MCP, the language server, the IDE, VS Code, `beamtalk doc`.
- Rename and refactoring of a class with a full name. They use one text both as key and as source.
- Protocols and type aliases of two packages with the same name.

An independent review of a first version, which gave every package full names, found the last of the gaps about `name` and about live patches, and most of what the ADR lists under "Full names for every package: later". It read the code of the live patch, the wire format and the standard library, and ran today's version.

It then reviewed the present version, and found that the project's line must not change what a library's source means, that `fullName` has to be full for every package, and the alternative of a command that keeps the copy. A review for the owner then brought the package's own line, the two inputs of a compile and the survey of native code, and a fourth reviewer the present rules for plain names and for the prompt.

The counts of places to change in the ADR (compiler, runtime, tools) come from a reading of `main` at 7159915 and are ±20%.
