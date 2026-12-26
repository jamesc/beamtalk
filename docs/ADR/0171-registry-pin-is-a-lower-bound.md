# ADR 0171: A Registry Pin Means "At Least This Version" Within a Compatible Series

## Status
Accepted (2026-12-26), BT-7219. The rule and `[overrides]` are built (BT-7221); the checks in `publish` are not yet.

Replaces the version policy of [ADR 0070](0070-package-namespaces-and-dependencies.md) ("different versions … is a resolve error") for registry dependencies, and answers the question that [ADR 0073](0073-package-distribution-and-discovery.md)'s amendment left open, whether ranges are ever supported: no.

## Context

A registry dependency names one exact version, and a package may appear once in the graph. If two packages name different versions, the build fails, however small the difference. Run on 2026-12-26 with 0.11.0-edge+5738df0, for a project with `buccaneer = "0.1.14"` and `http = "0.4.0"`, both the newest release:

```text
  × Version conflict for dependency 'buccaneer':
  │   Version '0.1.13' required (from registry: 0.1.13, by 'http')
  │   Version '0.1.14' already resolved (from registry: 0.1.14, by 'app')
```

Our packages are stacked: `catalina` and `hpack` are used by `buccaneer`, `buccaneer` and `mint` by `http`, and `http` by `linear`, `oauth` and `exdura`. A fix in `catalina` therefore reaches a user of `linear` only after `buccaneer`, `http` and `linear` have each had a release. Some of those releases change nothing else: the notes of `mint` 0.2.3 say "Depends on hpack 0.1.2 instead of 0.1.1 … No API or behaviour change".

How often that matters, from the manifests of all 97 releases in the registry on 2026-12-26, 19:44 UTC:

| | Exact pins (today) | The new rule |
|---|---|---|
| Days from 9 November to 26 December on which the newest releases of all packages did **not** fit together | 34.8 of 47.8 | 2.9 of 47.8 |
| Projects with two of `linear`, `oauth`, `exdura`, `http`, `buccaneer`, `mint`, `catalina`, `hpack`, in any two published versions, that resolve | 782 of 2295 | 1985 of 2295 |

Every one of the 782 pairs that resolve today gets exactly the same versions under the new rule.

This was computed from the manifests, dating a release by its tagged commit; it says that the versions resolve, not that the code works. The bot that opens pull requests for new dependency versions was not switched on in that time, so the first row does not show that a bot would fail.

## Decision

### The rule

**The version a package names is the lowest it accepts. The graph uses the highest version that any manifest in it names, if all of them are in one compatible series. Otherwise it is today's error.**

The manifest looks as it does now (`http = "0.4.0"`). There are no ranges and no `"latest"`. A version that nobody in the graph names is never taken, so a release published today changes no build until someone writes it down. The result depends only on the manifests; the lockfile saves the work of finding it again. This is close to what Go calls [minimal version selection](https://research.swtch.com/vgo-mvs); the difference is below.

For a project with `http = "0.3.11"` and `linear = "0.1.4"` (which names `http` 0.3.6):

```text
$ beamtalk deps update
  http    0.3.11
  linear  0.1.4
  …
```

With `linear = "0.1.5"`, which names `http` 0.4.0, it is still an error, because 0.3 and 0.4 are different series:

```text
  × Version conflict for dependency 'http':
  │   'linear' 0.1.5 needs 0.4.0 or a later 0.4 release
  │   'app' needs 0.3.11 or a later 0.3 release
  │   These series are not compatible. `beamtalk deps upgrade http` moves your own pin.
```

So a fix in `catalina` reaches a user of `linear` once *somebody* in the graph names it. That can be the user, with one line for a package they do not use themselves (`catalina = "0.2.12"`), on the day of the release. Without that line they wait for the packages in between, as today. The line gets old: when `buccaneer` later moves to `catalina` 0.3, it causes a conflict. `deps list` therefore says when another package in the graph names the same or a higher version, so that the line no longer changes anything: `catalina  0.2.12  (also needed by buccaneer 0.1.15)`. Whether to remove it is up to the user, who may use the package directly.

**With a lockfile**, only the locked versions are read. If, for every package, the highest version named is the locked one and all versions named are in the same series, that is the answer. This keeps today's promise that a project with a complete lockfile builds without the index and, once the locked commits are there, without a network. A version that lost is not in the lockfile and is not needed: deleting its tag breaks no locked build. The price is that a circle (see below) through a version that is not locked goes unnoticed until the project is resolved anew, for example by `deps update`, and is an error only then. That is accepted: the locked versions do meet every requirement.

**Without one, or when it does not match**, start with the project's own versions. Walk the graph with the versions chosen so far, and for each package take the highest version named on that walk. Repeat, each time from scratch, until a walk gives the versions it started with, then check the series.

A version that lost has no say, in either direction. `http` 0.3.2 names `mint` 0.1.0 and 0.3.3 names 0.2.1; when 0.3.3 wins, 0.1.0 must not cause a conflict. And if a release goes back to an older dependency because the newer one was bad, the newer one must not stay chosen. Go differs here: it also counts what the losing versions name, and has no conflict to avoid, because there the highest version simply wins.

**There is one answer, and the steps end,** if the packages do not depend on each other in a circle, counting every version that was read. Then the packages can be put in an order in which each one comes after those that name it, and each round settles at least the next one. With a circle neither holds. Say `a` 0.1.0 names `b` 0.1.0 and `c` 0.1.0, `b` 0.1.0 names `c` 0.1.1, `c` 0.1.0 names `b` 0.1.1, and the two 0.1.1 name nothing: then `b` 0.1.0 with `c` 0.1.1 is stable, and so is `b` 0.1.1 with `c` 0.1.0. So a circle, of two packages or more, is an error, also when one of its versions lost. The error lists the packages with their versions, says which are only there because they were looked at, and mentions [`[overrides]`](#a-way-out-when-a-raised-version-breaks-a-package). No packages in the registry form a circle over all their versions. None of the 2295 pairs above needed more than four rounds, counting the last one that changes nothing.

### What a compatible series is

- Before 1.0: the same first two numbers (`0.4.x`).
- From 1.0: the same first number (`1.x`).

That is [Cargo's rule](https://doc.rust-lang.org/cargo/reference/specifying-dependencies.html#default-requirements), except that Cargo treats each `0.0.z` as its own series. It is stricter than [SemVer](https://semver.org/#spec-item-4), which promises nothing before 1.0; all our packages are there, so the rule has to say something about it.

### What an author promises

A release in the same series (0.4.0 to 0.4.1, or 1.2 to 1.3) must work for code that worked with the earlier one. It does not:

- remove or rename a public class or method, or accept less than before, or return or raise something that a caller did not have to handle before;
- move a dependency to a new series, because the user's other packages may still need the old one;
- break a system that loads it while it runs. A raised dependency is loaded into a running workspace at the next sync (see [below](#a-running-workspace)), so a changed state of an actor needs its `migrateFromV…:`.

A bug fix may change behaviour that was wrong. A new public class is allowed, but it can still break a user: a running system has one class per name, so it can collide with a class of the project or another package. The release notes should name new classes.

**We have not kept this promise so far**, because nobody relied on it:

| Release | What it did in a patch |
|---|---|
| `mint` 0.2.4 | removed the public method `MintHTTP1 sendLine:` |
| `catalina` 0.2.11 | raises `ListenerError` when the listen sockets cannot open |
| `catalina` 0.2.12 | `Socket shutdown:` takes three symbols instead of any `Symbol` |
| `linear` 0.1.5, `oauth` 0.2.4 | moved `http` from 0.3 to 0.4 |

`beamtalk publish` can check the second point from two manifests. The others need a comparison of the public API with the previous release, which does not exist.

### The project's own pin

It may be lower than what a dependency asks for, and is then raised like any other. The project's `beamtalk.toml` is not edited. The user sees it in these places:

- **When a resolve raises it** (the lockfile changes), once: `http 0.4.0 -> 0.4.1 (linear 0.1.6 needs 0.4.1)`. An ordinary build with an unchanged lockfile stays quiet. `deps add` and `deps update` list every other package that they raised in the same way.
- **The result of a sync**, when the sync raised it. Today a workspace drops what a successful `deps build` prints.
- **`deps list`**, always, also for a package that the project does not name (today it shows only the project's own dependencies): `http  0.4.1  (beamtalk.toml says 0.4.0; raised by linear 0.1.6)`, with fields for it in the JSON.
- **`beamtalk.lock`**, which records the version that was used, as today.

`deps outdated` then compares the newest release with the version *in use*, not with the one written down: a pin of 0.4.0 that is raised to the newest 0.4.1 is up to date, also for `--check`.

### A running workspace

`:sync`, `Workspace sync` and MCP `load_project` need no new rule. They ask the compiler port whether `_build/` was built from what is on disk (`dependency_inputs::is_current`, through `beamtalk_workspace_dependency_sync:build_if_changed/1`); `beamtalk.toml` and `beamtalk.lock` are part of that. A dependency is raised or overridden only by a change to one of them, or to the manifest of a path dependency, which counts too. After the build, `load_changed/3` compares each compiled module with the one this node loaded, whichever package it is in and whoever asked for it. So a raised `catalina` is loaded like one whose pin was edited: actors keep their state, `migrateFromV…:` runs, and it is all or nothing. A test has to hold this for a package that the project does not name itself.

### The other kinds of dependency

- **Git and path.** They have no series: they name one source. A package named from git or a path by one and from the registry by another stays the source conflict it is today (tried with `http` from git at `v0.4.0` and from a path, both with `linear` 0.1.5). The versions that a git or path package names in its own manifest count like all others.
- **`min-beamtalk`.** Only the chosen versions are checked, not one that lost. If a raised version needs a newer Beamtalk, it is today's error, which also says who raised it. The resolver does not fall back to an older version. This will happen: `catalina` 0.2.11 was the first patch with `min-beamtalk = "0.10.0"`.
- **Native (hex) dependencies.** No change. rebar3 resolves them; the first declaration wins, with a warning. So a raised package can lose its newer constraint to the older one of another package.
- **Two registries.** There is only ever one: the project's `[registry]` governs the whole graph, and a dependency cannot choose another.
- **Prereleases.** No change: `mint = "0.2.4-rc1"` is refused. Use a git dependency.
- **`[dev-dependencies]`**, if they come ([ADR 0163](0163-property-based-testing-in-bunit.md)): they must not raise a version that the release then does not have, or the tests test something else than what ships.
- **Retired versions**, if they come ([ADR 0073](0073-package-distribution-and-discovery.md)): naming one gives a warning and never changes the choice, and its entry stays in the index.

### A way out when a raised version breaks a package

The normal way is forward: the author publishes a fix, and the project names it, without waiting for the packages in between.

Until then the project needs a way to say "exactly this one". That is a table that only counts in the project being built, not in its dependencies:

```toml
[overrides]
http = "0.4.0"                      # not 0.4.1, although linear asks for it
buccaneer = { path = "../buccaneer" }  # or a local copy, for the whole graph
```

`deps list` and `deps outdated` mark an overridden package. Go ([`replace` and `exclude`](https://go.dev/ref/mod#go-mod-file-replace)) and Cargo ([`[patch]`](https://doc.rust-lang.org/cargo/reference/overriding-dependencies.html#the-patch-section)) have the same restriction to the main project.

**An override always wins.** It replaces everything the graph says about that package, so it also gets past a series conflict: `http = "0.3.11"` wins over a `linear` that needs 0.4. That is the user's own decision, and it can build something that does not work. So each resolve says so when an override is lower than what a package asks for or in another series: `http 0.3.11 (override; linear 0.1.5 needs 0.4.0)`. `min-beamtalk` is still checked, as it says that the package does not run at all. An override for a package that is not in the graph is an error, since it is a typo or left over. `publish` says that the users of the package do not get its overrides.

The second line of the example also gives something that is impossible today: trying a local change of `http` in a project that also uses `linear`.

## What gets worse

- **A package is built with versions its author never tested.** Today `linear` 0.1.4 always gets `http` 0.3.6. Afterwards it may get 0.3.11, and only the author of `http` has promised that this works.
- **A bad patch release reaches more people.** Today it can be avoided by not naming it. Afterwards one dependency that names it brings it in for everyone above.
- **Reading a manifest no longer tells you what is used.** You need `deps list` or the lockfile.
- **New code reaches a running system without an edit to its line.** Someone raises `catalina` in a library, and the next sync of a workspace that uses the library loads it.
- **A warning can be missed.** Warnings in dependencies are not shown, so if a raised version no longer fits a package's types, the first sign can be a failure while running.
- **Every author has to know the promise.** So far nobody had to.

How real is the first one? I ran existing test suites with raised versions, with the original versions beside them:

| Package | Raised to | Result |
|---|---|---|
| `http` 0.4.0 | `buccaneer` 0.1.14, `catalina` 0.2.12 | 0 of 395 tests fail, the same as with its own versions |
| `linear` 0.1.4 | `http` 0.3.11 and what it uses | 0 of 47 fail, the same |
| `http` 0.3.11 | `buccaneer` 0.1.14, `catalina` 0.2.12, `mint` 0.2.4 | the same 2 of 328 fail with both (IPv6, which the test machine does not have) |
| `http` 0.3.6, `oauth` 0.2.1 | newer `http` stack | not comparable: they do not build on today's Beamtalk with their own versions either |

So none of the broken promises above hurt our own packages. That is three samples from one author, not proof.

## Prior Art

| | Which version | Two incompatible versions |
|---|---|---|
| [Go](https://go.dev/ref/mod#minimal-version-selection) | the highest that any manifest names, also one of a version that lost | Allowed from v2 on, because the major version is part of the import path. For v0 there is no promise, and the highest wins without an error |
| [Cargo](https://doc.rust-lang.org/cargo/reference/resolver.html) | usually the newest published one that fits, kept by the lockfile | Both are built into the program |
| [Hex and Mix](https://hex.pm/docs/usage) | the newest that fits the ranges, kept by the lockfile | An error; the project can set [`override: true`](https://hexdocs.pm/mix/Mix.Tasks.Deps.html) |
| [Gleam](https://gleam.run/documentation/gleam-toml-reference) | ranges in Hex's format, kept in `manifest.toml` | The pages read do not say |
| [rebar3](https://rebar3.org/docs/configuration/dependencies/#dependency-version-handling) | the one closest to the project, "regardless of their versions" | No error by default |

We take Go's choice of version and Cargo's idea of a series. Building two versions, as Cargo does, is not possible here: the BEAM has one module per name.

**Smalltalk: Metacello.** An image also has one version of each project, so the question is the same. Metacello answers it at load time, in the order of loading, and only the direction counts: ["By default, upgrades are allowed"](https://github.com/Metacello/metacello/blob/master/docs/MetacelloUserGuide.md), so a newer version replaces the loaded one, and "by default, downgrades are disallowed". That is the highest version, as here, but without a promise about compatibility. Another repository for the same project is an error, as our source conflict is. The user decides otherwise with `onUpgrade:`, `onDowngrade:` and `onConflict:`, or with [`lock`](https://github.com/Metacello/metacello/blob/master/docs/LockCommandReference.md), after which Metacello "will always use the locked project specification" for dependent projects too, with a warning when something else is asked for. That is `[overrides]`, in the image where we have a line in a file. (The two pages differ on downgrades: the second says that the exception must be handled.) Metacello was read about, not tried. Newspeak was not looked at.

## User Impact

- **Newcomer:** `deps add` of two packages works more often, and no new syntax has to be learned. But `beamtalk.toml` can say 0.4.0 while 0.4.1 is used, and they have to know `deps list` to understand why.
- **Smalltalk developer:** familiar from Metacello: the newer one is taken. But it happens when resolving, not when loading, and nothing asks them as `onUpgrade:` does.
- **BEAM developer:** gets a repeatable result without a solver. But they expect `~>` from Hex, and there is no way to exclude one bad version for the users of a library.
- **Package author:** no more releases that only change a number. But every patch is a promise, and may be loaded into running systems of people they do not know.
- **Operator:** can bring a security fix in `catalina` into an application with one line, on the day it is out. But the versions that run are in `beamtalk.lock`, not in `beamtalk.toml`, so a review has to read the lockfile's changes, and the combination may be one that no author tested.

## Steelman Analysis

**For exact pins, with `deps upgrade` and a bot** (the strongest):
- **Operator:** "Every combination I run was tested by the author of the package on top. You trade that for a promise that five of your own patch releases broke."
- **Package author:** "`deps upgrade` now finds the newest versions that fit in seconds, and says who holds one back. The rest is work for a machine: a bot that releases all dependents within an hour. It was never switched on, so you don't know that it isn't enough."
- What `deps upgrade` solves alone: nobody has to search for a set that fits, and most conflicts in a project with old pins go away. What it cannot do: take `http` 0.4.1, which came out today, in a project with `linear` 0.1.5. No version of `linear` names it, so it has to wait for a release of `linear`.

**For "your own pin decides"** (see below):
- **Newcomer:** "What I write is what I get."
- **Language designer:** "No rounds, no versions that lost, no circle to forbid. One comparison, and the project always knows, because it wrote the line."

**For ranges with a solver:**
- **BEAM developer:** "Everybody on this VM uses `~>` and `mix.lock`. And I can say `!= 0.4.1`, which you can't."

**For `"latest"`:**
- **Newcomer:** "In a notebook or a first project I never want to see a version."

**Tension.** The operator wants to know exactly what runs, and wants a fix today; exact pins give the first and this rule the second. The author wants fewer releases, but gets a promise to keep. The language designer's rule is the simplest, and makes each application repeat what a library could have said once.

## Alternatives Considered

**Your own pin decides within its series.** A version that the *project* names also satisfies every package that asks for a lower one in the same series. Everything else stays exact, as today. It needs one comparison, no rounds, and no version ever changes that the project did not write. Over the same 2295 pairs:

| | resolve |
|---|---|
| Exact pins (today) | 782 |
| Your own pin decides | 1208 |
| The new rule | 1985 |

Where both resolve, the versions are the same. The other 777 pairs all resolve too after one line in the project is added or changed: in 610 the project's own pin is too low, in 167 two libraries disagree about a package that the project does not name. `deps upgrade` could write that line. Its weakness is those 167: a library cannot settle the disagreement for its users, so each application above it carries a line for a package it does not use, and has to keep it up to date.

**The project's own pin always wins, whatever the others ask for** (as in rebar3, or `override` in Mix). Very little to build, and nothing changes without the project saying so. But every project has to list packages it does not use itself, such as `catalina`, and a library cannot solve it for its users. It is worth having as the way out, not as the rule.

**Ranges with a solver** (`http = "~> 0.4.0"`, as in Hex, Gleam and Cargo). The best known, and an author can exclude a bad version. But the result depends on what is published at the time, so only the lockfile makes a build repeatable; a solver has to be built or added; and its errors are hard to explain. A package is just as untested with the versions it gets, and more often.

**`"latest"`.** Shortest to write. The same project builds differently tomorrow, and it says nothing about what works.

**Stay as we are, and let a bot release all dependents.** Every combination was tested by an author, which is the strongest argument for today's rule. The workflow for it exists. But one fix in `catalina` is then three rounds of releases, each with its own tests and merge, and it only works while one person owns all the packages. The table at the top is how it went, although that bot was not switched on.

## Consequences

**Positive:** a patch release can be used on the day it is published, by naming it; releases that change only a number are no longer needed; builds stay repeatable without a solver, and a locked project still builds without a network.

**Negative:** see [What gets worse](#what-gets-worse). Authors also have to think about running systems in each patch.

**Neutral:** a new incompatible series still needs every package in between to move, as it should.

## Implementation

In this order (BT-7221). Each step can be merged on its own; steps 3 and 4 have to be in the same release.

1. **Read a release's manifest without checking it out.** The resolver fetches a package into `_build/deps/<name>` and reads it there, so it cannot look at two versions of one package. `deps upgrade` (BT-7220) needs the same and is built first, under today's rule. Its check of whether versions fit together sits in one function that the resolver also uses. *Tests: with BT-7220.*
2. **Choose versions before fetching.** The resolver computes all versions first, the lockfile first as described, then fetches each package once. The check for circles moves here. No visible change yet. *Tests: the existing resolver tests; a locked project builds without index and network, also when the tag of an unused version is gone, or when a fresh resolve would find a circle; a pin changed to an older series is an error although the lockfile has the highest version.*
3. **Change the rule** in that one function, with the new error text and the line about a raised version. *Tests: own pin too low and too high; two libraries that disagree; another series; a version that lost and named something higher, lower, in another series, or for a newer Beamtalk; the circle above; the same result for every order of the walk, over generated graphs; the pairs of this ADR as a fixture.* What has to change with it:
   - The offline walk (`walk_dependencies` in `beamtalk-project`), which the CLI, the language server and the MCP server share, visits each name once, through the first manifest that names it. It has to collect every requirement.
   - Two places compare the lockfile with the version that a manifest names, and have to compare it with the chosen one: `locked_deps_match`, which would otherwise find every build with a raised version out of date, and the shortcut in `resolve_registry_dep`, which would otherwise drop the locked commit.
   - `deps add` fetches the version it was given and writes it to the lockfile; it has to take the chosen one. So does `deps update <name>`.
   - `deps list`, `deps outdated` and their JSON, and the result of a sync, as described above, with the mark for a line that no longer changes anything. *Tests: each of them in text and JSON; a sync that raises a package the project does not name, with a running actor of it.*
4. **`[overrides]`**, with its messages. *Tests: past a version, past a series, a path, an unused name, `min-beamtalk`, a dependency's own overrides are ignored, a sync after adding one.*
5. **Checks in `publish`**: a patch that moves a dependency to a new series, a missing `min-beamtalk`, and the note about overrides. *Tests: one each.*

## Migration Path

- A project that resolves today gets the same versions: every manifest in its graph names the same one, which is then also the highest.
- The lockfile format does not change, and an existing lockfile stays valid.
- **A team with different versions of Beamtalk.** An older one does not use a lockfile with a raised version. It compares the manifests, stops with today's `Version conflict for dependency 'http'` and leaves the lockfile alone (tried with today's version). That message cannot say that a newer Beamtalk would build it.
- `[overrides]` in the project's own `beamtalk.toml` is an unknown table for an older one, and so an error: ``unknown field `overrides` `` (tried). In a dependency's manifest it is ignored with a warning.
- So a project or package that needs the new rule should set `min-beamtalk`. `publish` can check that.

## Decisions

By the owner, on 2026-12-26:

1. **The rule is right**, although packages are then built with versions that their authors never tested.
2. **A series is `0.4.x` before 1.0**, with the author's promise as written, from now on also for our own packages. (`linear` 0.1.5 would then have been 0.2.0.)
3. **The project's own pin may be raised** without stopping the build, if every place above says so.
4. **`[overrides]` comes with the rule**, in the same release, and always wins, also over a series conflict.

5. **"Your own pin decides within its series" was considered and turned down**, with the numbers above, because a library cannot settle a disagreement for its users.

## References
- Issues: BT-7219 (this), BT-7220 (`deps upgrade`), BT-2977 (registry), BT-6217 (bump workflow), BT-6837 (`min-beamtalk`)
- ADRs: 0070 (version policy), 0073 (registry)
- [Package management](../beamtalk-packages.md)
- Russ Cox, [Minimal Version Selection](https://research.swtch.com/vgo-mvs)
