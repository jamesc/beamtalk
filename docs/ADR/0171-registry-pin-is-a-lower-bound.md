# ADR 0171: A Registry Pin Means "At Least This Version" Within a Compatible Series

## Status
Proposed (2026-12-26), BT-7219. Nothing is built. The questions for the owner are under [Decisions for the owner](#decisions-for-the-owner).

Would replace the version policy of [ADR 0070](0070-package-namespaces-and-dependencies.md) ("different versions … is a resolve error") for registry dependencies, and answer the question that [ADR 0073](0073-package-distribution-and-discovery.md)'s amendment left open, whether ranges are ever supported: no. Both get a note pointing here if this is accepted, not before.

## Context

A registry dependency names one exact version, and a package may appear once in the graph. If two packages name different versions, the build fails, however small the difference. Run on 2026-12-26 with 0.11.0-edge+5738df0, for a project with `buccaneer = "0.1.14"` and `http = "0.4.0"`, both the newest release:

```text
  × Version conflict for dependency 'buccaneer':
  │   Version '0.1.13' required (from registry: 0.1.13, by 'http')
  │   Version '0.1.14' already resolved (from registry: 0.1.14, by 'app')
```

Our packages are stacked: `catalina` and `hpack` are used by `buccaneer`, `buccaneer` and `mint` by `http`, and `http` by `linear`, `oauth` and `exdura`. A fix in `catalina` therefore reaches a user of `linear` only after `buccaneer`, `http` and `linear` have each had a release. Some of those releases change nothing else: the notes of `mint` 0.2.3 say "Depends on hpack 0.1.2 instead of 0.1.1 … No API or behaviour change".

How often that matters, from the manifests of all releases in the registry on 2026-12-26:

| | Exact pins (today) | This proposal |
|---|---|---|
| Days from 9 November to 26 December on which the newest releases of all packages did **not** fit together | 34.8 of 47.9 | 2.9 of 47.9 |
| Projects with two of `linear`, `oauth`, `exdura`, `http`, `buccaneer`, `mint`, `catalina`, `hpack`, in any two published versions, that resolve | 778 of 2245 | 1947 of 2245 |

Every one of the 778 pairs that resolve today gets exactly the same versions under the proposal.

This was computed from the manifests, dating a release by its tagged commit; it says that the versions resolve, not that the code works.

## Decision

### The rule

**The version a package names is the lowest it accepts. The graph uses the highest version that any manifest in it names, if all of them are in one compatible series. Otherwise it is today's error.**

The manifest looks as it does now (`http = "0.4.0"`). There are no ranges and no `"latest"`. A version that nobody in the graph names is never taken, so a release published today changes no build until someone writes it down. The result depends only on the manifests, with or without a lockfile. This is close to what Go calls [minimal version selection](https://research.swtch.com/vgo-mvs); the difference is below.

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

**How it is computed.** Start with the project's own versions. Walk the graph with the versions chosen so far, and for each package take the highest version named on that walk. Repeat, each time from scratch, until a walk gives the versions it started with, then check the series.

A version that lost has no say, in either direction. `http` 0.3.2 names `mint` 0.1.0 and 0.3.3 names 0.2.1; when 0.3.3 wins, 0.1.0 must not cause a conflict. And if a release goes back to an older dependency because the newer one was bad, the newer one must not stay chosen. Go differs here: it also counts what the losing versions name, and has no conflict to avoid, because there the highest version simply wins.

This ends as long as packages do not depend on each other in a circle, which is an error already. Only if one version of `a` uses `b` and another version of `b` uses `a` could the choice go back and forth; the resolver then stops with an error that names the packages. None of the 2245 pairs above did that or needed more than four rounds, counting the last one that changes nothing.

### What a compatible series is

- Before 1.0: the same first two numbers (`0.4.x`).
- From 1.0: the same first number (`1.x`).

That is [Cargo's rule](https://doc.rust-lang.org/cargo/reference/specifying-dependencies.html#default-requirements), except that Cargo treats each `0.0.z` as its own series. It is stricter than [SemVer](https://semver.org/#spec-item-4), which promises nothing before 1.0; all our packages are there, so the rule has to say something about it.

### What an author promises

A release in the same series (0.4.0 to 0.4.1, or 1.2 to 1.3) must work for code that worked with the earlier one. It does not:

- remove or rename a public class or method, or accept or return less than before;
- move a dependency to a new series, because the user's other packages may still need the old one.

A bug fix may change behaviour that was wrong. A new public class is allowed, but it can still break a user: a running system has one class per name, so it can collide with a class of the project or another package. The release notes should name new classes.

**We have not kept this promise so far**, because nobody relied on it:

| Release | What it did in a patch |
|---|---|
| `mint` 0.2.4 | removed the public method `MintHTTP1 sendLine:` |
| `catalina` 0.2.11 | raises `ListenerError` when the listen sockets cannot open |
| `catalina` 0.2.12 | `Socket shutdown:` takes three symbols instead of any `Symbol` |
| `linear` 0.1.5, `oauth` 0.2.4 | moved `http` from 0.3 to 0.4 |

`beamtalk publish` can check the second point from two manifests. The first needs a comparison of the public API with the previous release, which does not exist.

### The project's own pin

It may be lower than what a dependency asks for, and is then raised like any other. The project's `beamtalk.toml` is not edited. The user sees it in three places:

- **When a resolve raises it** (the lockfile changes), once: `http 0.4.0 -> 0.4.1 (linear 0.1.6 needs 0.4.1)`. An ordinary build with an unchanged lockfile stays quiet.
- **`deps list`**, always: `http  0.4.1  (beamtalk.toml says 0.4.0; raised by linear 0.1.6)`, with a field for it in the JSON.
- **`beamtalk.lock`**, which records the version that was used, as today.

### The other kinds of dependency

- **Git and path.** They have no series: they name one source. A package named from git or a path by one and from the registry by another stays the source conflict it is today (tried with `http` from git at `v0.4.0` and from a path, both with `linear` 0.1.5). The versions that a git or path package names in its own manifest count like all others.
- **`min-beamtalk`.** Only the chosen versions are checked. If a raised version needs a newer Beamtalk, it is today's error, which also says who raised it. The resolver does not fall back to an older version. This will happen: `catalina` 0.2.11 was the first patch with `min-beamtalk = "0.10.0"`.
- **Native (hex) dependencies.** No change. rebar3 resolves them; the first declaration wins, with a warning.
- **Two registries.** There is only ever one: the project's `[registry]` governs the whole graph, and a dependency cannot choose another.
- **Prereleases.** No change: `mint = "0.2.4-rc1"` is refused. Use a git dependency.

### A way out when a raised version breaks a package

The normal way is forward: the author publishes a fix, and the project names it, without waiting for the packages in between.

Until then the project needs a way to say "exactly this one". The proposal is a table that only counts in the project being built, not in its dependencies:

```toml
[overrides]
http = "0.4.0"                      # not 0.4.1, although linear asks for it
buccaneer = { path = "../buccaneer" }  # or a local copy, for the whole graph
```

`deps list` marks an overridden package. Go ([`replace` and `exclude`](https://go.dev/ref/mod#go-mod-file-replace)) and Cargo ([`[patch]`](https://doc.rust-lang.org/cargo/reference/overriding-dependencies.html#the-patch-section)) have the same restriction to the main project.

An override replaces everything the graph says about that package, so it also gets past a conflict: `http = "0.3.11"` would win over a `linear` that needs 0.4. That is deliberate, since it is the user's own decision, but it can build something that does not work. `min-beamtalk` is still checked, as it says that the package does not run at all.

The second line also gives something that is impossible today: trying a local change of `http` in a project that also uses `linear`.

### Existing projects and lockfiles

- A project that resolves today gets the same versions: every manifest in its graph names the same one, which is then also the highest.
- The lockfile format does not change, and an existing lockfile stays valid.
- An older Beamtalk reports a version conflict for a project that needs the new rule. A package whose own dependencies need it must set `min-beamtalk`; `publish` can check that.

## What gets worse

- **A package is built with versions its author never tested.** Today `linear` 0.1.4 always gets `http` 0.3.6. Afterwards it may get 0.3.11, and only the author of `http` has promised that this works.
- **A bad patch release reaches more people.** Today it can be avoided by not naming it. Afterwards one dependency that names it brings it in for everyone above.
- **Reading a manifest no longer tells you what is used.** You need `deps list` or the lockfile.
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

We take Go's choice of version and Cargo's idea of a series. Building two versions, as Cargo does, is not possible here: the BEAM has one module per name. Smalltalk's Metacello and Newspeak were not looked at.

## Alternatives Considered

**Only the project's own pin wins** (as in rebar3, or `override` in Mix). Very little to build, and nothing changes without the project saying so. But every project has to list packages it does not use itself, such as `catalina`, and a library cannot solve it for its users. It is worth having as the way out, not as the rule.

**Ranges with a solver** (`http = "~> 0.4.0"`, as in Hex, Gleam and Cargo). The best known, and an author can exclude a bad version. But the result depends on what is published at the time, so only the lockfile makes a build repeatable; a solver has to be built or added; and its errors are hard to explain. A package is just as untested with the versions it gets, and more often.

**`"latest"`.** Shortest to write. The same project builds differently tomorrow, and it says nothing about what works.

**Stay as we are, and let a bot release all dependents.** Every combination was tested by an author, which is the strongest argument for today's rule. The workflow for it exists. But one fix in `catalina` is then three rounds of releases, each with its own tests and merge, and it only works while one person owns all the packages. The table at the top is how it went, although that bot was not switched on.

## Consequences

**Positive:** a patch release can be used on the day it is published; releases that change only a number are no longer needed; builds stay repeatable without a solver.

**Negative:** see [What gets worse](#what-gets-worse).

**Neutral:** a new incompatible series still needs every package in between to move, as it should.

## Implementation

If accepted, in this order. Each step can be merged on its own.

1. **Read a release's manifest without checking it out.** The resolver now fetches a package into `_build/deps/<name>` and reads it there, so it cannot look at two versions of one package. `deps upgrade` (BT-7220) needs the same and is built first, under today's rule. Its check of whether versions fit together sits in one function that the resolver also uses.
2. **Choose versions before fetching.** The resolver computes all versions first, then fetches each package once. No visible change yet.
3. **Change the rule** in that one function, with the new error text, the line about a raised version, `deps list` and the documentation. Two places compare the lockfile with the version a manifest names, and have to compare it with the *chosen* version instead: the check whether the dependencies are up to date (`locked_deps_match`), which would otherwise find every build with a raised version out of date, and the shortcut that takes a locked commit without asking the registry (`resolve_registry_dep`), which would otherwise drop the locked commit. The language server and MCP read what is in `_build/deps` and need only a test.
4. **`[overrides]`.**
5. **Checks in `publish`**: a patch that moves a dependency to a new series, and a missing `min-beamtalk`.

## Decisions for the owner

1. **Is the rule itself right**, given that packages are then built with versions their authors never tested? *Suggestion: yes. Keep exact pins only if tested combinations matter more than quick fixes.*
2. **Is a series `0.4.x` before 1.0**, with the author's promise as written, also for our own packages from now on? *Suggestion: yes. `linear` 0.1.5 would then have been 0.2.0.*
3. **May the project's own pin be raised silently except for one line and `deps list`**, or should the build stop and ask for an edit? *Suggestion: raise it and say so. Stopping would bring back an edit for each patch.*
4. **Does `[overrides]` come together with the rule, or later when someone needs it?** *Suggestion: together, in the same release, since otherwise there is no way back from a bad patch. It also lets a project force versions of different series together, at its own risk.*

## References
- Issues: BT-7219 (this), BT-7220 (`deps upgrade`), BT-2977 (registry), BT-6217 (bump workflow), BT-6837 (`min-beamtalk`)
- ADRs: 0070 (version policy), 0073 (registry)
- [Package management](../beamtalk-packages.md)
- Russ Cox, [Minimal Version Selection](https://research.swtch.com/vgo-mvs)
