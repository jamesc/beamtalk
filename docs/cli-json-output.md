# CLI machine-readable output (`--format json`)

`lint`, `type-coverage`, `workspace list`, `workspace start`, `test`, `build`, `check`, `deps list`, `deps outdated` and `deps upgrade`
take `--format text|json` (default `text`). The rules are the same for every
command:

- **stdout** carries only the JSON. Nothing else is written there, not even
  with `-v`/`-vv` (tracing goes to stderr).
- **stderr** carries all human text: progress, rendered diagnostics, the test
  report. It is unchanged by `--format json` (for `test`, the per-class report
  moves from stdout to stderr).
- **Exit codes** are unchanged (`0` success, `1` failure, `2` usage error).
  A usage error prints nothing on stdout.
- Keys are stable. A key never changes type; one that does not apply is
  `null`. New keys may be added, so consumers must ignore unknown keys.

`lint` and `type-coverage` keep their own documented shapes (a stream of
diagnostic lines plus a final summary, and a report object). The
commands below each print **one JSON value** on stdout.

## `beamtalk test --format json`

One object. Printed after the run, also when tests fail (exit `1`). If the run
aborts before any test executes (a compile error, a runner crash), stdout is
empty and the error is on stderr.

```json
{
  "success": false,
  "classes": [
    {
      "name": "GreeterTest",
      "kind": "bunit",
      "total": 2, "passed": 1, "failed": 1, "skipped": 0,
      "tests": [
        { "name": "testHello", "status": "passed", "message": null, "frames": [] },
        { "name": "testBye", "status": "failed",
          "message": "Expected b, got a\n  at TestCase>>assert:equals: (test_case.bt:222)\n  at GreeterTest>>testBye (test/greeter_test.bt)\n  (4 frames hidden; --raw-mfa shows all)",
          "frames": [ { "class": "TestCase", "selector": "assert:equals:", "class_side": false,
                        "kind": "beamtalk", "block": false, "file": "test_case.bt",
                        "line": 222, "repeat": 1, "hidden": false,
                        "display": "TestCase>>assert:equals: (test_case.bt:222)",
                        "module": "bt@stdlib@test_case", "function": "__method_assert:equals:", "arity": 3 },
                      { "class": "GreeterTest", "selector": "testBye", "class_side": false,
                        "kind": "beamtalk", "block": false, "file": "test/greeter_test.bt",
                        "line": null, "repeat": 1, "hidden": false,
                        "display": "GreeterTest>>testBye (test/greeter_test.bt)",
                        "module": "bt@myapp@test@greeter_test", "function": "testBye", "arity": 0 } ] }
      ]
    },
    { "name": "my_mod_tests", "kind": "native",
      "total": 3, "passed": 3, "failed": 0, "skipped": 0, "tests": [] }
  ],
  "native_output": null,
  "property_seed": 0,
  "summary": {
    "files": 2, "total": 5, "passed": 4, "failed": 1, "skipped": 0,
    "duration_secs": 1.25
  }
}
```

| Key | Type | Meaning |
|---|---|---|
| `success` | bool | `summary.failed == 0` |
| `classes[].name` | string | Test class name, or the `EUnit` module for `kind: "native"` |
| `classes[].kind` | `"bunit"` \| `"native"` | |
| `classes[].tests[].status` | `"passed"` \| `"failed"` \| `"skipped"` | |
| `classes[].tests[].message` | string \| null | Failure text: the message, the `Hint:` line of an error that has a hint, the `Reason:` line of one raised with `signal:reason:`, and the trace. `null` unless failed |
| `classes[].tests[].frames` | array | The runner's structured stack frames for a failure, innermost first, in the shape documented in [surface-parity](development/surface-parity.md) (`class`, `selector`, `kind`, `block` (a boolean), `file`, `line`, `hidden`, `display`, `module`, `function`, `arity`, ...). `[]` when none were captured |
| `classes[].tests[].property` | object | On a failed test that was a property (ADR 0163, BT-6453, BT-6454); absent otherwise. `{ "name": string, "case": int \| null, "shrunk": bool, "token": string \| null, "shrinkSteps": int, "baseSeed": int }`. `name` is `Class>>selector#k`; `case` is the case the property failed at (or, for a property the runner killed at its deadline, the last case it had reached; `null` before its first, and in a replay, which has no case number); `shrunk` is true once an accepted shrink was reported (a failure that shrank) and `shrinkSteps` counts them; `token` is the replay token of the failing case or best shrink so far, `null` while no case has failed (a case still running has none: its choices are known only when it ends) and for an Arbitrary that hung before it made a value; `baseSeed` is the run's base seed. **Every failing property has one, not only one that timed out:** the seed and the token are what a failure needs to be reproduced (`--property-replay TOKEN`), so a consumer should not have to parse them out of `message`. A property that gave up (too many discards), or whose `ensure:` block failed, has none: it has no case to replay, and so does a test that caught a property's failure and then failed another way. The `test` operation's entries and MCP's `test` tool carry the same object (`tests/conformance/property_object_conformance.json`). `message` carries the same facts as text, and so does the JUnit failure body |
| `property_seed` | int | The run's base seed: `--property-seed`, `BEAMTALK_PROPERTY_SEED`, or 0 (ADR 0163). With `--property-seed random` it is the seed that was drawn, which is also printed first on stderr, so the document names it. The same flags give the same document once `summary.duration_secs` is taken out |
| `native_output` | string \| null | Captured `EUnit` output when a native module failed. Native modules report counts only (`tests` is `[]`) |
| `summary.files` | int | Test files plus native test modules |
| `summary.duration_secs` | number | Wall-clock seconds for the whole command |
| `profile` | object | Only with `--profile` (BT-6061): what the BUnit run cost, `{ "wall_ms": number, "methods": [...] }`. `methods` is the top 10 `{class, selector}` pairs of actor sends by total time then call count: `class` (string), `selector` (string), `calls` (int), `total_us` (int), `mean_us` (number), `errors` (int, calls that raised or timed out). Absent without `--profile`. Native `EUnit` modules are not profiled. The human table goes to stderr in this mode |

With `--profile` the document gains a `profile` key:

```json
"profile": {
  "wall_ms": 1043.2,
  "methods": [
    { "class": "Counter", "selector": "increment", "calls": 120,
      "total_us": 2130, "mean_us": 17.75, "errors": 0 }
  ]
}
```

With nothing to test, the document is the same with `classes: []` and zero
counts.

## `beamtalk build --format json`

One object, printed also when the build fails (exit `1`). Not available with
`--escript` (rejected with exit `1`, nothing on stdout).

```json
{
  "success": false,
  "error": "Failed to compile './src/bad.bt'",
  "diagnostics": [
    { "file": "./src/bad.bt", "line": 3, "column": 1,
      "severity": "error", "code": null,
      "message": "Unexpected token: expected expression, found <eof>",
      "hint": null, "notes": [] }
  ],
  "summary": {
    "files_compiled": 0, "files_unchanged": 0,
    "errors": 1, "warnings": 0, "hints": 0,
    "output_dir": "./_build/dev/ebin"
  }
}
```

| Key | Type | Meaning |
|---|---|---|
| `success` | bool | The build succeeded (exit `0`) |
| `error` | string \| null | Why the build failed. `null` on success |
| `diagnostics[].file` | string | Path as the build saw it |
| `diagnostics[].line`, `.column` | int | 1-based; the column counts characters |
| `diagnostics[].severity` | `"error"` \| `"warning"` \| `"hint"` | Lints are not reported by `build` |
| `diagnostics[].code` | string \| null | The diagnostic category (for example `Type`, `Dnu`, `Unused`), `null` for syntax errors |
| `diagnostics[].hint` | string \| null | Suggested fix |
| `diagnostics[].notes` | array | Extra context, kept out of `message`: `{ "message", "line", "column" }` each, with `line`/`column` (1-based) `null` for a note with no source location. `[]` when none. A diagnostic about a protocol's provided method, reported once for every class that flattens it, carries a `while flattening into A, B` note |
| `summary.files_compiled`, `.files_unchanged` | int | `0` when the build stopped before compiling |
| `summary.errors`, `.warnings`, `.hints` | int | Counts of `diagnostics` by severity. Under `--warnings-as-errors` a warning that fails the build stays `warning` here: decide failure from `success` |
| `summary.output_dir` | string \| null | `null` if the build stopped before locating it |

Diagnostics for files that were unchanged since the last build are replayed
from the cache, so a warm build reports the same diagnostics as a cold one.
`--no-warnings` drops warnings and hints from `diagnostics`.

## `beamtalk check --format json`

One object, printed also when the check fails (exit `1`). `check` analyses
every file without emitting bytecode, so the document is `build`'s with a
smaller `summary`. `diagnostics` has exactly the record shape documented for
`build` above (`file`, `line`, `column`, `severity`, `code`, `message`, `hint`,
`notes`), and the stdout/stderr and exit-code rules are the same.

```json
{
  "success": false,
  "error": "check failed: 1 of 3 file(s) contain errors",
  "diagnostics": [
    { "file": "./src/bad.bt", "line": 3, "column": 1,
      "severity": "error", "code": null,
      "message": "Unexpected token: expected expression, found <eof>",
      "hint": null, "notes": [] }
  ],
  "summary": { "files_checked": 3, "errors": 1, "warnings": 0, "hints": 0 }
}
```

| Key | Type | Meaning |
|---|---|---|
| `success` | bool | The check passed (exit `0`) |
| `error` | string \| null | Why the check failed. `null` on success |
| `diagnostics` | array | As for `build` |
| `summary.files_checked` | int | Source files analysed (a file that could not be read is not counted); `0` when the check stopped before analysing any |
| `summary.errors`, `.warnings`, `.hints` | int | Counts of `diagnostics` by severity. Decide failure from `success` |

## `beamtalk deps list --format json`

One array, one object per declared dependency, in manifest order, and after them
one per package that the project does not name and that is overridden, or used in
a higher version than another package asked for (`direct` is then `false`); `[]`
when there are none.

```json
[
  { "name": "dep1", "version": "0.1.0", "source": "path",
    "path": "../dep1", "url": null, "tag": null, "branch": null, "rev": null,
    "requested_version": null, "locked_sha": null,
    "direct": true, "raised_by": null, "also_needed_by": null,
    "overridden": false },
  { "name": "json", "version": "0.2.2", "source": "registry",
    "path": null, "url": "https://github.com/acme/json.git",
    "tag": "v0.2.2", "branch": null, "rev": null,
    "requested_version": "0.2.1", "locked_sha": "9f1c…full 40-hex sha",
    "direct": true, "raised_by": "http", "also_needed_by": null,
    "overridden": false }
]
```

| Key | Type | Meaning |
|---|---|---|
| `name` | string | Dependency name |
| `version` | string \| null | Version in the dependency's own `beamtalk.toml`; `null` if not fetched yet |
| `source` | `"path"` \| `"git"` \| `"registry"` | |
| `path` | string \| null | `path` sources: the manifest path |
| `url` | string \| null | `git` sources: the manifest URL. `registry` sources: the resolved git URL from the lockfile |
| `tag`, `branch`, `rev` | string \| null | The git reference; at most one is set |
| `requested_version` | string \| null | `registry` sources: the version in `beamtalk.toml`, or for a package it does not name the lowest one that another package names. `version` is the one in use |
| `locked_sha` | string \| null | The full commit pinned in `beamtalk.lock`; `null` when unlocked (path dependencies are never locked) |
| `direct` | boolean | Whether `beamtalk.toml` names it |
| `raised_by` | string \| null | The package that needs `version`, when that is higher than `requested_version` |
| `also_needed_by` | string \| null | Another package that needs the version in `beamtalk.toml`, so that the line there does not change which version is used |
| `overridden` | boolean | `[overrides]` says where the package comes from; `source` and `version` are then those |

## `beamtalk deps outdated --format json`

One array, one object per direct dependency in manifest order; `[]` when there
are none. Exit status: `0`, or with `--check` `3` when a registry dependency is
outdated (the JSON is printed either way); `1` when the registry index cannot be
read (stdout is then empty).

```json
[
  { "name": "utils", "source": "path", "pinned": null, "in_use": null,
    "latest": null, "status": "not_checked", "overridden": false,
    "available": null, "held_by": null, "held_reason": null },
  { "name": "http", "source": "registry", "pinned": "0.3.6", "in_use": "0.3.6",
    "latest": "0.5.0", "status": "outdated", "overridden": false,
    "available": "0.4.1", "held_by": "linear",
    "held_reason": "linear 0.1.5 needs 0.4.0" }
]
```

| Key | Type | Meaning |
|---|---|---|
| `name` | string | Dependency name |
| `source` | `"registry"` \| `"git"` \| `"path"` | |
| `pinned` | string \| null | `registry` sources: the exact version in `beamtalk.toml` |
| `in_use` | string \| null | `registry` sources: `pinned`, or the locked version when another package needs a higher one. `status` compares this one with `latest` |
| `latest` | string \| null | `registry` sources: the highest version in the refreshed index |
| `status` | `"up_to_date"` \| `"outdated"` \| `"not_checked"` | `not_checked` for git, path and overridden sources; a version above the index's latest is `up_to_date` |
| `overridden` | boolean | `[overrides]` says where the package comes from; `source` is then that one |
| `available` | string \| null | `outdated` only: the version higher than `in_use` that `deps upgrade` would take; `null` if none, or if a package's repository could not be read (stderr says so) |
| `held_by` | string \| null | The package because of which a newer version cannot be taken yet |
| `held_reason` | string \| null | The same in words; also set without `held_by`, for example when a release needs a newer Beamtalk |

## `beamtalk deps upgrade --format json`

One array, one object per dependency in manifest order, or only the named ones.
With `--dry-run` it is what would be done. Exit status: `0`, also when there was
nothing to upgrade; `1` on a failure (stdout is then empty and nothing is
changed); `2` for a usage error.

```json
[
  { "name": "http", "source": "registry", "from": "0.3.6", "to": "0.4.1",
    "latest": "0.5.0", "status": "upgraded", "overridden": false, "new_series": true,
    "held_by": "linear", "held_reason": "linear 0.1.5 needs 0.4.0" },
  { "name": "liquid", "source": "git", "from": null, "to": null,
    "latest": null, "status": "not_checked", "overridden": false, "new_series": false,
    "held_by": null, "held_reason": null }
]
```

| Key | Type | Meaning |
|---|---|---|
| `name` | string | Dependency name |
| `source` | `"registry"` \| `"git"` \| `"path"` | |
| `from`, `to` | string \| null | `registry` sources: the version before and after; equal when it does not move |
| `latest` | string \| null | `registry` sources: the highest version in the refreshed index |
| `status` | `"upgraded"` \| `"held_back"` \| `"up_to_date"` \| `"not_checked"` | `held_back`: a newer version exists and none can be taken. `not_checked` for git, path and overridden sources |
| `overridden` | boolean | `[overrides]` says where the package comes from, so its line in `[dependencies]` is left alone |
| `new_series` | boolean | `to` starts a new series (0.3 to 0.4, 1 to 2) and may break its users |
| `held_by`, `held_reason` | string \| null | Why `to` is not `latest`, as in `deps outdated` |

## `beamtalk workspace start --format json`

Starts the current project's workspace node, or reuses the one already running,
and prints where it listens. It opens no REPL. `beamtalk-mcp --start` runs it
(BT-6040) instead of reading the `beamtalk repl` banner.

One object on one line, printed once the node is up:

```json
{"port":41234,"workspace_id":"0123456789ab"}
```

| Key | Type | Meaning |
|---|---|---|
| `port` | int | Port the workspace's REPL backend accepts connections on |
| `workspace_id` | string | The workspace's id, the name of its directory under `~/.beamtalk/workspaces/` (the cookie is read from there) |

- A second run, while the workspace is up, reuses it and prints the same
  `port` and `workspace_id`. stderr says `started` or `already running`.
- The package-compile summary (`Compiled demo v0.1.0 (3 classes)`) goes to
  stderr, so stdout stays one line.
- `--idle-timeout <secs>` applies only to a node this run starts.
- On failure stdout is empty, the reason is on stderr, and the exit code is
  `1`. Consumers read the document with `beamtalk_workspace::WorkspaceStart`,
  the type the command renders it with.
