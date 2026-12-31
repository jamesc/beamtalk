# Tooling

Tooling is part of the language, not an afterthought. Beamtalk is designed to be used interactively — by humans and AI agents alike — through a live workspace that all tools connect to over the same WebSocket protocol.

## CLI Tools

```bash
# Project management
beamtalk new mylib          # Create new library project
beamtalk new myapp --app    # Create new application project (supervisor + Main)
beamtalk build              # Compile to BEAM
beamtalk run                # Compile and start (status to stderr, program output to stdout)
beamtalk check              # Check for errors without compiling
beamtalk agents refresh     # Rewrite the generated region of AGENTS.md and .github/copilot-instructions.md from this toolchain's template
beamtalk agents check       # Exit non-zero if either generated region is out of date (BT-5228)

# Command-line tools (ADR 0099)
beamtalk build --escript --entry "Main main:" -o mytool   # One file that runs with only Erlang/OTP installed

# Dependencies (see Package Management guide)
beamtalk deps add json --git https://github.com/jamesc/beamtalk-json --tag v1.0.0
beamtalk deps list          # Show resolved dependencies
beamtalk deps update        # Update lockfile
beamtalk deps upgrade       # Take the newest versions that fit together (--dry-run, --format json)
beamtalk deps build         # Compile the dependencies only
beamtalk deps outdated      # List registry dependencies with a newer release (--check, --format json)

# Development
beamtalk repl               # Interactive REPL (connects to workspace)
beamtalk test               # Run test suite
beamtalk test .             # Every test in the project; skips a folder outside src/, test/, native/ and stubs/ that holds another project (its own beamtalk.toml)
beamtalk test-docs --doc-comments src  # Run the /// examples

# Type coverage (ADR 0077)
beamtalk type-coverage              # Per-class coverage report
beamtalk type-coverage --detail     # Show each Dynamic expression with location and reason
beamtalk type-coverage --format json          # Machine-readable JSON output
beamtalk type-coverage --at-least 75          # Exit non-zero if coverage < 75% (CI ratchet)
beamtalk type-coverage --class MyApp          # Filter to a specific class
beamtalk type-coverage --detail --class MyApp # Detail for one class

# Releases (ADR 0125)
beamtalk release                          # Build an OTP release (requires [application] in beamtalk.toml)
beamtalk release --output dist/           # Override output directory
beamtalk release --no-include-erts        # Slim image; requires a host OTP
beamtalk release --upgrade-from prev/     # Shape-compatibility preflight against a previous release

# Native Erlang
beamtalk generate native MyActor # Generate skeleton gen_server from a native: Actor class
```

For full details on `beamtalk.toml`, dependencies, lockfiles, qualified names, and collision detection, see the [Package Management](beamtalk-packages.md) guide.

**`beamtalk build --escript`** packs the project, all of its dependencies (path, git, registry and native, transitive ones included) and the Beamtalk runtime into one executable file. The machine that runs it needs Erlang/OTP, not Beamtalk. The modules in it have no debug information or documentation chunks, to keep the file small: stack traces still show line numbers, but a program that reads the abstract code of its own modules does not find it. Files in a package's `priv/` cannot be used from inside it: a native library (`.so`, `.dll`, `.dylib`) fails the build, and any other file is a warning that names the package and the file. A link in `priv/` to a directory outside its package fails the build too. Use `beamtalk release` for a program that needs them. `Subprocess` and `ReactiveSubprocess` start programs through the helper `beamtalk-exec`, which is not in the file: they need Beamtalk on the `PATH` of the machine that runs it, and answer an error `Result` that says so without it. The build warns and names each place that uses them, in the project and in its dependencies. Use `OS run:` in an escript: it needs no helper, but does less. It runs one shell command line and waits for its end (30 seconds, or the `timeout:` given), answers what the command wrote to standard output (UTF-8 text, at most 10 MB), and reports no exit status. It cannot write to the command's input, read its output line by line, or set its environment or directory, and text you do not control must not go into the command line.

### Project Types

`beamtalk new` creates a **library** by default — a package with source and tests, no application supervisor. Pass `--app` to create an **application** project with a supervisor and `Main` entry point.

| Variant | Command | What you get |
|---------|---------|--------------|
| Library (default) | `beamtalk new foo` | `beamtalk.toml`, `src/foo.bt`, `test/foo_test.bt` |
| Application | `beamtalk new foo --app` | `beamtalk.toml` with `[application]`, `src/foo_app_sup.bt`, `src/main.bt`, `test/main_test.bt` |

Both variants generate a `Justfile`, `.github/workflows/ci.yml`, `AGENTS.md`, and `.mcp.json`. The generated part of `AGENTS.md` and `.github/copilot-instructions.md` sits between `<!-- beamtalk:template begin -->` and `<!-- beamtalk:template end -->` markers; `beamtalk agents refresh` rewrites only that region (text outside the markers is kept) and `beamtalk agents check` fails when it differs from the installed toolchain's template. A file with no marker pair is reported as an error, and a missing file is skipped (BT-5228).

### Standard Justfile Targets

Every generated project includes a `Justfile` with these targets:

| Target | Command | Description |
|--------|---------|-------------|
| `build` | `beamtalk build` | Compile the project |
| `test` | `beamtalk test` | Run the test suite |
| `fmt` | `beamtalk fmt-check` | Check formatting |
| `fmt-fix` | `beamtalk fmt` | Format in place |
| `lint` | `beamtalk lint` | Lint source files |
| `clean` | `rm -rf _build` | Remove build artifacts |
| `ci` | `fmt lint build test` | Full CI check |
| `release` | *(script)* | Tag a release from `beamtalk.toml` version |
| `publish` | `git push origin --tags` | Push release tags |
| `run` | `beamtalk run` | Run the application (**`--app` only**) |

**`beamtalk fmt` never loses source (BT-5183).** Before writing a file, the formatter re-parses its own output and checks that every comment is still there, every number keeps its spelling (`16rFF`, `1e10`) and the program is unchanged. A binary-selector symbol in an expression or a match pattern keeps its spelling too: `#+` stays `#+` and `#'+'` stays `#'+'` (BT-5781). A bare one that would land directly before a `,` (written `#+ ,`) prints quoted, since `#+,` reads as the one symbol `+,`; so does one used as a map-pattern key or in a `uses:` selector list, and `#\` (in an interpolation, `#\}` would read as the escape `\}`). If any check fails — a comment in one of the refused positions below, or else a formatter bug — the file is left untouched, `fmt` prints what would have been lost and exits non-zero (`fmt-check` too). A file with parse errors is skipped with a warning, as before. A CRLF file keeps CRLF line endings, and a file that starts with a UTF-8 byte order mark keeps it (BT-5788). A line comment keeps its exact prefix when the text after `//` starts with a symbol (`//// banner`, `//! note`, `//-----`); `//note` becomes `// note` (BT-5726). The LSP's document formatting applies the same check and returns no edits when it fails.

**`beamtalk fmt` lays out to one line length (BT-6344).** The default is 100 columns; a package sets its own with `[format] line-length` in `beamtalk.toml` (see [`[format]` Section](beamtalk-packages.md#format-section)). `fmt`, `fmt-check`, the language server and the `long-line` lint all use that value. `fmt` re-fills a `///` doc comment paragraph to it but never splits a string literal or a `//` comment, so a line can still run over; the `long-line` lint reports those. A method header or a protocol method signature that does not fit wraps one keyword part per line, the return type after the last part (BT-6372), the later parts indented two levels under the method so the header reads apart from the body (BT-6374); in a protocol, a keyword on a later line that is indented deeper than the signature's first line belongs to that signature, and one at the same indent starts the next signature. When the last part with its return type still does not fit (or the selector is unary, binary or one keyword), the return type moves to a line of its own, led by `->`, at the same indent as a later keyword part (BT-6668, BT-6748). A declared type that is too long by itself (a parameter, return, field or local type) breaks inside its type arguments, or before each `|` of a union. A line break written by hand in a signature that fits is joined. A `++` chain that does not fit fills its lines, breaking before a `++` only when its operand would overflow (BT-6375). A `match:` arm that does not fit breaks after its `->` and keeps its pattern whole. A one-keyword send stays beside its receiver unless moving the keyword down makes it fit. A parenthesised expression that spans lines closes with its `)` alone at the indent of the line it opened on, and a message after it stays on that line when it fits. A `#(...)` array or a type union whose elements are all one token fills its lines; a union that does not fit leads with its own `|` (`type Kind =` alone, then `| member` lines), which the parser accepts. A one-statement block goes under its receiver (`recv` / `  kw: [stmt]`) when that fits, and hugs the keyword only when it does not. `header => body` shares a line only when the joined line is at most 80 columns (four fifths of the line length) or the body is atomic (`@primitive`, `self delegate`, a name). In a run of consecutive sends of one multi-keyword selector, if one breaks, all of them break one keyword per line.

**Comment positions `fmt` supports (BT-5788).** A comment in one of these places is kept (it may move to its own line or to the end of the line before):

- before or after a statement (a `!` cast included), at the end of a file, after a method's `=>`, and on the first line of a method or block body;
- before a class, a method or a class method, between methods, at the end of a class, after a method body and after a `state:` declaration;
- inside an expression: before a keyword part of a send, between a keyword and its argument, around a binary operator, around a cascade `;`, between unary messages, after `(` and before `)`, around a block's parameters, `|` and `]`, after `:=`, `^` or `=` before the value, before `match:`, after `match: [` and after a match arm; inside a match arm, between the pattern and `when:`, before the `->` and between the `->` and the body (BT-6739);
- inside a method header: between selector parts, before `=>`, and inside a parameter or return type annotation, where it moves to the end of that keyword part (BT-7059);
- before or after a class's `uses:` clause;
- between the pairs of a map literal or map pattern and after a literal pair's `=>`, and between the elements of a list, array, tuple literal or tuple pattern.

A comment in one of these places is refused: `fmt` leaves the file unchanged, exits non-zero and names the comment's line. Inside a statement or a `state:` default the message is `cannot keep a comment written inside an expression (// c on line 4): move it to a line above the statement`; elsewhere it lists what would be lost (`lost: // c on line 4`; if the same comment text is also written where it is kept, every line holding it is named):

- inside a class header (`Object subclass: Foo`);
- inside a `state:` declaration before its `=`, and inside a type annotation outside a method header (a `state:` field, a typed local, a block parameter, a protocol's method signature);
- inside a string interpolation (`"a{x // c\n}"`), and at some spots deep inside a longer expression;
- inside a map pattern after a pair's `=>` (`#{#a => // c\n v}`);
- inside a match guard: between `when:` and `[`, just after `[` and just before `]`.

Each position has a test in `crates/beamtalk-core/src/unparse/tests/format_comment_positions.rs`.

**`beamtalk run --raw-mfa`** (script and `--connect` modes) follows an uncaught error's message with the complete stack, one `  at Class>>selector (file:line)  [module:function/arity]` line per frame, hidden frames included. Without it the message is followed by the visible frames, `  at Class>>selector (file:line)`, and `(N frames hidden; --raw-mfa shows all)` when some were left out, as `beamtalk test` prints. Put the flag before the program arguments (`beamtalk run Greeter main: --raw-mfa Alice`); after the first argument it is passed to the program. It is rejected for service mode (`beamtalk run .`).

**`beamtalk run .` environment:** service mode starts the workspace node with your shell's environment, so a service reads its configuration the usual way (`PORT=8080 beamtalk run .`), as script mode does. The node does not take `ERL_AFLAGS`, `ERL_FLAGS`, `ERL_ZFLAGS`, `ERL_LIBS`, `ERL_COMPILER_OPTIONS`, `ERL_ROOTDIR` or `ERL_INETRC`, which would change how it boots or compiles. The workspace is persistent, so a client that attaches to it later (you, with its cookie) can read the same variables through `System getEnv:`. Other workspaces get only a few variables; see [When the application doesn't start](#when-the-application-doesnt-start). If the project's workspace is already running, `run .` starts the service in it, with that workspace's environment; run `beamtalk workspace stop` first to pass your shell's.

#### When the application doesn't start

A project that has an `[application]` opens in two steps: its workspace starts and loads the code, then the application starts. If the application fails, `beamtalk repl`, `beamtalk workspace start`, `beamtalk ide` and the desktop app open the project all the same. Code, tests, changes and evaluation work, and the command says what is wrong:

```text
Workspace 3f0c2a9d81be started on port 49731
The project is open, but its application shop isn't running: SHOP_DB is not set
SHOP_DB is set in this shell, but a workspace gets only a few of its variables. To pass it on: beamtalk workspace start --env SHOP_DB
The whole report: /home/you/.beamtalk/workspaces/3f0c2a9d81be/startup.log
```

`beamtalk run .` starts the application again in that workspace. Without a workspace that runs already, a failed start still ends `beamtalk run .` with the reason and an exit status, and leaves no workspace.

A start that fails halfway ends what it had started: the processes of its supervisors go, and their ports are free again. The packages the project needs (`[native.dependencies]`) stay, and the next start uses them as they are. What the application did outside its processes, such as a file or a row in a database, stays too.

`--no-application` opens the project without starting its application, for example when it would take a port or change a database. It doesn't make it safe to open code that you don't trust: building and loading a project can run its code too.

**Which variables a workspace gets.** `beamtalk run .` passes your shell's variables on. Every other workspace gets only what it needs to run (`PATH`, `HOME`, the language, the time zone, temporary directories, …), so that no key gets into it unnoticed. `--env NAME` passes one more variable of your shell on; give it once for each. It takes the name only, and the value isn't stored: a workspace started later needs the option again. If the workspace runs already and its application doesn't, `beamtalk workspace start --env NAME` sets the variable there and starts the application. In the project itself, `System setEnv:value:` sets one as well.

**A service runs until you stop it:** `beamtalk run .` starts its workspace without the stop after four idle hours. If the project's workspace is already running, from `beamtalk repl` or `beamtalk workspace start`, `run .` ends its idle stop, so the service isn't stopped with it.

**`beamtalk run` output routing:** Status and progress lines (`Building...`, `Running ClassName>>selector...`, `Connecting to workspace...`, and service mode's `Started <app> v<version> / Supervisor / REPL port / Logs` banner) are written to **stderr** in all three run modes — script, connected, and service (`beamtalk run .`). Stdout carries only the dispatched program's own output, keeping it clean for piped/programmatic consumers (`beamtalk run MyApp run | head`). `beamtalk build --escript` follows the same convention for its `Building...` line.

**Where log output goes:** `Logger warning:`, `Logger error:`, the runtime's own warnings and OTP's crash reports go to one place per node:

| Command | Log | Shown by default |
|---|---|---|
| `beamtalk run Class selector`, an escript, a release's `bin/<name> eval` | stderr | `warning` and above |
| `beamtalk test` | stderr, with the failure of the test that logged it; see [What a test logs](#what-a-test-logs) | `warning` and above |
| `beamtalk run .`, `beamtalk repl`, `beamtalk workspace start` | the workspace's `workspace.log` (`beamtalk workspace logs`) | `info` and above (`beamtalk repl --log-level`) |
| `beamtalk run Class selector --connect`, `bin/<name> rpc` | the log of the node it connects to | that node's level |
| a release's `bin/<name> foreground` | OTP's `default` handler: stdout, or what the release's `sys.config` says | `notice` and above |

`Logger logLevel: #info` in the program shows more (or less). Until it is sent, a log on stderr starts at `#warning` although `Logger logLevel` answers `#notice`, the level of the node. `Transcript` output is the program's output, not a log message, so `Logger logLevel:` does not silence it. `Logger logFormat: #json` switches the log to one JSON object per event, which also carries the `metadata:`. Under `bin/<name> foreground` the release's `sys.config` chooses the format; `logFormat:` changes nothing there. Log lines never go to the stdout of the commands in the first two rows, so piped output and `--format json` stay clean. A closed stderr (`beamtalk run … 2>&1 | head`) ends the log, not the program. Secrets are redacted in the same way in all of them. A release in the foreground logs to stdout because container platforms collect a service's log there. `Logger addFile:path:` adds [log files of your own](guide-observability.md#log-files-of-your-own) in all of them.

**Debug targets:** `Logger enableDebug:` shows the events of one part of the node in that log, whatever the level is, and leaves `Logger logLevel` as it is:

| Target | Shown |
|---|---|
| `Logger enableDebug: Counter` | the `Logger` sends in the methods of `Counter`, also after a reload |
| `Logger enableDebug: myCounter` (an actor) | the `Logger` sends in that process, until it ends |
| `Logger enableDebug: #user` | every `Logger` send in Beamtalk code |
| `Logger enableDebug: #runtime`, `#dispatch`, `#supervisor`, … (`Logger debugTargets`) | the runtime, or a part of it |

A target stays on until `Logger disableDebug:` or `Logger disableAllDebug`, even when the session that enabled it is closed. To see what is on, use `Logger activeDebugTargets` or `Logger loggerInfo`. Only the events of a target are built and logged. An active target costs well under a microsecond for each suppressed `Logger` send elsewhere in the node; `Logger logLevel: #debug` builds and writes every one. Secrets are redacted as in any other event.

**`beamtalk run` exit codes (Unix):** 0 on clean exit, SIGINT (Ctrl+C) or SIGTERM (the node shuts down cleanly). 1 when the program raises an uncaught error or the class or selector does not exist. `128 + signal` when the BEAM process is killed by a signal it does not handle (e.g. 137 for SIGKILL, 139 for SIGSEGV). Windows always exits 1 on abnormal termination.

**A closed stdout or stderr** (`beamtalk run … 2>&1 | head -1`) does not change how a `beamtalk` command exits: the text nobody can read is dropped, and the command finishes with the status it would have had with a reader, so `run` still runs the program and `test` still reports its verdict in the exit code. A command that writes until it is interrupted (`beamtalk transcript`, `beamtalk workspace logs --follow`) exits 0 when its reader goes away. A program's own `Console` writes to a closed stream are dropped too. Any other failure to write stdout (a full disk) is reported on stderr, and a command that would have succeeded exits 1.

### Control Characters

Text that others wrote, such as a package's `README.md`, a file's name or a value from outside, can hold control characters that change what a terminal shows or put text on the clipboard. The CLI shows them as escapes, `\r`, `\e` or `\x{9B}`, in its messages and in what it prints to a terminal. Line ends and tabs stay, and so do other scripts and emoji. What your own program writes, for example with `Transcript`, reaches the terminal as it is.

Standard output that goes to a pipe or a file is not changed. `printString` isn't either: the REPL shows a String as its `printString`, with the control characters visible.

## Build System

`beamtalk build` compiles a project (or a single `.bt` file) to BEAM bytecode. The build pipeline is incremental — unchanged files are skipped, and the compiler caches class metadata across builds.

### Build Phases

Every build runs through three sequential phases:

1. **Pass 1 (Discovery)** — Read each `.bt` source file and parse it into an AST. Extract class names, superclass relationships, and method signatures. This produces the `class_module_index` (class name to BEAM module name) and `class_superclass_index` (class to superclass) needed for cross-file resolution in Pass 2. Dependency validation (stdlib reservation checks, native module collision detection) also runs here.

2. **Pass 2 (Compile)** — For each changed source file: run semantic analysis (type checking, protocol conformance, dependency warnings), then generate Core Erlang. The full class-module index from Pass 1 is injected so cross-file class references resolve correctly. Each `.bt` file produces a `.core` file in the build directory.

3. **BEAM compilation (`erlc`)** — Invoke OTP's `compile` module to turn each `.core` file into a `.beam` file. This is the standard Erlang compiler — Beamtalk delegates BEAM bytecode generation entirely to OTP.

   **Every build runs every optimisation pass (BT-7052).** `beamtalk build`, `run`, `test`, the project build the REPL starts with, `beamtalk release` and `beamtalk build --escript` all compile with the same `compile` options, and so do the stdlib, dependencies, native `native/*.erl` modules, test files and the REPL's per-expression compiles. In 0.9.0 and the builds after it, until BT-7052, a default `build`, `run`, `test` and REPL project build skipped the SSA optimiser (`no_ssa_opt`) to save build time. On OTP 28 and 29 that option can make correct Core Erlang compute a wrong result, so never use it on Beamtalk's Core Erlang.

   **Development builds and `--optimize` (BT-6099).** A default `build`, `run`, `test` or REPL project build is a development build: in the package and its dependencies it adds the check of constructors that run in the caller (ADR 0167 §4, [the development check](guide-classes-and-values.md#resources-made-by-mistake)). `beamtalk release` and `beamtalk build --escript` leave it out, and so do `beamtalk build`, `run` and `test` with `--optimize`, for benchmarks and profiling. That check is the only difference. `--optimize` is part of the build provenance stamp, so turning it on or off rebuilds the package once. Every `beamtalk run` mode, service mode (`beamtalk run .`) included, builds as `beamtalk build` does, so a `build` after a `run .` finds a warm build (BT-6201).

### Incremental Compilation

Beamtalk uses content-hash-based change detection to avoid redundant work (BT-3120):

- Each `.bt` source file's SHA-256 content hash is compared against the hash recorded for it in a `.beamtalk-beam-hashes.json` sidecar (the hash that produced its current `.beam`). If the hashes differ (or no `.beam` exists), the file is recompiled. mtime is deliberately not used for this decision — it lies under git operations (a branch switch restores old content under a fresh mtime) and under tools that preserve or backdate mtimes on write, either of which could make an mtime-keyed check serve a stale `.beam`. The recorded hash also folds in the slice of the cross-file analysis surface (class, protocol and type-alias signatures) that the file's last compile actually consulted, which the sidecar stores next to it (BT-4690). A signature change therefore rebuilds the files that looked it up, not the whole package; a file with no stored record keys on the whole package-wide surface instead, and a doc-only or method-body edit rebuilds only its own file.
- **Pass 1 caching** — The class-module index from Pass 1 is cached in `_build/dev/ebin/.beamtalk-pass1-cache.json`, also keyed by each file's content hash. On subsequent builds, only files whose content hash has changed since the cache was written are re-parsed. Unchanged files reuse their cached class metadata. If the `beamtalk.toml` manifest changes (an mtime check — the manifest itself isn't content-hashed), the entire cache is invalidated and all files are re-parsed.
- **Force rebuild** — `beamtalk build --force` ignores all caches and recompiles everything. Useful after toolchain upgrades or when build artifacts may be stale (e.g. switching git branches or worktrees).
- **Orphan detection** — `.beam` files with no corresponding `.bt` source are reported as warnings (the source may have been deleted or renamed).
- **`--warnings-as-errors` with cached diagnostics** — `build --warnings-as-errors` judges replayed cached diagnostics against the current run's options (BT-5045). A second `build --warnings-as-errors` after a plain `build` of the same sources fails on warnings, even though the files were not recompiled.
- **Test fixtures (BT-6869)** — `beamtalk test` keeps the compiled `test/fixtures/*.bt` in `_build/dev/test_fixtures/ebin/` and decides with the same hashes, consulted signatures and provenance stamp which of them to compile again. A run of a directory loads all fixtures. A run of one test file outside a package loads only the fixtures the file names, directly or through other fixtures (BT-7209); if the file, or a fixture it needs, looks classes up at run time (`Beamtalk classNamed:`, `allSubclasses` and the like), it loads all of them too. In a package every run loads all. Outside a package (as in the repository's `stdlib/test`), the `_build/` is made next to the `fixtures/` directory. A run copies the compiled fixtures before it starts, so two runs in one checkout don't affect each other. With `BEAMTALK_NO_BUILD_LOCK=1` no fixture is kept, and every run compiles all of them.

### Running `///` Examples

`beamtalk test-docs --doc-comments src` runs the ` ```beamtalk ` blocks of the `///` comments in every `.bt` file below `src`. A block with a `// =>` line is an example: it runs in a session of its own and each `// =>` is compared with what the REPL prints (`_` matches anything, and a second `//` adds a note). In a package (a `beamtalk.toml` above the file) the package and its dependencies are built first, as for `beamtalk test`, so examples use their classes without loading anything. To leave a block out, put `/// <!-- btskip: reason -->` on the line before its fence.

### Diagnostic Summary (BT-2014)

At the end of a successful build, `beamtalk build` prints a summary of non-error diagnostics grouped by category and severity. This lets you track typing progress at a glance:

```
Diagnostic summary (42 files):
  Type              12 warning
  Dnu                3 warning
  Total             15  (15 warning)
```

The summary is suppressed when `--no-warnings` is passed.

`beamtalk test`, `build`, `check`, `deps list`, `deps outdated` and `deps upgrade` also take `--format json`; see [CLI machine-readable output](cli-json-output.md).

`beamtalk lint` prints the same summary at end of run. In `--format json` mode, a `summary` JSON object is emitted as the last line with `totals_by_severity`, `totals_by_category`, `files_checked`, and `total` fields for CI diffing.

When walking a directory, `beamtalk lint` — like `fmt` and MCP lint — skips paths ignored by `.gitignore` (BT-4135): the `.gitignore` files in and below the walked directory, plus, inside a git repository, those between the repository root and the walked directory. A gitignored `.worktrees/` directory holding nested checkouts is therefore not linted twice. As in git, a nested repository (a subdirectory containing `.git`, such as a submodule) is governed only by its own `.gitignore` files: the outer repository's rules decide whether it is walked, but not which files inside it are skipped. Neither the per-clone `.git/info/exclude` nor the global `core.excludesFile` is consulted, so every clone sees the same files, and a directory passed explicitly is always walked even if an ancestor rule ignores it. `build`, `test`, `doc` and the LSP workspace preload do **not** consult `.gitignore`: what gets compiled never depends on it, so a generated, uncommitted `.bt` source under `src/` still builds, and the LSP indexes exactly what builds.

A directory below the linted one with its own `beamtalk.toml` is a package of its own: `beamtalk lint` and MCP `lint` check its files, those in its `native/` too, with its own dependencies and settings, as if it were linted by itself. `beamtalk type-coverage` measures such packages the same way, in a directory that has no `src/` of its own; with one, it measures only `src/`. Its dependencies are not fetched for that; without them on disk, unknown classes in it are not reported.

A `.beamtalk-lint-exempt` file in the linted directory lists subdirectory names (one per line, `#` comments) whose diagnostics are suppressed: they are not printed, not counted, and do not affect the exit code. The exempted directories still feed cross-file context — resolution and type information — so they do not create false positives in the files that are reported. This is CLI-only; MCP `lint` does not read the file.

`beamtalk lint` types calls to Erlang functions from the `-spec`s of the installed Erlang/OTP, the package's own Erlang modules and its dependencies, as `beamtalk build` does, and needs no build first. What it reads is cached in `_build/type_cache/`, checked against the `.beam` files.

If some of these types cannot be read, for example because `erl` does not start, `beamtalk lint`, `beamtalk type-coverage` and MCP `lint` stop with an error that gives the reason: without the types they would report correct calls and miss wrong ones. `beamtalk build`, `check` and `test` print the same text as a warning and go on, and the language server shows it as a message.

### `long-line` lint (BT-6344)

`beamtalk lint` warns about a line longer than the package's `[format] line-length` (default 100) and gives the column where it goes over:

```text
line is 104 columns, over the 100-column limit (goes over at column 101)
```

`beamtalk fmt` already breaks every line it can, so a line this rule reports is one the formatter cannot shorten: a `//` or `///` comment, a string literal, or a single token. Shorten or split it by hand, or raise `line-length`. A line is reported once. These lines are never reported:

- an expected-output line (`// => value`), or a line whose overflow is inside a trailing `// =>` annotation;
- a line whose overflow is inside one string literal (an interpolated string counts as one literal, interpolations included), when only closing punctuation follows the literal;
- a line that contains a URL (`scheme://`);
- inside a `///` doc comment, a table row (`/// | ... |`) and every line inside a code fence;
- a line that is a single unbreakable token (after the indent and any `//` or `///`, it has no blank).

The rule is a warning: it is shown, and `beamtalk lint` still exits 0 (this repository holds the `.bt` sources of `stdlib/` and `examples/` at zero findings with `just lint-long-lines`; the `.btscript` files of `stdlib/bootstrap-test`, which `beamtalk lint` does not read, are held there by a test in `beamtalk-lint`). Columns are characters, not bytes. Turn it off with `long-line = "off"` in `[diagnostics]`, or make it fail the run with `long-line = "error"`. Like every lint it runs in `beamtalk lint` and the MCP `lint` tool, not in `build`.

### `untyped-element-send` lint (ADR 0166)

A declaration that names a generic collection class with no type arguments, such as `bodies :: List`, leaves its element type undeclared, so every send to an element is a dynamic send. `beamtalk lint` reports the annotation once, with the number of sends it affects and up to three of them:

```text
untyped-element-send: 7 sends ('=:=', 'x', 'y' and 2 more) on elements of `bodies :: List` are dynamic sends
help: declare `bodies :: List(E)` with the element classes (e.g. `List(Body)`) so sends on its elements can compile to guarded direct calls, or `bodies :: List(Dynamic)` to keep them dynamic on purpose
```

The declarations it tracks are method parameters, annotated locals (`xs :: List := ...`), fields (read directly or through their getter) and method return types, in the file being linted, whose class is `Collection` or one of its subclasses (`List`, `Array`, `Set`, `Bag`, `Dictionary`, ...). An element is a parameter of a block passed to the collection (`do:`, `collect:`, `select:`, `inject:into:`, `keysAndValuesDo:`, ...), the result of a send whose declared return type is the class's own type parameter (`first`, `last`, `at:`, `detect:`, ...), or a local assigned from either. Elements bound by a `match:` pattern are not tracked.

Fix a finding one of two ways:

- **Name the element type** when the elements have one class or a small union: `bodies :: List(Body)`, `subscribers :: Dictionary(Pid, Reference)`.
- **Opt out with `Dynamic`** when the annotation would gain nothing (heterogeneous, abstract-typed or actor elements): `jobs :: List(Dynamic)`, `entries :: Dictionary(String, Dynamic)`. An explicit `Dynamic` element type is declared, not missing, so the lint stays quiet. This is the opt-out: the lint has no `@expect` category or `[diagnostics]` key of its own (the catch-all `@expect lint` and `lint = "off"` cover it as they cover every lint).

The lint does not consult code generation, so it also fires where naming the type would not make the send direct. It is a lint, not a compiler warning: `beamtalk build` never reports it, and like every lint an unsuppressed finding makes `beamtalk lint` exit non-zero. It runs in `beamtalk lint` and the MCP `lint` tool, which share one pipeline.

### CLI/REPL Diagnostic Parity (BT-4334)

The same source must get the same verdict from batch compilation and from a
REPL `load-project`. All surfaces share one checker (`analyse_full` via the
`diagnostic_provider` pipelines) and one severity mapping (the package's
`[diagnostics]` table applied after `@expect` suppression), with the same
config: project-complete knowledge scope inside a package, the manifest's
`has_package_dependencies` guard, `current_package`, the FFI type registry,
and project-known Erlang modules. `beamtalk test` previously compiled
test/fixture files with the conservative `ModuleOnly` default, suppressing
DNU/Type diagnostics the REPL live recheck reported — it now declares the
same scope as `build`.

- `beamtalk build` / `beamtalk test` fail on `Error` diagnostics, and with
  `--warnings-as-errors` also on `Warning`/`Hint` (except the documented
  `UnresolvedClass`/`UnresolvedFfi`/`ArityMismatch` exclusions,
  which an explicit `[diagnostics]` entry can opt back in).
- `beamtalk lint` is the lint-severity gate by default. With
  `--warnings-as-errors` it additionally fails on the live-recheck set — the
  non-error `Dnu`/`Type` diagnostics the REPL whole-image recheck surfaces
  (`relevant_image_diagnostic` in `beamtalk_recheck.erl`) plus any `Error`,
  parse errors included — so it fails the same sources a REPL load rejects.
  The package's `[diagnostics]` table is applied first, through the same
  `apply_diagnostics_table` helper `build` and the REPL use, so a category
  set to `off` passes here exactly as it loads clean in the REPL (BT-4377).
  The severity × category → verdict rule is pinned on both sides by the
  shared fixture
  `runtime/apps/beamtalk_workspace/test/fixtures/live_recheck_verdict_conformance.json`.
  `just ci` does not run this gate; add `beamtalk lint --warnings-as-errors`
  to your own project's CI to get the REPL verdict there. The MCP `lint`
  tool applies the same table and takes the same gate as an optional
  `warnings_as_errors` flag, classified by the same shared rule
  (`diagnostics_policy::is_live_recheck_failure`; BT-4336). Both surfaces
  run the same analysis pipeline (`beamtalk_package::lint_pipeline`, BT-4585),
  `.erl` linting included, so they report the same diagnostics and
  verdict. Both build the FFI type registry the same way too, ADR 0075
  stub tiers included, and for `stdlib/src` targets from the stdlib's
  runtime specs (BT-4643). One input stays surface-specific: MCP reads
  dependencies, and their stubs, only from checkouts already on disk (it
  never fetches). When the CLI cannot resolve its dependencies (a network
  error, a dependency cycle), it reads those same checkouts instead.
- `beamtalk build` re-checks a byte-identical file when a signature it
  type-checks against changes elsewhere (BT-4336): every pre-loaded class
  (project and dependency, trait provisions flattened in), protocol and
  type alias, plus the project-known Erlang modules, is hashed into each file's incremental cache key, so a
  dependent is recompiled — and its diagnostics recomputed — rather than
  replayed from the cache against the old signature. Doc-comment edits and
  line shifts leave the hash alone; any signature change rebuilds the whole
  package (per-file edges: BT-4586).

Intentionally surface-specific behaviour (not parity bugs):

- Plain `beamtalk lint` failing only on lint-severity diagnostics is by
  design; use the flag for the type/DNU verdict.
- `beamtalk build` replays cached diagnostics for a file whose content
  and cross-file analysis surface are both unchanged; `beamtalk build
  --force` or the cache-free `lint` gate re-sweeps everything.
- The compiler-port `diagnostics/3` entry (keystroke squiggles, recheck
  round-trips) runs without on-disk project context (no FFI registry or
  manifest package — BT-4322), while the batch paths load both. FFI-heavy
  code can therefore still read stricter in the REPL than in `build`; that
  residual gap is tracked by BT-4325.
- MCP `lint` without `warnings_as_errors` fails only on `Error`
  diagnostics, not on Lint-severity ones as plain `beamtalk lint` does; its
  `lint_failures` count carries the plain-CLI verdict.

### Build Artifact Layout (`BuildLayout`)

All build output goes under `_build/` in the project root. The `BuildLayout` struct centralises path construction so all commands (build, test, run, repl, deps) use consistent locations.

```text
<project_root>/
  _build/
    dev/
      ebin/                        — compiled .beam files from .bt sources
        .beamtalk-pass1-cache.json — Pass 1 incremental cache
        .beamtalk-beam-hashes.json — Pass 2 .beam staleness sidecar (BT-3120)
      native/
        ebin/                      — compiled .beam files from native .erl sources
        .beamtalk-native-beams.json — what each of those was built from (BT-6808)
        include/                   — generated headers (e.g. beamtalk_classes.hrl)
        default/lib/               — rebar3 hex dependency libs (ERL_LIBS)
        rebar.config               — generated rebar3 config (when hex deps exist)
    deps/
      <name>/                      — git dependency checkout
        ebin/                      — compiled .beam files for the dependency
    separate/                      — a second dev/ and deps/, see below
```

If a workspace of another Beamtalk version runs from the project, `beamtalk build`, `test`, `check`, `lint`, `type-coverage`, `run <Class> <selector>`, `release`, `publish` and `deps` leave its files alone. They write to `_build/separate/` and say so. The workspace doesn't load anything from there, and the editor and `beamtalk-mcp` don't read it either: to take up a new dependency, stop it and start it with the version you use. `beamtalk clean` empties both places. A release always goes to `_build/release/`.

`_build` itself may be a link, for example to another disk. A command that builds or changes the project (`build`, `run`, `test`, `check`, `lint`, `release`, `deps`, `version`) fails if a directory in it that Beamtalk writes to is one, such as `_build/dev/ebin`: a project can come with such a link, and a build would write or delete where it leads. Remove the link and try again; `beamtalk clean` works with it and follows no link. A link in the place of a file in these directories is removed; the file that it leads to stays.

The `ebin/` of a dependency has no `.app` file but the dependency's own. The build removes any other that a package brings along, because Erlang/OTP would find another application by it.

For single-file builds (no `beamtalk.toml`), output goes to `build/` alongside the source file instead of `_build/dev/ebin/`.

### Module Naming

Beamtalk uses a namespaced BEAM module naming scheme to avoid collisions in the flat BEAM module namespace:

| Mode | Module name | Example |
|------|-------------|---------|
| Package (`beamtalk.toml` present) | `bt@<package>@<relative_path>` | `bt@myapp@counter` |
| Single file (no manifest) | `bt@<module>` | `bt@counter` |

Subdirectories within `src/` are reflected in the module name: `src/models/user.bt` in package `myapp` becomes `bt@myapp@models@user`.

### Dependency Compilation Order

When a project has dependencies (declared in `beamtalk.toml`), the build resolves and compiles the full transitive dependency graph in topological order before compiling the project's own sources. Each dependency's class-module index is merged into the project's index so cross-package class references resolve during codegen.

Native Erlang dependencies (`.erl` files under `native/` or hex packages) are compiled after Pass 1 but before Pass 2. This ordering ensures the generated `beamtalk_classes.hrl` header (which maps Beamtalk class names to BEAM module names) is available for native `.erl` files to include.

A `native/*.erl` module is compiled again only when its source, a file it includes, the compiler options, the include paths or the OTP version changed. A new `.beam` replaces the old one in one step, so a node that runs from the same `_build` can load the module at any time during a build. A module that uses a parse transform is compiled on every build, because `erlc` doesn't report the transform's code as an input; its file changes only when the result does. `beamtalk build --force` compiles every module.

### `__beamtalk_meta/0` Protocol

Every compiled Beamtalk class module exports a `__beamtalk_meta/0` function — a zero-process reflection entry point that returns a map of class metadata without requiring any gen_server process to be running:

```erlang
%% Counter, from `beamtalk new demo` (an Actor with `state: value :: Integer = 0`).
%% Abridged: `method_info` shows one of its three methods.
Module:'__beamtalk_meta'() ->
    #{
        class                 => 'Counter',
        superclass            => 'Actor',
        package               => demo,
        kind                  => actor,
        visibility            => public,
        is_sealed             => false,
        is_abstract           => false,
        is_value              => false,
        is_typed              => false,
        is_internal           => false,
        type_params           => [],
        superclass_type_args  => [],
        uses                  => [],
        fields                => [value],
        %% A type is an atom, or a tagged tuple when it is composite:
        %% `List(Integer)` is {generic, 'List', ['Integer']}. `return_type`
        %% and `param_types` below use the same form. A module from an older
        %% compiler has a composite field type as one atom, 'List(Integer)'.
        field_types           => #{value => 'Integer'},
        field_has_default     => #{value => true},
        %% ADR 0124 §1/B5a: per-field slot kind (`eager` | `late`),
        %% instance-side (a class has no fields, ADR 0153).
        field_kinds           => #{value => eager},
        initialize_assigns    => [],
        %% An actor's own fields that need a value after `initialize`, as
        %% `[{port, <<"Integer">>}]`; the key is left out when there are none.
        %% init_required_fields => [],
        method_info           => #{
            increment => #{arity => 0, is_sealed => false, param_types => [],
                           return_type => 'Integer', visibility => public}
            %% ...
        },
        class_method_info     => #{},
        slot_getters          => [],   %% the instance methods generated to answer a slot
        threads_actor_state   => true,
        module_abi            => 10,
        beamtalk_version      => <<"0.11.2-dev+b057876">>,
        otp_release           => <<"28-16.4">>
        %% plus defines_user_class_new0 and defines_user_class_new1 (both false here)
    }
```

This metadata serves multiple purposes:
- **Incremental builds**: The compiler server caches `__beamtalk_meta/0` output for all loaded classes, injecting it into each compilation request so the type checker can validate cross-class method calls on user-defined classes (see [ADR 0050](ADR/0050-incremental-compiler-class-hierarchy.md)).
- **Crash recovery**: When the compiler port restarts, the server scans all loaded BEAM modules and repopulates its class cache from `__beamtalk_meta/0` — no persistent state files needed.
- **Tooling**: Debuggers, documentation generators, and the reflection API (`Beamtalk allClasses`, `Beamtalk help:`) can query class structure without sending a message.

### Hot-Patching

When a `.bt` file is reloaded (via `Workspace load:`, `Counter reload`, `:sync`, or a VS Code file save), the compiler produces new BEAM bytecode and the runtime hot-loads it using standard OTP code loading (`code:load_binary/3`). The runtime replaces the class's row (its published facts) in one write — hot-patched methods take effect on the next message send without restarting the actor.

The compiler server is also notified of the change so its class cache stays current. Since `__beamtalk_meta/0` is a compiled function baked into the module, it reflects the original compilation — not hot-patches. The class's row is the authoritative live view; the compiler server receives updates synthesised from it, not from the stale `__beamtalk_meta/0`.

### Embedded Compiler Architecture

The Beamtalk compiler (`beamtalk-core`, written in Rust) runs as an OTP Port managed by `beamtalk_compiler_server` — a supervised gen_server inside the BEAM node ([ADR 0022](ADR/0022-embedded-compiler-via-otp-port.md)). This replaces the older separate-daemon architecture and provides:

- **Supervised lifecycle** — The compiler port is restarted automatically on crash. No orphaned socket files or manual recovery.
- **A workspace needs its compiler to start** — If the compiler can't be started, `beamtalk repl`, `beamtalk run .` and the MCP server end with the reason and the path of the program. A running workspace is never stopped for it. A program (`beamtalk run Class selector`, a release) runs without a compiler and logs why.
- **Cross-platform** — OTP Ports work on all platforms (Linux, macOS). No Unix-specific IPC.
- **Stateless port** — The Rust compiler binary is a pure function: source code + metadata in, Core Erlang out. All session state (class cache, known variables) lives in the Erlang gen_server and is injected per request via ETF (Erlang Term Format) over length-prefixed frames.

## Check

`beamtalk check` runs the full analysis pipeline — lexing, parsing, type inference, annotation and `@expect` handling, cross-file alias/protocol resolution, and visibility checks — and then generates the code of each file without errors, for what only code generation refuses, such as a field that a `TestCase` assigns in a stored block. It fails on the same error diagnostics as `beamtalk build`, and writes no output files.

```bash
beamtalk check              # Check the current project
beamtalk check path/to/dir  # Check a specific directory
beamtalk check path/to/file.bt  # Check a single file
```

**What it runs:** Pass 1 indexing plus the full semantic-analysis pipeline and code generation over every source file. It checks all files instead of stopping at the first failure, several at a time (one per core), and reports them in the order of their names.

**A path in a package:** For `src`, `test`, a directory below them or one file there, `check` reads the whole package, so it knows its other classes, and reports only on the files you named. If another file has syntax errors, a note names it. Without a path, `check` leaves out `test/`, as `build` does.

**What it skips:** No `.core` or `.beam` files are written for Beamtalk sources (the package's own `native/*.erl` is compiled, see below), the findings of the post-codegen verifier are not shown, and no OTP packaging (`.app` file, corpus) is produced.

**FFI note:** `check` compiles the package's own `native/*.erl` first (as `build` does), so its `-spec`s type FFI calls the same on a clean tree as after a build. A passing `beamtalk check` still does not guarantee `beamtalk build` succeeds.

**Warning flags:** `--warnings-as-errors` also fails on `Warning`/`Hint` diagnostics (same exclusions as `build`); `--no-warnings` suppresses warning output. The two are mutually exclusive (BT-5045).

**Exit codes:** 0 for success, 1 if any file produces an error-severity diagnostic (or a warning under `--warnings-as-errors`).

## Releases (ADR 0125)

`beamtalk release` assembles a standard OTP release — a self-contained directory (or tarball) bootable with `erl -boot`, independent of the development workspace. Requires an `[application]` section in `beamtalk.toml` (a release is a long-running service with a root supervisor).

```bash
beamtalk release                                    # build the release
beamtalk release --output dist/                     # override output directory
beamtalk release --no-include-erts                  # slim image; requires host OTP
beamtalk release --upgrade-from prev-release/       # shape-compatibility preflight
beamtalk release --force                            # force rebuild
beamtalk release --force-output                     # replace an unmarked, release-shaped --output dir
```

### Release Configuration

Configured via the `[release]` section in `beamtalk.toml`:

```toml
[release]
name = "myapp"                    # release name (defaults to package name)
apps = ["extra_otp_app"]          # additional OTP apps to include beyond the computed closure
include-erts = true               # bundle ERTS (default: true)
strip-beams = false               # drop debug_info chunks from .beam files
include-compiler = false          # stage the compiler port binary (for runtime compilation)
console = false                   # start with an interactive console (requires a cookie; see deploying.md)
bind = "127.0.0.1"               # REPL bind address (only meaningful when console = true)
sys-config = "config/sys.config"  # custom sys.config path
vm-args = "config/vm.args"        # custom vm.args path
```

The release name must not contain `@` (it forms part of the `-sname` flag).

### What a Release Contains

| Directory | Contents |
|-----------|----------|
| `lib/<app>-<vsn>/ebin/` | Compiled `.beam` files for each app in the closure |
| `lib/<app>-<vsn>/priv/` | An app's `priv/` directory, when it has one, copied from beside its source `ebin/` (dependency `priv/` is staged to `_build/deps/<name>/priv` at build time, by the same rule for links, and again when a file in it changed), so `code:priv_dir/1` resolves |
| `lib/beamtalk_stdlib-<vsn>/priv/exec/<os>-<arch>/` | `beamtalk-exec`, the helper that starts programs (`Subprocess`, `ReactiveSubprocess`), for the platform of the build. The target machine needs no Beamtalk, but [must be of that platform](development/deploying.md#starting-programs), also with `--no-include-erts` |
| `erts-<vsn>/` | Bundled Erlang runtime (when `include-erts = true`) |
| `releases/<vsn>/` | `.rel`, `start.boot`, `sys.config`, `vm.args` |
| `releases/<vsn>/beamtalk-provenance.json` | OTP/beamtalk versions, `required_otp` range |
| `releases/<vsn>/shapes.json` | Flattened field maps and migration tables for upgrade safety |
| `releases/RELEASES` | OTP release metadata |
| `bin/<name>` | POSIX launcher script |
| `bin/<name>.cmd` | Windows launcher script |
| `<name>-<vsn>.tar.gz` | Distributable tarball: the same release as the directory, launcher included — unpack it anywhere and run `bin/<name>`. It leaves out `releases/RELEASES` (absolute paths of the build host's directory) and the `.beamtalk-release` output marker |

### Launcher Commands

The generated `bin/<name>` script (and `bin/<name>.cmd` on Windows) supports these commands:

| Command | Description |
|---------|-------------|
| `foreground` (default) | Start the release in the foreground |
| `stop` | Stop a running release |
| `ping` | Check if the release is running. Answers `pong` (exit 0) only once the release has finished booting, so its own classes are registered and an `rpc` straight after is safe; while it is still starting it exits 1 with "is starting" |
| `remote_console` | Attach a remote Erlang shell. A crash of an actor started from it shows there too, with the declared secrets redacted |
| `eval "Class selector [args]"` | Dispatch one entry in a throwaway VM (no distribution) |
| `rpc "Class selector [args]"` | Dispatch one entry into the running node over Erlang distribution |
| `version` | Print the release version |

When the release runs on a host OTP (`--no-include-erts`), the launcher refuses to start if the host OTP major is outside the release's `required_otp` range: the build major to build major + 2, recorded in `beamtalk-provenance.json`. A release that bundles its own ERTS skips the check.

epmd (the Erlang port mapper) keeps running after `stop`, as it always does. On Windows, `bin\<name>.cmd` has erl start it from outside the release directory, with its working directory outside it too, so a stopped release can be replaced in place with `beamtalk release --output <dir>`. It uses the host's `epmd.exe` on `PATH`, unless that one belongs to a beamtalk release, and otherwise a per-user copy of the bundled one in `%LOCALAPPDATA%\beamtalk\epmd\erts-<vsn>\`. It honours `ERL_EPMD_PORT`. A release built by an older beamtalk started epmd from `<dir>\erts-*\bin`, in the launcher's working directory. If such an epmd is still running, `beamtalk release --output <dir>` names it and prints how to stop it: `epmd -kill` with its port when no node is registered with it, or `taskkill` when its port cannot be found.

### Upgrade Preflight

`beamtalk release --upgrade-from <prev-release-dir-or-tarball>` compares the new release's `shapes.json` and `beamtalk-provenance.json` against a previous release and prints a compatibility report:

- **Error** (non-zero exit): a `shapeVersion:` bump without a corresponding `migrateFromVN:` method
- **Warning**: field changes without a version bump, removed classes, a changed `module_abi`, or a changed stdlib method that compiled code runs in place of a send

An upgrade is a restart: stop the running release and start the new one. With a changed `module_abi` there is no other way, because a running node refuses a module of another ABI. It also refuses a stdlib module that changes a method compiled code runs in place (`restart_required`, see [language features](guide-actors.md#passing-blocks-through-class-methods)). The refusal changes nothing: the class keeps its code, and its actors keep running.

Use this as a CI deploy gate to catch missing migration methods before production. [Upgrading](beamtalk-upgrading.md#releases) has the steps for a release built with 0.11.

## REPL

The Beamtalk REPL is an interactive development environment connected to a persistent workspace — a detached BEAM node that survives disconnections ([ADR 0004](ADR/0004-persistent-workspace-management.md)). Actors keep running between sessions; REPL variable bindings are session-local.

**`BEAMTALK_HOME`.** The CLI, VS Code extension and runtime resolve workspace state under `~/.beamtalk` by default. Set `BEAMTALK_HOME` to override this root (e.g. `export BEAMTALK_HOME=/data/beamtalk`). Without it, the root is `<home>/.beamtalk`, where `<home>` is resolved by the same rule on every platform and in every component (CLI, MCP, LSP and runtime): `HOME` if set and non-empty, then `USERPROFILE`, then the operating system's profile folder. On Windows this means a `HOME` set by Git Bash, MSYS or an isolated test environment wins over your profile folder. Earlier CLI versions ignored `HOME` on Windows, so if you set it, workspaces started before upgrading live under `%USERPROFILE%\.beamtalk`: stop them with the old CLI first, or set `BEAMTALK_HOME=%USERPROFILE%\.beamtalk` to keep using that root. The detached BEAM node, `beamtalk workspace`, and the VS Code extension all honour the same variable, so they agree on where workspaces live. The CLI always passes the root it resolved to the nodes it starts as `BEAMTALK_HOME`, so code in a workspace sees it set even when you did not set it. Every other environment variable the code reads is listed in [environment-variables](development/environment-variables.md); the `beamtalk workspace` subcommands and flags are in [cli-workspace](cli-workspace.md).

### Starting the REPL

```bash
beamtalk repl                # Start or reconnect to workspace
beamtalk repl --foreground   # Start node in foreground (debug mode; starts epmd if none is running; conflicts with --workspace,
                             # --persistent, --ephemeral and --idle-timeout)
beamtalk repl --idle-timeout 600  # Stop the workspace after 10 idle minutes
beamtalk repl --no-application    # Open the project without starting its application
beamtalk repl --env SHOP_DB       # Pass this variable of the shell on to the workspace
beamtalk repl --port 9090    # Use a specific port
beamtalk repl --node mynode  # Use a specific node name
beamtalk repl ssh://devbox/src/app   # Run the REPL on a remote host over ssh
beamtalk -C ~/src/app repl   # Run as if started in that directory (like `git -C`)
```

**Remote workspaces (ADR 0165).** `beamtalk repl` and `beamtalk workspace attach` accept an `ssh://[user@]host[:port]/<dir>` address and `beamtalk-mcp` takes `--remote ssh://...`; the remote `beamtalk` runs `-C <dir>` on that host over the system `ssh`, so the workspace cookie never leaves it. `--remote-command <path>` (or `BEAMTALK_REMOTE_COMMAND`) names the remote program. See [Remote Access](development/remote-access.md).

**Stopping a node with undelivered output.** When a workspace node stops, output still queued to a port (for example, for a child process that has stopped reading its input) is given 5 seconds to be delivered. What is left after that is dropped, and the node's exit status is then 255 instead of 0. The workspace has saved its state by then. The limit is the VM flag `+zhft 5000`; without it the node would wait for ever. Releases set it too (see [Deploying](development/deploying.md#stopping-a-release)).

**Session idle period.** A REPL session whose client disconnected stays resumable for 4 hours, then the workspace stops it. A session no client ever attached to (a dist-attached LiveView) is stopped after the same period without an eval. Change the period with the `BEAMTALK_SESSION_IDLE_SECONDS` environment variable of the workspace node, or with `{beamtalk_workspace, [{session_idle_seconds, N}]}` in `sys.config` (which wins). This is separate from `--idle-timeout`, which stops the whole workspace node.

On startup, the REPL prints the version and a help hint:

```text
Beamtalk v0.11.2-dev+b057876 (2026-12-14)
Type :help for available commands, :exit to quit.

  Workspace: 2398efd4b2b6 (auto-discovered from /home/you/project)
  Project:   /home/you/project

Connected to REPL backend on port 45215.
[beamtalk] session: session_1797239475942833_5a55b20abd746dbf

>
```

A release build prints its plain version (for example `Beamtalk v0.11.2`).

If a workspace is already running (from a previous session or another terminal), the REPL reconnects to it. All previously loaded classes and running actors are still available.

### Expression Evaluation

The REPL evaluates any Beamtalk expression and prints the result. Variables assigned in one expression persist across subsequent expressions within the same session.

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> x := 42
42

> x + 10
52

> Workspace load: "examples/counter.bt"
#(Counter)

> counter := Counter spawn
Actor(Counter, 0.503.0)

> counter increment
1

> counter getValue
1
```

Actor message sends are synchronous: the send returns the reply, in the REPL and in compiled code alike. Use postfix `!` for an asynchronous cast.

Variable reassignment works as expected:

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> x := 100
100

> x + 10
110
```

Loop mutations also persist across REPL inputs:

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> count := 0
0

> 5 timesRepeat: [count := count + 1]
nil

> count
5
```

### Commands Reference

REPL commands start with `:` and provide shortcuts for common operations. Most are thin wrappers around Beamtalk-native message sends ([ADR 0040](ADR/0040-workspace-native-repl-commands.md)), so the same operations work from compiled code, scripts, and actor methods.

What `:help <topic>`, `:test`, `:sync`, `:bindings` and `:clear` mean, the workspace says. `beamtalk repl` can connect to a running workspace of another Beamtalk version if both speak the same protocol; a line at the start then names both versions. Your code, also what `:sync` loads, is compiled and run with the workspace's version. If the workspace doesn't have a command, the REPL says so. The Workspace panel of the [IDE](deployment/remote-liveview-ide.md) has these commands too.

#### Code Loading

| Command | Native equivalent | Description |
|---------|-------------------|-------------|
| *(none)* | `Workspace load: "path/to/file.bt"` | Compile and hot-load one `.bt` file; answers the list of loaded classes. A directory is an error |
| *(none)* | `Counter reload` | Recompile a class from its source file |
| `:sync` / `:s` | `Workspace sync` | Sync workspace with project (requires `beamtalk.toml`) |
| `:recheck image` | `Workspace recheckImage` | Re-check all live classes for stale callers / broken signatures |
| `:unload Counter` | *(removes class)* | Unload a user class from the workspace |

There are no `:load` or `:reload` commands: `:load path` answers `Unknown command: :load (type :help for a list of commands)`. Use `Workspace load:` for one file, `Counter reload` for one class, and `:sync` for the whole project.

**`Workspace load:`** compiles the file and hot-loads the resulting BEAM module. If a class with the same name already exists, the new code replaces it — live actors pick up the new methods on their next message send.

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> Workspace load: "examples/counter.bt"
#(Counter)

> c := Counter spawn
Actor(Counter, 0.497.0)

> c increment
1
```

`Workspace load:` takes a single file; passing a directory raises `Failed to read file: eisdir`. To load several files, use `:sync` (the whole project) or one `Workspace load:` per file. Loading a directory is deliberately not provided (BT-5113): `:sync` is the multi-file path and understands `beamtalk.toml`, source roots and incremental reuse, which a bare directory walk would not.

**`:sync`** loads (or reloads) the entire project defined by `beamtalk.toml` in the current directory. It is incremental: unchanged files are skipped, except that a class is compiled again when a protocol it `uses:` changed, or something of a dependency that it uses:

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> :sync
Reloaded 2 of 2 files
Classes: Counter, Demo

> :s
Reloaded 0 of 2 files (2 unchanged)
```

A sync first compiles all the files, and then loads them one after another. Each is checked against the new version of all the others, as `beamtalk build` checks them. So the warnings of a sync are those of the build. When a file does not compile, its old version stays loaded while the other files are checked against the new one; the error says so when another file that was loaded uses it. Fix the file and sync again.

Actors go on running during a sync, those of a changed class with its new code as soon as that is loaded. So files with new classes are loaded first: when the new code of a running actor needs a new class, it is there. A new class or protocol that does not compile keeps out the changed files whose code refers to it, directly or through other new ones. Their old versions stay loaded, and an error for each names what to fix. Some cases are not covered:

- A changed class can run before another changed class whose new method it calls. The call raises `does_not_understand` until that one is loaded too, which can end an actor. That takes a few hundredths of a second per file that is loaded in between: about 0.1 seconds in all for a sync of 3 files, 0.3 for 10 and 8 for 329. The Erlang VM can't load modules like these all at once.
- When a changed file is kept out or does not compile, another changed file that calls a new method of its class is loaded all the same. The call raises `does_not_understand` until you have fixed the error and synced again.
- A new class whose superclass changed is loaded after that superclass. If the superclass refers to the new class, its code runs without it for a moment. If the new class does not compile, the error says that the superclass is loaded and needs it.

The Erlang compiler, which takes most of the time, works on several files at once: on as many as there are cores, at most four, at low priority so that the actors go first. If somebody changes a class while a sync runs, the files that are still to be loaded are compiled again, each right before its load. That takes longer, and longer between two loads. It is the same for the one sync in which two files take over each other's classes. If somebody changes a class whose own file is still to be loaded, the sync warns: when the file had changed too, the version in the file is loaded, and `Workspace changes` still lists the edit; otherwise the edit is kept.

A changed dependency is built and loaded first, and named in the summary; see [Changing a Dependency While the Workspace Runs](beamtalk-packages.md#changing-a-dependency-while-the-workspace-runs).

**`:unload`** removes a user class from the workspace. Stdlib classes cannot be unloaded:

```text
> :unload Counter
"Class 'Counter' removed from system"

> :unload Integer
Error: Cannot remove stdlib class 'Integer'
Hint: Stdlib classes are protected and cannot be removed.

> :unload MyClass
Error: No class is called `MyClass`.
Hint: Use Workspace classes to see loaded classes.
```

#### Inspection and Documentation

| Command | Native equivalent | Description |
|---------|-------------------|-------------|
| `:help` / `:h` / `:?` | *(none)* | Show REPL help message |
| `:help Counter` | `Beamtalk help: Counter` | Show class documentation and methods |
| `:help Counter increment` | `Beamtalk help: Counter selector: #increment` | Show method documentation |
| `:help Counter class` | *(class-side docs)* | Show class-side methods (spawn, new, reload, ...) |
| `:help Counter class create:` | *(class-side method docs)* | Show class-side method documentation |
| `:help Erlang lists` | `Beamtalk erlangHelp: "lists"` | Show Erlang module docs and function signatures |
| `:help Erlang lists reverse` | `Beamtalk erlangHelp: "lists" selector: #reverse` | Show Erlang function docs and type signature |
| `:bindings` / `:b` | *(session-local)* | Show current variable bindings |
| `:show-codegen <expr>` / `:sc <expr>` | *(REPL-only)* | Show generated Core Erlang for an expression |

**`:help`** provides interactive documentation lookup:

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> :help Integer
│ == Integer < Number ==
│ [sealed]
│ Integer — Whole number arithmetic and operations.
│ Integers in Beamtalk are arbitrary precision (Erlang integers).
...
│ Instance methods:
│   % [sealed]
│   * [sealed]
...
│ Class methods:
│   parse: text :: Binary radix: base :: Integer -> Result(Integer, Error) [sealed]
│ Inherited from Number (13 methods): between:and:, degreesToRadians, isFloat, ... (10 more)
│ Inherited from Object (28 methods): class, clearField:, delegate, ... (25 more)
│ Inherited from ProtoObject (3 methods): ==, doesNotUnderstand:args:, perform:withArguments:timeout:
│ Inherited class methods from Object (1 methods): delegate
│ Inherited class methods from Value (2 methods): new, new:
│ Use :help ClassName selector for method details, or Beamtalk help: ClassName selector: #method in code.nil

> :help Integer +
== Integer >> + ==
│ [sealed]
│   + other :: Number -> Integer
│ Add an integer to the receiver.
│ ## Examples
│ ```beamtalk
│ 3 + 4         // => 7
│ -1 + 1        // => 0
│ ```nil

> :help Integer isPositive
== Integer >> isPositive ==
│ (inherited from Number)
│   isPositive -> Boolean
│ Test if the receiver is positive (greater than zero).
│ ## Examples
│ ```beamtalk
│ 5 isPositive      // => true
│ -3 isPositive     // => false
│ 0 isPositive      // => false
│ ```nil
```

Package-qualified class names are also supported:

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> :help stdlib@Integer
== Integer < Number ==
│ [sealed]
│ Integer — Whole number arithmetic and operations.
...
```

Erlang FFI modules are also supported — shows type signatures and EEP-48 docs:

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> :help Erlang lists
Erlang module: lists
List processing functions.
This module contains functions for list processing.
...
Functions:
  all: pred :: Block list: list :: List -> Boolean
  any: pred :: Block list: list :: List -> Boolean
  append: listoflists :: List -> List
  append: list1 :: List list2: list2 :: List -> List
...

> :help Erlang lists reverse
lists:reverse
  Erlang: -spec reverse(List1, Tail) -> List2
                 when
                     List1 :: [T],
                     Tail :: term(),
                     List2 :: [T],
                     T :: term().
  Erlang: -spec reverse(List1) -> List2
                 when List1 :: [T], List2 :: [T], T :: term().
  reverse: list1 :: List tail: tail :: Dynamic -> List
  reverse: list1 :: List -> List
Returns a list containing the elements in `List1` in reverse order.
...
```

Tab completion works for module names (`:h Erlang li<TAB>`) and function names (`:h Erlang lists re<TAB>`). The names of packages complete too, in `Package classes: "` and `Package named: "`.

**`:bindings`** lists the variable names bound in the current session
(BT-2369 / ADR 0081 Phase 6: it evaluates `Session current bindings keys`, so
it shows binding *names*; evaluate a name to see its value):

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> x := 42
42

> name := "hello"
"hello"

> :bindings
  name
  x
```

**`:show-codegen`** displays the Core Erlang output for any expression, useful for understanding what the compiler generates:

```erlang
> :sc 2 + 3
module 'beamtalk_repl_codegen_3' ['eval'/1,
				  'module_info'/0,
				  'module_info'/1]
  attributes []
'eval'/1 =
  fun (Bindings) ->
	let <State> = Bindings
	in  let <Result> =
		call 'erlang':'+'
		    (2, 3)
	    in  {Result,State}
...
end
```

The expression itself becomes the `call 'erlang':'+' (2, 3)` inside `eval/1`; the module name changes with each evaluation.

#### Testing

| Command | Native equivalent | Description |
|---------|-------------------|-------------|
| `:test` / `:t` | `Workspace test` | Run all loaded test classes |
| `:test CounterTest` | `Workspace test: CounterTest` | Run a specific test class |

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> Workspace load: "test/counter_test.bt"
#(CounterTest)

> :test CounterTest
TestResult(2 tests, 2 passed (0.0s))
```

`:test` first syncs the project's test files, then runs. `Workspace test` runs only the test classes already loaded, so in a fresh session it can report `TestResult(0 tests, 0 passed (0.0s))` until the tests are loaded (`:test` or `Workspace load:`).

#### ChangeLog and flush (ADR 0082)

The live-edit save model: live patches install in memory and append to the
workspace **ChangeLog**; the on-disk `.bt` files are only updated when you
`flush`. See [Language Features — Saving live edits back to disk](guide-live-code.md#saving-live-edits)
for the full model.

| Command | Native equivalent | Description |
|---------|-------------------|-------------|
| `:changes` | `Workspace changes` | Show the ChangeLog (returns a `ChangeLog` object) |
| `:dirty` | `Workspace changes dirtyMethods` | Per-class set of dirty selectors |
| `:flush` | `flush` operation (as `Workspace flush`) | Write every durable + flushable Tier 1 entry back to its source file |
| `:flush Counter` | `flush` operation, class scope | Flush entries targeting one class |
| `:flush #'new-class'` | `flush` operation, kind scope (`new-class`, `remove-method`, `remove-class`, `rename-class`, `rename-method`) | Flush only entries of one kind |
| `:flush #increment` | `flush` operation, selector scope | Flush entries for one method selector in every class |
| `:flush Counter>>#increment` | `flush` operation, class + selector scope | Flush entries for one method of one class |
| `:flush #{ #file => "path" }` | `flush` operation, file scope | Flush entries against one file |
| `:flush-destructive` | `flush` operation with `confirm_destructive` | Flush all pending entries including Tier 2 (`remove-class` — file deletion); prompts `y/N` |
| `:flush-destructive Counter` | `flush` operation, class scope, `confirm_destructive` | Destructive flush scoped to one class; prompts `y/N` |
| `:remove-method Counter increment` | `Counter removeSelector: #increment` | Remove a method from a class (strips optional `#` from selector) |
| `:remove-class Counter` | `Counter removeFromSystem` | Remove a class entirely (memory-only; prompts `y/N`). Flush separately to delete the file |
| `:rename-class Counter Accumulator` | `Counter renameTo: #Accumulator` | Rename a class (memory-only; prompts `y/N`). Flush separately (`:flush-destructive`) to move the file and rewrite cross-file references |
| `:rename-method Counter increment incrementBy` | `Counter renameSelector: #increment to: #incrementBy` | Rename a method, instance-side only (memory-only; prompts `y/N`). Flush separately to write confirmed sites to disk |

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> Workspace load: "src/counter.bt"
#(Counter)

> Counter >> increment => self.value := self.value + 1   // memory patched, logged
⚠ reload check: Counter>>increment signature changed; 1 caller re-checked, 0 stale
"Counter>>increment"

> :dirty
#{#Counter => Set(#increment)}

> :flush
Flushed 1 change(s) across 1 file(s)

> :dirty
#{}
```

A file that was formatted before is still formatted after a flush
([Layout](guide-live-code.md#layout)).

If `flush` detects an external edit on a target file, nothing is written; the
entries stay pending and the result's `conflicts` name the file. When a target
file is gone, its entries stay pending too, but as a rule the other files are
written, and `:flush` begins with "Partial flush". Recover with
`Workspace changes revert: anEntry` (undo one change, e.g. by re-installing a
method's prior body), `Workspace changes revertAll: entries` (undo several in one
step; it leaves alone what someone else edited since), `Workspace changes clear` (drop the pending ChangeLog
entries — note already-installed patches remain live until workspace restart; use `revert:` if
you also want to roll back the in-memory method body), or reconcile the file by
hand and retry `:flush`.

For write-through editor semantics: `Workspace autoflush: true` flips a
per-workspace setting so every successful durable patch flushes immediately.
The setting persists across restarts. It waits while an edit from a connection
without `save` access is pending (see
[`autoflush`](guide-live-code.md#autoflush)).

#### Session Control

| Command | Description |
|---------|-------------|
| `:interrupt` / `:int` | Cancel a running evaluation (out-of-band interrupt over a separate connection) |
| `:clear` | Forget the names you gave |
| `:raw-mfa [on\|off]` | Per-session: list every stack frame of an error (hidden ones too) with its raw `module:function/arity`; bare `:raw-mfa` toggles. Affects only this session |
| `:exit` / `:quit` / `:q` | Exit the REPL (Ctrl+D also works) |

**`:clear`** removes all session-local variable bindings:

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> x := 42
42

> :clear
Bindings cleared.

> x
Error: Undefined variable: x
Hint: Check the spelling of `x`, or assign it with `:=` before use
```

**`:interrupt`** cancels a running evaluation. Because the main connection is blocked while an eval is in progress, the interrupt is sent out-of-band on a separate connection. Ctrl-C during an eval sends an interrupt automatically.

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> :interrupt
Interrupt sent for your last evaluation.
```

When there is nothing to interrupt it answers: ``Nothing of yours to interrupt. `:interrupt` never cancels another shell's evaluation; Ctrl-C in the shell that is running it does.``

### Multi-line Input

The REPL automatically detects incomplete input (unclosed brackets, trailing operators, etc.) and shows a `..>` continuation prompt. For constructs where the REPL cannot determine completeness from syntax alone — protocol definitions and class definitions without methods — press **Enter on a blank line** to submit the accumulated input.

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> Protocol define: Greetable
..>   greet -> String
..>                          ← blank line submits the definition
"Protocol Greetable defined"
```

The box of the Workspace in the IDE (`beamtalk ide`) follows the same rule: **Enter** runs what is finished and makes a new line where it is not. **Ctrl+Enter** (**⌘ Enter** on a Mac) and the button always run it as it is, and **Shift+Enter** always makes a new line.

Class definitions with at least one method (`=>`) auto-submit. A line that ends in the `=>` itself waits for the body of the method. A blank line is only needed for class headers with state declarations only (before you have added methods):

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> Actor subclass: Config
..>   state: verbose = false
..>                          ← blank line submits the class
"Config"
```

Multi-line expressions work naturally with blocks, collections, and keyword messages:

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> [
..>   :x |
..>   x * 2
..> ] value: 21
42

> #{
..>   #name => "Alice",
..>   #age => 30
..> } at: #name
"Alice"
```

While the input leaves a string literal open, the continuation prompt is `.."> `. The string may hold lines that look like a class definition; the input waits until the closing `"` (BT-5778):

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> s := "doc
.."> Object subclass: Foo
..">   bar => 1
.."> "
⚠ string literal runs over a line that starts a definition (`Object subclass: Foo`); if a closing " is missing before it, add one
"doc\nObject subclass: Foo\n  bar => 1\n"
```

Each line is added as typed while a string is open, so indentation and trailing spaces inside the string are kept; other lines are trimmed (BT-5836), except that a line ending in the space character literal `$ ` keeps its space (BT-5846).

Use **Ctrl+C** to cancel multi-line input without submitting, for example after a missing `"`.

### Interactive Class Definitions

Classes can be defined directly at the REPL prompt without writing a `.bt` file:

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> Actor subclass: InlineCounter
..>   state: value = 0
..>   increment => self.value := self.value + 1
"InlineCounter"
```

Methods can be added or replaced on a class whose source the workspace holds, using Tonel-style standalone method definitions (`>>`). The REPL recompiles the class from its stored source and hot-loads it:

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> InlineCounter >> getValue => self.value
"InlineCounter>>getValue"

> c := InlineCounter spawn
Actor(InlineCounter, 0.502.0)

> c increment
1

> c getValue
1
```

Redefining a method replaces it for all future message sends, including on existing actor instances:

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> InlineCounter >> increment => self.value := self.value + 10
"InlineCounter>>increment"

> c2 := InlineCounter spawn
Actor(InlineCounter, 0.520.0)

> c2 increment
10
```

This is a live edit, not a way to extend a class from another file. It works for a class of your project and for a class of a [dependency](beamtalk-packages.md#changing-a-class-of-a-dependency), whose change is never written to a file. A stdlib class is read-only in the workspace, and a class whose source is not known (one made with `ClassBuilder`) fails with "Class source not available". In a `.bt` file, `Foo >> sel => ...` is valid only in the file that defines `Foo`, where it is folded into the class. In any other file it is a compile error, reported by `build`, `check`, `lint`, MCP `lint`, the LSP and `Workspace load:` (ADR 0152).

### Hot Reload

When a class is reloaded (via `Workspace load:`, `Counter reload`, `:sync`, or an inline redefinition), existing actor instances pick up the new code on their next message send. State is preserved across the reload.

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> Workspace load: "examples/counter.bt"
#(Counter)

> c := Counter spawn
Actor(Counter, 0.497.0)

> c increment
1

> c increment
2

// Edit counter.bt to change increment behavior, then:
> Counter reload
Counter

// Existing actor uses the file's current code, state preserved
// (unedited here, so the count carries on from 2)
> c increment
3
```

Class-based reload uses the source file path recorded at load time:

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> Counter sourceFile
"/home/you/project/examples/counter.bt"

> Counter reload     // Recompiles from that path
Counter

> Integer sourceFile // Stdlib classes have no source file
nil

> Integer reload     // Cannot reload stdlib
Error: Integer has no source file; stdlib classes cannot be reloaded
(8 frames hidden; :raw-mfa shows all)
```

`sourceFile` answers the absolute path of the file that was loaded.

#### Values built before a reload

An actor's state is migrated when its class is reloaded. A `Value` has no process: an instance can sit in a binding, an actor's state, an ETS table, a message or a file, so a reload changes none of them. An instance keeps the fields it was built with, and is read in its class's **current** shape:

| The class now | Reading the field on an older instance |
|---|---|
| declares a field with a default | answers the default, the expression `new` evaluates. It is evaluated again at each read, so `DateTime now` or a unique id differs each time |
| declares a field without a default | answers `nil`; in a `typed` class whose field type does not allow `nil`, raises `shape_migration_failed`, naming the class and the field |
| no longer declares the field | the stored value is ignored: `fieldAt:` answers `nil`, and `fieldNames` and the Inspector leave it out |

These are the rules for an actor's state, except that the error comes when the field is read, not at the reload. A method that reads such a field through `self` raises on entry, before its body runs, even if the read is in a branch that would not be taken. They hold for `self.field`, the getter, `fieldAt:`, `hasField:`, `fieldNames`, a map pattern or destructure (`#{#field => v}`), printing and the Inspector, for inherited fields when only the parent was reloaded, and for an instance that a new [release](development/deploying.md) reads back from storage. Printing never raises: a field with no value prints as `<unassigned>`. Reading, printing or inspecting an older instance evaluates the class's defaults, as `new` does, so a default with a side effect (`Worker spawn`) has it each time.

```text
> p := Point x: 1 y: 2
Point(x: 1, y: 2)

// Edit point.bt to add `field: z = 0`, then:
> Point reload
Point

> p z
0

> (p withZ: 5) z
5
```

Some things can still show that an instance is old:

- **`==`, `=:=` and `hash`.** An older instance equals another one with the same stored fields, and does not equal one built after the reload until the new fields are set (`p withZ: p z`). So a reload does not lose a `Value` used as a `Dictionary` key.
- **`self`.** In a method that reads a missing field through `self.field`, `self` is a copy with the fields filled in. So `self =:= other` compares that copy, and a `self` that the method answers or sends on has the new fields, while the caller's instance does not. The same holds for a variable or catch-all arm of a `match:` whose map patterns name a missing field.
- **`with*:`** copies the instance as it is and sets one field; other missing fields stay missing.
- **A map pattern inside another pattern** matches the stored fields only.
- **A removed field** the instance still holds is still listed when the value is printed, with `"[redacted]"` as its value (it may have been a [secret field](guide-classes-and-values.md#secret-fields)); it matches a map pattern that names it, and `hasField:` answers `true` for it.

A field read on an instance that has all its fields costs what it did before.

#### Processes that run the old code

The BEAM keeps two versions of a class's code: the current one and the one before it. A process that is inside one of the class's methods when the class is reloaded finishes that method on the version it started with. That is fine for one reload. A second one needs the place of the version that process still runs, so the process is ended.

A load always goes through. It first waits up to half a second for such processes to leave the old version, then ends the ones that have not, and names them in its warnings and in the workspace log:

```text
Loading Cart ended 1 process(es) that still ran its code from before the previous load: Cart <0.312.0> in gen:do_call/4, called from Cart>>waitForPayment:
```

Loading a whole project (`:sync`, or the IDE's sync) waits once for all its classes and native modules together, not once for each. The half second starts at the first one whose old version is still in use. By the time a later one is loaded, its processes have had the same half second to leave.

A supervised actor that is ended this way is restarted by its supervisor, on the new code. The rule is the same for every way to load a class into a workspace: `reload`, `Workspace load:`, `:sync`, a saved method or an inline redefinition. It also holds for the native `.erl` modules of a project. Saving one in the LiveView IDE loads it once, like a `reload`.

Most waiting processes are not affected, because a method whose last act is a send leaves nothing of itself behind. A process that waits in `core resultOf: id`, where the method is only `resultOf: id => self store waitFor: id`, survives any number of reloads of `core`'s class. That holds for supervisor methods, `Value` methods and class methods, which run in the process that calls them, and for a process that waits for an actor's reply.

These do keep running the class's code while they wait:

- a method that still has something to do after the wait: `(self store waitFor: id) + 1`, or a statement after it;
- a wait inside `on:do:`, `ensure:` or a block with a `^`, since the method has to be there to catch what comes out;
- a wait directly in an Erlang function whose argument types the compiler knows (`Erlang timer sleep: 60000`), since the method turns an Erlang error into a Beamtalk one;
- an actor that is busy in one of its own methods, since the actor sends the reply and keeps the new state afterwards.

To write a long wait that survives any number of reloads, do one of these:

- make the wait the last thing the method does, so that the method only delegates to it, and put the wait itself in a class you don't reload;
- wait in a process of its own, running code you don't reload, that sends the answer on as a message. The actor then stays free between messages.

Outside a workspace there is no wait and no warning: `code:load_file/1` and an OTP release upgrade with `brutal_purge` end the processes on the older version, as for any Erlang module.

### Workspace and Reflection Facades

`Beamtalk` and `Workspace` are ordinary sealed, stateless classes whose API is entirely class-side (ADR 0129) — no `current` accessor, no injected name. `Beamtalk` works in the REPL, in compiled code and via the MCP server; `Workspace` works wherever a workspace runs and raises `no_workspace` elsewhere (`Workspace isAvailable` asks without raising). See the [language reference](guide-workspace-and-reflection.md#workspace-and-reflection) for the full tables.

**`Beamtalk`** — system reflection:

| Method | Description |
|--------|-------------|
| `version` | Beamtalk version string |
| `allClasses` | All registered classes as class objects |
| `classNamed: #Counter` | Look up a class by name |
| `help: Counter` | Formatted class documentation |
| `help: Counter selector: #increment` | Formatted method documentation |
| `erlangHelp: "lists"` | Documentation for an Erlang module (`erlangHelp:selector:` for one function) |
| `releaseInfo` | This node's release provenance (`#{#release => nil}` outside a release) |
| `shapeManifest` | Shape manifest of every registered project class |

Logging and debug control (`logLevel`, `enableDebug:`, ...) live on `Logger`, not `Beamtalk`.

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> Beamtalk version
"0.11.2-dev+b057876"

> Beamtalk allClasses
#(Demo, Counter, Printable, JsonRepresentable, JsonMappable, Enumerable, ...)

> Beamtalk classNamed: #Integer
Integer
```

**`Workspace`** (class: `Workspace`) — project operations:

| Method | Description |
|--------|-------------|
| `load: "path"` | Compile and hot-load one file (a directory raises `eisdir`; use `sync`) |
| `sync` | Sync workspace with project (`beamtalk.toml`) |
| `classes` | All loaded user classes |
| `testClasses` | All loaded test classes |
| `isAvailable` | True iff a workspace is running (never raises) |
| `bindings` | Live view of the `bind:as:` entries |
| `test` | Run all test classes |
| `test: CounterTest` | Run a specific test class |
| `bind: value as: #Name` | Register a value in the workspace namespace |
| `unbind: #Name` | Remove a workspace binding |

Node facts (`actors`, `actorsOf:`, `actorAt:`, `processes`, `supervisors`) are on `Node`, e.g. `Node current actors`.

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> Workspace load: "examples/counter.bt"
#(Counter)

> Workspace classes
#(Demo, Counter)

> myActor := Counter spawn
Actor(Counter, 0.500.0)

> Node current actors unwrap
#(Actor(TranscriptStream, 0.461.0), Actor(Counter, 0.500.0))

> (Node current actorsOf: Counter) unwrap
#(Actor(Counter, 0.500.0))

> Workspace test
TestResult(0 tests, 0 passed (0.0s))

> Workspace bind: myActor as: #MyTool
nil

> MyTool
⚠ No class is called `MyTool`.
  Hint: This class is not defined in the current compilation unit or standard library. Suppress with @expect unresolved_class if it exists at runtime.
Actor(Counter, 0.500.0)

> Workspace unbind: #MyTool
nil
```

### Variable Persistence and Name Resolution

REPL variable bindings are **session-local** — each connected REPL session has its own variable scope. Bindings persist across expressions within the same session but are lost when the session disconnects.

A stored block (`f := [x]`) keeps the variables it reads as they were when it was made, other stored blocks included. Blocks that each use two or more earlier ones double in size with each step. An input that would make them take more than 32 MB in this way ends with a `resource_limit` error, and the variables stay as they were. Write such code as methods of a class. The limit also counts a large value that a block reads and another block uses. It does not count large data itself, so a collection that each input doubles (`p := #(p, p)`) still grows. A collection that holds one large value many times is refused when its copy would take more than 32 MB and more than four times what it takes now.

Workspace bindings (via `Workspace bind:as:`) are **workspace-level** — they persist across sessions and are visible to all connected clients.

Name resolution in a REPL expression follows a three-tier chain (ADR 0129 §7):

```
Session locals  →  Workspace bindings  →  Class registry
  x = 42            MyTool = <actor>       Integer = <class>
  counter = ...                            Counter = <class>
                                           Transcript = <class>
```

1. **Session locals** — per-connection variables (`x := 42`), created by `:=` assignment
2. **Workspace bindings** — workspace-level names registered via `Workspace bind:as:` (listed by `Workspace bindings`)
3. **Class registry** — every registered class, including the stdlib and the `Beamtalk`, `Workspace`, `Transcript` and `SystemNavigation` facades, which are ordinary classes rather than bindings

Method bodies and batch-compiled code use only the class registry. `bind:as:` refuses to shadow a registered class name; a class name cannot be assigned to (`Integer := 3` is an error).

### Common Workflows

#### Load, Edit, Reload, Test

The typical interactive development cycle:

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> Workspace load: "src/counter.bt"          // Load the class
#(Counter)

> c := Counter spawn            // Try it out
Actor(Counter, 0.497.0)

> c increment
1

// ... edit counter.bt in your editor ...

> Counter reload               // Hot-reload the change
Counter

> c increment                   // Existing actor uses the file's current code
2

> Workspace load: "test/counter_test.bt"     // Load tests
#(CounterTest)

> :test CounterTest             // Run tests
TestResult(2 tests, 2 passed (0.0s))
```

#### Project Sync Workflow

For projects with `beamtalk.toml`, use `:sync` to load the whole project:

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> :sync                         // Initial load
Reloaded 2 of 2 files
Classes: Counter, Demo

// ... edit files ...

> :s                            // Incremental reload (short alias)
Reloaded 0 of 2 files (2 unchanged)

> :test                         // Run all tests
TestResult(3 tests, 3 passed (0.0s))
```

#### Prototyping with Inline Classes

Define and iterate on classes without creating files:

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> Actor subclass: Greeter
..>   state: name = "World"
..>   greet => "Hello, " ++ self.name
"Greeter"

> g := Greeter spawn
Actor(Greeter, 0.496.0)

> g greet
"Hello, World"

// Add a method
> Greeter >> greetWith: prefix => prefix ++ " " ++ self.name
"Greeter>>greetWith:"

> g greetWith: "Hi"
"Hi World"

// Replace a method
> Greeter >> greet => "Hey there, " ++ self.name
⚠ `++` on String expects a String argument, got none
  Hint: Convert the argument to String first
"Greeter>>greet"

> g greet
"Hey there, World"
```

#### Actor Lifecycle Management

Inspect, stop, and kill actors through the workspace:

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> c := Counter spawn
Actor(Counter, 0.497.0)

> c isAlive
true

> Node current actors unwrap       // See all live actors
#(Actor(TranscriptStream, 0.461.0), Actor(Counter, 0.497.0))

> c stop                        // Graceful shutdown
ok

> c isAlive
false

> c stop                        // Idempotent
ok
```

`Node current actors` and the workspace `actors` op (what MCP `list_actors`, the VS Code sidebar and the connect snapshot show) list the same set: every live actor on the node, including `native:` actors and the runtime's own actors such as `TranscriptStream`. The runtime's own actors are marked `"system": true` in the JSON, and the text lists (the startup banner's "Available actors:" and MCP `list_actors`) print them with a trailing `[system]`, for example `TranscriptStream (<0.9.0>) [system]`. `inspect` works on them; `kill` refuses them with a `system_actor` error. A `native:` pid whose backing module is shared by several classes is listed once, under the alphabetically first class.

When `beamtalk repl` or `beamtalk workspace attach` joins a workspace that already runs, the banner shows these actors as a tree: each supervisor with what it holds, then the actors no supervisor holds. Siblings whose whole subtrees hold the same classes are shown once with a count (the lines below say what each of them holds), and a long tree is cut with a line saying how many actors it leaves out (`Node current actors` lists every one):

```text
Available actors:
  ServerSupervisor (<0.944.0>)
    Listener (<0.946.0>)
    AcceptorPoolSupervisor (<0.947.0>)
      AcceptorSupervisor ×100
        Acceptor
        ConnectionSupervisor
  Counter (<0.1085.0>)
  TranscriptStream (<0.923.0>) [system]
```

The banner gives the tree 1 s (a workspace that is slow to accept a connection can add to that). If it does not arrive, for example because a supervisor does not answer, the banner says there is no supervision tree and counts the actors by class instead; `ProcessNavigation default tree` asks again.

## MCP Server (AI Agent Interface)

Beamtalk includes an MCP (Model Context Protocol) server that gives AI coding agents structured access to the live workspace. The MCP tools connect via the same WebSocket protocol as the REPL and VS Code extension — the agent interacts with the same running system.

The server binary is `beamtalk-mcp` (generated projects get an `.mcp.json` that runs `beamtalk-mcp --start`, which starts a workspace if none is running, with the `beamtalk` beside `beamtalk-mcp` in the same install, falling back to the one on `PATH` only when there is none). Tool names use underscores, exactly as listed below; `beamtalk-surface-drift` fails CI if this table and the server's tool list disagree.

**A workspace of another version.** `beamtalk-mcp` works with a workspace that another Beamtalk version runs, if both speak the same protocol, and says so with the first answer of the workspace. `lint`, `diagnostic_summary`, `search_classes` and `search_examples` don't ask the workspace: they use the compiler and the library that `beamtalk-mcp` was built with. If those differ from the workspace's, each of these answers says so, in its text and as `note` in its structured content.

**Which workspace it attaches to (BT-5080).** `beamtalk-mcp` attaches only to the running workspace of the current project; it never silently attaches to another project's. With no flag and no running workspace for this project, startup fails; if other projects' workspaces are running, the error names them and says to pick one with `--workspace-id <id>`, give a port with `--port`, or start this project's with `--start`. An explicit `--workspace-id` that is not running is an error and never falls back to a different workspace. Tool output shows which workspace a call touched: `describe` starts with a `Workspace: <id>` line, and `flush`, `remove_class` and `rename_class` end with one (`Workspace: (explicit --port)` when the server was given `--port`).

**While the workspace starts, and when it can't (BT-7373).** With `--start` the server answers its client at once and starts the workspace behind that: the first start compiles the project, which can take minutes. A tool call waits up to 45 s for the workspace and then says that it is still starting, so the agent can call again. If the workspace can't start, the call says why, and the next one tries again. `lint`, `diagnostic_summary`, `search_classes` and `search_examples` need no workspace, so they answer at once in both cases, also when the project doesn't compile. Only `lint` with `unsaved` needs it, and waits like the other tools. If only the project's application doesn't run, for example because a setting is missing, all tools work: the first call that uses the workspace says why it doesn't run and how to pass the setting on, and `describe` says so each time. The start goes on when the client leaves; `beamtalk workspace list` shows it as `starting` from the beginning, and `beamtalk workspace stop` ends it. The server never takes a variable of its own environment into the workspace by itself.

Path arguments of `lint`, `diagnostic_summary`, `load_file`, `load_project`, `test` (file) and `export_traces` are confined to the project root (symlinks and `..` are resolved); pass `--allow-outside-project` to `beamtalk-mcp` to lift that. `--access read,change` limits what the server may do in the workspace to the [access classes](repl-protocol.md#access-classes-bt-5727) named (`read`, `change`, `save`, `admin`; `read` is always included): with `read,change` an agent can run and edit code in memory, and `flush` is refused. It states what the agent is meant to do and does not contain it, as evaluated code can write files itself. `--interrupt-on-disconnect` makes the workspace stop what the server is still evaluating as soon as the server ends, also when it is killed; processes that the evaluated code started, and a method already running in an actor, go on. `--turns <key>` is for an IDE that starts the server for its agent: the ChangeLog then records with each edit which question it was made for (`ChangeEntry turn`). Every edit made on an MCP connection, by a tool or by evaluating code, is recorded in the ChangeLog as an agent's, and so is one made by a block that code forks or by an actor while it handles the session's message. Every tool carries MCP `readOnlyHint`, and every non-read-only tool a `destructiveHint`. `beamtalk-mcp --print-read-only-tools` prints the names of the tools that need no more than `read` access and exits, for a program that asks a person before an agent's other calls.

| MCP Tool | Description |
|----------|-------------|
| `evaluate` | Run any Beamtalk expression in the workspace (optional `timeout_secs` overrides the default 30 s; `BEAMTALK_MCP_EVAL_TIMEOUT` env var sets the server-wide default; `trace=true` returns per-statement step values). A request is at most 1 MiB; a bigger one is refused, unsent, with a "Request too large" error naming the limit (BT-5780, [REPL protocol § Transport](repl-protocol.md#transport)) |
| `complete` | Autocompletion suggestions for partial input |
| `interrupt` | Cancel a running evaluation, or a test run. With `run`, stop the test run with this number, whoever started it. Without it, stop what the server waits for, or else the test runs it started |
| `inspect` | The state of running actors. `actor` is a PID, a class name for all its running actors, or several of these with commas. Shows at most 20 actors and about 20 KB, and names the rest |
| `show_codegen` | Show generated Core Erlang for an expression (`code`) or a loaded class (`class`, optional `selector`) |
| `load_file` | Compile and hot-load a `.bt` file |
| `load_project` | Load all project files in dependency order |
| `reload_class` | Hot-reload a class, migrating running actors to the new code |
| `unload` | Remove a class from the workspace and stop its running actors. It records a `remove-class` change, as `remove_class` does, so a later `flush` with `confirm_destructive` deletes its file. Refuses stdlib classes and classes with subclasses |
| `list_classes` | List loaded Beamtalk classes (optional `filter`: a superclass, `stdlib` or `user`) |
| `list_packages` | List loaded packages as a JSON array of names (`detail=true`: one line each with version, class count and dependencies). `readme="http"` shows the README of that package instead, at most its first 40 KB. The package's authors wrote it, so the answer says so and every line of it begins with `> `. Runs no code, so `read` access is enough |
| `package_classes` | List the classes belonging to a named package. Runs no code, so `read` access is enough |
| `docs` | Query class/method documentation (`class`, or `erlang_module` for Erlang FFI, plus optional selector). Runs no code, so `read` access is enough |
| `test` | Run tests (all, by `class`, or by `file`; `class` and `file` are mutually exclusive). Returns the run as `structuredContent` (`run`, `state`, `planned`, `program`, `duration`, `total`, `passed`, `failed`, `skipped`, `tests`), with an `outputSchema`. A run that takes longer than an answer goes on: see [Long test runs](#long-test-runs-bt-7497). A `file` with no loaded `TestCase` class is an error. `profile: true` adds a `profile` (`wall_ms` and the top methods by total time) for "why are my tests slow?" (BT-6061) |
| `test_result` | Wait for the test run with the number `run`, or read what an ended one found. With `tests_of`, only the tests of that class, all of them. Without `run`, list the last runs, one line each. Runs no code, so `read` access is enough |
| `lint` | Style and redundancy lint of a file or directory (`path`, `warnings_as_errors`). It reads files; with `unsaved` it checks them as `flush` would write them. The answers of `save_method`, `save_class`, `change_class_comment`, `try_method` and `evaluate` have the lint findings of the code they brought, with rule, line and hint; what was there before is only counted, and a finding never refuses an edit. A class defined with `evaluate` has no file, so only that answer has its findings; `lint` can't check it. Methods of protocols and files in `native/` are checked only by this tool and `beamtalk lint` (BT-7491) |
| `search_examples` | Search the bundled example corpus (offline), with key words or a question: words such as "how do I" are ignored and rare words count for more. The toolchain's own tests count for a third, so examples written to be read come first. A long example is cut at about 2 KB and the answer at about 10 KB, and both say so; `query` with the id of an example gives all of it |
| `search_classes` | Search classes and their methods by name and documentation (offline), with key words or a question. Names up to five matching methods of each class with the first line of their comments, and shows the start of each class comment; `docs` has all of it |
| `describe` | Discover the supported REPL operations and protocol version |
| `list_actors` | List live actors (PID and class) |
| `supervision_tree` | Snapshot the live supervision tree (`scope`: `default` or `system`) |
| `nodes` | List connected BEAM nodes with their shape-skew counts |
| `read_method` | One method's source as it runs now, with its `version` (`class`, `selector`, optional `side`). Runs no code, so `read` access is enough |
| `save_method` | Durable live patch (ADR 0082): wraps `aClass compile: #sel source: body`; logs a durable ChangeEntry. Optional `side` (`instance`, the default, or `class`) installs a class-side method (BT-5165). For a keyword or binary selector the body must be the whole method, header included, because only the header names the parameters (BT-6902). A `///` doc comment or `@expect` that the method has stays when the new text has none (BT-7103). With `base_version`, the version `read_method` or the last save answered, the save is refused when somebody has changed the method since, and a whole method is taken as it is: a comment left out is deleted. Without it the save replaces whatever runs and says so (BT-7274) |
| `try_method` | Ephemeral spike (ADR 0082): wraps `aClass tryCompile: #sel source: body` (`aClass class tryCompile: ...` with `side` `class`, BT-5165); logs an ephemeral ChangeEntry (not flushable — pruned on workspace restart or via `Workspace changes clear`) |
| `save_class` | Create a new class file (ADR 0082): sends the `save-class` op (`Workspace newClass: source at: path` semantics); logs a `kind: #'new-class'` ChangeEntry (flush writes the file to disk). The source is laid out as `beamtalk fmt` does it; if the formatter refuses it, it is kept as typed and a warning says why. The answer has the recorded text when it isn't the text that was sent; so do those of `save_method`, `try_method` and `evaluate` (BT-7486) |
| `read_class` | A class as it runs now: its definition without the methods, and the comment in its source with the comment's `version` (`class`). Runs no code, so `read` access is enough |
| `change_class_comment` | Give a class another comment (`class`, `comment` without the `///`, `base_version` from `read_class`). Refused if somebody has changed the comment since. Live at once; `flush` writes it. Not for protocols, and not for a class without a file |
| `remove_method` | Remove a method from a class (ADR 0112): wraps `Behaviour>>removeSelector:` with an optional `if_absent` fallback: Beamtalk code that runs, and whose value is answered, when the class itself has no such method; blank answers `nil`. Instance side only. Refused for a class without recorded source, such as a stdlib class |
| `remove_class` | Remove a class entirely (ADR 0113): wraps `removeFromSystem`, in memory only: stops its actors, and a later `flush` with `confirm_destructive` deletes the file. Refuses stdlib classes and classes with subclasses |
| `rename_class` | Rename a class in the running system (ADR 0114): wraps `renameTo:`, auto-rewriting in-project cross-file references. Files change only with a later `flush` with `confirm_destructive`. Refuses stdlib and dependency classes and a name that is taken |
| `rename_method` | Rename a method on a class (ADR 0114): wraps `renameSelector:to:` (instance-side only), auto-rewriting only structurally-safe self/super sends; other callers are yours to change. A class-side rename goes through `evaluate`: `Counter class renameSelector: #old to: #new` |
| `flush` | Write pending durable changes to disk (ADR 0082): wraps `Workspace flush` (optional `class`, `file` or `kind` selects a subset, one of them at a time; `selector` selects one method, alone or with `class`; an empty text is refused). An edit whose file was changed on disk meanwhile is listed as a conflict and stays pending; what isn't written for another reason is listed as skipped, with the reason. Pass `confirm_destructive: true` to include Tier 2 entries (`remove-class`/`rename-class`/`rename-method` — file deletion or multi-file rewrite) |
| `list_changes` | The pending changes of `Workspace changes`, as a JSON array: class, selector, kind, who made it and its diff. Runs no code, so `read` access is enough |
| `dirty_methods` | The per-class dirty selectors of `Workspace changes dirtyMethods`, as a JSON object. Runs no code, so `read` access is enough |
| `enable_tracing` | Enable detailed trace event capture for actor dispatch (also switches on the opt-in `[beamtalk, actor, dispatch, *]` telemetry events, BT-4113) |
| `disable_tracing` | Disable trace event capture (aggregate stats keep recording until `disable_stats`) |
| `profile` | Profile one expression: run `code` once and return `{value, wall_ms, methods: [{class, selector, calls, total_us, mean_us, errors}]}`, the top `top` (default 10) methods by total time. Turns the stats on for the run only, and counts only actor sends. The code runs as the body of a block: it can read session variables but not assign them, and its brackets must pair, as a stray one can end the block early and run the rest outside the profile. The first thing to use to find what is slow, instead of `enable_tracing` + `evaluate` + `actor_stats` (BT-6061) |
| `enable_stats` | Record the per-class aggregates only: exact counts and durations, no per-actor rows or trace events. Off by default, so actor sends do no tracing work until this or `enable_tracing` (BT-5984) |
| `disable_stats` | Stop recording the per-class aggregates; `actor_stats` then says stats are off |
| `get_traces` | Retrieve trace events with optional filters (`actor`, `selector`, `class`, `outcome`, `min_duration_ns`) and a `limit`, newest first |
| `export_traces` | Export trace events to a JSON file, with the filters of `get_traces`. `path` defaults to a new file with the time in its name in the current directory |
| `actor_stats` | Get aggregate per-class (and, while tracing, per-actor), per-method statistics (call counts, durations, error rates). Says so when stats are off instead of answering an empty map |
| `precheck_method` | Pre-save advisory (ADR 0105 Phase 3): compile a pending method edit and report would-be-stale dependents without installing it (`findings`, `checked`, `totalCandidates`, `notChecked`, `capNote`, `checkedOwners`; empty when the signature stays the same). Instance side only. Runs no code, so `read` access is enough |
| `recheck_image` | Whole-image re-check (ADR 0105 Phase 3): re-check all live classes for stale callers and broken signatures (`checked`, `stale`, `findings`). The check after a save covers only the dependents of the changed method, and at most a fixed number. Runs no code, so `read` access is enough |
| `diagnostic_summary` | Aggregated diagnostic counts by category/severity plus type-coverage stats (offline) |

### Where the tests run (BT-7485)

While the project's application runs in the workspace, `test` runs the tests in a program of their own, as `beamtalk test` does: they don't meet the names and files that the application has registered or opened. That program has the code of the workspace, changes that are not flushed included. A port that the application listens on is still taken. Without a running application the tests run in the workspace, which is faster by the start of a program.

`program` chooses one of them: `own` or `running`. With `running` a test can stop or change what the application needs. The answer says in `program` where the tests ran.

### Long test runs (BT-7497)

The workspace runs the tests and keeps what they found; a tool call only waits for it. `test` answers when the run is over, or after 120 s (`BEAMTALK_MCP_TEST_TIMEOUT`, in seconds). In the second case the run goes on. The answer has its number, how many tests have ended, and those that failed:

```text
Run 3 goes on: 412 of 812 tests ended, 2 failed, 120 s.
Call 'test_result' with run 3 to wait for more, 'interrupt' with run 3 to stop it.
```

- `test_result` with this number waits for up to another 120 s and answers in the same way.
- The workspace keeps the last 10 runs until it is stopped, so another agent, or a new session of this one, can read them. `test_result` without a number lists them.
- While a run goes on, `test` for the same classes starts no second one. It says so and waits for the first. With another `program`, `profile` or property option it is refused, as the answer would be of the other run.
- A run ends when its `test` or `test_result` call is cancelled, and when `beamtalk-mcp` ends, so with the agent that started it. With `keep_running: true` it goes on in both cases. When several calls of `test` get the same run, also from agents that share one `beamtalk-mcp`, it goes on until the last of them is given up. `interrupt` with its number stops it for all.
- An answer lists the tests that failed or were skipped, at most 100 of them, and counts the others. A run with at most 200 tests that is over lists all. `test_result` with `run` and `tests_of` lists all tests of a class.

`profile` waits no longer than an evaluation: it runs its code in the session, for at most 30 s. To profile tests, use `test` with `profile: true`, which can take as long as it needs.

Every read-only tool works on a server started with `--access read` (BT-7274); `supervision_tree` with `scope: "system"`, which shows every process on the node, needs `change`. `evaluate`, and `remove_method` with `if_absent`, run code.

All MCP tools map to the same `Workspace` and `Beamtalk` APIs available in the REPL. The tracing tools correspond to the `Tracing` stdlib class (see [Language Features — Actor Observability](guide-observability.md#tracing)). The live-edit save tools (`read_method`, `read_class`, `save_method`, `try_method`, `save_class`, `change_class_comment`, `remove_method`, `remove_class`, `rename_class`, `rename_method`, `flush`, `list_changes`, `dirty_methods`) correspond to the ChangeLog model (see [Language Features — Saving live edits back to disk](guide-live-code.md#saving-live-edits)); the same operations are exposed to editors via the LSP `executeCommand` handlers `beamtalk.flush`, `beamtalk.flush.class`, `beamtalk.flush.file`, `beamtalk.flush.kind`, `beamtalk.saveClass`, and `beamtalk.removeMethod`, which emit `workspace/applyEdit` on each flushed file so open buffers refresh automatically. When a destructive flush deletes a `.bt` file, the LSP emits a typed `DeleteFile` resource operation so the editor closes any open buffer for the removed file. When a destructive flush renames/moves a class file, the LSP sends a custom `beamtalk-lsp/documentMoved` notification (`{oldUri, newUri}`) so the VS Code extension can retarget open tabs; cross-file reference rewrites emit `TextDocumentEdit` per confirmed site (see [surface-parity.md](development/surface-parity.md) for the full breakdown).

## VS Code Extension

The [Beamtalk VS Code extension](https://github.com/jamesc/beamtalk/tree/main/editors/vscode) connects to the live workspace and provides:

- **Syntax highlighting** for `.bt` files, with semantic highlighting from the language server on top: classes, protocols, type aliases, type parameters (`K` in `type Table(K, V) = …`), fields, parameters and locals each get their theme colour
- **LSP integration** — diagnostics, completions, go-to-definition (on a `self delegate` method it opens the backing Erlang module, at the `handle_call` clause for an actor's instance method, otherwise at the function), find references (`includeDeclaration`-aware), go-to-implementation, rename (F2; classes and selectors, editing files with no workspace running: the declaration and references are rewritten plus the file rename for a class; for a selector the definition and provable `self`/`super` sends are rewritten and every other send is offered as an unticked candidate, per ADR 0114), call hierarchy (incoming/outgoing), type hierarchy (supertypes/subtypes), document symbols, workspace symbol search, hover, and signature help. Hover and signature help surface Options parameter docs (names, types and doc comments) while typing keyword sends. Sends to a `P class`-typed receiver show class-side protocol provisions in completions and signature help. **Shape-typed receivers** get key-aware completion after `at: #` (and other keyed sends), listing every key with its value type and marking optional keys; inside a `#{ … }` literal whose expected type is a shape, completion lists keys not yet written; hover on a symbol key shows the key's value type and whether it may be absent; go-to-definition on a shape alias works as for any alias (BT-4735). References, implementation, incoming call hierarchy, and document/workspace symbols can delegate to the runtime via the `delegateToRuntime` flag for live results (REPL-loaded classes with no source file appear in workspace symbols, marked `(no source file)`); type hierarchy and outgoing call hierarchy always answer from in-process indexes (the `ClassHierarchy` index and method-body AST walker respectively). The LSP preloads the source of every dependency declared in `beamtalk.toml`, transitively and including path dependencies (up to 5,000 source files in all, the project and the standard library included; at the limit the editor shows a warning, and files beyond it are not indexed until they are opened), so dependency classes resolve and dependency extensions are visible: when every dependency loaded completely, does-not-understand hints work in a package with dependencies just as in `beamtalk build`.
- **Workspace tree view** — live actors, loaded classes, and session bindings in the sidebar
- **Transcript view** — real-time output from the workspace
- **Inspector panels** — inspect live actor state
- **Workspace status** — connected/disconnected indicator

The extension connects to the same workspace as the REPL and MCP server. Changes made in VS Code (file saves trigger hot-reload) are immediately visible in the REPL and to AI agents.

## LiveView IDE

The [LiveView IDE](https://github.com/jamesc/beamtalk/tree/main/editors/liveview/) is a Phoenix LiveView client that connects to the workspace over **Erlang distribution** (the Attach topology), bypassing the WebSocket JSON protocol entirely. It consumes native `op_result()` terms end-to-end via `beamtalk_repl_ops:dispatch/4`.

```bash
beamtalk ide      # in your project's folder
```

`beamtalk ide` starts the project's workspace, or uses the running one, starts the IDE for it on this machine only, and opens the browser at `/next` once the page answers. It also prints the address. Ctrl+C stops the IDE; the workspace goes on. If the IDE for that workspace runs already, its page is opened. If port 4000 is taken, the IDE takes a free one and says so.

| Option | Meaning |
|---|---|
| `--port <PORT>` | Port of the page (default 4000; `0` always takes a free one) |
| `--no-browser` | Print the address, but don't open the browser |
| `--workspace <WORKSPACE>` | Open the IDE on this workspace (name or id) instead of the current project's |
| `--ide-dir <DIR>` | Use the built IDE in this folder; the variable `BEAMTALK_IDE_DIR` does the same |
| `--download` | Download the IDE without asking, if there is none yet; with `--app`, the app |
| `--app` | Open the project in the desktop app instead of the browser, see below |

The IDE comes from the first of these places that has one:

1. the folder you name with `--ide-dir` or `BEAMTALK_IDE_DIR`;
2. `dist-liveview` in Beamtalk's source tree, if you run `beamtalk` from there. `just dist-liveview` builds it; the command says when it is older than its sources;
3. the download for exactly this version, in `~/.beamtalk/ide/<version>`.

If there is none, a release or a nightly asks once and downloads the archive of its own version. The archive is checked against its published checksum before it is unpacked. Without a terminal, the command doesn't ask; it says to use `--download`. A new download removes older ones: it keeps the newest other one and any that `beamtalk ide` or the desktop app has running. For a build from source, no archive is published, so the command tells you to run `just dist-liveview`. Archives exist for Linux, on x86_64 and from 0.12.0 on also on ARM, and for macOS. The desktop app takes [its IDE](deployment/desktop-attach-client.md#which-ide-it-opens) from the same places as this command.

**In the desktop app.** `beamtalk ide --app` starts the project's workspace and opens it in the [desktop app](deployment/desktop-attach-client.md), which goes on by itself; an app that runs already opens the project too. On macOS the command also installs the app that was published for its own version into `~/Applications`, after asking, and a later call updates it. On Linux it opens the installed app (a `beamtalk-desktop` on your `PATH`), and else says where to get the installer.

`beamtalk ide` recognises an IDE that it or the desktop app started, but not one started with `bin/server` or `just web`. It is for local use only: with sign-in (OIDC) set up it refuses to start, see [the deployment guide](deployment/remote-liveview-ide.md).

The page is described in [the IDE guide](deployment/remote-liveview-ide.md#the-screens). `/`, the address without anything after it, leads to `/next` as well, and so does `/classic`, where the screens of 0.11 were while 0.12 was made.

What you typed for a method in `/next` and did not accept is still there after the page is loaded again or the IDE is started again, under *Changes* and as *Go on editing* at the method. It is in `ide-drafts.json` in the workspace's directory, readable by you only. With sign-in, or for a workspace on another machine, it lasts only as long as the page. While the page has no connection to the IDE it says *Not connected to the IDE. What you type is kept.*, nothing on it can be pressed, and what you type stays in the browser tab. When the IDE is back, the page connects by itself and the text is under *Go on editing*. `ide-last-page.json` beside it has the address and title of the page you read last, for *Go on with* on the project's page. What you ran in the Workspace panel is on no disk: the running project keeps it in memory, encrypted with the key in `ide-runs.key` beside these files, and it is gone when the project stops or when you clear the list.

`/next` can also run Claude Code beside the Workspace. It is off by default; switch it on in the settings (the gear, ⌘, or Ctrl+,). See [The Agent in the IDE](https://github.com/jamesc/beamtalk/blob/main/docs/beamtalk-ide-agent.md).

**Sessions and sign-in:**

- **Per-tab session isolation** — each browser tab gets its own workspace-supervised session via a per-tab `sessionStorage` token; bindings and loaded classes persist across evals
- **Session resume** — reconnecting tabs (LiveView reconnect, page reload) resume their existing session within a grace window instead of starting fresh
- **Logout and session revocation** — when an auth gate (OIDC / dev-auth) is active the top bar shows a "Log out" button. Logging out revokes the session server-side, so a copied cookie stops working immediately (revocations are ETS-tracked and swept after the session TTL)
- **One evaluation at a time** — while one runs in a tab, another is not started there; *Stop* ends the running one
- **Hot-reload coherence** — a method saved in one tab is immediately visible to evals in all tabs (inherent to the shared workspace node in the Attach topology)

**Packaging:** The IDE ships on its own release lane (separate from the `beamtalk` toolchain bundle). `beamtalk ide` gets it for you; the other paths:

- **From source** (contributors): `just web-setup && just web <name>` — requires Elixir ≥ 1.17 on a supported OTP (28–29; see `.tool-versions`)
- **Release archive**: self-contained, ERTS-embedded `beamtalk-ide-<version>-<platform>.tar.gz` for `linux-x86_64`, `linux-arm64`, `macos-arm64`, `macos-x86_64` — extract and run `bin/server <workspace-id>` (resolves node + cookie from `~/.beamtalk/workspaces/`) or `bin/bt_attach start` with explicit env
- **Docker image**: `ghcr.io/jamesc/beamtalk-ide:<version>` bundles Elixir + OTP + built assets

Version is derived from the repo `VERSION` file. See `editors/liveview/README.md` and [docs/deployment/remote-liveview-ide.md](deployment/remote-liveview-ide.md) for full setup and remote deployment.

## Testing Framework

Beamtalk includes a native test framework inspired by Smalltalk's SUnit.

<!-- btskip: illustrative BUnit test class: it uses classes the page does not define -->
```beamtalk
// stdlib/test/counter_test.bt

TestCase subclass: CounterTest

  testInitialValue => self assert: Counter spawn getValue equals: 0

  testIncrement => self assert: Counter spawn increment equals: 1
```

Each test method gets a fresh instance with `setUp` → test → `tearDown` lifecycle.

### Assertion Methods

| Method | Description | Example |
|--------|-------------|---------|
| `assert:` | Assert condition is true | `self assert: (x > 0)` |
| `assert:equals:` | Assert two values are equal | `self assert: result equals: 42` |
| `deny:` | Assert condition is false | `self deny: list isEmpty` |
| `should:raise:` | Assert block raises error | `self should: [1 / 0] raise: #badarith` |
| `waitUntil:`, `waitUntil:timeout:` | Wait until block answers `true` | `self waitUntil: [store isLoaded] timeout: 500` |
| `fail:` | Unconditional failure | `self fail: "not implemented"` |
| `allowUnknownCast:` | A cast of this name that no actor understands doesn't fail the test | `self allowUnknownCast: #news:` |

### Running Tests

```text
// From the REPL:
> Workspace load: "stdlib/test/counter_test.bt"
#(CounterTest)

> :test CounterTest
TestResult(2 tests, 2 passed (0.0s))

// Equivalent native API — works from compiled code too:
> (Workspace test: CounterTest) failed
// => 0
```

### Parallel Test Runner

By default, `beamtalk test` runs test classes concurrently using the BEAM scheduler count:

```bash
beamtalk test              # Auto parallelism (default)
beamtalk test --jobs 4     # Up to 4 classes concurrently
beamtalk test -j 1         # Sequential (backward-compatible)
beamtalk test --show-logs  # The whole log as it is written, not only that of tests that fail
beamtalk test --raw-mfa    # Every stack frame per failure (hidden ones too), raw module:function/arity beside each name
beamtalk test --profile    # After the results, the methods the run spent its time in (BT-6061)
beamtalk test --junit PATH # Also write the BUnit run as JUnit XML, one case per test with its time (BT-6080; CI's slowest-test summary)
beamtalk test --property-seed random --property-cases 10000 --property-timeout-cap 300   # A property soak
beamtalk test --property-replay "Class>>testSelector#1=p1.AAoA"                          # Replay one failing property case
```

**Property options** (ADR 0163). A property test (`forAll:check:`) runs the same cases every time by default: base seed 0, each property's own case count (100 unless its class sets `propertyCases`). Four flags change that for one run:

| Flag | Variable | Effect |
|---|---|---|
| `--property-seed N\|random` | `BEAMTALK_PROPERTY_SEED` | The base seed. `random` draws one and prints `property base seed: N` first, so a failure can be run again with `--property-seed N` |
| `--property-cases N` | `BEAMTALK_PROPERTY_CASES` | Overrides every property's case count. Use it for a soak |
| `--property-replay TOKEN` | | Runs exactly the one case a failure's replay token names, once, and no other test. A failing property prints its token on its `replay:` line |
| `--property-timeout-cap S` | | The most a property test's deadline may be extended to, in seconds. Default 30, the ordinary test timeout |

A flag beats its variable. The same options are the `test` operation's `propertySeed`, `propertyCases` and `propertyReplay` parameters (the REPL protocol and MCP's `test` tool), and `TestCase class run:replay:` replays a token from Beamtalk: `CounterTest run: #testRoundTrip replay: "CounterTest>>testRoundTrip#1=p1.AAoA"`. `--format json` carries the base seed as `property_seed` and each failing property's `property` object, with its `token` and `baseSeed` ([CLI machine-readable output](cli-json-output.md)); the `test` operation's entries and MCP's `test` tool carry the same object. The LiveView Tests page has no control for them and runs the defaults.

`--profile` answers "why are my tests slow?": it prints the wall time and the top 10 actor methods by total time (calls, total and mean microseconds, errors), the same table `Tracing profile:` prints at the REPL. With `--format json` the report is the document's `profile` ([CLI machine-readable output](cli-json-output.md)). Native `EUnit` modules are not profiled.

Each class is reported when it finishes, so with parallel classes the order varies from run to run; failures and the summary come at the end. When nothing was reported for 30 seconds, a line on stderr says how many tests are done and which are running.

#### How a failure is shown

A failure has the message, the hint of the error if it has one, the stack trace with the source around the line that failed, and what the test logged. An empty line separates two failures:

```text
FAIL TransferTest testRetries: Expected 3, got 2
  at TestCase>>assert:equals: (test_case.bt:274)
  at TransferTest>>testRetries (test/transfer_test.bt:14)
      13 |     transfer run
    > 14 |     self assert: transfer tries equals: 3
      15 |
  (4 frames hidden; --raw-mfa shows all)

FAIL TransferTest testReads: File 'readAll:': file not found
Hint: Check that the file exists
  at TransferTest>>testReads (test/transfer_test.bt:17)
```

On a terminal, `FAIL` and the number of failures are red, the class, the test and the line that failed are bold, and the frames outside the test class, the source around that line and the log are dim. The colours follow the REPL's rules: none if `NO_COLOR` is set, if `TERM` is `dumb`, or for a stream that is not a terminal. `--format json` has none either.

#### What a test logs

What a test logs is kept, and shown below its failure if it fails:

```text
FAIL TransferTest testRetries: Expected 3, got 2
  at TransferTest>>testRetries (test/transfer_test.bt:14)
  log of TransferTest>>testRetries:
    2026-12-25T10:15:30.123456+00:00 [warning] connection refused, trying again
```

The log of tests that pass is only counted. `--show-logs` shows everything on stderr as it is written instead.

- **Processes:** a line belongs to the test that started the process it comes from, also through other processes, and while other classes run at the same time.
- **After the test:** a process may log after its test has ended. If that test failed, the line is shown with it, below `logged after it had ended`. If it passed, the line is shown with each test that fails and was running then, below `logged meanwhile by processes of tests that had passed`: a server that one test started may serve the next.
- **`setUpOnce` and `tearDownOnce`:** what they log is shown with the first failure of the class.
- **Belongs to no test:** a line of a process that no test started, such as one of the application under test, goes to stderr at once.
- **Long logs:** at most 64 KB are kept per test, half from the start and half from the end, with a note of how much was left out.
- **Native `EUnit` modules:** the log is kept per module.
- **A run that does not finish:** if the test node dies, or the run is stopped with Ctrl-C or `SIGTERM`, the failures so far, the tests that were running and their logs are shown on stderr.

`Console errorLine:` is a program's output, not its log, and is always shown.

From code: `TestRunner runAll: 0` (auto), `TestRunner runAll: 4` (bounded), `TestRunner runAll` (sequential).

**Serial opt-out:** Test classes that touch global state (registered names, ETS tables, `TranscriptStream`) should override `serial` to prevent interference:

```beamtalk
TestCase subclass: TracingTest
  class serial -> Boolean => true

  testEnable =>
    self assert: Tracing isEnabled equals: false
```

Serial classes run alone, sequentially, after all concurrent classes complete.

## Type Coverage (ADR 0077)

`beamtalk type-coverage` reports what percentage of expressions in your project have non-Dynamic inferred types. This helps track type adoption progress and gate CI on coverage regressions.

### Basic Usage

```console
$ beamtalk type-coverage
Type Coverage Report
====================

File                          Class              Coverage
src/account_service.bt        AccountService     92.3%  (48/52 expressions, 0 narrowing)
src/router.bt                 Router             87.1%  (54/62 expressions, 0 narrowing)
src/config_loader.bt          ConfigLoader       71.4%  (30/42 expressions, 0 narrowing)
src/my_app.bt                 MyApp              45.0%  (9/20 expressions, 0 narrowing)
──────────────────────────────────────────────────────────────────────
Total                                            80.1%  (141/176 expressions, 0 narrowing)
```

Coverage is defined as **(expressions with non-Dynamic inferred type) / (total expressions in the TypeMap)**. Every AST node that produces a TypeMap entry is counted — identifiers, message sends, assignments, literals, block bodies, and binary operations. Sub-expressions are counted individually.

### Flags

| Flag | Description |
|------|-------------|
| `--detail` | Show each Dynamic expression and each narrowing cast with `file:line:col` location |
| `--format json` | Machine-readable JSON output for dashboards and CI |
| `--at-least N` | Exit non-zero if total coverage < N% (CI ratchet) |
| `--class ClassName` | Filter to a specific class |

### Narrowing Casts (BT-4719)

A local annotation narrower than its right-hand side, such as `n :: Integer := opts at: #max`, is an unchecked cast: nothing verifies it at runtime. `type-coverage` counts these separately, per class (the `narrowing` column) and in total, and `--detail` lists each as `file:line:col (:: Integer from Dynamic)`. JSON output carries `narrowing_casts` on the report and on each class, plus `narrowing_entries` under `--detail`. The coverage percentage is unchanged. To flag them as diagnostics, enable the opt-in `narrowing-cast` lint under `[diagnostics]` (off by default). See [Local Variable Type Annotations](guide-types.md#local-variable-type-annotations).

### Detail Mode

```console
$ beamtalk type-coverage --detail --class MyApp
Type Coverage Report
====================

File                          Class              Coverage
src/my_app.bt                 MyApp              45.0%  (9/20 expressions, 0 narrowing)
──────────────────────────────────────────────────────────────────────
Total                                            45.0%  (9/20 expressions, 0 narrowing)

Dynamic expressions:
  src/my_app.bt:12:5                             (unannotated return)
  src/my_app.bt:15:9                             (dynamic receiver)
  src/my_app.bt:18:5                             (dynamic receiver)
  ...
```

Each Dynamic expression shows its `file:line:col` location and the reason the type could not be determined. The reason strings match those shown in LSP hover (see [Dynamic Type Visibility](guide-types.md#dynamic)).

### CI Integration

Use `--at-least` to prevent coverage regressions in CI pipelines:

```yaml
# In CI pipeline
- run: beamtalk type-coverage --at-least 75 --format json
```

The command exits non-zero if total coverage falls below the threshold. JSON output includes a `passed` field for easy scripting:

```json
{
  "classes": [
    {
      "coverage_percent": 92.3,
      "file": "src/account_service.bt",
      "name": "AccountService",
      "narrowing_casts": 0,
      "total": 52,
      "typed": 48
    }
  ],
  "coverage_percent": 80.1,
  "narrowing_casts": 0,
  "passed": true,
  "threshold": 75.0,
  "total_expressions": 176,
  "typed_expressions": 141
}
```

### Scope and Limitations

- Coverage reports only the project's own classes. Dependencies and stdlib classes are excluded.
- Block parameters and block bodies in collection methods (`collect:`, `inject:into:`) often infer as Dynamic because stored blocks lose type context. Classes using heavy iteration idioms may show systematically lower coverage.
- Coverage measures what the compiler knows, not what you annotated — good type inference yields high coverage with few annotations. Well-spec'd Erlang FFI modules (via `NativeTypeRegistry`) also contribute positively.

## Shared Protocol Architecture

All browser-facing interfaces — REPL, VS Code, MCP — connect to the same live BEAM workspace node via the same WebSocket JSON protocol (`beamtalk_ws_handler`). This means:

- An agent loading a file via MCP is immediately visible in VS Code and the REPL
- A developer hot-reloading a class in VS Code is immediately available to the agent
- All interfaces share actors, loaded modules, and workspace state

Adding a new WebSocket-based interface requires only a protocol adapter over the existing transport. The LiveView IDE uses an alternative **Attach topology** — it runs as a separate BEAM node and calls into the workspace over Erlang distribution, consuming native `op_result()` terms from `beamtalk_repl_ops:dispatch/4` without the JSON encoding step.

## Native Erlang Integration

For packages that need hand-written Erlang code — gen_server implementations, hex.pm dependencies, or direct OTP control — see the [Native Erlang Integration guide](beamtalk-native-erlang.md). It covers the `native/` directory layout, the `native:` keyword for actor classes, the `generate native` stub generator, and hex dependency management via `[native.dependencies]` in `beamtalk.toml`.
