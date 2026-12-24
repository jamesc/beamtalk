# Beamtalk Architecture

How the compiler, tooling, and runtime fit together to deliver live programming.

For persistent workspaces (actors survive REPL disconnect, multiple sessions), see [ADR 0004: Persistent Workspace Management](ADR/0004-persistent-workspace-management.md).

---

## Table of Contents

- [Overview](#overview)
- [Why Rust for the Compiler?](#why-rust-for-the-compiler)
- [Component Responsibilities](#component-responsibilities)
- [Compilation Pipeline](#compilation-pipeline)
- [Live Development Flow](#live-development-flow)
- [Compiler Port](#compiler-port)
- [BEAM Node Integration](#beam-node-integration)
- [Directory Structure](#directory-structure)
- [Performance Targets](#performance-targets)
- [Actor Runtime Model](#actor-runtime-model)
- [Code Generation Details](#code-generation-details)
- [State Migration During Hot Reload](#state-migration-during-hot-reload)
- [Future/Promise Implementation](#futurepromise-implementation)
- [Architecture: Next Steps](#architecture-next-steps)
- [References](#references)

---

## Overview

The Beamtalk compiler is written in **Rust** and runs as an OTP Port owned by the BEAM node (see [Compiler Port](#compiler-port)); the CLI's batch commands (`beamtalk build`, `check`) run the same compiler in-process. It compiles `.bt` source files to BEAM bytecode, which is then hot-loaded into a running BEAM node. The Rust compiler is **not** part of the runtime — it's build infrastructure.

```
┌─────────────────────────────────────────────────────────────┐
│                    Developer Machine                         │
│                                                              │
│  ┌──────────────┐      ┌──────────────┐      ┌────────────┐ │
│  │ Editor/REPL  │ ──── │ Rust Compiler│ ──── │ .beam files│ │
│  │ (VS Code)    │ IPC  │ (beamtalk)   │      │ (bytecode) │ │
│  └──────────────┘      └──────────────┘      └─────┬──────┘ │
│                                                     │        │
└─────────────────────────────────────────────────────┼────────┘
                                                      │ hot load
                                                      ▼
                              ┌────────────────────────────────┐
                              │       Running BEAM Node        │
                              │                                │
                              │  ┌────────┐  ┌────────┐       │
                              │  │Counter │  │ Agent  │  ...  │
                              │  └────────┘  └────────┘       │
                              └────────────────────────────────┘
```

---

## Why Rust for the Compiler?

BEAM is optimized for concurrency and fault tolerance, not compiler workloads. Compilers need:

- Fast tree traversal
- Heavy string manipulation
- Efficient symbol table lookups
- Low-latency file I/O

Rust delivers **10-100x better performance** for these tasks than BEAM languages.

### Additional Benefits

| Benefit | Explanation |
|---------|-------------|
| **No bootstrap problem** | Don't need Beamtalk to build Beamtalk |
| **Single binary distribution** | The front end (parse, analysis, Core Erlang generation) is one Rust binary; producing `.beam` needs Erlang/OTP |
| **Cross-compilation** | Build for any platform from any platform |
| **Memory safety** | Compiler bugs don't crash production systems |

### What About Self-Hosting?

Self-hosted compilers (compiler written in its own language) are elegant but costly:

- **Gleam**: Written in Rust, not Gleam
- **Elixir**: Bootstrapped from Erlang, not pure Elixir
- **Rust**: Self-hosted, but took years to stabilize

For Beamtalk, self-hosting would delay shipping by 1+ years with no user-facing benefit. The liveness advantage shows up in *running* Beamtalk code, not in compiling it.

---

## Component Responsibilities

| Component | Runs Where | Written In | Purpose |
|-----------|------------|------------|---------|
| **Compiler** | Dev machine (OTP Port under the BEAM node, or in-process for `build`/`check`) | Rust | Parse, type-check, generate Core Erlang |
| **LSP Server** | Dev machine | Rust | IDE features (completions, errors, hover) |
| **REPL CLI** | Dev machine | Rust | Thin shell, sends input to BEAM node |
| **REPL Backend** | BEAM node | Erlang | Receives code, coordinates with compiler, evaluates |
| **Runtime** | BEAM node | Erlang | Supervision, distribution, standard library |
| **Your Actors** | BEAM node | Compiled Beamtalk | Your application code |

---

## Compilation Pipeline

```
  .bt source
      │
      ▼
┌─────────────┐
│   Lexer     │  Tokens with source spans
└─────────────┘
      │
      ▼
┌─────────────┐
│   Parser    │  AST with error recovery
└─────────────┘
      │
      ▼
┌─────────────┐
│  Analyzer   │  Type checking, name resolution
└─────────────┘
      │
      ▼
┌─────────────┐
│  Codegen    │  Core Erlang output
└─────────────┘
      │
      ▼
┌─────────────┐
│ compile:forms │  BEAM bytecode (.beam)
└─────────────┘
      │
      ▼
  Running BEAM node (hot load)
```

### Incremental Compilation

Incremental compilation works differently for the editor-facing language
service than for batch builds — neither is a Salsa-style graph of memoized
queries; both are coarser, file-granularity caches:

- **Language service (`SimpleLanguageService`, used by the LSP):** caches
  each file's source text, parsed AST, and diagnostics in a per-file
  `FileData` map (`crates/beamtalk-language-service/src/lib.rs`), and
  merges cross-file class/alias/protocol info into a `ProjectIndex`.
  Editing a file reparses only that file and calls `ProjectIndex::update_file`
  (or `remove_file` on delete) to refresh the project-wide index —
  file-granularity invalidation, not whole-project reanalysis.
- **Batch builds (`beamtalk build`):** a two-pass, content-hash-keyed cache
  (BT-3120). Pass 1 (class indexing) persists per-file class/alias
  metadata to `.beamtalk-pass1-cache.json`, keyed by a SHA-256 hash of the
  source file's contents, so unchanged files skip re-parsing
  (`crates/beamtalk-cli/src/commands/build_cache.rs`, BT-1683). Pass 2
  (codegen) compares each source file's content hash against the hash
  recorded (in a sidecar, `.beamtalk-beam-hashes.json`) for the content that
  produced its current `.beam` output, and recompiles only files whose hash
  differs (`crates/beamtalk-cli/src/commands/build/changes.rs`, `build/mod.rs`). Content hashing
  replaced mtime comparison because mtime lies under git operations (a
  branch switch restores old content under a fresh mtime) and under tools
  that preserve or backdate mtimes on write — either of which could make an
  mtime-keyed cache serve a stale `.beam`. A toolchain provenance stamp (ADR
  0098) gates both passes ahead of the hash checks, so a compiler/OTP version
  change forces a full rebuild regardless of source content.

Query-based incrementality (a Salsa-style dependency graph of memoized
queries) does not exist today — it's deliberately deferred until profiling
shows these file-granularity caches aren't enough at scale.

Target: **<50ms** for single-file change to loaded code.

---

## Live Development Flow

### 1. Editing in VS Code

```
┌─────────────────────────────────────────────────────────────┐
│  VS Code                                                    │
│  ┌─────────────────────────────────────────────────────┐   │
│  │  counter.bt                                          │   │
│  │  ─────────────────────────────────────────────────   │   │
│  │  Actor subclass: Counter                             │   │
│  │    state: value = 0                                  │   │
│  │                                                      │   │
│  │    increment => self.value := self.value + 1   ← you edit here   │   │
│  │    getValue => ^self.value                           │   │
│  └─────────────────────────────────────────────────────┘   │
│                           │                                 │
│                           │ LSP (JSON-RPC over stdio)       │
│                           ▼                                 │
│  ┌─────────────────────────────────────────────────────┐   │
│  │  Beamtalk LSP Server (Rust)                         │   │
│  │  - Receives textDocument/didChange                   │   │
│  │  - Incremental recompile                             │   │
│  │  - Returns diagnostics                               │   │
│  │  - Provides completions, hover, go-to-def            │   │
│  └─────────────────────────────────────────────────────┘   │
└─────────────────────────────────────────────────────────────┘
```

### 2. Hot Reload

The language server does not compile to BEAM or load code on save: `didSave` only clears the file's dirty flag and republishes diagnostics. Reload is a workspace operation. The workspace recompiles the file through its compiler port and loads the module (`:sync`, `Workspace sync`, `Counter reload`, or the `reload-file` / `load-source` REPL ops); live actors then pick up the new code.

```
  :sync  (or  Counter reload)
        │
        ▼
  Workspace sends counter.bt to the compiler port
        │
        ▼
  Core Erlang → compile:forms → bt@counter
        │
        ▼
  Loader activates the module in the running BEAM node
  (beamtalk_repl_loader_activate; code:load_binary)
        │
        ▼
  beamtalk_hot_reload upgrades live instances
  (sys:change_code → code_change/3)
```

### 3. REPL Interaction

```
┌─────────────────┐         ┌─────────────────────────────┐
│  REPL CLI       │  TCP    │      Running BEAM Node      │
│  (Rust)         │ ◄─────► │                             │
│                 │         │  ┌─────────────────────┐    │
│  > counter := Counter spawn     │ REPL Server Process │    │
│  > counter increment      │  │ (Erlang)            │    │
│  > counter getValue       │  │                     │    │
│  => 1                     │  │ 1. Receive input    │    │
│                 │         │  │ 2. Call compiler    │    │
│                 │         │  │ 3. Load bytecode    │    │
│                 │         │  │ 4. Evaluate         │    │
│                 │         │  │ 5. Return result    │    │
│                 │         │  └─────────────────────┘    │
└─────────────────┘         └─────────────────────────────┘
```

The REPL compiles each expression on demand:

1. **Input**: `counter increment`
2. **REPL server** sends to the compiler port (`beamtalk_compiler_server`)
3. **Compiler** returns bytecode for the expression
4. **REPL server** loads and evaluates
5. **Result** sent back to CLI for display

---

## Compiler Port

There is no separate compiler daemon process (`beamtalk` has no `daemon` subcommand). Inside a running workspace the compiler is an **OTP Port**: `beamtalk_compiler_server`, a supervised gen_server in the BEAM node, owns the Rust compiler binary (`beamtalk-compiler-port`) and serialises requests to it. If the port crashes, the supervisor restarts it. See [ADR 0022](ADR/0022-embedded-compiler-via-otp-port.md).

```
REPL server / class loader (Erlang)
        │  gen_server:call
        ▼
beamtalk_compiler_server  ──ETF over length-prefixed frames──►  Rust compiler port
        ◄────────── Core Erlang / diagnostics / class metadata ─────────
```

### Port protocol

Requests and replies are Erlang terms (ETF) in length-prefixed frames over the port's stdin/stdout, not JSON-RPC and not a socket. The port is stateless: source plus metadata in, Core Erlang or diagnostics out. Session context is supplied from the Erlang side: the known variables of a REPL expression are passed with each request, and the ambient class, protocol and alias caches live in `beamtalk_compiler_server` (a single node-wide process) and are sent along when a request opts into them.

For batch work (`beamtalk build`, `beamtalk check`, `beamtalk test`) the CLI calls the compiler crates directly and does not use the compiler port; it compiles Core Erlang to `.beam` in a BEAM node running `beamtalk_build_worker`.

### Compiler State

Illustrative sketch of the state a persistent compiler process would need to
track (the compiler port itself is stateless; see above) — see "Incremental Compilation" above for what's actually implemented
today (`SimpleLanguageService`'s per-file cache and `ProjectIndex`, plus the
batch build's two-pass content-hash cache; there is no query-graph database):

```rust
struct CompilerState {
    // Parsed files (invalidated on change)
    file_cache: HashMap<PathBuf, ParsedFile>,

    // Module dependency graph
    deps: DependencyGraph,

    // Connected BEAM nodes for hot reload
    nodes: Vec<NodeConnection>,
}
```

---

## BEAM Node Integration

There is no compiler-to-node connection to manage: inside a workspace the compiler is a port owned by `beamtalk_compiler_server` in the node itself (see [Compiler Port](#compiler-port)), and no separate loader process exists. Loading a compiled module is done by the workspace loader (`beamtalk_repl_loader*`, activation in `beamtalk_repl_loader_activate`). Upgrading live instances is `beamtalk_hot_reload:trigger_code_changes/2`, which calls `sys:change_code/5` on each instance.

---

## Directory Structure

```
my_project/
├── beamtalk.toml           # Project config
├── src/
│   ├── my_app.bt           # Main module
│   └── actors/
│       ├── counter.bt
│       └── agent.bt
├── test/
│   └── counter_test.bt
├── native/                  # Optional Erlang sources
└── _build/                  # Compiler output
    ├── dev/
    │   ├── ebin/
    │   │   └── bt@my_project@counter.beam
    │   └── native/ebin/     # Compiled native Erlang
    └── deps/
        └── <dep>/ebin/      # Dependencies
```

---

## Performance Targets

| Operation | Target | Notes |
|-----------|--------|-------|
| Keystroke to diagnostics | <50ms | LSP responsiveness |
| Save to hot reload | <100ms | Edit-run cycle |
| Cold compile (100 files) | <5s | Initial build |
| Incremental compile (1 file) | <50ms | Typical edit |
| REPL expression | <100ms | Interactive feel |

---

## Actor Runtime Model

Every Beamtalk actor is a BEAM process running a `gen_server`. This section describes the runtime representation.

### Process State Structure

Each actor holds its state in a map, installed in the actor's state cell (a process-dictionary entry) while a method runs ([ADR 0156](ADR/0156-single-home-for-actor-state-in-compiled-methods.md)). Field reads and writes in compiled methods go through that cell, not a threaded `State` argument. The map holds the user-defined fields plus two bookkeeping keys:

```erlang
%% State of a Counter actor, as built by init/1 in the generated bt@counter
~{
  '__class_mod__' => 'bt@counter',
  '__shape_version__' => 1,
  'value' => 0
}~
```

There is no per-instance method table in the state: methods are functions of the module, called by the clauses of its `dispatch/4`, and `method_table/0` is a module function.

### gen_server Callbacks

A generated actor is a `gen_server` module named `bt@<file>` (here `bt@counter`). This is an abridged view of what `beamtalk build counter.bt` writes to `build/bt@counter.core`:

```erlang
module 'bt@counter' ['start_link'/1, 'init'/1, 'handle_cast'/2, 'handle_call'/3,
                     'dispatch'/4, 'safe_dispatch'/3, 'method_table'/0, ...]
  attributes ['behaviour' = ['gen_server'], 'beamtalk_class' = [{'Counter', 'Actor'}]]

%% init/1 builds the default state and merges the spawn arguments
'init'/1 = fun (InitArgs) -> ... {'ok', State}

%% Synchronous send: the default for `counter increment`
'handle_call'/3 = fun (Msg, From, State) ->
    ... call 'bt@counter':'safe_dispatch'(Selector, Args, State) ...

%% Fire-and-forget send: `counter increment!`
'handle_cast'/2 = fun (Msg, State) ->
    ... case Msg of <{'cast', Selector, Args, PropCtx}> -> call 'bt@counter':'safe_dispatch'(Selector, Args, State) ...
```

Both callbacks install the state into the cell around the dispatch (`beamtalk_actor_state:install/1` and `uninstall/1`). A `!` cast has no caller and no future.

### Message Dispatch

A message send compiles to a synchronous `gen_server:call` (via `beamtalk_actor:sync_send`) and evaluates to the method's result. A `!` send is a `gen_server:cast` and evaluates to `nil`:

```
// Beamtalk
counter increment      // synchronous: waits for the method, returns its value
counter increment!     // cast: returns immediately
```

Generated code never creates a future ([ADR 0043](ADR/0043-sync-by-default-actor-messaging.md)); see [Future/Promise Implementation](#futurepromise-implementation).

Every compiled actor class generates its own `dispatch/4`: a `case` on the
selector, one clause per method the class defines, which calls the method's own
function (`'__method_<selector>'`), and a final clause for any
other selector. That final clause tries, in order, the memoised inherited
compiled method, the superclass walk (`beamtalk_dispatch:super`), and the
class's own `doesNotUnderstand:args:` method if it defines one. If none applies it returns a
`does_not_understand` `#beamtalk_error{}` (`dispatch(Selector, Args, Self, State)`
returns `{reply, Result, NewState}` or `{error, Error, State}`).

There is no extension-registry step: cross-file extension methods were removed
(ADR 0152), so the compiler rejects a `Class >> selector => ...` in a file that
does not define `Class`, and nothing outside a class's own source can change
which method answers a send to it.

### doesNotUnderstand: Metaprogramming

Unknown messages trigger `doesNotUnderstand:` if defined:

```
Actor subclass: Proxy
  state: target = nil

  doesNotUnderstand: selector args: args =>
    // Forward to target
    self.target perform: selector withArguments: args
```

The generated `dispatch/4` calls the class's `doesNotUnderstand:args:` method
(found in the module's `method_table/0`) with `[Selector, Args]` when the
lookup fails. Without one, the caller of a synchronous send gets a `does_not_understand`
`#beamtalk_error{}` and the actor keeps running. For a `!` cast there is no caller to hand an error to, so an error in the method (a does-not-understand included) terminates the actor ([ADR 0134](ADR/0134-errors-in-no-reply-handlers-crash-the-actor.md)).

A `Value` works the same way. Its `dispatch/3` chain ends at `ProtoObject`, whose
default clause calls `beamtalk_dispatch:value_not_understood/3`: that looks up the
receiver's override in the live class hierarchy, so a reload that adds or removes
one takes effect on the next send, and raises `does_not_understand` when there is none.

---

## Code Generation Details

Beamtalk compiles to Core Erlang, which a BEAM node then compiles to BEAM bytecode with `compile:forms` (`erlc` is used only for native `.erl` sources). This section shows concrete examples.

### Simple Actor

**Beamtalk source:**
```
Actor subclass: Counter
  state: value = 0

  increment => self.value := self.value + 1
  getValue => ^self.value
```

**Generated Core Erlang** (abridged from `beamtalk build counter.bt`):
```erlang
module 'bt@counter' ['start_link'/1, 'init'/1, 'handle_cast'/2, 'handle_call'/3,
                     'dispatch'/4, 'safe_dispatch'/3, 'method_table'/0, ...]
  attributes ['behaviour' = ['gen_server'], 'beamtalk_class' = [{'Counter', 'Actor'}]]

'init'/1 = fun (InitArgs) ->
    ... let DefaultState = ~{'__class_mod__' => 'bt@counter',
                            '__shape_version__' => 1,
                            'value' => 0}~
    in ... {'ok', State}

'dispatch'/4 = fun (Selector, Args, Self, State) ->
    case Selector of
        <'increment'> when 'true' -> ...   %% reads and writes 'value' in the state cell
        <'getValue'> when 'true' ->
            let _EntryStore = call 'beamtalk_actor_state':'store'(State) in
            let _CellReply = call 'maps':'get'('value',
                call 'erlang':'element'(2, call 'erlang':'get'('$bt_actor_state'))) in ...
        <OtherSelector> when 'true' -> ...  %% inherited method, then doesNotUnderstand:args:
    end
```

Methods are functions called by the clauses of `dispatch/4`, reached from `handle_call/3` and `handle_cast/2` through `safe_dispatch`; there are no per-method `gen_server` callbacks.

### Block Compilation

Blocks compile to Erlang funs:

**Beamtalk:**
```
doubled := #(1, 2, 3) collect: [:x | x * 2]
```

**Core Erlang:**
```erlang
let Fun = fun (X) -> call 'erlang':'*'(X, 2)
in let Doubled = call 'lists':'map'(Fun, [1, 2, 3])
```

### Keyword Message Compilation

Keyword messages flatten to function calls:

**Beamtalk:**
```
#{#x => 1} at: #x put: "hello"
```

**Core Erlang** (`:show-codegen` in the REPL):
```erlang
%% A Dictionary is a map, not a process: the send goes through the message dispatcher
call 'beamtalk_message_dispatch':'send'(~{'x'=>1}~, 'at:put:', ['x'|[{'beamtalk_string', ...}]])
```

### Binary Operations with Math Precedence

**Beamtalk:**
```
result := 2 + 3 * 4  // => 14 (standard precedence)
```

**Core Erlang:**
```erlang
%% Parser handles precedence, generates correct tree
let Temp = call 'erlang':'*'(3, 4)
in let Result = call 'erlang':'+'(2, Temp)
```

---

## State Migration During Hot Reload

The "live programming" promise requires preserving actor state across code changes. This is one of the trickier parts of the system.

### BEAM's Code Upgrade Mechanism

BEAM supports two versions of a module simultaneously:
- **Current**: New code, used for new calls
- **Old**: Previous code, still running in existing processes

When hot-loading:
1. New code becomes "current"
2. Old code becomes "old"
3. Processes running old code continue until they make a fully-qualified call
4. `code_change/3` callback allows state transformation (delegated to `beamtalk_hot_reload`)

### Generated code_change Callback

```erlang
%% Called when module is hot-reloaded
%% Delegates to beamtalk_hot_reload domain service
code_change(OldVsn, State, Extra) ->
    beamtalk_hot_reload:code_change(OldVsn, State, Extra).
```

### Field Migration

`beamtalk_hot_reload:code_change/3` migrates each instance's state map to the new class shape (`beamtalk_shape_migration`, ADR 0123). The state's own `'__shape_version__'` decides whether anything is done.

| Change | Behaviour |
|--------|-----------|
| New field with a default | Added with its default value |
| New field without a default | `nil` on an untyped class; a runtime `shape_migration_failed` error on a `typed` class (a `late` field stays absent) |
| Removed field | Dropped from the state, with a `?LOG_WARNING` |

None of these is a compile error. A failed migration leaves the actor suspended, and a send that times out on it says so (`beamtalk_migration_status`).

### Triggering Hot Reload

The workspace loader (`beamtalk_repl_loader_activate`) loads the new module, and `beamtalk_hot_reload:trigger_code_changes/2` calls `sys:change_code/5` on each live instance of the class, in parallel and under one deadline, which runs the module's `code_change/3` (above). BEAM also calls `code_change/3` on its own for a process that reaches the new code through a qualified call.

### Limitations and Safety

**What works:**
- Adding fields with defaults
- Changing method implementations
- Adding new methods

**What's risky:**
- Changing field types (the existing value is kept as is)
- Removing fields (data loss: the value is dropped)
- Changing actor hierarchy

**No opt-in step:** the compiler does not warn about unsafe migrations and asks for no opt-in; the runtime logs a warning when it drops an undeclared field and fails the migration (leaving the actor suspended) when a required field cannot be filled.

---

## Future/Promise Implementation

Message sends are synchronous (ADR 0043): an actor send returns the value directly, and `await`, `awaitForever` and `await:` are not messages (BT-5909). A future is an FFI-only library, `beamtalk_future`, for Erlang code and for Beamtalk that creates one through FFI, e.g. `(Erlang beamtalk_future) new`. A future handle is the tuple `{beamtalk_future, Pid}` and reports its class as `Future`. This section describes that library.

### Design Choice: Lightweight Processes

Each future is a lightweight BEAM process. Why?

| Alternative | Pros | Cons |
|-------------|------|------|
| **Process per future** | Simple, isolated, exits on its own idle timeout | Memory overhead (~2KB/process) |
| **Ref + registry** | Less memory | Complex tracking, no isolation |
| **ETS-based** | Fast lookup | Manual cleanup, no mailbox |

BEAM processes are cheap enough that process-per-future is the right default. Optimization can come later if needed.

### Future Process Implementation

Simplified from `beamtalk_future.erl` (the real loop also tracks a producer and a pending-cap timer):

```erlang
-module(beamtalk_future).

%% Spawn a new future; the handle is a tagged tuple
new() ->
    {beamtalk_future, spawn(fun() -> pending([]) end)}.

%% Future states
pending(Waiters) ->
    receive
        {resolve, Value} ->
            %% Notify all waiters
            [Pid ! {future_resolved, self(), Value} || Pid <- Waiters],
            resolved(Value);
        {reject, Reason} ->
            [Pid ! {future_rejected, self(), Reason} || Pid <- Waiters],
            rejected(Reason);
        {await, Pid} ->
            %% Add to waiters list
            pending([Pid | Waiters]);
        {add_callback, resolved, Callback} ->
            pending([{callback, resolved, Callback} | Waiters]);
        {add_callback, rejected, Callback} ->
            pending([{callback, rejected, Callback} | Waiters])
    end.

resolved(Value) ->
    receive
        {await, Pid} ->
            Pid ! {future_resolved, self(), Value},
            resolved(Value);
        {add_callback, resolved, Callback} ->
            Callback(Value),
            resolved(Value);
        {add_callback, rejected, _} ->
            resolved(Value)  % Ignore reject callback
    after 300000 ->
        ok                   % Exit after 5 minutes of inactivity
    end.

rejected(Reason) ->
    receive
        {await, Pid} ->
            Pid ! {future_rejected, self(), Reason},
            rejected(Reason);
        {add_callback, rejected, Callback} ->
            Callback(Reason),
            rejected(Reason);
        {add_callback, resolved, _} ->
            rejected(Reason)  % Ignore resolve callback
    after 300000 ->
        ok                    % Exit after 5 minutes of inactivity
    end.
```

### Waiting for a Future

No message sent to a future waits for it, and `x await` on a non-future raises `does_not_understand`. Code that needs a future's value calls the library directly:

```beamtalk
// In a method or script. At the REPL the pending future on line 1 is auto-awaited and times out.
future := (Erlang beamtalk_future) new         // => _
future class                                   // => Future
(Erlang beamtalk_future) resolve: future with: 7   // => _
(Erlang beamtalk_future) await: future         // => 7
```

`beamtalk_future:await/1,2` blocks until the future resolves or rejects (a rejection raises), with a timeout. The REPL still auto-awaits a future handle it is given as a result.

### Future Cleanup

The BEAM never collects a process just because nothing references it, so a future ends by timeout: a settled future's process exits after 5 minutes without a message, and a pending future that nobody settles is rejected after 1 hour (a producer registered with the future lifts that cap).

---

## Architecture: Next Steps

The following area still needs detailed specification:

### Distribution Model

Actors across BEAM nodes:
- Transparent remote message sending
- Location discovery and registration
- Failure detection across nodes
- State migration during node handoff

---

## References

- [Gleam Compiler Architecture](https://github.com/gleam-lang/gleam) — Similar Rust-to-BEAM approach
- [Erlang Code Loading](https://www.erlang.org/doc/man/code.html) — Hot code loading APIs
- [LSP Specification](https://microsoft.github.io/language-server-protocol/) — IDE protocol
- [Salsa](https://github.com/salsa-rs/salsa) — Incremental computation framework
