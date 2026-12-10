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
| **Single binary distribution** | No Erlang/OTP dependency for the compiler |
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
│   erlc     │  BEAM bytecode (.beam)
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
  `FileData` map (`crates/beamtalk-core/src/language_service/mod.rs`), and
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
  differs (`crates/beamtalk-cli/src/commands/build.rs`). Content hashing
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

### 2. Hot Reload on Save

```
  Ctrl+S in VS Code
        │
        ▼
  LSP Server compiles counter.bt
        │
        ▼
  Produces bt@counter.beam
        │
        ▼
  Sends to BEAM node via:           ┌────────────────────────┐
  - TCP connection, or              │    Running BEAM Node   │
  - Unix socket, or         ────────►                        │
  - File watch + signal             │  code:load_file(...)   │
        │                           │         │              │
        │                           │         ▼              │
        │                           │  ┌─────────────────┐   │
        │                           │  │ Counter actors  │   │
        │                           │  │ now use new     │   │
        │                           │  │ increment code  │   │
        │                           │  └─────────────────┘   │
        │                           └────────────────────────┘
        │
  Total time: <100ms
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

Requests and replies are Erlang terms (ETF) in length-prefixed frames over the port's stdin/stdout, not JSON-RPC and not a socket. The port is stateless: source plus metadata in, Core Erlang or diagnostics out. Session state (class cache, known variables) lives in the Erlang gen_server and is injected per request.

For batch work (`beamtalk build`, `beamtalk check`, `beamtalk test`) the CLI calls the compiler crates directly and no port is involved.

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

### Loader Process

A small Erlang process runs in the BEAM node to receive hot reloads:

```erlang
-module(beamtalk_loader).
-behaviour(gen_server).

%% Illustrative sketch (no module named beamtalk_loader exists): receives
%% compiled .beam files from the compiler
handle_cast({load_module, Module, Binary}, State) ->
    code:load_binary(Module, "", Binary),
    {noreply, State};

%% Receives expressions to evaluate (REPL)
handle_call({eval, Binary}, _From, State) ->
    code:load_binary('beamtalk_repl_temp', "", Binary),
    Result = 'beamtalk_repl_temp':eval(),
    {reply, Result, State}.
```

### Connection to Compiler

Options for compiler-to-node communication:

| Method | Pros | Cons |
|--------|------|------|
| **TCP socket** | Works across machines | Need to manage port |
| **Unix socket** | Fast, local | Unix-only |
| **Distributed Erlang** | Native, supports remote | Requires cookie setup |
| **File watch** | Simple | Slower, polling |

**Recommended**: TCP socket for simplicity, with Distributed Erlang for remote nodes.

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
├── _build/                  # Compiler output
│   ├── dev/
│   │   ├── counter.beam
│   │   └── agent.beam
│   └── test/
└── deps/                    # Hex dependencies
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

Each actor maintains state in a map:

```erlang
%% Runtime state for a Counter actor
#{
  '__class__' => 'Counter',
  '__methods__' => #{
    increment => fun handle_increment/2,
    decrement => fun handle_decrement/2,
    getValue => fun handle_getValue/2,
    'incrementBy:' => fun 'handle_incrementBy:'/2
  },

  %% User-defined state fields
  value => 0
}
```

### gen_server Callbacks

Generated actors implement `gen_server`:

```erlang
-module(beamtalk_counter).
-behaviour(gen_server).

%% Start with initial state
init(Args) ->
    InitialState = #{
        '__class__' => 'Counter',
        '__methods__' => method_table(),
        value => proplists:get_value(initial, Args, 0)
    },
    {ok, InitialState}.

%% Async messages (cast) - returns future
handle_cast({Selector, Args, FuturePid}, State) ->
    case dispatch(Selector, Args, State) of
        {reply, Result, NewState} ->
            FuturePid ! {resolved, Result},
            {noreply, NewState};
        {noreply, NewState} ->
            {noreply, NewState}
    end.

%% Sync messages (call) - blocks caller
handle_call({Selector, Args}, _From, State) ->
    case dispatch(Selector, Args, State) of
        {reply, Result, NewState} ->
            {reply, Result, NewState}
    end.
```

### Message Dispatch

Message sends compile to `gen_server:cast` (async) or `gen_server:call` (sync):

```
// Beamtalk
counter increment

// Compiles to (async, returns future)
FuturePid = spawn_future(),
gen_server:cast(CounterPid, {increment, [], FuturePid}),
FuturePid
```

Every compiled actor class generates its own `dispatch/4`: a `case` on the
selector, one clause per method the class defines, and a final clause for any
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
    self.target perform: selector withArgs: args
```

The generated `dispatch/4` calls the class's `doesNotUnderstand:args:` method
(found in the module's `method_table/0`) with `[Selector, Args]` when the
lookup fails. Without one, the caller gets a `does_not_understand`
`#beamtalk_error{}`; it does not crash the actor.

---

## Code Generation Details

Beamtalk compiles to Core Erlang, which `erlc` then compiles to BEAM bytecode. This section shows concrete examples.

### Simple Actor

**Beamtalk source:**
```
Actor subclass: Counter
  state: value = 0

  increment => self.value := self.value + 1
  getValue => ^self.value
```

**Generated Core Erlang:**
```erlang
module 'beamtalk_counter' ['start_link'/1, 'init'/1,
                           'handle_cast'/2, 'handle_call'/3]
  attributes ['behaviour'='gen_server']

'start_link'/1 = fun (Args) ->
    call 'gen_server':'start_link'('beamtalk_counter', Args, [])

'init'/1 = fun (Args) ->
    let State = #{
        '__class__' => 'Counter',
        '__methods__' => #{
            'increment' => fun 'handle_increment'/2,
            'getValue' => fun 'handle_getValue'/2
        },
        'value' => 0
    }
    in {'ok', State}

'handle_increment'/2 = fun (Args, State) ->
    let Value = call 'maps':'get'('value', State)
    in let NewValue = call 'erlang':'+'(Value, 1)
    in let NewState = call 'maps':'put'('value', NewValue, State)
    in {'noreply', NewState}

'handle_getValue'/2 = fun (Args, State) ->
    let Value = call 'maps':'get'('value', State)
    in {'reply', Value, State}
```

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

**Core Erlang:**
```erlang
%% Selector becomes 'at:put:'
call 'dispatch'('at:put:', [#x, <<"hello">>], DictPid)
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

**Current behavior:** The `beamtalk_hot_reload` domain service preserves state unchanged. Future enhancements will support automatic field migration.

### Explicit State Migration in Beamtalk

State migration during hot reload is handled by the `beamtalk_hot_reload` module. When the compiler/loader supplies new instance variable info via `code_change/3`, the module can add fields with defaults and remove obsolete fields. Without this info, state is preserved unchanged.

### Automatic Field Migration

When the compiler detects state schema changes:

| Change | Automatic Behavior |
|--------|-------------------|
| New field with default | Add field with default value |
| New field without default | Compilation error (must specify) |
| Removed field | Keep in state (warn) unless explicit removal |
| Type change | Compilation error (must specify migration) |

### Triggering Hot Reload

```erlang
%% In beamtalk_loader
handle_cast({hot_reload, Module, Binary}, State) ->
    %% Load new code
    code:load_binary(Module, "", Binary),

    %% Trigger code_change in all running instances
    %% (BEAM does this automatically when process makes qualified call)

    %% Optionally: force immediate migration via sys:change_code
    [sys:change_code(Pid, Module, undefined, [])
     || Pid <- find_actors_of_class(Module)],

    {noreply, State}.
```

### Limitations and Safety

**What works:**
- Adding fields with defaults
- Changing method implementations
- Adding new methods

**What's risky:**
- Changing field types (need explicit migration)
- Removing fields (data loss)
- Changing actor hierarchy

**Safety mechanism:** Compiler warns about potentially unsafe migrations and requires explicit opt-in.

---

## Future/Promise Implementation

Message sends are synchronous (ADR 0043): an actor send returns the value directly, and `await`, `awaitForever` and `await:` are not messages (BT-5909). A future is an FFI-only library, `beamtalk_future`, for Erlang code and for Beamtalk that creates one through FFI, e.g. `(Erlang beamtalk_future) new`. A future handle is the tuple `{beamtalk_future, Pid}` and reports its class as `Future`. This section describes that library.

### Design Choice: Lightweight Processes

Each future is a lightweight BEAM process. Why?

| Alternative | Pros | Cons |
|-------------|------|------|
| **Process per future** | Simple, isolated, GC'd naturally | Memory overhead (~2KB/process) |
| **Ref + registry** | Less memory | Complex tracking, no isolation |
| **ETS-based** | Fast lookup | Manual cleanup, no mailbox |

BEAM processes are cheap enough that process-per-future is the right default. Optimization can come later if needed.

### Future Process Implementation

```erlang
-module(beamtalk_future).

%% Spawn a new future
new() ->
    spawn(fun() -> pending([]) end).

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
    end.
```

### Waiting for a Future

No message sent to a future waits for it, and `x await` on a non-future raises `does_not_understand`. Code that needs a future's value calls the library directly:

```beamtalk
future := (Erlang beamtalk_future) new
(Erlang beamtalk_future) resolve: future with: 7
(Erlang beamtalk_future) await: future   // => 7
```

`beamtalk_future:await/1,2` blocks until the future resolves or rejects (a rejection raises), with a timeout. The REPL still auto-awaits a future handle it is given as a result.

### Future Cleanup

Futures are garbage collected when:
1. No references remain to the future pid
2. The resolved/rejected value has been delivered to all waiters

BEAM's per-process GC handles this naturally — no manual cleanup needed.

---

## Architecture: Next Steps

The following areas need detailed specification in future iterations:

### Supervision Tree Generation

How declarative supervision compiles to OTP supervisor specs:
- Child specification generation
- Restart strategies (one_for_one, one_for_all, rest_for_one)
- Dynamic vs static children
- Supervision across language boundaries (Beamtalk + Elixir)

### Error-Recovering Parser

Tooling-first parsing architecture:
- How partial/invalid code produces an AST
- Error node insertion and recovery strategies
- Preserving trivia (comments, whitespace) for formatting
- Incremental re-parsing on edit

### Distribution Model

Actors across BEAM nodes:
- Transparent remote message sending
- Location discovery and registration
- Failure detection across nodes
- State migration during node handoff

### Type System Architecture

If/when optional types are implemented:
- Where type checking fits in the pipeline
- Dialyzer spec generation from type annotations
- Type inference approach and limitations
- Gradual typing semantics

---

## References

- [Gleam Compiler Architecture](https://github.com/gleam-lang/gleam) — Similar Rust-to-BEAM approach
- [Erlang Code Loading](https://www.erlang.org/doc/man/code.html) — Hot code loading APIs
- [LSP Specification](https://microsoft.github.io/language-server-protocol/) — IDE protocol
- [Salsa](https://github.com/salsa-rs/salsa) — Incremental computation framework
