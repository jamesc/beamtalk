# Erlang/OTP/BEAM Best Practices

Guidelines for generating Erlang code and working with the BEAM runtime in the Beamtalk compiler.

> The Rust-side comment cleanup (`rust-guidelines.md` § Comments) has not yet been applied to the Erlang runtime (`runtime/`); that sweep is tracked separately (BT-3485).

## References

- [OTP Design Principles](https://www.erlang.org/doc/system/design_principles.html) - Official OTP patterns
- [Erlang Efficiency Guide](https://www.erlang.org/doc/system/efficiency_guide.html) - Performance best practices
- [Core Erlang Specification](https://www.it.uu.se/research/group/hipe/cerl/) - Core Erlang format
- [The BEAM Book](https://blog.stenmans.org/theBeamBook/) - How the VM works inside
- [Gleam compiler](https://github.com/gleam-lang/gleam) - Another compiler from Rust to the BEAM

---

## Generated Code Style

When generating Core Erlang or Erlang source:

```erlang
%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_counter).
-behaviour(gen_server).
-compile([no_auto_import]).

-moduledoc "Counter actor backed by gen_server.".

-export([start_link/1, increment/1, get_value/1]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2]).
```

**Naming:**
- `snake_case` for modules, functions, and variables
- Prefix unused variables with underscore: `_Var`
- Module names should be descriptive: `beamtalk_actor`, not `actor`

**Attributes:**
- Always include `-module(name).` and `-export([...]).`
- Add `-behaviour(gen_server).` for OTP behaviors
- Include `-compile([no_auto_import]).` to avoid import conflicts

**Documentation (EEP-59):**
- Use EEP-59 structured doc attributes (OTP 27+)
- `-moduledoc "Module purpose here".` after `-behaviour` for the module summary
- `-doc "Function purpose here".` before each exported function
- Do **not** use `-doc false` for internal helpers — keep docs visible for developers and tooling
- A line `%%% **DDD Context:** ContextName` isn't required in a new module. Leave the ones that are there. If you write one, use **triple `%`** (module-level style), never `%%`, and a label from the table
- Reference: [EEP-59](https://www.erlang.org/eeps/eep-0059), [EEP-48](https://www.erlang.org/eeps/eep-0048)

**DDD Context labels:**

| Context | Used for |
|---|---|
| `Actor System Context` | Actor lifecycle, supervision, message delivery between processes |
| `Concurrency Context` | Fan-out and join, synchronization primitives |
| `Object System Context` | Classes, methods, dispatch, metaclasses, instances, standard library ops |
| `Hot Reload Context` | Hot code reload, state migration |
| `Workspace Context` | Workspace state, session management, configuration |
| `REPL Session Context` | REPL evaluation, protocol, commands, transcript, I/O capture |
| `Compilation (Anti-Corruption Layer)` | Compiler infrastructure bridging Rust compiler to BEAM |

---

## Core Erlang Generation

```erlang
%% Generated Core Erlang should be readable
module 'my_module' ['main'/0]
  attributes []

'main'/0 = fun () ->
    call 'erlang':'+'(1, 2)
```

**Requirements:**
- Use fully qualified calls: `'erlang':'+'` not `+`
- Generate unique variable names to avoid shadowing (use counters: `_cor0`, `_cor1`)
- Preserve source locations in annotations for error messages
- Quote all atoms: `'module_name'`, `'function_name'`

**The Rust code that writes it** uses only the `Document` / `docvec!` API with typed leaves
([ADR 0089](../ADR/0089-typed-document-leaves.md)):
- **Leaves:** `leaf::atom`, `leaf::var`, `leaf::string_lit`, `leaf::int_lit`, `leaf::fname`, `leaf::binary_lit` and the others in `leaf`. Never `format!()` or joined strings, not even for an atom, an arity or a map key. Convert older code of that kind when you meet it.
- **Structure** (`let`, `case`, `try`, `do`, `call`, `primop`) comes from the constructors in `beamtalk_cerl_doc::form`: `let_in`, `case_of` with `clause`, `try_of_catch`, `seq`, `call`, `primop`. Don't write `"let "`, `" in "` or `"catch <"` as strings.
- **The shared shapes** for `try` and for wrapping an error are `try_catch_doc` and `wrap_and_reraise_doc` (`crates/beamtalk-codegen/src/core_erlang/exception_forms.rs`).

**Variable Generation:**
```erlang
%% Use predictable unique names
let <_cor0> = <expr1> in
let <_cor1> = <expr2> in
call 'erlang':'+'(_cor0, _cor1)
```

---

## OTP Patterns

### gen_server for Actors

Beamtalk actors map to `gen_server`. The compiler generates the whole
callback module (`init/1`, `handle_call/3`, `handle_cast/2`, `dispatch/4`,
`method_table/0`, ...); there is no hand-written actor callback path.

```erlang
%% Actor state structure (what a compiled Counter's init/1 builds)
#{
  '__class_mod__' => 'bt@counter',
  '__shape_version__' => 1,
  %% User-defined state
  value => 0
}
```

**Best practices:**
- Use maps for state (not records) - easier hot code reload
- The class module sits in `'__class_mod__'`; reflection and `safe_dispatch/3` go through it
- Methods live in the generated module (`dispatch/4`, `method_table/0`), not in the state map
- Delegate to `beamtalk_actor` module for common behavior

### Supervision Trees

```erlang
%% Always supervise actors
-module(my_sup).
-behaviour(supervisor).

init([]) ->
    SupFlags = #{
        strategy => one_for_one,
        intensity => 5,
        period => 10
    },
    Children = [
        #{id => worker1, start => {my_worker, start_link, []}}
    ],
    {ok, {SupFlags, Children}}.
```

**Rules:**
- Every long-running process must be supervised
- Use `one_for_one` strategy by default
- Set reasonable restart intensity (5 restarts in 10 seconds)
- Prefer `gen_statem` over deprecated `gen_fsm`

---

## FFI Class Methods (ADR 0153)

A class has no state of its own (ADR 0153): there are no class variables, and compiled code never reads or writes them. A class method implemented directly in hand-written Erlang (rather than compiled from `.bt` source) takes `(ClassSelf, Args...)` and returns the **bare result**. Keep state in an Actor, `AtomicCounter`, `Ets` or `PersistentTerm`, not in the class (the migration table is in the [CHANGELOG](../../CHANGELOG.md)).


**Rules:**
- **A runtime catch boundary needs no class-variable handling.** An Erlang `catch`/`try` that runs a Beamtalk block (`Result tryDo:`, `TestCase should:raise:`, Inspector `evaluate:`, the FFI `badarg` retry) catches and classifies the error with nothing to save or restore.
- **Never pass `nil` as the receiver.** The class-method helpers need the real `ClassSelf` class object.
- **Recognise a `^` throw with `?IS_NLR(T)` from `beamtalk.hrl`, never a hand-rolled `{'$bt_nlr', ...}` pattern.** Pass it through with `throw:Nlr:Stack when ?IS_NLR(Nlr) -> erlang:raise(throw, Nlr, Stack)`, ordered before any catch-all clause. `just lint-nlr-tuple-matches` (part of `just lint`) fails on any code use of the `'$bt_nlr'` atom in `runtime/apps/*/{src,include}` outside the allowlist in `scripts/ci/lint-nlr-tuple-matches.sh` (BT-3758).
- **Callers of `beamtalk_class_dispatch:class_self_dispatch_local/4`** pass `(Name, Selector, Args, ReceiverTag)`. The arity is unchanged but the old third argument (`ClassVars`) is gone; a stale caller fails with `badarg` or `function_clause`. For a virtual class-side self-send call `class_self_send/3` (`(Name, Selector, Args)`, starting at the receiving class); for a class-side `super` call `class_super_dispatch/4` (`(DefiningClass, Selector, Args, ReceiverTag)`, starting at the defining class's superclass). The old `class_self_dispatch/4` is removed (BT-4254).

### Actor state (ADR 0137)

While an actor callback runs, the actor state map lives in one cell owned by `beamtalk_actor_state`: `install/1` and `uninstall/1` bracket a callback, `take/0` yields the new state on a normal exit, and `adapt/1` converts a `{reply, R, NewState}` result (native methods, `dispatch/4`) into the cell. Never touch `'$bt_actor_state'` with `erlang:get/put/erase` yourself: runtime and test code goes through the helpers, and so do the generated callbacks. A block writing a field away from its actor's process raises `actor_state_unreachable`.

---

## Error Handling - CRITICAL

**No error reaches the user as a bare tuple.** Every error that a user can see MUST be a structured `#beamtalk_error{}`. A helper inside the runtime may return `{ok, V} | {error, R}` if the public boundary translates it.

### Structured Error Records

All Beamtalk errors use `#beamtalk_error{}` records from `runtime/apps/beamtalk_runtime/include/beamtalk.hrl`:

```erlang
-include("beamtalk.hrl").

%% Creating errors in runtime Erlang code
Error0 = beamtalk_error:new(does_not_understand, 'Integer', 'foo'),
Error1 = beamtalk_error:with_hint(Error0, <<"Check spelling">>),
Error2 = beamtalk_error:with_details(Error1, #{arity => 0}),
error(Error2).
```

### Generated Core Erlang Errors

When generating Core Erlang, ALWAYS use `beamtalk_error` module calls:

```erlang
%% ❌ WRONG - a bare tuple or atom reaches the user
call 'erlang':'error'({'some_error', 'message'})
call 'erlang':'error'('simple_atom')

%% ✅ RIGHT - structured error
let Error0 = call 'beamtalk_error':'new'('instantiation_error', 'Actor', 'new') in
let Error1 = call 'beamtalk_error':'with_hint'(Error0, <<"Use spawn instead">>) in
call 'erlang':'error'(Error1)
```

### Error Kinds

| Kind | When | Class Example |
|------|------|---------------|
| `does_not_understand` | Unknown method | `'Integer'`, `'Counter'` |
| `immutable_value` | Mutation attempt on primitive | `'Integer'`, `'String'` |
| `type_error` | Wrong argument type | Any class |
| `arity_mismatch` | Wrong argument count | Any class |
| `instantiation_error` | Wrong instantiation method | `'Actor'` |
| `timeout` | Operation timeout | Any class |

### Helper for Binary Strings in Core Erlang

When generating hints in Core Erlang, use the binary literal format:

```erlang
%% Binary "Use spawn instead" in Core Erlang
#{#<85>(8,1,'integer',['unsigned'|['big']]),
  #<115>(8,1,'integer',['unsigned'|['big']]),
  %% ... one entry per character
  #<100>(8,1,'integer',['unsigned'|['big']])}#
```

In codegen, `leaf::binary_lit` writes this form. For a text the module carries as data (a
source, a doc comment, a signature) use `leaf::embedded_text`: the same literal in the `.beam`,
at about a fiftieth of the `.core` text.

### Values in Error Texts and Logs

A term that is written with `~p` or `~w` may hold a value with a secret field. `beamtalk_error:format_text/2` and `term_text/1` redact those fields. `just lint-banned-patterns` reports only `chars_to_binary(io_lib:format(...))`. With `iolist_to_binary` or a bare `io_lib:format`, redact a term that may hold a value yourself: `beamtalk_value_redaction:redact/1`.

### Benefits

1. **Consistency** - All errors have same structure
2. **Tooling** - Can pattern match on `kind`, `class`, `selector`
3. **User Experience** - Hints provide actionable guidance
4. **Debugging** - Details map stores context without breaking format
5. **Future-proof** - Easy to add metadata without breaking changes

### Example Complete Error

```erlang
#beamtalk_error{
    kind = instantiation_error,
    class = 'Actor',
    selector = 'new',
    message = <<"Cannot call 'new' on Actor">>,
    hint = <<"Use spawn instead">>,
    details = #{}
}
```

---

## Logging with OTP Logger

**Use OTP logger macros (`?LOG_*`) for all logging.** Do NOT use `io:format` for diagnostics or direct `logger:debug/2`, `logger:info/2`, `logger:warning/2`, `logger:error/2`, or `logger:log/3` function calls.

Logger macros automatically include caller location metadata (module, function, arity, line) in every log entry, which is essential for debugging via file logs.

**Every `.erl` file that logs MUST include:**
```erlang
-include_lib("kernel/include/logger.hrl").
```

Place the include after `-behaviour(...)` (if present) or after `-module(...)`.

### Log Levels

| Level | Macro | Use Case | Example |
|-------|-------|----------|---------|
| **debug** | `?LOG_DEBUG(Msg, Meta)` | Detailed diagnostics, JSON parse errors, dispatch traces | Protocol parsing failures |
| **info** | `?LOG_INFO(Msg, Meta)` | Important events | Workspace started, daemon ready |
| **warning** | `?LOG_WARNING(Msg, Meta)` | Recoverable issues | Accept error, failed cleanup |
| **error** | `?LOG_ERROR(Msg, Meta)` | Errors affecting operations | Method not found, timeout |

### Domain Metadata (ADR 0064)

**Every `?LOG_*` call in runtime modules MUST include `domain` metadata** so log events can be filtered by subsystem and formatted correctly by the JSON formatter (`beamtalk_json_formatter`).

| Module location | Domain | Example |
|----------------|--------|---------|
| `beamtalk_runtime` app | `[beamtalk, runtime]` | Actor lifecycle, dispatch, supervisor |
| `beamtalk_stdlib` app | `[beamtalk, stdlib]` | Class loading, registry, logger |
| `beamtalk_compiler` app | `[beamtalk, runtime]` | Compilation pipeline, port I/O |
| `beamtalk_workspace` app | `[beamtalk, runtime]` | Workspace bootstrap, REPL server |
| User code (via `Logger debug:`) | `[beamtalk, user]` | Injected by compiler codegen (BT-1435) |

**Preferred approach — set process metadata in `init/1`:**

```erlang
init(Args) ->
    logger:set_process_metadata(#{domain => [beamtalk, runtime]}),
    %% ... rest of init
```

This automatically applies to all `?LOG_*` calls from the process without repeating domain in every call.

**Alternative — per-call metadata** (for modules without a process lifecycle):

```erlang
?LOG_DEBUG("Cache miss", #{
    domain => [beamtalk, runtime],
    key => Key
})
```

### Usage Pattern

Always use structured metadata (maps), not format strings:

```erlang
%% ❌ WRONG - old style io:format
io:format(standard_error, "JSON parse failed: ~p~n", [Reason])

%% ❌ WRONG - function calls (no MFA metadata in log output)
logger:debug("JSON parse failed", #{reason => Reason})

%% ❌ WRONG - no domain metadata (invisible to subsystem filtering and JSON formatter)
?LOG_DEBUG("JSON parse failed", #{reason => Reason})

%% ✅ RIGHT - logger macros with domain (includes MFA automatically)
?LOG_DEBUG("JSON parse failed", #{
    domain => [beamtalk, runtime],
    class => Class,
    reason => Reason,
    stack => lists:sublist(Stack, 3),
    data => Data
})
```

### File Logging (BT-541)

Workspace nodes automatically write logs to `~/.beamtalk/workspaces/{workspace_id}/workspace.log`:
- **All levels** captured — the file handler sets primary logger level to `debug` at startup so all events reach the file
- **Log rotation**: 5 files × 1 MB
- **Format**: `timestamp [level] module:function/arity message`
- **Disable**: Set `BEAMTALK_NO_FILE_LOG=1` environment variable
- **Handler**: `logger_std_h` added during workspace supervisor init
- **Foreground pruning (BT-3672)**: starting an anonymous foreground workspace spawns a background prune of stale `foreground_*` dirs under `~/.beamtalk/workspaces`. Set `BEAMTALK_NO_FOREGROUND_PRUNE=1` to skip it. The Justfile EUnit recipes and the `repl_protocol.rs` e2e harness set it; any other BEAM-spawning harness or test that starts a foreground-shaped workspace should set it too, so it never prunes a developer's real workspaces dir.

### Benefits

1. **MFA in logs** - Every log entry shows which module/function/line emitted it
2. **File logging** - Persistent workspace logs for post-hoc debugging
3. **Clean test output** - Configure logger level in test environment
4. **Structured metadata** - Easy to parse and filter
5. **Flexible output** - Console, file, or custom handlers
6. **Standard OTP** - Follows Erlang best practices
7. **Configurable** - Control via `sys.config` or runtime

### Test Configuration

Configure logger in `test/sys.config` to suppress non-error logs:

```erlang
[
    {kernel, [
        %% Only show errors in tests for clean output
        {logger_level, error},
        {logger, [
            {handler, default, logger_std_h, #{
                level => error,
                formatter => {logger_formatter, #{
                    single_line => true,
                    template => [msg]
                }}
            }}
        ]}
    ]}
].
```

### Production Configuration

For production, use info level with JSON output for log aggregation (Datadog, Splunk, ELK, Loki):

```beamtalk
Logger logLevel: #info
Logger logFormat: #json
```

Or via `sys.config` for static configuration:

```erlang
[
    {kernel, [
        {logger_level, info},
        {logger, [
            {handler, default, logger_std_h, #{
                level => info,
                formatter => {logger_formatter, #{
                    single_line => true,
                    template => [time, " [", level, "] ", mfa, " ", msg, "\n"]
                }}
            }}
        ]}
    ]}
].
```

### Runtime Control (ADR 0064)

Control logging via the `Logger` class in the REPL:

```beamtalk
Logger logLevel                     // => #info
Logger logLevel: #warning           // reduce verbosity

Logger debugTargets                 // => #(#actor, #supervisor, #dispatch, ...)
Logger enableDebug: #supervisor     // enable per-subsystem
Logger enableDebug: Counter         // enable per-class
Logger activeDebugTargets           // see what's enabled
Logger disableAllDebug              // reset

Logger logFormat: #json             // structured JSON for production
Logger logFormat: #text             // human-readable (default)

Logger loggerInfo                   // full config dump
```

View logs from outside the REPL:

```bash
beamtalk workspace logs                         // last 50 lines
beamtalk workspace logs --follow                // tail -f style
beamtalk workspace logs --level error           // filter by severity
beamtalk workspace logs --log-format json     // parse JSON for level filtering
```

For direct Erlang FFI access (power users):

```erlang
logger:set_module_level(beamtalk_repl_server, debug).
logger:unset_module_level(beamtalk_repl_server).
```

---

### Message Protocols

Actor sends are synchronous by default (ADR 0043): a compiled `.` send is a
`gen_server:call` through `beamtalk_actor:sync_send/3,4`. A `!` send is a
fire-and-forget cast (`beamtalk_actor:cast_send/3`). See the
`Message Protocol` section of `beamtalk_actor.erl`'s module doc.

```erlang
%% Sync message (blocks; the default for a compiled send)
gen_server:call(ActorPid, {Selector, Args})

%% Cast (`!`: no reply)
gen_server:cast(ActorPid, {cast, Selector, Args})
```

**Best practices:**
- Use the `beamtalk_actor` send helpers rather than a raw `gen_server:call`/`cast`
- Always include timeout for sync calls: `gen_server:call(Pid, Msg, 5000)`
- Handle `{noreply, State}` vs `{reply, Result, State}` correctly

---

## BEAM Interop

### Type Mappings

| Beamtalk | Erlang | Notes |
|----------|--------|-------|
| Integer | `integer()` | Arbitrary precision |
| String | `binary()` | UTF-8 encoded |
| Symbol | `atom()` | Lowercase, quoted |
| Block | `fun()` | Anonymous function |
| List | `list()` | Linked list |
| Map | `map()` | Hash map |
| nil | `nil` atom | Not `undefined` |
| true/false | `true`/`false` atoms | |

### Tagged Map Types for FFI Specs

Beamtalk objects are Erlang tagged maps with a `'$beamtalk_class'` key. When
writing `-spec` attributes for FFI modules, use typed map types instead of bare
`map()` so the type checker infers the correct Beamtalk class:

```erlang
%% Define a tagged map type for the class
-type t() :: #{'$beamtalk_class' := 'AtomicCounter', atom() => term()}.
-export_type([t/0]).

%% Use t() in specs instead of map()
-spec increment(t()) -> integer().        %% Good — infers AtomicCounter
-spec increment(map()) -> integer().      %% Bad — infers Dictionary
```

The spec reader (`beamtalk_spec_reader.erl`) recognizes the `'$beamtalk_class'`
field and maps it to the Beamtalk class name. Without it, `map()` still maps to
`Dictionary`, which loses class-specific inference and can surface downstream
false positives.

For complex types, use remote type references:

```erlang
-spec 'readAll:'(binary()) -> beamtalk_result:t().   %% Resolves to Result
```

**Edge case:** The `'$beamtalk_class'` tag must appear as a literal
`map_field_exact` in the type definition — type aliases or indirect references
to the tag are not recognized by the spec reader.

### Atoms

```erlang
%% Always quote atoms in generated code
'my_atom'
'ClassName'
'method_name'

%% Avoid atom table exhaustion
%% Don't generate atoms from user input!
```

### Binaries (Strings)

```erlang
%% Prefer binaries over lists for strings
<<"hello">>           %% Good - O(1) size, compact
[104,101,108,108,111] %% Bad - O(n) size, slow

%% Binary pattern matching
<<First:8, Rest/binary>> = <<"hello">>
```

#### Keep binary literals ASCII (BT-3026)

Binary literals have **byte** semantics. A non-ASCII character is silently
truncated to its low 8 bits — no compiler warning — so the mangled text reaches
the user:

```erlang
%% ❌ WRONG - U+2014 truncates to 0x14, a DC4 control character
<<"List is empty — guard with `isEmpty` before indexing">>

%% ✅ RIGHT - ASCII; use `;` where an em-dash joined two clauses
<<"List is empty; guard with `isEmpty` before indexing">>

%% ✅ RIGHT - /utf8 when the character is genuinely needed (arrows, test data)
<<"Actor → Inspector"/utf8>>
```

Prefer ASCII for error messages and hints: they are also consumed by tests, the
JSON protocol, and log backends. Reach for `/utf8` only when the character
carries meaning that ASCII cannot (the inspector's `→`/`↩`, Unicode test
fixtures).

Plain (non-binary) strings are unaffected — they are lists of codepoints, so
`?LOG_ERROR("a — b")` and `-doc "a — b"` are fine.

`just lint-binary-literal-encoding` enforces this across all tracked Erlang
sources. It tokenises with `erl_scan` rather than grepping, so it sees through
comments, escapes, and binaries spanning multiple lines.

### Exception Handling

```erlang
%% Full exception handling
try
    dangerous_operation()
catch
    error:Reason:Stacktrace ->
        %% Handle errors (like throw in other languages)
        log_error(Reason, Stacktrace);
    throw:Value ->
        %% Handle throws (non-local returns)
        Value;
    exit:Reason ->
        %% Handle exits (process termination)
        {error, Reason}
end
```

---

## Performance Guidelines

### Process Design

```erlang
%% Good: Small, focused processes
%% Each actor handles one responsibility

%% Bad: Monolithic process with huge state
%% Leads to GC pauses and message queue buildup
```

**Rules:**
- Keep process state small (< 1MB ideally)
- Avoid process dictionary (`put`/`get`) - makes debugging hard
- Monitor message queue length in production
- Use `process_info(self(), message_queue_len)` for debugging

### Memory

```erlang
%% Prefer binaries > 64 bytes (stored on binary heap, shared)
LargeBinary = <<"this is more than 64 bytes...">>

%% Small binaries are copied (< 64 bytes)
SmallBinary = <<"hi">>

%% Use binary:copy/1 to force a copy when holding reference to large binary
Substr = binary:copy(binary:part(LargeBin, 0, 100))
```

### Tail Recursion

```erlang
%% Good: Tail recursive (constant stack)
loop(State) ->
    NewState = process(State),
    loop(NewState).

%% Bad: Body recursive (grows stack)
factorial(0) -> 1;
factorial(N) -> N * factorial(N - 1).

%% Good: Tail recursive with accumulator
factorial(N) -> factorial(N, 1).
factorial(0, Acc) -> Acc;
factorial(N, Acc) -> factorial(N - 1, N * Acc).
```

---

## Testing Generated Code

### EUnit Tests

```erlang
-module(my_module_tests).
-include_lib("eunit/include/eunit.hrl").

simple_test() ->
    ?assertEqual(42, my_module:answer()).

setup_test_() ->
    {setup,
     fun() -> my_module:start() end,      %% Setup
     fun(_) -> my_module:stop() end,      %% Cleanup
     fun(_) ->
         [?_assertEqual(ok, my_module:do_thing())]
     end}.
```

### Running Tests

```bash
# Run all tests
rebar3 eunit

# Run specific module tests
rebar3 eunit --module=beamtalk_actor_tests

# Run with coverage
rebar3 eunit --cover
rebar3 cover

# Quick test from command line
erl -noshell -eval 'my_module:test(), halt().'
```

### Testing OTP Behaviors

```erlang
%% Test gen_server lifecycle
gen_server_test_() ->
    {setup,
     fun() ->
         {ok, Pid} = my_server:start_link([]),
         Pid
     end,
     fun(Pid) ->
         gen_server:stop(Pid)
     end,
     fun(Pid) ->
         [
          ?_assertEqual(ok, my_server:do_thing(Pid)),
          ?_assertEqual({error, invalid}, my_server:bad_thing(Pid))
         ]
     end}.
```

### Common Test Patterns

```erlang
%% Test message queue doesn't grow
no_message_leak_test() ->
    {ok, Pid} = my_server:start_link([]),
    [my_server:async_call(Pid) || _ <- lists:seq(1, 1000)],
    ok = beamtalk_test_wait:sync(Pid),
    {message_queue_len, Len} = process_info(Pid, message_queue_len),
    ?assertEqual(0, Len),
    gen_server:stop(Pid).

%% Test supervision restart
supervisor_restart_test() ->
    {ok, SupPid} = my_sup:start_link(),
    [{_, ChildPid, _, _}] = supervisor:which_children(SupPid),
    exit(ChildPid, kill),
    %% Wait with beamtalk_test_wait, never a bare timer:sleep (testing-strategy.md)
    beamtalk_test_wait:until(fun() ->
        case supervisor:which_children(SupPid) of
            [{_, P, _, _}] when is_pid(P) -> P =/= ChildPid;
            _ -> false
        end
    end).
```

---

## Dialyzer

Run Dialyzer for static type checking:

```bash
# Build PLT (first time)
dialyzer --build_plt --apps erts kernel stdlib

# Check project
rebar3 dialyzer

# Or use Just command
just dialyzer
```

### Type Specs for Generated Code

Always add `-spec` annotations for public functions:

```erlang
-spec increment(pid()) -> ok.
increment(Pid) ->
    gen_server:cast(Pid, increment).

-spec get_value(pid()) -> integer().
get_value(Pid) ->
    gen_server:call(Pid, get_value).
```

### Precise Specs for Custom Types ⚠️

**CRITICAL:** When returning Beamtalk's structured types (`#beamtalk_error{}`, `#beamtalk_object{}`, etc.), always use the **precise type** in specs, not `term()`.

**Why this matters:** Vague specs like `-> term()` won't catch bugs where you accidentally return bare tuples instead of structured records.

```erlang
%% ❌ WRONG - Vague spec, won't catch tuple bugs
-spec build_error(atom(), atom()) -> term().
build_error(Kind, Class) ->
    beamtalk_error:new(Kind, Class).
    %% If someone changes to {error, Kind, Class}, Dialyzer won't catch it!

%% ✅ RIGHT - Precise spec catches mistakes
-spec build_error(atom(), atom()) -> beamtalk_error:error().
build_error(Kind, Class) ->
    beamtalk_error:new(Kind, Class).
    %% Now if someone returns {error, Kind, Class}, Dialyzer fails!
```

**Custom types to use precisely:**

| Record | Type Alias | Use Case |
|--------|------------|----------|
| `#beamtalk_error{}` | `beamtalk_error:error()` | All error construction functions |
| `#beamtalk_object{}` | `#beamtalk_object{}` | Object creation/spawn functions |
| `#class_state{}` | Internal only | Class state in gen_server |

**Example from codebase:**
```erlang
%% All immutable_primitive_error functions
-spec immutable_primitive_error(atom(), term()) -> beamtalk_error:error().
immutable_primitive_error(Class, FieldName) ->
    Error0 = beamtalk_error:new(immutable_primitive, Class, 'fieldAt:put:'),
    beamtalk_error:with_hint(Error0, <<"Use assignment instead">>).
```

**When to be vague:**
- Functions that can return multiple types: `-> term()` is OK
- Internal helper functions with obvious types
- Callbacks that accept any term: `handle_info(term(), State) -> ...`

**When to be precise:**
- ✅ Functions returning custom records (`#beamtalk_error{}`, `#beamtalk_object{}`)
- ✅ Functions with specific error tuples: `-> {ok, Result} | {error, atom()}`
- ✅ Public API functions (always document return type)

---

## Workspace→Runtime Cross-Context Coupling Rules

`beamtalk_workspace` is built on `beamtalk_runtime` and `beamtalk_stdlib`, which call each other. Don't add a direct call from `beamtalk_runtime` to a module of the workspace: go through `beamtalk_workspace_callback`. Older code still calls the workspace without it: `beamtalk_logging_config` and `beamtalk_stdlib_test` directly, `beamtalk_class_refactor` and `beamtalk_behaviour_intrinsics` through `erlang:apply/3`.

The Workspace context (DDD Context: `Workspace Context`) is a *customer* of the Object System context and the Hot Reload context. These rules govern direct calls from workspace source files to **Object System and Hot Reload internals only**. Shared infrastructure modules (`beamtalk_error`, `beamtalk_actor`, etc.) that are used across all contexts are not subject to these rules.

### Approved Cross-Context API

**All cross-context calls from workspace to runtime must go through `beamtalk_runtime_api`.** This module is the sole approved entry point for workspace code calling into the runtime — implemented as part of BT-1106.

Do **not** call the underlying runtime modules directly from workspace source files. Adding a new cross-context call requires adding a delegating function to `beamtalk_runtime_api` with a matching `-spec`.

The following functions are exposed by `beamtalk_runtime_api`:

| Facade Function | Delegates To |
|---|---|
| `all_class_names/0` | `beamtalk_class_registry:all_class_names/0` |
| `class_exists/1` | `beamtalk_class_registry:class_exists/1` |
| `user_classes/0` | `beamtalk_class_registry:user_classes/0` |
| `inherits_from/2` | `beamtalk_class_registry:inherits_from/2` |
| `class_object_tag/1` | `beamtalk_class_registry:class_object_tag/1` |
| `drain_class_warnings_by_names/1` | `beamtalk_class_registry:drain_class_warnings_by_names/1` |
| `drain_pending_load_errors_by_names/1` | `beamtalk_class_registry:drain_pending_load_errors_by_names/1` |
| `clear_pending_load_errors_by_names/1` | `beamtalk_class_registry:clear_pending_load_errors_by_names/1` |
| `get_method_return_type/2` | `beamtalk_class_registry:get_method_return_type/2` |
| `get_class_method_return_type/2` | `beamtalk_class_registry:get_class_method_return_type/2` |
| `remove_class_from_system/1` | `beamtalk_behaviour_intrinsics:classRemoveFromSystemByName/1` (resolving the module first) |
| `remove_class_unrecorded/1` | `beamtalk_behaviour_intrinsics:remove_class_unrecorded/1` |
| `module_name/1` | `beamtalk_object_class:module_name_safe/1` |
| `class_methods/1` | `beamtalk_object_class_read:instance_methods_safe/1` |
| `local_class_methods/1` | `beamtalk_object_class_read:local_class_method_selectors_safe/1` |
| `local_instance_methods/1` | `beamtalk_object_class_read:instance_methods_safe/1` |
| `instance_variables/1` | `beamtalk_object_class_read:instance_variables_safe/1` |
| `superclass/1` | `beamtalk_object_class_read:superclass_safe/1` |
| `is_sealed/1` | `beamtalk_object_class:is_sealed/1` |
| `is_typed/1` | `beamtalk_object_class:is_typed/1` |
| `is_abstract/1` | `beamtalk_object_class:is_abstract/1` |
| `is_internal/1` | `beamtalk_object_class:is_internal/1` |
| `class_doc/1` | `beamtalk_object_class_read:class_doc_safe/1` |
| `field_defaults/1` | `beamtalk_object_class_read:field_defaults_safe/1` |
| `compiled_method/3` | `beamtalk_object_class_read:compiled_method_safe/3` |
| `is_protocol/1` | `beamtalk_protocol_registry:is_protocol/1` |
| `protocol_info/1` | `beamtalk_protocol_registry:protocol_info/1` |
| `all_instances/1` | `beamtalk_actor_scan:scan_class/1` (scan of actor markers; ADR 0150) |
| `marked_instances/1` | `beamtalk_actor_scan:scan_marked_classes/1` (marked actors only, no `native:` fallback) |
| `dispatch_lookup/5` | `beamtalk_dispatch:lookup/5` |
| `message_send/3` | `beamtalk_message_dispatch:send/3` |
| `message_send/4` | `beamtalk_message_dispatch:send/4` |
| `field_names/1` | `beamtalk_reflection:field_names/1` |
| `actor_crashed/1` | `beamtalk_actor_crash:crashed/1` |
| `describe_actor_crash/2` | `beamtalk_actor_crash:describe/2` |
| `hide_declared_in_crashes/1` | `beamtalk_actor_crash:hide_declared/1` |
| `method_in_stack/1` | `beamtalk_actor_crash:place/1` |
| `tagged_map_class_of/1` | `beamtalk_tagged_map:class_of/1` |
| `is_tagged/1` | `beamtalk_tagged_map:is_tagged/1` |
| `print_string/1` | `beamtalk_primitive:print_string/1` |
| `process_label/1` | `beamtalk_primitive:process_label/1` |
| `primitive_class_of/1` | `beamtalk_primitive:class_of/1` |
| `pid_label/1` | `beamtalk_primitive:pid_label/1` |
| `block_label/1` | `beamtalk_primitive:block_label/1` |
| `character_print_string/1` | `beamtalk_character:print_string/1` |
| `trigger_code_changes/1` | `beamtalk_hot_reload:trigger_code_changes/1` |
| `failures_left_suspended/1` | `beamtalk_hot_reload:failures_left_suspended/1` |
| `failures_still_busy/1` | `beamtalk_hot_reload:failures_still_busy/1` |
| `failures_not_upgraded/1` | `beamtalk_hot_reload:failures_not_upgraded/1` |
| `migration_failure_text/1` | `beamtalk_migration_status:failure_text/1` |
| `hierarchy_foldl/2` | `beamtalk_class_metadata:foldl/2` |
| `is_keyword_selector/1` | `beamtalk_class_builder:is_keyword_selector/1` |
| `is_binary_selector_char/1` | `beamtalk_class_builder:is_binary_selector_char/1` |

(`all_field_names/1`, delegating to `beamtalk_behaviour_intrinsics:classAllFieldNamesByName/1`, is exported in test builds only.)

#### Package native code → runtime: `beamtalk_native_api`

Package native Erlang code (`native/`, ADR 0072) that calls back into Beamtalk goes through `beamtalk_native_api`, the supported, documented contract for that direction (BT-4556). `beamtalk_runtime_api` stays the workspace boundary; native code must not call it or any other runtime module. User-facing docs: `docs/beamtalk-native-erlang.md` § Calling Beamtalk from native code.

| Facade Function | Delegates To |
|---|---|
| `send/3` | `beamtalk_message_dispatch:send/3` |
| `send/4` | `beamtalk_message_dispatch:send/4` (a class object's timeout reaches `beamtalk_class_dispatch:class_send/4`) |
| `class_named/1` | `beamtalk_class_registry:resolve_class_object/1` |
| `string_from_binary/1` | `beamtalk_primitive:is_utf8/1` + `beamtalk_primitive:string_from_binary/1` |
| `string_to_binary/1` | `beamtalk_primitive:string_to_binary/1` |
| `result_from_tuple/1` | `beamtalk_result:from_tagged_tuple/1` |
| `result_to_tuple/1` | `beamtalk_result:to_tagged_tuple/1` |

Every function delegates; adding behaviour here means adding it to the module it delegates to. Changing a function's contract breaks packages outside this repository, so treat it as a public API change.

### Rules

1. **Only call `beamtalk_runtime_api`.** Workspace source files must never call the underlying runtime modules directly. Any new cross-context call requires a corresponding delegating function in `beamtalk_runtime_api`.

2. **No calls from runtime to workspace.** The dependency is one-way: Workspace → `beamtalk_runtime_api` → Object System / Hot Reload. Runtime modules must never import or call workspace modules.

---

## Common BEAM Pitfalls ⚠️

**Gotchas that commonly bite developers coming from other languages:**

### 1. Atom Table Exhaustion

**Problem:** Atoms are never garbage collected. Creating atoms from user input can exhaust the atom table (1,048,576 limit).

| ❌ Wrong | ✅ Right | Why |
|---------|---------|-----|
| `list_to_atom(UserInput)` | Use `binary()` for dynamic strings | Atoms never GC'd |
| `binary_to_atom(UserInput, utf8)` | Validate against whitelist first | Can exhaust atom table |
| Creating atoms in loops | Use binaries or existing atoms | Memory leak |

**Safe patterns:**
```erlang
%% ❌ DANGEROUS - creates atoms from user input
handle_call({method, MethodName}, _From, State) ->
    Method = binary_to_atom(MethodName, utf8),  % DANGEROUS!
    dispatch(Method, State).

%% ✅ SAFE - validate against the class's known methods first
handle_call({method, MethodName}, _From, State) ->
    %% Module: the actor's generated class module. method_table/0 has atom keys and
    %% only the class's own methods; inherited selectors need beamtalk_dispatch.
    Methods = Module:method_table(),
    try binary_to_existing_atom(MethodName, utf8) of
        Selector ->
            case maps:is_key(Selector, Methods) of
                false -> {reply, {error, method_not_found}, State};
                true -> {reply, dispatch(Selector, State), State}
            end
    catch
        error:badarg -> {reply, {error, method_not_found}, State}
    end.
```

### 2. String Type Confusion

**Problem:** Erlang has multiple string types. Using the wrong one causes performance issues.

| Type | Syntax | Use Case | Performance |
|------|--------|----------|-------------|
| **List** | `"hello"` | Legacy code, char ops | Slow (linked list) |
| **Binary** | `<<"hello">>` | Modern strings, I/O | Fast (compact) |
| **Atom** | `'hello'` | Constants, tags | Fast (integers) |

**Best practices:**
```erlang
%% ❌ WRONG - lists are slow for strings
String = "hello " ++ "world",  % Slow
Length = length(String),        % O(n)

%% ✅ RIGHT - binaries are fast
String = <<"hello world">>,       % Fast
Length = byte_size(String),       % O(1)

%% Generated Beamtalk code should always use binaries
'my_method'/1 = fun (Self) ->
    <<"Generated string literal">>
end
```

### 3. Process Limits

**Problem:** BEAM has process limits. Default max is 262,144 processes.

**Guidelines:**
- Design for 10K-100K actors in production
- Use pooling for high-volume short-lived operations
- Monitor process count: `erlang:system_info(process_count)`
- Increase limit only after profiling: `erl +P 1000000`

**Anti-patterns to avoid:**
```erlang
%% ❌ BAD - spawn per HTTP request
handle_request(Req) ->
    spawn(fun() -> process_request(Req) end).  % Will exhaust limit

%% ✅ GOOD - use poolboy or similar
handle_request(Req) ->
    poolboy:transaction(worker_pool, fun(Worker) ->
        gen_server:call(Worker, {process, Req})
    end).
```

### 4. Hot Code Loading Complexity

**Problem:** Hot code loading keeps two versions alive simultaneously during reload.

**Key facts:**
- Old version runs until all processes finish with it
- Recursive functions need fully qualified calls to upgrade
- `-on_load` attribute for initialization

**Safe code loading pattern:**
```erlang
%% ❌ RISKY - local call prevents upgrade
loop(State) ->
    receive
        Msg -> loop(handle(Msg, State))  % Stuck on old version!
    end.

%% ✅ SAFE - fully qualified call allows upgrade
loop(State) ->
    receive
        Msg -> ?MODULE:loop(handle(Msg, State))  % Upgrades on next iteration
    end.
```

### 5. Pattern Matching vs Evaluation

**Problem:** Erlang pattern matches, it doesn't evaluate expressions in patterns.

```erlang
%% ❌ WRONG - tries to match variable Value against 42
Value = get_value(),
case Value of
    Value == 42 -> true;  % SYNTAX ERROR!
    _ -> false
end.

%% ✅ RIGHT - pattern match against literal
case get_value() of
    42 -> true;
    _ -> false
end.

%% ✅ RIGHT - use guard for evaluation
case get_value() of
    Value when Value == 42 -> true;
    _ -> false
end.
```

### 6. Variable Single Assignment

**Problem:** Erlang variables are single-assignment (immutable).

```erlang
%% ❌ WRONG - cannot rebind X
X = 5,
X = X + 1.  % ERROR: badmatch

%% ✅ RIGHT - use new variable
X = 5,
X1 = X + 1,
X2 = X1 * 2.

%% Pattern matching allows "rebinding" if value matches
X = 5,
X = 5.  % OK - matches
X = 6.  % ERROR - doesn't match
```

**Codegen strategy:**
```erlang
%% Generate sequential variable names
let <X> = 5 in
let <X1> = call 'erlang':'+'(X, 1) in
let <X2> = call 'erlang':'*'(X1, 2) in
X2
```

### 7. Security: binary_to_term

**Problem:** `binary_to_term/1` can execute arbitrary code and exhaust resources.

```erlang
%% ❌ DANGEROUS - untrusted data
Data = receive_from_network(),
Term = binary_to_term(Data).  % CAN EXECUTE CODE!

%% ✅ SAFER - use safe option (but still risky)
Term = binary_to_term(Data, [safe]).

%% ✅ SAFEST - use explicit parsing
case parse_json(Data) of
    {ok, Parsed} -> Parsed;
    {error, Reason} -> handle_error(Reason)
end.
```

**Never use `binary_to_term/1` on:**
- Network input
- User uploads
- External storage
- Anything not generated by your own code

### 8. Message Queue Unbounded Growth

**Problem:** Process mailboxes can grow unbounded, exhausting memory.

**Protection strategies:**
```erlang
%% ✅ Monitor mailbox size
handle_info(check_mailbox, State) ->
    {message_queue_len, Len} = process_info(self(), message_queue_len),
    case Len > 10000 of
        true -> 
            error_logger:warning_msg("Mailbox overflow: ~p messages", [Len]),
            {noreply, State};
        false -> 
            {noreply, State}
    end.

%% ✅ Use process_flag for hibernation
init([]) ->
    process_flag(message_queue_data, off_heap),  % Reduce GC pressure
    {ok, #state{}}.

%% ✅ Add backpressure
handle_cast({work, Item}, #state{queue = Queue} = State) when length(Queue) > 1000 ->
    {noreply, State};  % Drop work when overloaded
handle_cast({work, Item}, #state{queue = Queue} = State) ->
    {noreply, State#state{queue = [Item | Queue]}}.
```

### 9. Large Binary Memory Leaks

**Problem:** Large binaries (>64 bytes) are reference counted. Holding references prevents GC.

```erlang
%% ❌ LEAKS - keeps entire binary in memory
extract_header(LargeBinary) ->
    <<Header:32/binary, _Rest/binary>> = LargeBinary,
    Header.  % Rest is still in memory via LargeBinary!

%% ✅ BETTER - copy small part
extract_header(LargeBinary) ->
    <<Header:32/binary, _Rest/binary>> = LargeBinary,
    binary:copy(Header).  % Now Rest can be GC'd
```

### 10. ETS Table Leaks

**Problem:** ETS tables aren't garbage collected. Owned by creating process.

```erlang
%% ❌ WRONG - table dies with temporary process
spawn(fun() ->
    Table = ets:new(temp, [public]),
    ets:insert(Table, {key, value})
    %% Process dies, table deleted!
end).

%% ✅ RIGHT - owned by long-lived process
init([]) ->
    Table = ets:new(persistent, [named_table, public, {read_concurrency, true}]),
    {ok, #state{table = Table}}.
```

### 11. A Port's Output on Windows

**Problem:** on Windows, a port opened with `exit_status` reports the exit when the process ends, not
when its output has been read, and drops what was not read yet. Adding `eof` does not help: that `eof`
is sent at the exit too. On Unix both come after the output, so no test there sees the difference (BT-7118).

| You need | Use |
|---------|---------|
| The output only | `open_port/2` with `eof` and without `exit_status`; close the port at `{Port, eof}` |
| The output and the exit status | `beamtalk_exec_port:run/3` |
| The exit status only | `open_port/2` with `exit_status` |

### Summary Checklist

Before generating Erlang code, verify:

- [ ] No `list_to_atom/1` or `binary_to_atom/2` on untrusted input
- [ ] Use `binary()` for strings, not lists
- [ ] Process spawning is bounded (pooling, limits)
- [ ] Recursive functions use `?MODULE:function` for hot code loading
- [ ] Pattern matching doesn't try to evaluate expressions
- [ ] Variables follow single-assignment (use X, X1, X2...)
- [ ] No `binary_to_term/1` on untrusted data
- [ ] Message queue growth is monitored/bounded
- [ ] Large binaries are copied when extracting small parts
- [ ] ETS tables owned by long-lived processes
