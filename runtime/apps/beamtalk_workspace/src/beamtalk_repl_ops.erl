%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_ops).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Term-returning op-layer seam for the curated REPL protocol (ADR 0017
Phase 3).

This module is the single dispatch entry point for protocol ops (the op table
itself is `beamtalk_repl_op_table`) and the **only**
place JSON is produced for the WebSocket transport. It splits the curated op
layer into two halves:

* `dispatch/4` — routes an op to its handler and returns a structured Erlang
  **term** (`op_result()`), never JSON. This is the contract that
  dist-attached clients (Phoenix LiveView, runtime-attached LSP / MCP) consume
  directly over Erlang distribution, where JSON is both overhead and *lossy*
  (a live `{beamtalk_object, Class, Module, Pid}` carries a real remote pid
  that JSON would flatten to a dead display string).
* `dispatch_async/5` — the streaming variant of `dispatch/4` for the
  WebSocket transport (BT-5728): the same capability check, then the op's
  streaming handler, whose result reaches a subscriber as messages. Only
  `eval` streams; `run-entry` and `stdin` are WebSocket-only ops served by
  `beamtalk_ws_handler` itself.
* `request/3` — the entry point for a dist-attached caller: builds the
  request from an op name and a flat params map, then calls `dispatch/4`.
* `render/2` — the one rendering function for such a caller (display text for
  a term, a term list or an error).
* `start_session/2`, `attach_session/2`, `session_bindings/1`, `session_bind/3`,
  `session_alive/1`, `session_count/0` — the one implementation of starting a
  session, attaching an owner to it, reading its live bindings and probing it
  (BT-5202), used by the WebSocket handler and by LiveView. A session is not an
  op: it exists before any op can run in it.
* `encode/2` — encodes an `op_result()` to the protocol JSON binary at the
  **WebSocket transport edge only**. The browser wire format is unchanged.

So the data flow is:

```
                       ┌─ Phoenix / LSP / MCP (dist): consume terms directly
  dispatch/4 ─ term ───┤
                       └─ encode/2 ─ JSON ─ WebSocket (browser)
```

## The cross-surface contract (`op_result()`)

`op_result()` — together with the `#beamtalk_error{}` record (tagged
`beamtalk_error`, so Phoenix can match on the tag without sharing a `.hrl`) —
is the **documented, stable API boundary** across surfaces. It is deliberately
a small tagged union rather than raw internal shapes, so the contract does not
leak compiler/runtime internals.

| Tag | Shape | Produced by |
|-----|-------|-------------|
| result | `{ok, Value, Output, Warnings}` | `eval`, `unload`, tracing read ops, the `beamtalk_repl_ops_tools` ops |
| trace | `{trace, Steps, Output, Warnings}` | `eval` (trace mode) |
| script_exit | `{script_exit, Code, Output, Warnings}` | `eval` (connected `Program exit:`) |
| actors | `{actors, [ActorMeta]}` | `actors` |
| children | `{children, #{<<"children">> => [Row], <<"truncated">> => boolean()}}` | `children` |
| inspect | `{inspect, map() \| binary()}` | `inspect` |
| status | `{status, ok}` | `kill`, `interrupt`, `close`, `shutdown` |
| value | `{value, JsonValue}` | `nav-query`, `nav-symbols`, `export-traces`, `list-tests`, `reload-findings`, `statements`, `input-finished`, `command` |
| loaded | `{loaded, [LoadedClass], Warnings}` | `load-source` |
| load_project | `{load_project, Classes, Errors, Summary, Warnings}` | `load-project` |
| sessions | `{sessions, [SessionMeta]}` (`SessionMeta` = `#{id, connections}`) | `sessions` |
| health | `{health, WorkspaceId, Nonce}` | `health` |
| completions | `{completions, [binary()]}` | `complete`, `erlang-complete` |
| diagnostics | `{diagnostics, [map()]}` | `diagnostics` |
| docs | `{docs, binary()}` | `erlang-help`, `hover` |
| codegen | `{codegen, CoreErlang, Warnings}` | `show-codegen` |
| methods | `{methods, Methods, StateVars}` | `methods` |
| inherited_methods | `{inherited_methods, Methods}` | `inherited-methods` |
| class_list | `{class_list, [ClassInfo]}` | `list-classes` |
| test_results | `{test_results, TestResult}` | `test`, `test-all` |
| describe | `{describe, Ops, Versions}` | `describe` |
| error | `{error, #beamtalk_error{}}` | any op |
| error+io | `{error, #beamtalk_error{}, Output, Warnings}` | `eval`, `show-codegen` |

The keys and value types of the maps inside these terms (`SessionMeta`,
`ActorMeta`, `LoadedClass`, `TestResult` and its `TestEntry` rows) are
tabulated once, in `docs/repl-protocol.md` § "Inner shapes";
`beamtalk_repl_op_term_contract_tests` checks live replies against that table.

`Value` and `inspect` payloads are live terms — over distribution they retain
messageable pids and structure; only `encode/2` flattens them to JSON. The
`value` tag is distinct from `result`: its payload is *already* a wire-shaped
JSON value (a map/list of binaries, integers, booleans, and `null`), so
`encode/2` passes it through with the identity function rather than
`term_to_json/1`.

## Porting status

All curated protocol ops return native `op_result()` term shapes; the
`{json, Binary}` escape tag used during the incremental port has been
removed. Every op flows through the one `dispatch/4` → `encode/2` seam, and
dist-attached clients consume the live terms directly without any JSON step.

## References

* `docs/development/repl-op-term-contract.md` — the contract reference.
* `docs/research/phoenix-topology-spike.md` — "API shape: return terms, encode
  JSON only at the WebSocket edge".
* ADR 0017 Phase 3 (Browser Connectivity).
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

-export([
    dispatch/4,
    dispatch_async/5,
    request/3,
    request/4,
    check_access/2,
    with_grant/2,
    require_save/2,
    parse_grant/1,
    full_grant/0,
    render/2,
    encode/2,
    start_session/2,
    attach_session/2,
    session_bindings/1,
    session_bind/3,
    session_send/3,
    lend/2,
    keep_run/1,
    kept_runs/0,
    forget_runs/0,
    crashes/0,
    running/1,
    running/2,
    session_alive/1,
    session_count/0,
    with_warnings/2,
    missing_parameter/2
]).

-export_type([op_result/0]).

%% White-box tests of the error-text decoration (BT-5801).
-ifdef(TEST).
-export([with_formatted_text/1]).
-endif.

-type protocol_msg() :: beamtalk_repl_protocol:protocol_msg().

-doc """
The cross-surface op result contract. A dispatched op returns one of these
tagged terms; `encode/2` is the only thing that turns them into JSON.
""".
-type op_result() ::
    {ok, Value :: term(), Output :: binary(), Warnings :: [beamtalk_repl_protocol:warning()]}
    | {trace, Steps :: [term()], Output :: binary(), Warnings :: [beamtalk_repl_protocol:warning()]}
    | {script_exit, Code :: non_neg_integer(), Output :: binary(),
        Warnings :: [beamtalk_repl_protocol:warning()]}
    | {actors, [map()]}
    | {children, map()}
    | {inspect, map() | binary()}
    | {status, ok}
    | {value, JsonValue :: term()}
    | {loaded, Classes :: [map()], Warnings :: [beamtalk_repl_protocol:warning()]}
    | {load_project, Classes :: [binary()], Errors :: [map()], Summary :: binary(),
        Warnings :: [beamtalk_repl_protocol:warning()]}
    | {sessions, [map()]}
    | {health, WorkspaceId :: binary(), Nonce :: binary()}
    | {completions, [binary()]}
    | {diagnostics, [map()]}
    | {docs, binary()}
    | {codegen, CoreErlang :: binary(), Warnings :: [beamtalk_repl_protocol:warning()]}
    | {methods, Methods :: [map()], StateVars :: [map()]}
    | {inherited_methods, Methods :: [map()]}
    | {class_list, [map()]}
    | {test_results, map()}
    | {describe, Ops :: map(), Versions :: map()}
    | {error, #beamtalk_error{}}
    | {error, #beamtalk_error{}, Output :: binary(),
        Warnings :: [beamtalk_repl_protocol:warning()]}.

-doc """
Build a protocol request from an op name and a flat params map, then dispatch it.

The single request-building entry point for dist-attached clients (BT-5201):
the client passes the op name, the op's params as a map with binary keys, and
the `SessionPid` `dispatch/4` expects, and gets back the `op_result()` term.
The `protocol_msg()` record, and the `decode/1` + `get_params/1` prelude that
used to build it, stay on the workspace node. It is `dispatch/4` over a
request with no correlation `id` and no `session` field, except that an error
reply also carries its formatted text in `details.formatted` (BT-5801).

`Params` is *flat*, exactly like the WebSocket frame minus its envelope: each
op param is a top-level key (`#{<<"code">> => <<"1 + 1">>}`), never nested
under a `<<"params">>` key. Values are the wire-shaped JSON values a decoded
frame carries (binaries, numbers, booleans, `null`, lists, maps with binary
keys), so a handler cannot tell this entry point from the WebSocket. The
envelope keys `op`, `id` and `session` are not params and are dropped.
""".
-spec request(binary(), map(), pid()) -> op_result().
request(Op, Params, SessionPid) ->
    request(Op, Params, SessionPid, full_grant()).

-doc """
`request/3` for a caller holding only `Grant`, a list of access classes
(`beamtalk_repl_op_table:access_class()`): an op whose class is not in it is
refused by `check_access/2` before it runs (BT-5727). A dist-attached front that
serves several users can pass the signed-in user's grant, so the workspace
enforces the class as well as the front. (LiveView's `BtAttach.Facade` still
checks the role itself, before any dist call, and calls `request/3`.)
""".
-spec request(binary(), map(), pid(), [beamtalk_repl_op_table:access_class()]) -> op_result().
request(Op, Params, SessionPid, Grant) when
    is_binary(Op), is_map(Params), is_pid(SessionPid), is_list(Grant)
->
    %% The error's text included: it shows values, which can run a user class's `printString`.
    with_grant(Grant, fun() ->
        with_formatted_text(
            case check_access(Op, Grant) of
                ok -> request_granted(Op, Params, SessionPid);
                {error, _} = Refusal -> Refusal
            end
        )
    end).

%% Put the fully formatted text of an error reply in its `details`, under
%% `formatted` (BT-5801).
%%
%% `beamtalk_error:format/1` adds text only the workspace can compute: the
%% class-side hint for a `does_not_understand` (it asks the class table) and the
%% `Reason:` line it pretty-prints from `details.signal_reason`. A
%% distribution-attached client renders errors locally, with no remote call on
%% the error path, so the workspace computes the text once, here, when it builds
%% the reply. Every reply of `request/3,4`, `start_session/2` and
%% `session_bindings/1`, `session_bind/3` passes through this. Any other reply is returned as is.
-spec with_formatted_text(Result) -> Result when Result :: term().
with_formatted_text({error, #beamtalk_error{} = Err}) ->
    {error, put_formatted(Err)};
with_formatted_text({error, #beamtalk_error{} = Err, Output, Warnings}) ->
    {error, put_formatted(Err), Output, Warnings};
with_formatted_text(Result) ->
    Result.

-spec put_formatted(#beamtalk_error{}) -> #beamtalk_error{}.
put_formatted(#beamtalk_error{details = Details} = Err) ->
    %% `format/1` failing leaves the text out, so a client falls back to the
    %% record's message and hint rather than showing a term dump.
    try beamtalk_error:format_with_near(Err) of
        {Text, Near} ->
            %% `near`, the names of its "Did you mean", which the IDE makes clickable.
            More =
                case Near of
                    none -> #{formatted => Text};
                    _ -> #{formatted => Text, near => Near}
                end,
            try
                Err#beamtalk_error{details = maps:merge(Details, More)}
            catch
                %% A record built without `details` (an FFI module that leaves
                %% the field unset) still gets its text, never a crash.
                error:{badmap, _} -> Err#beamtalk_error{details = More}
            end
    catch
        _:_ -> Err
    end.

-spec request_granted(binary(), map(), pid()) -> op_result().
request_granted(Op, Params, SessionPid) ->
    case beamtalk_repl_protocol:decode_map(Params#{<<"op">> => Op}) of
        {ok, Msg} ->
            dispatch(Op, beamtalk_repl_protocol:get_params(Msg), Msg, SessionPid);
        {error, _Reason} ->
            %% Unreachable while `op` is always set; keeps the "return, never
            %% raise" contract if decode_map/1 ever validates more.
            unknown_op(Op)
    end.

-doc """
Start a workspace-supervised REPL session (BT-5202).

The one implementation of "start a session", shared by the WebSocket handler
(at auth) and by dist-attached LiveView (at mount). It starts the shell under
`beamtalk_session_sup`, which normalises `kind` in `Meta`. It does not register
the id in `beamtalk_session_table`: that table is what `resume`, `close` with a
`session` field and `Session withId:` resolve ids through, so only a caller that
wants other clients to reach the session by id (the WebSocket handler) inserts
the row. LiveView's sessions stay private to their front. Attaching an owner is
the separate `attach_session/2`.

Returns `{ok, SessionPid}` or `{error, #beamtalk_error{}}`.
""".
-spec start_session(binary(), map()) -> {ok, pid()} | {error, #beamtalk_error{}}.
start_session(SessionId, Meta) when is_binary(SessionId), is_map(Meta) ->
    case beamtalk_session_sup:start_session(SessionId, Meta) of
        {ok, SessionPid} ->
            {ok, SessionPid};
        {error, Reason} ->
            with_formatted_text({error, beamtalk_repl_errors:ensure_structured_error(Reason)})
    end.

-doc """
Make `OwnerPid` an owner (client) of the session (BT-5202).

The one implementation of "attach", shared by the WebSocket handler (create and
resume) and LiveView. The shell monitors the owner: while one is attached the
session never idles out; when the last goes away it counts as detached and the
workspace's idle reaping covers it (BT-5012). Returns the shell's reply
unchanged: `ok`; `gone` (the shell stopped, e.g. its idle period ran out, before
it handled the attach); or `timeout` (a busy shell did not answer within 5 s; it
is alive, so the caller must not discard the session).
""".
-spec attach_session(pid(), pid()) -> ok | gone | timeout.
attach_session(SessionPid, OwnerPid) when is_pid(SessionPid), is_pid(OwnerPid) ->
    beamtalk_repl_shell:attach(SessionPid, OwnerPid).

-doc """
The session's live bindings, as terms (BT-5202).

A term-only session API, deliberately not a wire op: BT-2369 removed the
`bindings` protocol op, and the other surfaces read bindings through `eval`
(`Session current bindings`). A dist-attached client that needs the values as
live terms (a bound actor is a real `{beamtalk_object, ...}` handle the
Inspector follows) asks here. Returns `{ok, #{atom() => term()}}` or
`{error, #beamtalk_error{}}` (`session_not_found` if the shell is gone,
`session_busy` if it did not answer in 5 s, `session_unavailable` otherwise).
""".
-spec session_bindings(pid()) -> {ok, map()} | {error, #beamtalk_error{}}.
session_bindings(SessionPid) when is_pid(SessionPid) ->
    with_formatted_text(
        ask_session(fun() ->
            {ok, #{} = Bindings} = beamtalk_repl_shell:get_bindings(SessionPid),
            {ok, Bindings}
        end)
    ).

-doc """
Give a live term a name in a session, as `name := value` does there. The value is
already known, so nothing is evaluated: the Inspector keeps an answer under a name
without sending the message again, and names an actor that has none.

Term-only, like `session_bindings/1`, and with the same errors; also `session_busy`
while the session evaluates something, and `type_error` for text that is no name.
""".
-spec session_bind(pid(), binary(), term()) -> ok | {error, #beamtalk_error{}}.
session_bind(SessionPid, Name, Value) when is_pid(SessionPid), is_binary(Name) ->
    with_formatted_text(
        case is_variable_name(Name) of
            true ->
                ask_session(fun() ->
                    case beamtalk_repl_shell:bind(SessionPid, binary_to_atom(Name), Value) of
                        ok -> ok;
                        {error, busy} -> {error, session_busy_error()}
                    end
                end);
            false ->
                {error,
                    beamtalk_repl_errors:make(
                        type_error,
                        'REPL',
                        <<"Not a name: ", Name/binary>>,
                        <<"A name starts with a lowercase letter; letters, digits and _ follow.">>
                    )}
        end
    ).

-doc """
Send a message to a live term in a session, as `eval` does with a name of the term in
front: for the Inspector, whose page shows an object that may have no name. None is made.
`Message` is the text of the message, `at: 1 put: x`, in which the session's names mean
what they always do. The result is that of `eval`.

Term-only, like `session_bind/3`. Refused where `eval` is.
""".
-spec session_send(pid(), term(), binary()) -> op_result().
session_send(SessionPid, Receiver, Message) when is_pid(SessionPid), is_binary(Message) ->
    with_formatted_text(
        case beamtalk_capability:check(<<"eval">>) of
            ok -> beamtalk_repl_ops_eval:send(SessionPid, Receiver, Message);
            {error, Err} -> {error, Err}
        end
    ).

-doc """
Lend live terms to the IDE's agent, each under a name that the IDE made, for as long as
the process `Owner` lives (ADR 0169, BT-7371): `beamtalk_workspace_lent_names`.

Term-only, like `session_bind/3`: the terms are those that the IDE's Inspector holds.
""".
-spec lend(pid(), [{binary(), term()}]) -> ok | {error, #beamtalk_error{}}.
lend(Owner, Lent) when is_pid(Owner), is_list(Lent) ->
    with_formatted_text(beamtalk_workspace_lent_names:lend(Owner, Lent)).

-doc """
Keep a run of the IDE, which the IDE has encrypted, as the latest one (BT-7376):
`beamtalk_workspace_kept_runs`.

Not on the wire on purpose, like `kept_runs/0` and `forget_runs/0`: what the person ran
is for the IDE only, so no other client gets an operation that leads there.
""".
-spec keep_run(binary()) -> ok | {error, #beamtalk_error{}}.
keep_run(Sealed) when is_binary(Sealed) ->
    with_formatted_text(beamtalk_workspace_kept_runs:keep(Sealed)).

-doc "The encrypted runs that are kept, the oldest first.".
-spec kept_runs() -> {ok, [binary()]} | {error, #beamtalk_error{}}.
kept_runs() ->
    with_formatted_text(beamtalk_workspace_kept_runs:kept()).

-doc "Forget the runs that are kept.".
-spec forget_runs() -> ok | {error, #beamtalk_error{}}.
forget_runs() ->
    with_formatted_text(beamtalk_workspace_kept_runs:forget()).

-doc """
The actors that crashed last (BT-7386): `beamtalk_workspace_crashes`.

Term-only, for the IDE's Inspector: not an operation of the REPL's protocol, so that
`beamtalk-mcp` gets no more than before.
""".
-spec crashes() -> beamtalk_workspace_crashes:crashes() | {error, unavailable}.
crashes() ->
    beamtalk_workspace_crashes:list().

-doc """
What runs, for the list and the overview of the IDE's Inspector (BT-7572):
`beamtalk_workspace_running`.

Term-only, as `crashes/0`: `actors` and `process-tree` are the operations for other clients.
The scope `system` shows the whole node, which is for owners, as `process-tree-system` is.
""".
-spec running(default | system) -> beamtalk_workspace_running:running().
running(Scope) ->
    beamtalk_workspace_running:read(Scope).

-doc "`running/1` for one who has read before and hands back the `seen` of that answer.".
-spec running(default | system, beamtalk_workspace_running:seen() | none) ->
    beamtalk_workspace_running:running().
running(Scope, Seen) ->
    beamtalk_workspace_running:read(Scope, Seen).

-spec is_variable_name(binary()) -> boolean().
is_variable_name(Name) ->
    byte_size(Name) =< 255 andalso
        not lists:member(Name, [<<"self">>, <<"super">>, <<"nil">>, <<"true">>, <<"false">>]) andalso
        re:run(Name, <<"\\A[a-z][A-Za-z0-9_]*\\z">>, [{capture, none}]) =:= match.

-spec session_busy_error() -> #beamtalk_error{}.
session_busy_error() ->
    beamtalk_repl_errors:make(
        session_busy,
        'REPL',
        <<"Session did not answer">>,
        <<"The session is busy; try again.">>
    ).

%% `Ask`, with an exit of its call to the session's shell as an error.
-spec ask_session(fun(() -> Reply)) -> Reply | {error, #beamtalk_error{}}.
ask_session(Ask) ->
    try
        Ask()
    catch
        exit:{timeout, _} ->
            {error, session_busy_error()};
        exit:{Reason, _} when Reason =:= noproc; Reason =:= normal; Reason =:= shutdown ->
            {error,
                beamtalk_repl_errors:make(
                    session_not_found,
                    'REPL',
                    <<"Session not found">>,
                    <<"The session has ended; start a new one.">>
                )};
        exit:Reason ->
            ?LOG_WARNING("Asking a session failed", #{
                reason => Reason, domain => [beamtalk, runtime]
            }),
            {error,
                beamtalk_repl_errors:make(
                    session_unavailable,
                    'REPL',
                    <<"Session unavailable">>,
                    <<"The session could not be asked; try again.">>
                )}
    end.

-doc """
Whether `SessionPid` is a live session of this workspace (BT-5202).

One local check on the supervisor's child list plus `is_process_alive/1`, so it
does not depend on any other session answering (unlike the `sessions` op, which
asks every shell for its id). The resume path uses it to decide between
re-binding a tab to its session and starting a fresh one.
""".
-spec session_alive(pid()) -> boolean().
session_alive(SessionPid) when is_pid(SessionPid) ->
    case whereis(beamtalk_session_sup) of
        undefined ->
            false;
        _Sup ->
            is_process_alive(SessionPid) andalso
                lists:any(
                    fun({_Id, Pid, _Type, _Modules}) -> Pid =:= SessionPid end,
                    supervisor:which_children(beamtalk_session_sup)
                )
    end.

-doc """
The number of live sessions under the session supervisor (BT-5202).

Counts the supervisor's active children, so an unresponsive shell is still
counted (the `sessions` op omits one that misses its 1 s window). Used by the
LiveView teardown tests to assert that no session is orphaned.
""".
-spec session_count() -> non_neg_integer().
session_count() ->
    case whereis(beamtalk_session_sup) of
        undefined -> 0;
        _Sup -> proplists:get_value(active, supervisor:count_children(beamtalk_session_sup), 0)
    end.

-doc """
The one rendering function for dist-attached clients (BT-5201).

A dist-attached client keeps live terms and renders them for display on its
own side; where it wants the workspace's own text it asks here, so the text is
byte-identical to what the WebSocket surfaces show.

* `render(value, Term)` — the display value for one term (the JSON-ready value
  the WebSocket sends: `term_to_json/1`).
* `render(values, Terms)` — `render(value, T)` for each term, in order, in one
  round-trip.
* `render(classes, Terms)` — the name of the class of each term, in order.
* `render(error, Reason)` — `{Structured, Message}`: the `#beamtalk_error{}` for
  any error reason (`beamtalk_repl_errors:ensure_structured_error/1`; a
  structured reason passes through) and the user-facing message text
  (`beamtalk_repl_json:format_error_message/1`).

Rendering never feeds back into `dispatch/4`: it is display only.
""".
-spec render
    (value, term()) -> term();
    (values, [term()]) -> [term()];
    (classes, [term()]) -> [binary()];
    (error, term()) -> {#beamtalk_error{}, binary()}.
render(value, Term) ->
    beamtalk_repl_json:term_to_json(Term);
render(values, Terms) when is_list(Terms) ->
    [beamtalk_repl_json:term_to_json(T) || T <- Terms];
render(classes, Terms) when is_list(Terms) ->
    [atom_to_binary(beamtalk_primitive:class_of(T)) || T <- Terms];
render(error, Reason) ->
    {
        beamtalk_repl_errors:ensure_structured_error(Reason),
        beamtalk_repl_json:format_error_message(Reason)
    }.

%%% Dispatch — op name → term result

-doc """
Route a protocol op to its handler, returning a structured `op_result()` term.

This is the term-returning entry point for dist-attached clients. It mirrors
the op routing previously inlined in `beamtalk_repl_server:handle_op/4`. Every
op returns a native `op_result()` term shape — handlers never raise a
user-facing error, they return `{error, #beamtalk_error{}}`.

Every op is first checked against the node's capabilities
(`beamtalk_capability:check/1`, ADR 0125 §1.5): on a release node, an op that
compiles source is refused with `release_mode_no_compiler` and one that
mutates the workspace with `release_mode_no_workspace`, before its handler
runs.

Then the op's required params are checked, once, against the op table
(`beamtalk_repl_op_table:required/1`): the first one whose key is absent (a
key that is present, even with a `null` value, is not missing) is refused with
`missing_parameter`, naming the op and the parameter in `details` (`op`,
`parameter`) as well as in the message (BT-6243). A handler never checks for
presence; it still checks the type and value of what is there.
""".
-spec dispatch(binary(), map(), protocol_msg(), pid()) -> op_result().
dispatch(Op, Params, Msg, SessionPid) ->
    case beamtalk_capability:check(Op) of
        ok -> route(Op, Params, Msg, SessionPid);
        {error, Err} -> {error, Err}
    end.

-doc """
Start a streaming op: the same capability check as `dispatch/4`, then the op's
streaming handler, which sends `Subscriber` the streamed output and one
terminal message (see `beamtalk_repl_ops_eval:handle_async/5`). Returns `ok`
once the op has started, or `{error, #beamtalk_error{}}` — in which case
nothing is sent to `Subscriber`. The op table names the handler; an op whose
handler exports no `handle_async/5` is refused as unknown.
""".
-spec dispatch_async(binary(), map(), protocol_msg(), pid(), pid()) ->
    ok | {error, #beamtalk_error{}}.
dispatch_async(Op, Params, Msg, SessionPid, Subscriber) ->
    case beamtalk_capability:check(Op) of
        ok -> route_async(Op, Params, Msg, SessionPid, Subscriber);
        {error, Err} -> {error, Err}
    end.

-spec route_async(binary(), map(), protocol_msg(), pid(), pid()) ->
    ok | {error, #beamtalk_error{}}.
route_async(Op, Params, Msg, SessionPid, Subscriber) ->
    %% The op table names the handler, as for `route/4`; an op streams when its
    %% handler exports `handle_async/5`.
    case beamtalk_repl_op_table:handler(Op) of
        {ok, Handler} ->
            %% `function_exported/3` is false for a module not yet loaded.
            _ = code:ensure_loaded(Handler),
            case erlang:function_exported(Handler, handle_async, 5) of
                true ->
                    case checked_params(Op, Handler, Params) of
                        {ok, Checked} ->
                            Handler:handle_async(Op, Checked, Msg, SessionPid, Subscriber);
                        {error, _} = Err ->
                            Err
                    end;
                false ->
                    unknown_op(Op)
            end;
        error ->
            unknown_op(Op)
    end.

-doc """
Route `Op` to the module the op table (`beamtalk_repl_op_table`) names for it.
Ops served by the WebSocket transport itself (`beamtalk_ws_handler`) are not
routed here and, like any op the table does not name, are refused as unknown.
""".
-spec route(binary(), map(), protocol_msg(), pid()) -> op_result().
route(Op, Params, Msg, SessionPid) ->
    case beamtalk_repl_op_table:handler(Op) of
        {ok, beamtalk_ws_handler} ->
            unknown_op(Op);
        {ok, Handler} ->
            case checked_params(Op, Handler, Params) of
                {ok, Checked} -> Handler:handle_term(Op, Checked, Msg, SessionPid);
                {error, _} = Err -> Err
            end;
        error ->
            unknown_op(Op)
    end.

-spec checked_params(binary(), module(), map()) -> {ok, map()} | {error, #beamtalk_error{}}.
checked_params(Op, Handler, Params) ->
    case check_required(Op, Params) of
        ok -> unqualify_class(Op, Handler, Params);
        {error, _} = Err -> Err
    end.

%% Every op that takes a class takes `json@Parser` too (BT-7398). The package is checked here,
%% once, and the handler gets the name of the class.
-spec unqualify_class(binary(), module(), map()) -> {ok, map()} | {error, #beamtalk_error{}}.
unqualify_class(<<"help">>, _Handler, Params) ->
    %% `help` also answers for a type alias, which is no class, and reads the package itself.
    {ok, Params};
unqualify_class(Op, Handler, Params) ->
    Key = class_param(Op),
    case Params of
        #{Key := Text} when is_binary(Text) ->
            case beamtalk_class_lookup:is_qualified(Text) of
                true ->
                    case beamtalk_runtime_api:find_class(Text) of
                        {ok, Name} ->
                            {ok, Params#{Key := atom_to_binary(Name)}};
                        _ ->
                            Error = beamtalk_repl_errors:class_not_found(
                                Text, class_context(Handler)
                            ),
                            {error, hint_for_gone_class(Op, Text, Error)}
                    end;
                false ->
                    {ok, Params}
            end;
        _ ->
            {ok, Params}
    end.

%% A class that was removed or renamed can still have changes to flush. Nothing tells its package
%% then, so only the bare name can ask for them.
-spec hint_for_gone_class(binary(), binary(), #beamtalk_error{}) -> #beamtalk_error{}.
hint_for_gone_class(<<"flush">>, Text, Error) ->
    [_Package, Name] = binary:split(Text, <<"@">>),
    case
        beamtalk_runtime_api:find_class(Name) =:= not_found andalso
            beamtalk_workspace_changelog_views:class_or_entries_exist(Name)
    of
        true ->
            Hint = beamtalk_error:format_text(
                "The class is gone, but has changes to flush: ask for ~ts, without the package",
                [Name]
            ),
            beamtalk_error:with_hint(Error, Hint);
        false ->
            Error
    end;
hint_for_gone_class(_Op, _Text, Error) ->
    Error.

%% `unload` takes its class as `module`.
-spec class_param(binary()) -> binary().
class_param(<<"unload">>) -> <<"module">>;
class_param(_Op) -> <<"class">>.

-spec class_context(module()) -> repl | tracing.
class_context(beamtalk_repl_ops_perf) -> tracing;
class_context(_Handler) -> repl.

%% The one required-param check (BT-6243): each op's required params are the
%% table's `params`. A param is missing when its key is absent; a value that is
%% empty, `null` or of the wrong type is present, and the handler judges it.
-spec check_required(binary(), map()) -> ok | {error, #beamtalk_error{}}.
check_required(Op, Params) ->
    {ok, Required} = beamtalk_repl_op_table:required(Op),
    case beamtalk_repl_params:absent(Params, Required) of
        [] -> ok;
        [Key | _] -> {error, missing_parameter(Op, Key)}
    end.

-doc """
The one `missing_parameter` error (BT-6243): op `Op` was sent without its
required param `Key`. Both are in `details` (`op`, `parameter`), so a client
reads them as fields; the message and hint name them for a person.
""".
-spec missing_parameter(binary(), binary()) -> #beamtalk_error{}.
missing_parameter(Op, Key) ->
    Err = beamtalk_repl_errors:make(
        missing_parameter,
        'REPL',
        iolist_to_binary([Op, <<" requires parameter `">>, Key, <<"`">>]),
        iolist_to_binary([<<"Pass `">>, Key, <<"` in the ">>, Op, <<" request.">>])
    ),
    beamtalk_error:with_details(Err, #{op => Op, parameter => Key}).

-doc """
Every access class: what a WebSocket client holding the workspace cookie gets
unless its `auth` message asks for less, and what `request/3` assumes.
""".
-spec full_grant() -> [beamtalk_repl_op_table:access_class()].
full_grant() ->
    [read, change, save, admin].

-doc """
The one access check (ADR 0091 Decisions 3 and 4, BT-5727): `ok` when the
caller's `Grant` holds `Op`'s access class (`beamtalk_repl_op_table:access/1`),
else a structured `permission_denied` error. An op the table does not name is
refused as unknown, never read as permitted. Every transport calls it before an
op runs: the WebSocket handler per connection, `request/4` per call.
""".
-spec check_access(term(), [beamtalk_repl_op_table:access_class()]) ->
    ok | {error, #beamtalk_error{}}.
check_access(Op, _Grant) when not is_binary(Op) ->
    unknown_op(Op);
check_access(Op, Grant) ->
    case beamtalk_repl_op_table:access(Op) of
        {ok, Class} ->
            case lists:member(Class, Grant) of
                true ->
                    ok;
                false ->
                    {error, no_access_error('REPL', [<<"Operation ">>, Op], Class)}
            end;
        error ->
            unknown_op(Op)
    end.

-spec no_access_error(atom(), iodata(), beamtalk_repl_op_table:access_class()) ->
    #beamtalk_error{}.
no_access_error(ErrorClass, What, Access) ->
    beamtalk_error:with_hint(
        beamtalk_error:with_message(
            beamtalk_error:new(permission_denied, ErrorClass),
            iolist_to_binary([
                What,
                <<" needs ">>,
                atom_to_binary(Access),
                <<" access, which this connection does not hold">>
            ])
        ),
        <<"Reconnect with an access grant that includes it.">>
    ).

-doc """
Run a request that `check_access/2` let through. When its connection holds no `save`, the
request and all it starts are marked (`beamtalk_refactor_support:without_save/1`): the edits it
makes hold autoflush back, and `require_save/2` refuses it (ADR 0169 Decision 4).
""".
-spec with_grant([beamtalk_repl_op_table:access_class()], fun(() -> T)) -> T.
with_grant(Grant, Fun) ->
    case lists:member(save, Grant) of
        true -> Fun();
        false -> beamtalk_refactor_support:without_save(Fun)
    end.

-doc """
Raise `permission_denied` when evaluated code asks for `Selector` (shown as `What`), which
writes files, on a connection without `save` access. It keeps an agent from saving by mistake.
It is no wall: evaluated code can still write a file itself.
""".
-spec require_save(atom(), binary()) -> ok.
require_save(Selector, What) ->
    case beamtalk_refactor_support:may_save() of
        true ->
            ok;
        false ->
            Error = no_access_error('Workspace', What, save),
            beamtalk_error:raise(Error#beamtalk_error{selector = Selector})
    end.

-doc """
Read a client's requested grant: absent (`undefined`) is `full_grant/0`; a
non-empty list of class names (`<<"read">>`, `<<"change">>`, `<<"save">>`,
`<<"admin">>`) is that set. `<<"execute">>`, one class until ADR 0169, stays valid
and is `change` and `save`. Anything else is `error`, so a malformed request is refused rather
than widened.
""".
-spec parse_grant(term()) -> {ok, [beamtalk_repl_op_table:access_class()]} | error.
parse_grant(undefined) ->
    {ok, full_grant()};
parse_grant(Names) when is_list(Names), Names =/= [] ->
    Classes = lists:flatmap(fun grant_classes/1, Names),
    case lists:member(error, Classes) of
        true -> error;
        false -> {ok, lists:usort(Classes)}
    end;
parse_grant(_Other) ->
    error.

-spec grant_classes(term()) -> [beamtalk_repl_op_table:access_class() | error].
grant_classes(<<"read">>) -> [read];
grant_classes(<<"change">>) -> [change];
grant_classes(<<"save">>) -> [save];
grant_classes(<<"execute">>) -> [change, save];
grant_classes(<<"admin">>) -> [admin];
grant_classes(_) -> [error].

%% A decoded frame's `op` can be any JSON value, so a non-String op is named
%% with `~p` rather than crashing the caller. A client of a newer build may ask
%% for an op that this one does not have (BT-7416), so the message says which
%% build this is.
-spec unknown_op(term()) -> op_result().
unknown_op(Op) ->
    Err0 = beamtalk_error:new(unknown_op, 'REPL'),
    Name =
        case is_binary(Op) of
            true -> Op;
            false -> unicode:characters_to_binary(io_lib:format("~p", [Op]))
        end,
    Err1 = beamtalk_error:with_message(
        Err0,
        iolist_to_binary([
            <<"Unknown operation: ">>,
            Name,
            <<". This workspace runs Beamtalk ">>,
            beamtalk_version:app_vsn(beamtalk_workspace),
            <<", which doesn't have it.">>
        ])
    ),
    {error, Err1}.

%%% Encode — term result → protocol JSON (WebSocket transport edge only)

%% The op_result tags whose reply is one `key => Value` plus `status: done`.
-define(KEYED_TAGS, #{
    docs => <<"docs">>,
    completions => <<"completions">>,
    class_list => <<"class_list">>,
    inherited_methods => <<"methods">>
}).
-doc """
Encode an `op_result()` term to the protocol JSON binary. This is the only
place JSON is produced for the curated op layer; dist-attached clients never
call it.
""".
-spec encode(op_result(), protocol_msg()) -> binary().
encode({ok, Value, Output, Warnings}, Msg) ->
    {Json, PrintWarnings} = beamtalk_repl_json:term_to_json_with_warnings(Value),
    beamtalk_repl_protocol:encode_result(
        Value,
        Msg,
        fun(_) -> Json end,
        Output,
        Warnings ++ PrintWarnings,
        fun beamtalk_repl_json:value_type/1
    );
encode({trace, Steps, Output, Warnings}, Msg) ->
    beamtalk_repl_protocol:encode_trace_result(
        Steps, Msg, fun beamtalk_repl_json:term_to_json/1, Output, Warnings
    );
encode({script_exit, Code, Output, Warnings}, Msg) ->
    %% connected-session `Program exit: Code`. Carries the POSIX exit
    %% status in a dedicated `exit_code` field; the session shell has already
    %% terminated by the time this reply is encoded.
    beamtalk_repl_protocol:encode_script_exit(Code, Msg, Output, Warnings);
encode({actors, Actors}, Msg) ->
    beamtalk_repl_protocol:encode_actors(Actors, Msg);
encode({children, Result}, Msg) ->
    %% Rows hold live `{beamtalk_supervisor | beamtalk_object, ...}` handles for
    %% a distribution client; JSON cannot carry them, so each becomes its stable
    %% id here, at the one seam every WebSocket reply passes through (BT-5205).
    encode({value, beamtalk_repl_ops_process:wire_children(Result)}, Msg);
encode({inspect, Map}, Msg) when is_map(Map) ->
    beamtalk_repl_protocol:encode_inspect(Map, Msg, fun beamtalk_repl_json:term_to_json/1);
encode({inspect, Bin}, Msg) when is_binary(Bin) ->
    beamtalk_repl_protocol:encode_keyed(Msg, #{<<"state">> => Bin}, []);
encode({status, ok}, Msg) ->
    beamtalk_repl_protocol:encode_status(ok, Msg, fun erlang:atom_to_binary/1);
encode({value, JsonValue}, Msg) ->
    %% Already-wire-shaped value (maps/lists/binaries/integers/booleans/null) —
    %% encode with identity so term_to_json does not stringify it.
    beamtalk_repl_protocol:encode_result(JsonValue, Msg, fun(V) -> V end);
encode({loaded, Classes, Warnings}, Msg) ->
    beamtalk_repl_protocol:encode_loaded(Classes, Msg, Warnings);
encode({load_project, Classes, Errors, Summary, Warnings}, Msg) ->
    beamtalk_repl_protocol:encode_keyed(
        Msg,
        #{<<"classes">> => Classes, <<"errors">> => Errors, <<"summary">> => Summary},
        Warnings
    );
encode({sessions, Sessions}, Msg) ->
    beamtalk_repl_protocol:encode_sessions(Sessions, Msg);
encode({health, WorkspaceId, Nonce}, Msg) ->
    beamtalk_repl_protocol:encode_keyed(
        Msg, #{<<"workspace_id">> => WorkspaceId, <<"nonce">> => Nonce}, []
    );
encode({diagnostics, Diagnostics}, Msg) ->
    beamtalk_repl_protocol:encode_diagnostics(Diagnostics, Msg);
encode({codegen, CoreErlang, Warnings}, Msg) ->
    beamtalk_repl_protocol:encode_keyed(Msg, #{<<"core_erlang">> => CoreErlang}, Warnings);
encode({methods, Methods, StateVars}, Msg) ->
    beamtalk_repl_protocol:encode_keyed(
        Msg, #{<<"methods">> => Methods, <<"state_vars">> => StateVars}, []
    );
encode({Tag, Value}, Msg) when is_map_key(Tag, ?KEYED_TAGS) ->
    beamtalk_repl_protocol:encode_keyed(Msg, #{map_get(Tag, ?KEYED_TAGS) => Value}, []);
encode({test_results, TestResult}, Msg) ->
    beamtalk_repl_protocol:encode_test_results(TestResult, Msg);
encode({describe, Ops, Versions}, Msg) ->
    beamtalk_repl_protocol:encode_keyed(
        Msg,
        #{
            <<"ops">> => Ops,
            <<"versions">> => Versions,
            %% BT-5933 (W8): what this server offers an `auth` message to opt in to.
            <<"capabilities">> => #{<<"request_jobs">> => true}
        },
        []
    );
encode({error, Err}, Msg) ->
    beamtalk_repl_json:encode_error(Err, Msg);
encode({error, Err, Output, Warnings}, Msg) ->
    beamtalk_repl_json:encode_error(Err, Msg, Output, Warnings).

-doc """
A `{value, Map}` op's map with its `warnings` texts, when there are any: the
ChangeLog warnings of an edit op, or a load's warnings such as a protocol
recheck that kept classes on the old provisions (BT-5776).
""".
-spec with_warnings(map(), [binary()]) -> map().
with_warnings(Value, []) -> Value;
with_warnings(Value, Warnings) -> Value#{<<"warnings">> => Warnings}.
