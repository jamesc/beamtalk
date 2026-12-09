%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_shell).
-behaviour(gen_server).

%%% **DDD Context:** REPL Session Context

-moduledoc """
REPL session shell for workspace

Maintains per-session state including:
- Variable bindings (counter := Counter spawn)
- Session ID
- Evaluation state and counter

Each REPL connection gets its own session process, allowing
multiple users to work in the same workspace with independent
bindings while sharing access to actors and loaded modules.
""".

-include_lib("kernel/include/logger.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%% Public API
-export([
    start_link/1,
    start_link/2,
    stop/1,
    eval/2,
    eval_async/4,
    dispatch_async/5,
    dispatch_async/6,
    eval_trace/2,
    interrupt/1,
    interrupt/2,
    interrupted_error/1,
    get_bindings/1,
    get_alias_table/1,
    get_session_id/1,
    get_session_id/2,
    get_session_meta/1,
    get_session_meta/2,
    attach/2,
    join/2,
    leave/2,
    connections/1,
    connections/2,
    lifecycle_state/1,
    lifecycle_state/2,
    session_idle_seconds/0,
    eval_max_heap_mb/0,
    eval_max_output_mb/0,
    enqueue_mutation/2,
    load_file/2,
    load_file/3,
    load_source/2,
    remove_from_tracker/2,
    get_module_tracker/1,
    show_codegen/2
]).

%% gen_server callbacks
-export([
    init/1,
    handle_call/3,
    handle_cast/2,
    handle_info/2,
    terminate/2,
    code_change/3
]).
-ifdef(TEST).
-export([
    clear_bindings/1,
    unload_module/2,
    spawn_eval_worker/1,
    worker_down_error/2
]).
-endif.

%% Default time a detached session stays resumable (4 hours, the workspace idle timeout).
-define(DEFAULT_SESSION_IDLE_SECONDS, 14400).
%% BT-5418: per-evaluation limits, in MB (0 = unlimited).
-define(DEFAULT_EVAL_MAX_HEAP_MB, 512).
-define(DEFAULT_EVAL_MAX_OUTPUT_MB, 16).
%% The last worker `spawn_eval_worker/1` started, and its heap limit.
-define(LIMITED_WORKER_KEY, '$beamtalk_limited_eval_worker').
%% Process-dictionary key for client-attachment bookkeeping. Kept out of the gen_server
%% state tuple (every clause matches `{SessionId, State, Worker}`) and out of
%% `beamtalk_repl_state` (an eval worker's returned snapshot overwrites it).
-define(LIFECYCLE_KEY, beamtalk_session_lifecycle).
%% How often a detached session with a running eval re-checks whether it may stop.
-define(BUSY_RECHECK_MS, 5000).
%% BT-5768: evals from joined shells waiting for the running one, in arrival order.
-define(QUEUE_KEY, beamtalk_session_eval_queue).
%% BT-5768: the protocol message id of the streaming eval now running (so an
%% `interrupt` can name it), or `undefined` for one that carries none.
-define(RUNNING_ID_KEY, beamtalk_session_running_eval_id).

%%% Public API

-doc "Start a REPL shell session (origin metadata defaults to `kind => unknown`).".
-spec start_link(binary()) -> {ok, pid()} | {error, term()}.
start_link(SessionId) ->
    start_link(SessionId, #{}).

-doc """
Start a REPL shell session carrying session origin/debug metadata.

`Meta` is the map recorded in the REPL state's `client_meta` (always normalised
to include a `kind` key) and surfaced by `Workspace sessions` / `Session info`.
""".
-spec start_link(binary(), map()) -> {ok, pid()} | {error, term()}.
start_link(SessionId, Meta) when is_map(Meta) ->
    gen_server:start_link(?MODULE, {SessionId, Meta}, []).

-doc "Stop a REPL shell session.".
-spec stop(pid()) -> ok.
stop(SessionPid) ->
    gen_server:stop(SessionPid, normal, 5000).

-doc """
Evaluate an expression in this session.

The `{script_exit, Code, Output, Warnings}` reply signals a
connected-session `Program exit: Code`: the shell sends it, then terminates this
session (the caller surfaces the status to the connecting client). The shared
node is unaffected.
""".
-spec eval(pid(), string()) ->
    {ok, term(), binary(), [binary()]}
    | {error, term(), binary(), [binary()]}
    | {script_exit, non_neg_integer(), binary(), [binary()]}.
eval(SessionPid, Expression) ->
    gen_server:call(SessionPid, {eval, Expression}, 30000).

-doc """
Evaluate an expression in trace mode.
Returns `{ok, Steps, Output, Warnings}' or `{error, Reason, Output, Warnings}'.
""".
-spec eval_trace(pid(), string()) ->
    {ok, [{binary(), term()}], binary(), [binary()]}
    | {error, term(), binary(), [binary()]}
    | {script_exit, non_neg_integer(), binary(), [binary()]}.
eval_trace(SessionPid, Expression) ->
    gen_server:call(SessionPid, {eval_trace, Expression}, 30000).

-doc """
Evaluate an expression with streaming subscriber.

Subscriber receives `{eval_out, Chunk}` messages during eval, then one terminal
message: `{eval_done, Value, Output, Warnings}`, `{eval_error, Reason, Output,
Warnings}`, or — when the expression called `Program exit:` in this connected
session — `{eval_script_exit, Code, Output, Warnings}`, after which the
session shell stops.

`#{trace => true}` evaluates in trace mode (the streaming counterpart of
`eval_trace/2`): the successful terminal is then
`{eval_trace_done, Steps, Output, Warnings}` instead of `{eval_done, …}`; the
error and `Program exit:` terminals are unchanged.

`msg_id` (BT-5768) is the protocol message id of the request; an `interrupt`
names it (`interrupt/2`) to cancel this eval and no other shell's.
""".
-spec eval_async(pid(), string(), pid(), #{
    trace => boolean(), msg_id => binary() | number() | undefined
}) ->
    ok.
eval_async(SessionPid, Expression, Subscriber, Opts) ->
    gen_server:cast(SessionPid, {eval_async, Expression, Subscriber, Opts}).

-doc """
Dispatch a class entry method with streaming output (ADR 0099 §3).

The connected-mode `beamtalk run ClassName selector [args] --connect` path: rather
than compiling an expression, run `ClassName selector` against the live image with
`Argv` (the program arguments as a `List(String)`) on a session eval worker.
`SelectorBin` keeps its trailing `:` for the arity-1 keyword (`main:`) form.

Streaming and termination mirror `eval_async/4` exactly — the `Subscriber`
receives `{eval_out, Chunk}` chunks, then one terminal `{eval_done, …}`,
`{eval_error, …}`, or `{eval_script_exit, Code, …}` message — so a connected
`Program exit: N` ends this session while the shared node stays up, and the
connecting client adopts `N` as its process exit status.
""".
-spec dispatch_async(pid(), binary(), binary(), [binary()], pid()) -> ok.
dispatch_async(SessionPid, ClassNameBin, SelectorBin, Argv, Subscriber) ->
    dispatch_async(SessionPid, ClassNameBin, SelectorBin, Argv, Subscriber, undefined).

-doc """
As `dispatch_async/5`, recording `MsgId`, the request's protocol message id, so an
`interrupt` naming it (`interrupt/2`) can cancel this entry run on a joined
session, like a streaming eval (BT-5768).
""".
-spec dispatch_async(
    pid(), binary(), binary(), [binary()], pid(), binary() | number() | undefined
) -> ok.
dispatch_async(SessionPid, ClassNameBin, SelectorBin, Argv, Subscriber, MsgId) ->
    gen_server:cast(
        SessionPid, {dispatch_async, ClassNameBin, SelectorBin, Argv, Subscriber, MsgId}
    ).

-doc """
Compile expression and return Core Erlang source.
Does NOT evaluate the code.
""".
-spec show_codegen(pid(), string()) -> {ok, binary(), [binary()]} | {error, term(), [binary()]}.
show_codegen(SessionPid, Expression) ->
    gen_server:call(SessionPid, {show_codegen, Expression}, 30000).

-doc """
Interrupt a running evaluation in this session.
If no evaluation is in progress, returns ok immediately.
""".
-spec interrupt(pid()) -> ok.
interrupt(SessionPid) ->
    gen_server:call(SessionPid, interrupt, 5000).

-doc """
Interrupt the streaming eval whose protocol message id is `TargetId` (BT-5768).

On a session other shells have joined, an interrupt names the eval it is for, so
one shell's cancel never reaches another shell's eval: if `TargetId` is the
running eval it is killed; if it is still queued it is dropped and answered
`interrupted`; if it already finished nothing happens. `undefined`, or a session
nobody joined (one shell, one eval at a time), interrupts whatever is running,
as `interrupt/1` does. On a joined session an untargeted interrupt is refused
with `{error, target_required}` while several shells are connected and the running
eval is one a shell can name: it could only cancel some shell's eval, and cannot
know whose. With one connection left, or for a synchronous eval (no recorded id),
it interrupts the running eval as before.
""".
-spec interrupt(pid(), binary() | number() | undefined) ->
    ok | {error, target_required | target_ambiguous}.
interrupt(SessionPid, TargetId) ->
    gen_server:call(SessionPid, {interrupt, TargetId}, 5000).

-doc "Get current variable bindings for this session.".
-spec get_bindings(pid()) -> {ok, map()}.
get_bindings(SessionPid) ->
    gen_server:call(SessionPid, get_bindings).

-doc """
Get this session's live type alias table (ADR 0108 Phase 8).

Used by `beamtalk_repl_ops_dev`'s `complete` op to offer type
alias names as candidates in type-annotation position, the live-REPL
counterpart to the static LSP path's `add_alias_name_completions`.
""".
-spec get_alias_table(pid()) -> {ok, #{binary() => beamtalk_repl_state:alias_entry()}}.
get_alias_table(SessionPid) ->
    gen_server:call(SessionPid, get_alias_table).

-doc """
Get the protocol session id this shell was started with (ADR 0081
Phase 7).

Used by `beamtalk_session_primitives:liveSessions/0` to mint a `Session` value
per live shell with the same id `withId/1` would resolve.  Like `get_bindings/1`
it is answered in any worker state, so enumeration does not block on a
mid-eval shell.

`get_session_id/2` takes an explicit `Timeout` so a callers enumerating many
shells can bound the wait per shell (a `gen_server:call` timeout raises `exit`,
which the enumeration catches to skip an unresponsive shell rather than stalling
the whole list on the default 5s).
""".
-spec get_session_id(pid()) -> {ok, binary()}.
get_session_id(SessionPid) ->
    gen_server:call(SessionPid, get_session_id).

-spec get_session_id(pid(), timeout()) -> {ok, binary()}.
get_session_id(SessionPid, Timeout) ->
    gen_server:call(SessionPid, get_session_id, Timeout).

-doc """
Get this shell's `{id, meta}` in one call (id plus the origin/debug metadata
map, which always includes `kind`).

Used by `beamtalk_session_primitives` when minting `Session` values so the kind
and other debug fields travel with the id without a second round-trip. Like
`get_session_id/1` it is answered in any worker state. `get_session_meta/2`
takes an explicit `Timeout` so enumeration can bound the per-shell wait.

The `{error, unknown_request}` arm covers hot-code overlap: an older shell whose
code predates this call falls through to the catch-all `handle_call/3` clause,
so callers must degrade gracefully rather than assume `{ok, _, _}`.
""".
-spec get_session_meta(pid()) -> {ok, binary(), map()} | {error, term()}.
get_session_meta(SessionPid) ->
    gen_server:call(SessionPid, get_session_meta).

-spec get_session_meta(pid(), timeout()) -> {ok, binary(), map()} | {error, term()}.
get_session_meta(SessionPid, Timeout) ->
    gen_server:call(SessionPid, get_session_meta, Timeout).

-doc """
Attach a client (the WebSocket handler process) to this session (BT-5012).

The shell monitors `ClientPid`; while at least one client is attached the session
never idles out. When the last client goes away (it exits, or the connection
drops without a clean close) the session is *detached*: it stays resumable for
`session_idle_seconds/0`, then stops itself and removes its `beamtalk_session_table`
row. Re-attaching (a `resume`) within that period cancels the countdown.

A cast, so a client that races a dying shell never crashes; ordering with a later
`lifecycle_state/1` call from the same process is preserved.
""".
-spec attach(pid(), pid()) -> ok | gone | timeout.
attach(SessionPid, ClientPid) when is_pid(ClientPid) ->
    %% A call, not a cast (BT-5084): a shell whose idle timeout is already queued
    %% stops before it handles the attach, and the caller must learn that instead
    %% of being told `session-started` for a session that is about to disappear.
    try
        gen_server:call(SessionPid, {attach, ClientPid}, 5000)
    catch
        %% BT-5129: a busy shell that does not answer in time is still alive —
        %% report that distinctly so the caller keeps resuming its live session
        %% instead of discarding it as `gone`.
        exit:{timeout, _} -> timeout;
        exit:_ -> gone
    end.

-doc """
Join this session as an additional connection (BT-5768, ADR 0081 amendment).

Like `attach/2`, but also marks the session *joined*: from then on it is
reference-counted by connection — it lives while any shell is connected and ends
when the last one disconnects (no connection is the owner), its evals from every
shell are serialised in arrival order instead of refused as `eval_busy`, and each
remaining shell is sent `{session_peer_left, Connections}` when another leaves.
A session nobody joined keeps the detach/resume behaviour of `attach/2`.

Returns `{ok, Connections}` (the count including this one), `gone` when the shell
stopped meanwhile, or `timeout` when a busy shell did not answer in time.
""".
-spec join(pid(), pid()) -> {ok, pos_integer()} | gone | timeout.
join(SessionPid, ClientPid) when is_pid(SessionPid), is_pid(ClientPid) ->
    try
        gen_server:call(SessionPid, {join, ClientPid}, 5000)
    catch
        exit:{timeout, _} -> timeout;
        exit:_ -> gone
    end.

-doc """
Disconnect `ClientPid` from a *joined* session without stopping it (BT-5768): the
`close` op of a shell that shares a session only leaves it. Returns `left`, or
`ended` when it was the last connection (the session stops), `not_connected` when
the session is joined but `ClientPid` is not one of its connections (it already
left), or `not_joined` for a session nobody joined — only then does the caller stop
the session as it always did. `gone` means the shell had already stopped, and
`{error, unavailable}` that a busy shell did not answer in time; neither may be
turned into a stop of a session other shells share.
""".
-spec leave(pid(), pid()) ->
    left | ended | not_joined | not_connected | gone | {error, unavailable}.
leave(SessionPid, ClientPid) when is_pid(SessionPid), is_pid(ClientPid) ->
    try
        gen_server:call(SessionPid, {leave, ClientPid}, 5000)
    catch
        %% It did not answer (busy in a long call): it is alive, and must not be
        %% stopped as if the caller had asked for that.
        exit:{timeout, _} -> {error, unavailable};
        %% Any other exit means the shell is gone: nothing is left to leave or stop.
        exit:_ -> gone
    end.

-doc """
The number of shells currently connected to this session (BT-5768). Answered in
any worker state, so listing sessions never blocks on a mid-eval shell.
""".
-spec connections(pid()) -> {ok, non_neg_integer()} | {error, term()}.
connections(SessionPid) ->
    connections(SessionPid, 5000).

-spec connections(pid(), timeout()) -> {ok, non_neg_integer()} | {error, term()}.
connections(SessionPid, Timeout) ->
    try
        gen_server:call(SessionPid, connections, Timeout)
    catch
        exit:_ -> {error, unavailable}
    end.

-doc """
How the idle monitor should see this session (BT-5012):

- `attached`   — a client is connected.
- `unattached` — no client has ever attached (a dist-attached session whose owner
  stops it explicitly); treated as active, as before.
- `busy`       — detached, but an eval is still running; treated as active.
- `detached`   — a client was attached and has gone; only this state lets the
  workspace be considered idle.

Answered in any worker state, like `get_session_id/1`.
""".
-spec lifecycle_state(pid()) -> attached | unattached | busy | detached.
lifecycle_state(SessionPid) ->
    lifecycle_state(SessionPid, 5000).

-spec lifecycle_state(pid(), timeout()) -> attached | unattached | busy | detached.
lifecycle_state(SessionPid, Timeout) ->
    gen_server:call(SessionPid, lifecycle_state, Timeout).

-doc """
How long a detached session stays resumable before it is stopped, in seconds.

Settable (BT-5084), first match wins: application env `session_idle_seconds` of
`beamtalk_workspace` (`sys.config`), then the `BEAMTALK_SESSION_IDLE_SECONDS`
environment variable of the workspace node, then the default of 4 hours (the same
as the workspace idle timeout). A session that has never had a client attached
(a dist-attached LiveView) is bounded the same way, counted from its
last eval.
""".
-spec session_idle_seconds() -> non_neg_integer().
session_idle_seconds() ->
    case application:get_env(beamtalk_workspace, session_idle_seconds) of
        {ok, N} when is_integer(N), N >= 0 ->
            N;
        _ ->
            case os:getenv("BEAMTALK_SESSION_IDLE_SECONDS") of
                false ->
                    ?DEFAULT_SESSION_IDLE_SECONDS;
                Str ->
                    case string:to_integer(Str) of
                        {N, ""} when N >= 0 -> N;
                        _ -> ?DEFAULT_SESSION_IDLE_SECONDS
                    end
            end
    end.

-doc """
Spawn a monitored evaluation worker running `Fun`, under the workspace's
per-evaluation limits (BT-5418): a heap of `eval_max_heap_mb/0` beyond the
session state the worker is spawned holding, and an output budget of
`eval_max_output_mb/0` (`beamtalk_eval_limits`).
""".
-spec spawn_eval_worker(fun(() -> term())) -> {pid(), reference()}.
spawn_eval_worker(Fun) ->
    HeapMb = eval_max_heap_mb(),
    OutputMb = eval_max_output_mb(),
    {Pid, _Ref} =
        Spawned = spawn_monitor(fun() ->
            ok = beamtalk_eval_limits:limit_heap(HeapMb),
            ok = beamtalk_eval_limits:start_output_budget(OutputMb),
            Fun()
        end),
    %% Which worker runs under which heap limit, for `worker_down_error/2`: a
    %% worker spawned any other way (a connected `run`) has none.
    put(?LIMITED_WORKER_KEY, {Pid, HeapMb}),
    Spawned.

-doc """
The error an interrupted eval answers. `Landed` is true when an install the eval
waited on had already committed (BT-5928, ADR 0157): the edit stays, and the
message and the `edit_landed` detail (the wire field of the same name) say so,
so the interrupt is not read as a cancelled edit.
""".
-spec interrupted_error(boolean()) -> #beamtalk_error{}.
interrupted_error(false) ->
    beamtalk_error:with_message(beamtalk_error:new(interrupted, 'REPL'), <<"Interrupted">>);
interrupted_error(true) ->
    Err = beamtalk_error:with_message(
        beamtalk_error:new(interrupted, 'REPL'),
        <<"Interrupted, but the edit had already been installed and stays in place">>
    ),
    beamtalk_error:with_details(Err, #{edit_landed => true}).

-doc """
The error worker `Pid`'s exit `Reason` is reported as. An interrupt
demonitors the worker before killing it, so a `killed` worker that
`spawn_eval_worker/1` started under a heap limit was most likely stopped by
it (BT-5418), and the error says so as a likelihood: a kill arriving through a
link exits the same way. A worker with no heap limit (a connected `run`)
gets the plain crash error. (The output limit does not end the worker; its
result carries that error.)
""".
-spec worker_down_error(pid(), term()) -> #beamtalk_error{}.
worker_down_error(Pid, killed) ->
    case get(?LIMITED_WORKER_KEY) of
        {Pid, HeapMb} when HeapMb > 0 -> beamtalk_eval_limits:heap_limit_error(HeapMb);
        _ -> eval_crashed_error(killed)
    end;
worker_down_error(_Pid, Reason) ->
    eval_crashed_error(Reason).

-spec eval_crashed_error(term()) -> #beamtalk_error{}.
eval_crashed_error(Reason) ->
    Err0 = beamtalk_error:new(eval_crashed, 'REPL'),
    beamtalk_error:with_message(
        Err0,
        beamtalk_error:chars_to_binary(io_lib:format("Evaluation crashed: ~tp", [Reason]))
    ).

-doc """
The heap one evaluation may use, in MB; `0` is unlimited (BT-5418). Application
env `eval_max_heap_mb` of `beamtalk_workspace`, which the CLI sets from the
project's `[eval] max-heap-mb`; 512 by default.
""".
-spec eval_max_heap_mb() -> non_neg_integer().
eval_max_heap_mb() ->
    limit_env(eval_max_heap_mb, ?DEFAULT_EVAL_MAX_HEAP_MB).

-doc """
The output one evaluation may write, in MB; `0` is unlimited (BT-5418).
Application env `eval_max_output_mb` of `beamtalk_workspace`, from the
project's `[eval] max-output-mb`; 16 by default (the MCP message
limit).
""".
-spec eval_max_output_mb() -> non_neg_integer().
eval_max_output_mb() ->
    limit_env(eval_max_output_mb, ?DEFAULT_EVAL_MAX_OUTPUT_MB).

-spec limit_env(atom(), non_neg_integer()) -> non_neg_integer().
limit_env(Key, Default) ->
    case application:get_env(beamtalk_workspace, Key) of
        {ok, N} when is_integer(N), N >= 0 -> N;
        _ -> Default
    end.

-ifdef(TEST).
-doc "Clear all variable bindings for this session.".
-spec clear_bindings(pid()) -> ok.
clear_bindings(SessionPid) ->
    gen_server:call(SessionPid, clear_bindings).
-endif.

-doc """
Enqueue a deferred session-local mutation (ADR 0081 Phase 2).

Called by `beamtalk_session_primitives` from inside this session's eval worker.
The `{op, Key, Value}` tuple is appended to `pending_mutations`; it is applied
(or dropped) by the eval-exit clauses when the worker completes.  Safe from the
worker because the shell is in `noreply` while the worker runs.
""".
-spec enqueue_mutation(pid(), beamtalk_repl_state:mutation()) -> ok.
enqueue_mutation(SessionPid, Mutation) ->
    gen_server:call(SessionPid, {enqueue_mutation, Mutation}).

-doc """
Load a Beamtalk source file in this session. `Warnings` are the load's
user-visible warnings, such as a protocol recheck that left its classes on the
old provisions (BT-5776).
""".
-spec load_file(pid(), string()) -> {ok, [map()], [binary()]} | {error, term()}.
load_file(SessionPid, Path) ->
    gen_server:call(SessionPid, {load_file, Path}, 30000).

-doc "Load a Beamtalk source file with pre-built class indexes; replies as `load_file/2`.".
-spec load_file(pid(), string(), map()) -> {ok, [map()], [binary()]} | {error, term()}.
load_file(SessionPid, Path, PrebuiltIndexes) ->
    gen_server:call(SessionPid, {load_file, Path, PrebuiltIndexes}, 30000).

-doc "Load Beamtalk source from an inline binary string; replies as `load_file/2`.".
-spec load_source(pid(), binary()) -> {ok, [map()], [binary()]} | {error, term()}.
load_source(SessionPid, Source) ->
    gen_server:call(SessionPid, {load_source, Source}, 30000).

-doc "Get the module tracker for this session (user-loaded modules only).".
-spec get_module_tracker(pid()) -> {ok, beamtalk_repl_modules:module_tracker()}.
get_module_tracker(SessionPid) ->
    gen_server:call(SessionPid, get_module_tracker, 5000).

-ifdef(TEST).
-doc """
Unload a module from this session, purging its code and removing it from the tracker.
""".
-spec unload_module(pid(), atom()) -> ok | {error, #beamtalk_error{}}.
unload_module(SessionPid, Module) ->
    gen_server:call(SessionPid, {unload_module, Module}, 5000).
-endif.

-doc """
Remove a module from the session tracker only (no BEAM purge).

Used when class removal has already purged the BEAM module
(e.g., via removeFromSystem), so we only need to clean up the tracker.
""".
-spec remove_from_tracker(pid(), atom()) -> ok.
remove_from_tracker(SessionPid, Module) ->
    gen_server:call(SessionPid, {remove_from_tracker, Module}, 5000).

%%% gen_server callbacks

init(SessionId) when is_binary(SessionId) ->
    %% Backward-compatible init for the bare-id arg shape: an in-flight start
    %% across a hot-code reload (old `start_link/1` MFA reaching new code) lands
    %% here. Mirrors the 2-tuple compat clause in `beamtalk_class_session:seed_session_context_from/1`
    %% — default to empty origin metadata (→ `kind => unknown`).
    init({SessionId, #{}});
init({SessionId, Meta}) when is_map(Meta) ->
    beamtalk_logging_config:set_domain(runtime),
    %% Create session-specific REPL state
    %% We use undefined for listen_socket and port since session doesn't own TCP connection
    %%
    %% ADR 0081 Phase 1: the session binding map starts EMPTY — it holds
    %% only session locals. Workspace bindings (singletons + bind:as: names) are no
    %% longer eagerly injected here; a free identifier that misses the locals map is
    %% resolved lazily at eval time via beamtalk_workspace:resolve_name/2.
    State0c = beamtalk_repl_state:new(undefined, 0, #{client_meta => Meta}),

    %% Join class-removed notification group so this session is notified
    %% when a class is removed via Beamtalk code (ClassName removeFromSystem).
    %% The group is in pg's default scope (BT-5729: the class group is not, see
    %% beamtalk_local_pg), so start that scope before joining, so a failure
    %% here is a real error, not a startup-race artefact.
    ok = beamtalk_local_pg:ensure_default_started(),
    ok = pg:join(beamtalk_repl_shells, self()),

    %% BT-5084: trap exits so a supervisor `shutdown` (the `close` op) runs
    %% terminate/2, which kills a running eval worker instead of orphaning it.
    process_flag(trap_exit, true),
    touch_unattached(),
    {ok, {SessionId, State0c, undefined}}.

handle_call({eval, Expression}, From, {SessionId, State, undefined}) ->
    put(?RUNNING_ID_KEY, undefined),
    %% Spawn eval in a monitored worker process so it can be interrupted
    Self = self(),
    SessionMeta = beamtalk_repl_state:get_client_meta(State),
    touch_unattached(),
    {WorkerPid, MonRef} = spawn_eval_worker(fun() ->
        %% ADR 0081: seed the worker process context so primitives that
        %% read it (Session current / Workspace currentSession) see this session.
        seed_session_context(Self, SessionId, SessionMeta),
        Result = beamtalk_repl_eval:do_eval(Expression, State),
        Self ! {eval_result, self(), Result}
    end),
    {noreply, {SessionId, State, {WorkerPid, MonRef, From}}};
handle_call({eval_trace, Expression}, From, {SessionId, State, undefined}) ->
    put(?RUNNING_ID_KEY, undefined),
    Self = self(),
    SessionMeta = beamtalk_repl_state:get_client_meta(State),
    touch_unattached(),
    {WorkerPid, MonRef} = spawn_eval_worker(fun() ->
        %% ADR 0081: seed worker process context (same as the eval path).
        seed_session_context(Self, SessionId, SessionMeta),
        Result = beamtalk_repl_eval:do_eval_trace(Expression, State),
        Self ! {eval_result, self(), Result}
    end),
    {noreply, {SessionId, State, {WorkerPid, MonRef, From}}};
handle_call({eval_trace, _Expression}, _From, {_SessionId, _State, {_Pid, _Ref, _}} = FullState) ->
    Err = beamtalk_repl_errors:eval_busy(),
    {reply, {error, Err, <<>>, []}, FullState};
handle_call({eval, _Expression}, _From, {_SessionId, _State, {_Pid, _Ref, _}} = FullState) ->
    %% Already evaluating — reject concurrent eval. Only the streaming path
    %% queues on a joined session (BT-5768): a synchronous caller's 30 s timeout
    %% would otherwise have to cover every eval ahead of it.
    Err = beamtalk_repl_errors:eval_busy(),
    {reply, {error, Err, <<>>, []}, FullState};
handle_call({interrupt, undefined}, From, {_SessionId, _State, Worker} = FullState) ->
    %% Refuse only when it is ambiguous whose eval this would cancel: several shells
    %% are connected and the running eval belongs to one that can name it. One
    %% connection, or a synchronous / unattributed eval (an IDE or MCP caller that
    %% sends no `target`), keeps the old behaviour (BT-5768).
    case lifecycle() of
        #{joined := true} ->
            case
                Worker =/= undefined andalso connection_count() > 1 andalso
                    get(?RUNNING_ID_KEY) =/= undefined
            of
                true -> {reply, {error, target_required}, FullState};
                false -> handle_call(interrupt, From, FullState)
            end;
        _ ->
            handle_call(interrupt, From, FullState)
    end;
handle_call({interrupt, TargetId}, From, {SessionId, State, Worker} = FullState) ->
    case lifecycle() of
        #{joined := true} when Worker =/= undefined ->
            Running = get(?RUNNING_ID_KEY) =:= TargetId,
            case matching_evals(TargetId, Running) of
                N when N > 1 ->
                    %% Two shells chose the same message id: do not guess whose.
                    {reply, {error, target_ambiguous}, FullState};
                _ when Running ->
                    handle_call(interrupt, From, FullState);
                _ ->
                    drop_queued(TargetId),
                    {reply, ok, {SessionId, State, Worker}}
            end;
        _ ->
            handle_call(interrupt, From, FullState)
    end;
handle_call(interrupt, _From, {SessionId, State, {WorkerPid, MonRef, EvalFrom}}) ->
    %% Kill the worker process and reply to the waiting eval caller
    erlang:demonitor(MonRef, [flush]),
    %% BT-5928: ask before the kill whether an install the worker waits on has
    %% committed; one that has not is cancelled and installs nothing.
    Landed = beamtalk_workspace_install_job:interrupt(WorkerPid) =:= committed,
    exit(WorkerPid, kill),
    %% Flush any eval_result message the worker may have sent before dying
    receive
        {eval_result, WorkerPid, _} -> ok
    after 0 -> ok
    end,
    Err1 = interrupted_error(Landed),
    reply_eval(EvalFrom, {eval_error, Err1, <<>>, []}),
    %% Apply any pending module removals that accumulated while the
    %% worker was running.  No WorkerState is returned on interrupt, so we
    %% drain directly from ShellState.
    CleanState0 = drain_pending_removals(State),
    %% ADR 0081 Phase 2: drain session-local mutations too — an
    %% interrupted eval's issued put/remove/clear edits are not lost.
    CleanState = drain_pending_mutations(CleanState0, SessionId),
    {reply, ok, drain_queue({SessionId, CleanState, undefined})};
handle_call(interrupt, _From, {_SessionId, _State, undefined} = FullState) ->
    %% No eval in progress — nothing to interrupt
    {reply, ok, FullState};
handle_call({enqueue_mutation, Mutation}, _From, {SessionId, State, Worker}) ->
    %% ADR 0081 Phase 2: a session-scope write issued by a primitive
    %% running inside this session's eval worker.  Enqueue the {op, Key, Value}
    %% tuple on pending_mutations rather than writing the bindings directly: the
    %% worker holds a state snapshot whose returned WorkerState would clobber a
    %% direct edit when {eval_result, ...} arrives.  This call is synchronous and
    %% completes before the worker sends {eval_result, ...}, so the ShellState
    %% bound in the eval-result handler always reflects the enqueued mutation.
    NewState = beamtalk_repl_state:add_pending_mutation(Mutation, State),
    {reply, ok, {SessionId, NewState, Worker}};
handle_call(get_bindings, _From, {SessionId, State, Worker}) ->
    Bindings = beamtalk_repl_state:get_bindings(State),
    {reply, {ok, Bindings}, {SessionId, State, Worker}};
handle_call(get_alias_table, _From, {SessionId, State, Worker}) ->
    AliasTable = beamtalk_repl_state:get_alias_table(State),
    {reply, {ok, AliasTable}, {SessionId, State, Worker}};
handle_call({attach, ClientPid}, _From, FullState) ->
    attach_client(ClientPid),
    {reply, ok, FullState};
handle_call({join, ClientPid}, _From, FullState) ->
    attach_client(ClientPid),
    put(?LIFECYCLE_KEY, (lifecycle())#{joined => true}),
    {reply, {ok, connection_count()}, FullState};
handle_call({leave, ClientPid}, _From, FullState) ->
    #{clients := Clients, joined := Joined} = lifecycle(),
    case {Joined, [R || {R, P} <- maps:to_list(Clients), P =:= ClientPid]} of
        {true, [Ref]} ->
            erlang:demonitor(Ref, [flush]),
            case detach_client(Ref) of
                last_joined_gone -> {stop, normal, ended, FullState};
                _ -> {reply, left, FullState}
            end;
        {true, []} ->
            {reply, not_connected, FullState};
        _ ->
            {reply, not_joined, FullState}
    end;
handle_call(connections, _From, FullState) ->
    {reply, {ok, connection_count()}, FullState};
handle_call(get_session_id, _From, {SessionId, State, Worker}) ->
    %% ADR 0081 Phase 7: answered in any worker state so
    %% liveSessions/0 enumeration never blocks on a mid-eval shell.
    {reply, {ok, SessionId}, {SessionId, State, Worker}};
handle_call(get_session_meta, _From, {SessionId, State, Worker}) ->
    %% id + origin/debug metadata in one call, for Session-value minting.
    %% Answered in any worker state (same non-blocking discipline as
    %% get_session_id) so enumeration never stalls on a mid-eval shell.
    Meta = beamtalk_repl_state:get_client_meta(State),
    {reply, {ok, SessionId, Meta}, {SessionId, State, Worker}};
handle_call(lifecycle_state, _From, {SessionId, State, Worker}) ->
    {reply, current_lifecycle_state(Worker), {SessionId, State, Worker}};
handle_call(clear_bindings, _From, {SessionId, State, Worker}) ->
    %% ADR 0081 Phase 1: clear only the session locals. Workspace bindings
    %% (singletons + bind:as: names) are no longer copied into the session map, so
    %% there is nothing to re-inject — they remain available via lazy resolution.
    ClearedKeys = maps:keys(beamtalk_repl_state:get_bindings(State)),
    NewState = beamtalk_repl_state:clear_bindings(State),
    %% The retired `beamtalk_bindings_events` channel pushed a refresh on
    %% clear; restore it as a typed, session-scoped `BindingChanged` per cleared
    %% local so the live bindings pane refreshes (each event is well-formed and the
    %% LiveView's session filter routes it to the right pane).
    announce_bindings_cleared(SessionId, ClearedKeys),
    {reply, ok, {SessionId, NewState, Worker}};
handle_call({load_file, Path}, _From, {SessionId, State, Worker}) ->
    load_reply(fun() -> beamtalk_repl_loader:handle_load(Path, State) end, SessionId, Worker);
handle_call({load_file, Path, PrebuiltIndexes}, _From, {SessionId, State, Worker}) ->
    load_reply(
        fun() -> beamtalk_repl_loader:handle_load(Path, State, PrebuiltIndexes) end,
        SessionId,
        Worker
    );
handle_call({load_source, Source}, _From, {SessionId, State, Worker}) ->
    load_reply(
        fun() -> beamtalk_repl_loader:handle_load_source(Source, "<editor>", State) end,
        SessionId,
        Worker
    );
handle_call(get_module_tracker, _From, {SessionId, State, Worker}) ->
    Tracker = beamtalk_repl_state:get_module_tracker(State),
    {reply, {ok, Tracker}, {SessionId, State, Worker}};
handle_call({unload_module, Module}, _From, {SessionId, State, Worker}) ->
    case code:is_loaded(Module) of
        {file, _} ->
            case code:soft_purge(Module) of
                true ->
                    _ = code:delete(Module),
                    Tracker = beamtalk_repl_state:get_module_tracker(State),
                    NewTracker = beamtalk_repl_modules:remove_module(Module, Tracker),
                    NewState = beamtalk_repl_state:set_module_tracker(NewTracker, State),
                    {reply, ok, {SessionId, NewState, Worker}};
                false ->
                    Err0 = beamtalk_error:new(module_in_use, 'Module'),
                    Err1 = beamtalk_error:with_selector(Err0, Module),
                    Err = beamtalk_error:with_hint(
                        Err1,
                        <<"Stop actors using this module first.">>
                    ),
                    {reply, {error, Err}, {SessionId, State, Worker}}
            end;
        false ->
            Err0 = beamtalk_error:new(module_not_loaded, 'Module'),
            Err1 = beamtalk_error:with_selector(Err0, Module),
            Err = beamtalk_error:with_hint(
                Err1,
                <<"Use :load <path> to load it first.">>
            ),
            {reply, {error, Err}, {SessionId, State, Worker}}
    end;
handle_call(
    {remove_from_tracker, _Module}, _From, {_SessionId, _State, {_Pid, _Ref, _}} = FullState
) ->
    %% Reject while an eval worker is active: the worker's snapshot would
    %% overwrite any tracker edit we make here once eval_result arrives.
    {reply, ok, FullState};
handle_call({remove_from_tracker, Module}, _From, {SessionId, State, undefined}) ->
    %% Remove module from tracker only (BEAM purge already done by caller).
    Tracker = beamtalk_repl_state:get_module_tracker(State),
    NewTracker = beamtalk_repl_modules:remove_module(Module, Tracker),
    NewState = beamtalk_repl_state:set_module_tracker(NewTracker, State),
    {reply, ok, {SessionId, NewState, undefined}};
handle_call({show_codegen, _Expression}, _From, {_SessionId, _State, {_Pid, _Ref, _}} = FullState) ->
    %% Reject if eval is in progress
    Err = beamtalk_repl_errors:eval_busy(<<"Wait for the current evaluation to complete.">>),
    {reply, {error, Err, []}, FullState};
handle_call({show_codegen, Expression}, _From, {SessionId, State, undefined}) ->
    case beamtalk_repl_eval:do_show_codegen(Expression, State) of
        {ok, CoreErlang, Warnings, NewState} ->
            {reply, {ok, CoreErlang, Warnings}, {SessionId, NewState, undefined}};
        {error, Reason, Warnings, NewState} ->
            {reply, {error, Reason, Warnings}, {SessionId, NewState, undefined}}
    end;
handle_call(_Request, _From, State) ->
    {reply, {error, unknown_request}, State}.

-doc "Async eval with streaming subscriber".
handle_cast({eval_async, Expression, Subscriber, Opts}, {SessionId, State, undefined}) ->
    put(?RUNNING_ID_KEY, maps:get(msg_id, Opts, undefined)),
    Self = self(),
    SessionMeta = beamtalk_repl_state:get_client_meta(State),
    Trace = maps:get(trace, Opts, false) =:= true,
    touch_unattached(),
    {WorkerPid, MonRef} = spawn_eval_worker(fun() ->
        %% ADR 0081: seed worker process context on the streaming path too
        %% so Session current behaves identically to the synchronous eval path.
        seed_session_context(Self, SessionId, SessionMeta),
        Result =
            case Trace of
                true -> beamtalk_repl_eval:do_eval_trace(Expression, State, Subscriber);
                false -> beamtalk_repl_eval:do_eval(Expression, State, Subscriber)
            end,
        Self ! {eval_result, self(), Result}
    end),
    From =
        case Trace of
            true -> {async_trace, Subscriber};
            false -> {async, Subscriber}
        end,
    {noreply, {SessionId, State, {WorkerPid, MonRef, From}}};
handle_cast(
    {eval_async, _Expression, Subscriber, _Opts} = Req,
    {_SessionId, _State, {_Pid, _Ref, _}} = FullState
) ->
    %% Already evaluating — a joined session queues it (BT-5768), else reject.
    case enqueue_if_joined({cast, Req}) of
        queued ->
            ok;
        refused ->
            Err = beamtalk_repl_errors:eval_busy(),
            Subscriber ! {eval_error, Err, <<>>, []}
    end,
    {noreply, FullState};
handle_cast(
    {dispatch_async, ClassNameBin, SelectorBin, Argv, Subscriber, MsgId},
    {SessionId, State, undefined}
) ->
    %% Connected-mode `beamtalk run` entry dispatch. Spawns a worker
    %% exactly like {eval_async, …} but runs `do_dispatch/5` (class entry) instead
    %% of compiling an expression, returning the same `eval_result()` shape so the
    %% existing {eval_result, …} handling (including the connected `Program exit:`
    %% / {script_exit, …} branch) applies unchanged.
    put(?RUNNING_ID_KEY, MsgId),
    Self = self(),
    SessionMeta = beamtalk_repl_state:get_client_meta(State),
    touch_unattached(),
    {WorkerPid, MonRef} = spawn_monitor(fun() ->
        %% BT-5418: not under the evaluation limits. A connected `run` is a
        %% program, not an evaluation: its entry runs in its class process
        %% and may write output for as long as it runs.
        seed_session_context(Self, SessionId, SessionMeta),
        Result = beamtalk_repl_eval:do_dispatch(
            ClassNameBin, SelectorBin, Argv, Subscriber, State
        ),
        Self ! {eval_result, self(), Result}
    end),
    {noreply, {SessionId, State, {WorkerPid, MonRef, {async, Subscriber}}}};
handle_cast(
    {dispatch_async, _ClassNameBin, _SelectorBin, _Argv, Subscriber, _MsgId} = Req,
    {_SessionId, _State, {_Pid, _Ref, _}} = FullState
) ->
    %% Already evaluating — queue on a joined session, else reject (parity with eval_async)
    case enqueue_if_joined({cast, Req}) of
        queued ->
            ok;
        refused ->
            Err = beamtalk_repl_errors:eval_busy(),
            Subscriber ! {eval_error, Err, <<>>, []}
    end,
    {noreply, FullState};
handle_cast(_Msg, State) ->
    {noreply, State}.

-doc """
Worker completed eval successfully

Use ShellState (gen_server state) instead of discarding it: it
carries pending_module_removals collected while the worker ran.  Apply them
to the worker's returned WorkerState so modules removed inside the expression
being executed are not reinstated when the worker snapshot is merged back.
""".
handle_info({eval_result, WorkerPid, Result}, {SessionId, ShellState, {WorkerPid, MonRef, From}}) ->
    erlang:demonitor(MonRef, [flush]),
    case Result of
        {ok, Value, Output, Warnings, WorkerState} ->
            reply_eval(From, {eval_done, Value, Output, Warnings}),
            %% ADR 0081 Phase 1: no refresh_ws_bindings — workspace globals
            %% are resolved live, not injected into the session map, so there is no
            %% injected copy to reconcile after an eval. The session map holds only
            %% locals (the worker's returned WorkerState).
            %% ADR 0081 Phase 2: apply removals first, then session-local
            %% mutations on top of the worker's returned locals (so the worker's
            %% own `x := …` is visible and a same-line `bindings at:put:` overrides
            %% it).  Success path applies all queued ops, including `clear`.
            FinalState0 = apply_pending_removals(ShellState, WorkerState),
            FinalState = apply_pending_mutations(ShellState, FinalState0, SessionId),
            {noreply, drain_queue({SessionId, FinalState, undefined})};
        {error, Reason, Output, Warnings, WorkerState} ->
            reply_eval(From, {eval_error, Reason, Output, Warnings}),
            %% ADR 0081 Phase 2: on the error path apply put/remove only
            %% (explicit per-key edits the user issued, independent of the failed
            %% expression) and DROP a queued `clear` — `Session current clear. typo`
            %% must not wipe every local because the line after `clear` failed.
            MergedState0 = apply_pending_removals(ShellState, WorkerState),
            MergedState = apply_pending_mutations_no_clear(ShellState, MergedState0, SessionId),
            {noreply, drain_queue({SessionId, MergedState, undefined})};
        {script_exit, Code, Output, Warnings, _WorkerState} ->
            %% ADR 0099 §3 / Phase 5: `Program exit: Code` in this
            %% connected session. Reply with the exit status, then stop this
            %% session's shell so the job ends while the shared node stays up. The
            %% shell is a `temporary` child of `beamtalk_session_sup`, so it is not
            %% restarted. Pending session-local mutations are dropped — the session
            %% is ending, so there is nothing left to read them back.
            reply_eval(From, {eval_script_exit, Code, Output, Warnings}),
            {stop, normal, {SessionId, ShellState, undefined}}
    end;
%% Worker process crashed
handle_info(
    {'DOWN', MonRef, process, WorkerPid, Reason},
    {SessionId, State, {WorkerPid, MonRef, From}}
) ->
    reply_eval(From, {eval_error, worker_down_error(WorkerPid, Reason), <<>>, []}),
    %% Apply any pending module removals that arrived while the
    %% worker was running.  No WorkerState is returned on crash.
    CleanState0 = drain_pending_removals(State),
    %% ADR 0081 Phase 2: DISCARD session-local mutations — a crashed
    %% worker's partial mutations are not trustworthy.  Reset the queue to [].
    CleanState = beamtalk_repl_state:clear_pending_mutations(CleanState0),
    {noreply, drain_queue({SessionId, CleanState, undefined})};
%% Class removed via Beamtalk code path — clean up session tracker.
%% Only updates tracker when no eval worker is active: if a worker is running it
%% holds a snapshot of State that would overwrite our edit on eval_result arrival.
%% The code:is_loaded filter in the modules op covers the stale-entry window.
handle_info({class_removed, _ClassName, Module}, {SessionId, State, undefined}) ->
    Tracker = beamtalk_repl_state:get_module_tracker(State),
    NewTracker = beamtalk_repl_modules:remove_module(Module, Tracker),
    NewState = beamtalk_repl_state:set_module_tracker(NewTracker, State),
    {noreply, {SessionId, NewState, undefined}};
handle_info({class_removed, _ClassName, Module}, {SessionId, State, Worker}) ->
    %% Eval worker is active — defer removal: add to pending_module_removals in
    %% the gen_server State so eval_result can apply it to the worker snapshot.
    %% (If we edited the tracker here the worker's returned NewState would
    %% overwrite our change when eval_result is processed.)
    NewState = beamtalk_repl_state:add_pending_module_removal(Module, State),
    {noreply, {SessionId, NewState, Worker}};
%% An attached client went away — start the idle countdown if it was the last.
handle_info({'DOWN', Ref, process, _Pid, _Reason}, {SessionId, _State, _Worker} = FullState) ->
    case detach_client(Ref) of
        last_joined_gone ->
            %% BT-5768: a joined session is reference-counted by connection.
            ?LOG_INFO("Joined REPL session has no connections left, stopping", #{
                session => SessionId, domain => [beamtalk, runtime]
            }),
            {stop, normal, FullState};
        _ ->
            {noreply, FullState}
    end;
%% Detached session idle period elapsed (BT-5012). A stale timer from an earlier
%% detach, or one that fires after a re-attach, finds the deadline not reached /
%% a client present and is ignored. A session still running an eval is kept.
handle_info(session_idle_timeout, {SessionId, _State, Worker} = FullState) ->
    case idle_expired() of
        false ->
            {noreply, FullState};
        true when Worker =/= undefined ->
            %% Mid-eval: never stop under a running evaluation; look again later.
            arm_idle_timer(?BUSY_RECHECK_MS),
            {noreply, FullState};
        true ->
            ?LOG_INFO("Detached REPL session idle, stopping", #{
                session => SessionId, domain => [beamtalk, runtime]
            }),
            {stop, normal, FullState}
    end;
handle_info(_Info, State) ->
    {noreply, State}.

terminate(Reason, {SessionId, _State, {WorkerPid, MonRef, _From}}) ->
    forget_session(SessionId),
    fail_queue(),
    %% Kill any running worker to avoid zombie evaluations
    erlang:demonitor(MonRef, [flush]),
    exit(WorkerPid, kill),
    ?LOG_INFO("REPL session terminated", #{
        session => SessionId, reason => Reason, domain => [beamtalk, runtime]
    }),
    ok;
terminate(Reason, {SessionId, _State, _Worker}) ->
    forget_session(SessionId),
    fail_queue(),
    ?LOG_INFO("REPL session terminated", #{
        session => SessionId, reason => Reason, domain => [beamtalk, runtime]
    }),
    ok;
terminate(Reason, _State) ->
    ?LOG_INFO("REPL session terminated", #{reason => Reason, domain => [beamtalk, runtime]}),
    ok.

code_change(_OldVsn, State, _Extra) ->
    {ok, State}.

%%% Internal functions

%% Run a `beamtalk_repl_loader` load in this shell and build the
%% `load_file`/`load_source` reply, with the warnings the load queued in this
%% process (`beamtalk_refactor_support:note_changelog_result/1`): a protocol
%% recheck that kept the old provisions reports itself this way (BT-5776).
-spec load_reply(fun(() -> Result), binary(), term()) ->
    {reply, {ok, [map()], [binary()]} | {error, term()}, {binary(), term(), term()}}
when
    Result ::
        {ok, [map()], beamtalk_repl_state:state()} | {error, term(), beamtalk_repl_state:state()}.
load_reply(Load, SessionId, Worker) ->
    case beamtalk_refactor_support:collect_changelog_warnings(Load) of
        {{ok, LoadedModules, NewState}, Warnings} ->
            {reply, {ok, LoadedModules, Warnings}, {SessionId, NewState, Worker}};
        {{error, Reason, NewState}, _Warnings} ->
            {reply, {error, Reason}, {SessionId, NewState, Worker}}
    end.

-doc """
Remove this shell's `beamtalk_session_table` row on any exit (idle timeout, `close`,
`Program exit:`), so a stopped session is never resumable and no row leaks. Only
deletes a row that still points at this process.
""".
-spec forget_session(binary()) -> ok.
forget_session(SessionId) ->
    beamtalk_session_table:delete(SessionId, self()).

-spec lifecycle() -> map().
lifecycle() ->
    case get(?LIFECYCLE_KEY) of
        undefined ->
            #{
                clients => #{},
                ever_attached => false,
                deadline => undefined,
                timer => undefined,
                joined => false
            };
        L ->
            L
    end.

-spec current_lifecycle_state(term()) -> attached | unattached | busy | detached.
current_lifecycle_state(Worker) ->
    #{clients := Clients, ever_attached := Ever} = lifecycle(),
    case {map_size(Clients) > 0, Ever, Worker} of
        {true, _, _} -> attached;
        {false, false, _} -> unattached;
        {false, true, undefined} -> detached;
        {false, true, _} -> busy
    end.

%% A session no client ever attached to has no detach to start a countdown, so
%% it would live forever (BT-5084). Give it the same idle bound, counted from its
%% start and pushed back by each eval so a busy dist-attached session is kept.
-spec touch_unattached() -> ok.
touch_unattached() ->
    case lifecycle() of
        #{clients := Clients, ever_attached := false} when map_size(Clients) =:= 0 ->
            Deadline = erlang:monotonic_time(millisecond) + session_idle_seconds() * 1000,
            put(?LIFECYCLE_KEY, (lifecycle())#{deadline => Deadline}),
            schedule_idle_timeout();
        _ ->
            ok
    end.

-spec attach_client(pid()) -> ok.
attach_client(ClientPid) ->
    #{clients := Clients} = lifecycle(),
    %% BT-5129: idempotent per client pid — a resume attaches from the
    %% registry probe and again from `bind_session`, which used to leave two
    %% monitors (and so two DOWNs) for one LiveView.
    case lists:member(ClientPid, maps:values(Clients)) of
        true ->
            ok;
        false ->
            Ref = erlang:monitor(process, ClientPid),
            cancel_idle_timer(),
            put(?LIFECYCLE_KEY, (lifecycle())#{
                clients => Clients#{Ref => ClientPid},
                ever_attached => true,
                deadline => undefined
            }),
            ok
    end.

%% Returns `last_joined_gone` when this was the last connection of a joined
%% session (BT-5768: it ends, rather than idling out), `ok` otherwise. While
%% other connections remain on a joined session, each is told a peer left.
-spec detach_client(reference()) -> ok | last_joined_gone.
detach_client(Ref) ->
    #{clients := Clients} = L = lifecycle(),
    case maps:take(Ref, Clients) of
        error ->
            ok;
        {_Pid, Rest} ->
            put(?LIFECYCLE_KEY, L#{clients => Rest}),
            Joined = maps:get(joined, L, false),
            case {map_size(Rest), Joined} of
                {0, true} ->
                    last_joined_gone;
                {0, false} ->
                    Ms = session_idle_seconds() * 1000,
                    Deadline = erlang:monotonic_time(millisecond) + Ms,
                    put(?LIFECYCLE_KEY, (lifecycle())#{deadline => Deadline}),
                    schedule_idle_timeout();
                {Left, true} ->
                    [Pid ! {session_peer_left, Left} || Pid <- maps:values(Rest)],
                    ok;
                {_, false} ->
                    ok
            end
    end.

-spec connection_count() -> non_neg_integer().
connection_count() ->
    #{clients := Clients} = lifecycle(),
    map_size(Clients).

%%% Joined-session eval queue (BT-5768)

%% Queue a request that arrived mid-eval, but only on a joined session; any other
%% session keeps refusing it as `eval_busy`.
-spec enqueue_if_joined(term()) -> queued | refused.
enqueue_if_joined(Req) ->
    case lifecycle() of
        #{joined := true} ->
            put(?QUEUE_KEY, queue:in(Req, queue_get())),
            queued;
        _ ->
            refused
    end.

-spec queue_get() -> queue:queue().
queue_get() ->
    case get(?QUEUE_KEY) of
        undefined -> queue:new();
        Q -> Q
    end.

%% The worker just finished: start the next queued request that still has a live
%% caller, in arrival order, until one occupies the worker slot or none is left.
drain_queue({_SessionId, _State, undefined} = FullState) ->
    case queue:out(queue_get()) of
        {empty, _} ->
            FullState;
        {{value, Req}, Rest} ->
            put(?QUEUE_KEY, Rest),
            case caller_alive(Req) of
                false ->
                    drain_queue(FullState);
                true ->
                    case run_queued(Req, FullState) of
                        {_, _, undefined} = Idle -> drain_queue(Idle);
                        Busy -> Busy
                    end
            end
    end.

run_queued({cast, Msg}, FullState) ->
    {noreply, FS} = handle_cast(Msg, FullState),
    FS.

%% A queued eval whose shell has since disconnected has nobody to answer: skip it.
caller_alive({cast, {eval_async, _Expr, Subscriber, _Opts}}) -> is_process_alive(Subscriber);
caller_alive({cast, {dispatch_async, _C, _S, _A, Subscriber, _Id}}) -> is_process_alive(Subscriber).

%% How many evals (the running one, when `Running`, plus queued ones) carry message
%% id `TargetId`. More than one means two shells picked the same id.
-spec matching_evals(binary(), boolean()) -> non_neg_integer().
matching_evals(TargetId, Running) ->
    Queued = length([
        x
     || Req <- queue:to_list(queue_get()), queued_msg_id(Req) =:= TargetId
    ]),
    Queued +
        case Running of
            true -> 1;
            false -> 0
        end.

queued_msg_id({cast, {eval_async, _E, _Sub, Opts}}) -> maps:get(msg_id, Opts, undefined);
queued_msg_id({cast, {dispatch_async, _C, _S, _A, _Sub, MsgId}}) -> MsgId;
queued_msg_id(_) -> undefined.

%% Drop the queued streaming eval with protocol message id `TargetId` and answer it
%% `interrupted`; a no-op when it is not queued (it already ran, or never was).
-spec drop_queued(binary()) -> ok.
drop_queued(TargetId) ->
    {Hit, Keep} = lists:partition(
        fun
            ({cast, {eval_async, _E, _Sub, Opts}}) ->
                maps:get(msg_id, Opts, undefined) =:= TargetId;
            ({cast, {dispatch_async, _C, _S, _A, _Sub, MsgId}}) ->
                MsgId =:= TargetId;
            (_) ->
                false
        end,
        queue:to_list(queue_get())
    ),
    put(?QUEUE_KEY, queue:from_list(Keep)),
    Err = beamtalk_error:with_message(beamtalk_error:new(interrupted, 'REPL'), <<"Interrupted">>),
    lists:foreach(
        fun
            ({cast, {eval_async, _E, Sub, _O}}) -> Sub ! {eval_error, Err, <<>>, []};
            ({cast, {dispatch_async, _C, _S, _A, Sub, _Id}}) -> Sub ! {eval_error, Err, <<>>, []}
        end,
        Hit
    ).

%% The session is ending with requests still queued: tell each caller instead of
%% leaving it waiting for a reply that cannot come.
-spec fail_queue() -> ok.
fail_queue() ->
    Err = beamtalk_repl_errors:session_down(<<"The session ended; reconnect.">>),
    lists:foreach(
        fun
            ({cast, {eval_async, _E, Sub, _O}}) -> Sub ! {eval_error, Err, <<>>, []};
            ({cast, {dispatch_async, _C, _S, _A, Sub, _Id}}) -> Sub ! {eval_error, Err, <<>>, []}
        end,
        queue:to_list(queue_get())
    ),
    erase(?QUEUE_KEY),
    ok.

-spec schedule_idle_timeout() -> ok.
schedule_idle_timeout() ->
    #{deadline := Deadline} = lifecycle(),
    Delay = max(0, Deadline - erlang:monotonic_time(millisecond)),
    arm_idle_timer(Delay).

%% Arm the single idle timer, cancelling any earlier one so flapping
%% attach/detach (or a busy recheck chain) never leaves duplicates alive.
-spec arm_idle_timer(non_neg_integer()) -> ok.
arm_idle_timer(Delay) ->
    cancel_idle_timer(),
    Ref = erlang:send_after(Delay, self(), session_idle_timeout),
    put(?LIFECYCLE_KEY, (lifecycle())#{timer => Ref}),
    ok.

-spec cancel_idle_timer() -> ok.
cancel_idle_timer() ->
    case lifecycle() of
        #{timer := Ref} when is_reference(Ref) ->
            _ = erlang:cancel_timer(Ref),
            put(?LIFECYCLE_KEY, (lifecycle())#{timer => undefined}),
            ok;
        _ ->
            ok
    end.

-spec idle_expired() -> boolean().
idle_expired() ->
    case lifecycle() of
        #{clients := Clients, deadline := Deadline} when
            map_size(Clients) =:= 0, is_integer(Deadline)
        ->
            erlang:monotonic_time(millisecond) >= Deadline;
        _ ->
            false
    end.

-doc """
ADR 0081: seed the eval-worker process dictionary with the session
context that session-aware primitives read.

`beamtalk_session_pid` is the shell's pid (the long-lived gen_server, not the
short-lived worker) so cross-session reads target the shell; `beamtalk_session_id`
is the protocol session id. A primitive that finds `beamtalk_session_pid =:=
undefined` (e.g. eval outside a shell-spawned worker) returns nil.

Seeded on BOTH spawn paths (synchronous eval/eval_trace and streaming
eval_async) so Session current behaves consistently regardless of eval mode.
""".
-spec seed_session_context(pid(), binary(), map()) -> ok.
seed_session_context(ShellPid, SessionId, Meta) ->
    put(beamtalk_session_pid, ShellPid),
    put(beamtalk_session_id, SessionId),
    %% Origin/debug metadata so `Session current` mints a fully-populated value
    %% (kind, peer, …) without a round-trip back to the shell.
    %% Also where a session `author` (BT-5805) is read from: see
    %% `beamtalk_refactor_support:current_author_context/0`.
    put(beamtalk_session_meta, Meta),
    ok.

-doc """
Apply pending module removals from ShellState to WorkerState.

ShellState is the gen_server state at eval_result time (may have accumulated
pending_module_removals while the worker ran).  WorkerState is the worker's
returned snapshot, based on the pre-expression state so it still has those
modules in its tracker.  We remove them here so the tracker stays consistent.

The pending_module_removals field in WorkerState is always [] (the worker
never sets it), so the returned state has a clean pending list.
""".
-spec apply_pending_removals(beamtalk_repl_state:state(), beamtalk_repl_state:state()) ->
    beamtalk_repl_state:state().
apply_pending_removals(ShellState, WorkerState) ->
    case beamtalk_repl_state:get_pending_module_removals(ShellState) of
        [] ->
            WorkerState;
        Pending ->
            Tracker = beamtalk_repl_state:get_module_tracker(WorkerState),
            NewTracker = lists:foldl(
                fun beamtalk_repl_modules:remove_module/2,
                Tracker,
                Pending
            ),
            beamtalk_repl_state:set_module_tracker(NewTracker, WorkerState)
    end.

-doc """
Apply pending module removals directly to State and clear the list.

Used when the worker exits via interrupt or crash (no WorkerState is returned).
In those paths the shell resumes using its own ShellState, so we fold the
pending list over that state's tracker and reset the list to [].
""".
-spec drain_pending_removals(beamtalk_repl_state:state()) -> beamtalk_repl_state:state().
drain_pending_removals(State) ->
    case beamtalk_repl_state:get_pending_module_removals(State) of
        [] ->
            State;
        Pending ->
            Tracker = beamtalk_repl_state:get_module_tracker(State),
            NewTracker = lists:foldl(
                fun beamtalk_repl_modules:remove_module/2,
                Tracker,
                Pending
            ),
            State1 = beamtalk_repl_state:set_module_tracker(NewTracker, State),
            beamtalk_repl_state:clear_pending_module_removals(State1)
    end.

-doc """
ADR 0081 Phase 2: apply queued session-local mutations on the success
exit path.

Reads the `pending_mutations` queue from ShellState (which accumulated the
primitive enqueues that completed before `{eval_result, …}`) and folds it over
TargetState's locals map in enqueue order, then resets the queue to `[]`.

`put`/`remove` edit a single key; `clear` empties the locals map (no
injected-key caveat now that the map is locals-only).  Mutations apply
on top of the worker's returned bindings already merged into TargetState, so a
same-line `bindings at:put:` overrides the worker's own assignment.
""".
-spec apply_pending_mutations(
    beamtalk_repl_state:state(), beamtalk_repl_state:state(), binary() | nil
) ->
    beamtalk_repl_state:state().
apply_pending_mutations(ShellState, TargetState, SessionId) ->
    Mutations = beamtalk_repl_state:get_pending_mutations(ShellState),
    fold_mutations(Mutations, TargetState, SessionId).

-doc """
ADR 0081 Phase 2: apply queued session-local mutations on the error
exit path — `put`/`remove` only.

A queued `clear` (whole-session destruction) is dropped: `Session current
clear. someTypo` should not wipe every local because the line after `clear`
failed.  `clear` applies only on the success path.  `put`/`remove` are explicit
per-key edits the user issued, independent of the failed expression, so they
take effect.
""".
-spec apply_pending_mutations_no_clear(
    beamtalk_repl_state:state(), beamtalk_repl_state:state(), binary() | nil
) ->
    beamtalk_repl_state:state().
apply_pending_mutations_no_clear(ShellState, TargetState, SessionId) ->
    Mutations = beamtalk_repl_state:get_pending_mutations(ShellState),
    Kept = [M || M <- Mutations, element(1, M) =/= clear],
    fold_mutations(Kept, TargetState, SessionId).

-doc """
ADR 0081 Phase 2: apply pending session-local mutations directly to
State and clear the queue.

Used when the worker exits via interrupt (no WorkerState is returned).  The
shell resumes using its own ShellState, so we fold the queue over that state's
locals and reset the queue to `[]`.  All ops apply (interrupt is not an error
path — the user's issued edits stand).
""".
-spec drain_pending_mutations(beamtalk_repl_state:state(), binary() | nil) ->
    beamtalk_repl_state:state().
drain_pending_mutations(State, SessionId) ->
    Mutations = beamtalk_repl_state:get_pending_mutations(State),
    fold_mutations(Mutations, State, SessionId).

-doc """
ADR 0081 Phase 2: fold a list of `{op, Key, Value}` mutations over the
locals map of State in order, then clear the pending-mutations queue.

Returns State unchanged (apart from clearing the queue) when the list is empty.
""".
-spec fold_mutations([beamtalk_repl_state:mutation()], beamtalk_repl_state:state(), binary() | nil) ->
    beamtalk_repl_state:state().
fold_mutations([], State, _SessionId) ->
    %% Always reset the queue, even when empty, so the shell returns to idle with
    %% a clean slate regardless of which fold path ran.
    beamtalk_repl_state:clear_pending_mutations(State);
fold_mutations(Mutations, State, SessionId) ->
    Bindings0 = beamtalk_repl_state:get_bindings(State),
    Bindings1 = lists:foldl(
        fun(Mutation, Acc) -> apply_one_mutation(Mutation, Acc, SessionId) end,
        Bindings0,
        Mutations
    ),
    State1 = beamtalk_repl_state:set_bindings(Bindings1, State),
    beamtalk_repl_state:clear_pending_mutations(State1).

-doc """
Apply a single {op, Key, Value} mutation to a locals map.

Each binding mutation also emits a typed, session-scoped `BindingChanged`
so the `bindings` push stream refreshes on `bindings at:put:` / `removeKey:` /
`clear` — not just on `:=` assignment — restoring the coarse refresh the retired
`beamtalk_bindings_events` channel provided. `put` carries the new value; `remove`
and `clear` carry `nil`; `clear` announces one event per local being removed.
""".
-spec apply_one_mutation(beamtalk_repl_state:mutation(), map(), binary() | nil) -> map().
apply_one_mutation({put, Key, Value}, Bindings, SessionId) ->
    beamtalk_repl_eval:announce_binding_changed(Key, Value, SessionId),
    Bindings#{Key => Value};
apply_one_mutation({remove, Key, _}, Bindings, SessionId) ->
    beamtalk_repl_eval:announce_binding_changed(Key, nil, SessionId),
    maps:remove(Key, Bindings);
apply_one_mutation({clear, _, _}, Bindings, SessionId) ->
    announce_bindings_cleared(SessionId, maps:keys(Bindings)),
    #{}.

-doc """
Announce a `BindingChanged` (value `nil`) for each cleared local so push
consumers refresh. One event per key keeps each announcement well-formed and lets
the LiveView's session filter route it; an empty session announces nothing.
""".
-spec announce_bindings_cleared(binary() | nil, [atom()]) -> ok.
announce_bindings_cleared(SessionId, Keys) ->
    lists:foreach(
        fun(Key) -> beamtalk_repl_eval:announce_binding_changed(Key, nil, SessionId) end,
        Keys
    ).

-doc """
Dispatch eval result to sync caller or async subscriber. A trace-mode
subscriber (`{async_trace, Subscriber}`) gets its success as
`{eval_trace_done, Steps, Output, Warnings}`, so it can tell trace steps from
a plain value.
""".
reply_eval({async, Subscriber}, Msg) ->
    Subscriber ! Msg,
    ok;
reply_eval({async_trace, Subscriber}, {eval_done, Steps, Output, Warnings}) ->
    Subscriber ! {eval_trace_done, Steps, Output, Warnings},
    ok;
reply_eval({async_trace, Subscriber}, Msg) ->
    Subscriber ! Msg,
    ok;
reply_eval(From, {eval_done, Value, Output, Warnings}) ->
    gen_server:reply(From, {ok, Value, Output, Warnings});
reply_eval(From, {eval_error, Reason, Output, Warnings}) ->
    gen_server:reply(From, {error, Reason, Output, Warnings});
%% Connected-session `Program exit:` — surface the status to the caller,
%% which encodes it for the connecting client before the session shell stops.
reply_eval(From, {eval_script_exit, Code, Output, Warnings}) ->
    gen_server:reply(From, {script_exit, Code, Output, Warnings}).
