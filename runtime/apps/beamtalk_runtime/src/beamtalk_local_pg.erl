%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_local_pg).

%%% **DDD Context:** Runtime Context

-moduledoc """
The node-local `pg` scope for the runtime's own process groups (BT-5729).

`pg` synchronises a scope with the scope of the **same name** on every
connected node: at connect each side sends the other its whole membership, and
every later join and leave is broadcast. The runtime's class group
(`beamtalk_classes`) and spawn-family supervisor-instance group
(`beamtalk_supervisor_instances`) are read node-locally only (BT-5192), so in
`pg`'s default scope that replication bought nothing and cost
O(classes × peers) memory and connect-time sync on every node.

This scope's name is unique to the running VM, so no peer runs a scope of the
same name and nothing is ever replicated: `pg`'s discovery messages to
`{Scope, Peer}` find no process and are dropped. Members are this node's
processes only, and `pg` still removes a member when it exits.

## Who owns the scope

The scope runs as a `temporary` child of kernel's `kernel_safe_sup`, the
supervisor OTP itself uses for the default `pg` scope (`kernel`'s `start_pg`).
That owner outlives every caller and every start and stop of the
`beamtalk_runtime` application, so the scope never dies with the process that
first needed it (a class gen_server, a REPL shell, a test fixture), and it is
the same owner whether or not the application is running. As a `temporary`
child it is never restarted by the supervisor, so a scope that keeps crashing
cannot exhaust `kernel_safe_sup`'s restart intensity; the next
`ensure_started/0` (every class start and every supervisor-instance start
calls it) starts it again.

A restarted scope is empty: every class and supervisor instance that had
joined is no longer listed until it starts again. `pg` scopes do not crash in
normal operation, so this is not recovered automatically; a restart under a
name chosen earlier logs a warning that says so.

## The name, and why choosing it is race-free

The name is `beamtalk_local_pg_<hex>`, the hex a hash of random bytes
(`rand:bytes/1`, whose state is seeded from the system time in nanoseconds,
the node and the process) together with the host name, the OS pid, the node
name, the system time and the time offset. Nothing in it is shared by two VMs:
two containers with the same host name and OS pid still get different names
(`erlang:system_info(start_time)` is not used: it is the same constant in
every VM).

It is chosen only inside the child's start function (`start_link/0`), which
`kernel_safe_sup` runs in its own process, one `start_child/2` at a time, and
only once per child id: a second concurrent `start_child/2` gets
`{already_started, Pid}`. The name is stored in `persistent_term` before the
scope starts and kept for the life of the VM, so a later start reuses it.

## Reads have no side effects

`whereis_scope/0` and `local_members/1` never start anything: with no scope
they answer `undefined` and `[]`. `ensure_started/0`, `join/2` and `scope/0`
start the scope when needed. Only this module names the scope.
""".

-include_lib("kernel/include/logger.hrl").

-export([
    scope/0,
    ensure_started/0,
    ensure_default_started/0,
    start/0,
    stop/0,
    whereis_scope/0,
    join/2,
    leave/2,
    local_members/1,
    start_link/0
]).

-define(SCOPE_KEY, {?MODULE, scope}).
%% Set by `stop/0` so the next start does not warn about a deliberate stop.
-define(STOPPED_KEY, {?MODULE, stopped}).
-define(OWNER, kernel_safe_sup).
%% Tries `start_child/0` makes before giving up on a stale child.
-define(START_ATTEMPTS, 3).

-doc "This VM's node-local `pg` scope name, starting the scope if needed.".
-spec scope() -> atom().
scope() ->
    ok = ensure_started(),
    persistent_term:get(?SCOPE_KEY).

-doc """
Start the scope unless it is already running. Idempotent and safe to call
concurrently; the scope is owned by `kernel_safe_sup`, never by the caller.
""".
-spec ensure_started() -> ok.
ensure_started() ->
    case whereis_scope() of
        undefined ->
            case start_child() of
                {ok, _Pid} -> ok;
                {error, {already_started, _Pid}} -> ok
            end;
        _Pid ->
            ok
    end.

-doc """
Start `pg`'s default scope, unlinked from the caller, unless it is already
running. The default scope holds the groups that are not node-local
(`beamtalk_repl_shells`); `beamtalk_bootstrap` and the REPL shell call this
before joining it.
""".
-spec ensure_default_started() -> ok.
ensure_default_started() ->
    case whereis(pg) of
        undefined ->
            case pg:start(pg) of
                {ok, _Pid} -> ok;
                {error, {already_started, _}} -> ok
            end;
        _Pid ->
            ok
    end.

-doc """
Start the scope and say whether this call started it: `{ok, Pid}`, or
`{error, {already_started, Pid}}` when it was already running. For a test
fixture that stops only what it started (`stop/0`).
""".
-spec start() -> {ok, pid()} | {error, {already_started, pid()}}.
start() ->
    case whereis_scope() of
        undefined -> start_child();
        Pid -> {error, {already_started, Pid}}
    end.

-doc """
Stop the scope (a test fixture's teardown). Every membership in it is lost;
the name is kept, so the next start reuses it.
""".
-spec stop() -> ok.
stop() ->
    case supervisor:terminate_child(?OWNER, ?MODULE) of
        ok ->
            %% Only a stop that really stopped a child is deliberate; with
            %% nothing running, a later crash must still warn.
            persistent_term:put(?STOPPED_KEY, true),
            ok;
        {error, not_found} ->
            ok
    end.

-doc "The scope process, or `undefined` if it is not running. Starts nothing.".
-spec whereis_scope() -> pid() | undefined.
whereis_scope() ->
    case persistent_term:get(?SCOPE_KEY, undefined) of
        undefined -> undefined;
        Scope -> whereis(Scope)
    end.

-doc "Join `Pid` (a local process) to `Group`, starting the scope if needed.".
-spec join(pg:group(), pid()) -> ok.
join(Group, Pid) ->
    pg:join(scope(), Group, Pid).

-doc """
Remove `Pid` from `Group`. `not_joined` when it is not a member, including
when the scope is not running.
""".
-spec leave(pg:group(), pid()) -> ok | not_joined.
leave(Group, Pid) ->
    case whereis_scope() of
        undefined -> not_joined;
        _ -> pg:leave(persistent_term:get(?SCOPE_KEY), Group, Pid)
    end.

-doc """
This node's members of `Group`. `[]` when the scope has never started or is
not running; starts nothing.
""".
-spec local_members(pg:group()) -> [pid()].
local_members(Group) ->
    case persistent_term:get(?SCOPE_KEY, undefined) of
        undefined -> [];
        Scope -> pg:get_local_members(Scope, Group)
    end.

-doc """
The child's start function, run by `kernel_safe_sup` (see the moduledoc for
why that makes choosing the name race-free). Not for direct use.
""".
-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() ->
    Scope =
        case persistent_term:get(?SCOPE_KEY, undefined) of
            undefined ->
                _ = persistent_term:erase(?STOPPED_KEY),
                New = new_scope_name(),
                persistent_term:put(?SCOPE_KEY, New),
                New;
            Existing ->
                case persistent_term:erase(?STOPPED_KEY) of
                    true -> ok;
                    false -> warn_restarted(Existing)
                end,
                Existing
        end,
    pg:start_link(Scope).

%% A scope that stopped without `stop/0` (it crashed or was killed) comes back
%% empty: say so. When the owner still listed the dead scope, removing it
%% (`start_child/0`) also leaves a `shutdown_error` supervisor report for
%% `beamtalk_local_pg` just before this warning; both describe the same earlier
%% death, and the scope running now is healthy.
warn_restarted(Existing) ->
    ?LOG_WARNING(
        "Node-local pg scope ~p (re)started: class and supervisor-instance "
        "registrations made before it stopped are lost until those processes "
        "start again",
        [Existing],
        #{domain => [beamtalk, runtime]}
    ).

%%====================================================================
%% Internal
%%====================================================================

%% Start the scope under `kernel_safe_sup`, or find the one already running.
%%
%% Once the scope dies, `whereis_scope/0` answers `undefined` at once, but the
%% owner drops the temporary child only when it handles the scope's 'EXIT',
%% which can arrive after another caller's `start_child/2`. Until then
%% `start_child/2` answers `{already_started, DeadPid}`, and a caller told `ok`
%% would get `noproc` from its `pg:join`. So a dead pid is removed with
%% `terminate_child/2` and the start is retried, a bounded number of times.
%% `terminate_child/2` is synchronous; for a temporary child whose process is
%% already gone it logs a `shutdown_error` supervisor report (the exit reason
%% it collects, e.g. `killed`) and then deletes the spec. That report, like
%% the `warn_restarted/1` warning that follows, describes the earlier death,
%% not a new failure.
%%
%% The whole sequence runs under a node-local lock: with every starter
%% serialised, the child `terminate_child/2` removes can only be the dead one,
%% never a scope another caller has just started. Its first step re-checks
%% `whereis_scope/0`, so a caller that waited for the lock while another
%% started the scope finds that scope instead of going to the supervisor.
%%
%% The lock is `global:trans/3` on this node only, not `beamtalk_fifo_lock`:
%% that lock's ETS table is created by `beamtalk_runtime_app` and owned by the
%% application master, but this module must work with the application stopped
%% and on bare test nodes (classes and supervisor instances start the scope
%% from there too). `global` is part of `kernel` and always running.
-spec start_child() -> {ok, pid()} | {error, {already_started, pid()}}.
start_child() ->
    global:trans(
        {{?MODULE, start}, self()},
        fun() ->
            case whereis_scope() of
                undefined -> start_child(?START_ATTEMPTS);
                Pid -> {error, {already_started, Pid}}
            end
        end,
        [node()]
    ).

start_child(Attempts) ->
    case supervisor:start_child(?OWNER, child_spec()) of
        {ok, Pid} ->
            {ok, Pid};
        {error, {already_started, Pid}} = Already ->
            case is_process_alive(Pid) of
                true ->
                    Already;
                false when Attempts > 1 ->
                    _ = supervisor:terminate_child(?OWNER, ?MODULE),
                    start_child(Attempts - 1);
                false ->
                    erlang:error({scope_not_started, {stale_child, Pid}})
            end;
        {error, Reason} ->
            erlang:error({scope_not_started, Reason})
    end.

child_spec() ->
    #{
        id => ?MODULE,
        start => {?MODULE, start_link, []},
        restart => temporary,
        shutdown => 5000,
        type => worker,
        modules => [pg]
    }.

-spec new_scope_name() -> atom().
new_scope_name() ->
    {ok, Host} = inet:gethostname(),
    Seed = term_to_binary({
        rand:bytes(16),
        Host,
        os:getpid(),
        node(),
        erlang:system_time(),
        erlang:time_offset()
    }),
    <<Prefix:8/binary, _/binary>> = erlang:md5(Seed),
    Hex = binary:encode_hex(Prefix, lowercase),
    % elp:fixme W0023 intentional atom creation: one atom per VM
    binary_to_atom(<<"beamtalk_local_pg_", Hex/binary>>, utf8).
