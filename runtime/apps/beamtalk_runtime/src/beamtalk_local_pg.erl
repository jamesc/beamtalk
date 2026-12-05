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
supervisor kernel keeps for children that must not take the node down.
That owner outlives every caller and every start and stop of the
`beamtalk_runtime` application, so the scope never dies with the process that
first needed it (a class gen_server, a REPL shell, a test fixture), and it is
the same owner whether or not the application is running. As a `temporary`
child it is never restarted by the supervisor, so a scope that keeps crashing
cannot exhaust `kernel_safe_sup`'s restart intensity; the next
`ensure_started/0` (every class start and every supervisor-instance start
calls it) starts it again.

`kernel_safe_sup` is internal to kernel, not a documented API. This module
depends on it being a registered `supervisor` that accepts `start_child/2`
of a `temporary` child; `beamtalk_dist_local_pg_tests` checks that, so an OTP upgrade that changes it
fails there by name (BT-5816).

Each start adds the child under an id of its own (`{beamtalk_local_pg, scope,
Ref}`). When the scope dies, its name is free at once, but the owner drops the
dead child only when it handles the scope's `'EXIT'`, which can come after
the next start. Under a fixed id that next start would answer
`{already_started, DeadPid}`; under a fresh id it starts the new scope, and
the dead entry goes when the `'EXIT'` arrives (an owner that never got the
`'EXIT'`, which only a test that unlinks the scope arranges, keeps listing it). So no starter removes another
starter's child and none waits for one: two concurrent starts both reach
`pg:start_link/1` (one at a time, in the owner), the second finds the name
taken and answers `{already_started, Pid}` with the first's scope (BT-5816).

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
`kernel_safe_sup` runs in its own process, one `start_child/2` at a time: the
first start chooses it, and every later one (a concurrent start, or a start
after the scope died) finds it chosen. The name is stored in `persistent_term`
before the scope starts and kept for the life of the VM, so a later start
reuses it.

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
    owns_default_scope/0,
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
Start `pg`'s default scope unless it is already running. The default scope
holds the groups that are not node-local (`beamtalk_repl_shells`);
`beamtalk_bootstrap` and the REPL shell call this before joining it. Like
this module's own scope, it runs as a `temporary` child of `kernel_safe_sup`
(BT-5816), never linked to the caller, and the next call starts it again if
it died. With the `start_pg` kernel parameter set, kernel owns the default
scope (a `permanent` child) and restarts it itself: this starts nothing
then, since a scope registered here first would make every one of kernel's
restarts fail with `already_started` until its supervisor gave up.
So `ok` there does not mean the scope is running: while kernel restarts it,
a following `pg:join(pg, ...)` can exit `noproc`.
""".
-spec ensure_default_started() -> ok.
ensure_default_started() ->
    case {whereis(pg), application:get_env(kernel, start_pg)} of
        {undefined, {ok, true}} ->
            ok;
        {undefined, _} ->
            case start_owned(default_pg, {pg, start_link, []}) of
                {ok, _Pid} -> ok;
                {error, {already_started, _}} -> ok
            end;
        {_Pid, _} ->
            ok
    end.

-doc """
Whether the running default `pg` scope is one `ensure_default_started/0`
started (rather than kernel's own, or none). For a test fixture that stops
only what it started.
""".
-spec owns_default_scope() -> boolean().
owns_default_scope() ->
    Pg = whereis(pg),
    is_pid(Pg) andalso
        lists:any(
            fun
                ({{?MODULE, default_pg, _}, Pid, _, _}) -> Pid =:= Pg;
                (_) -> false
            end,
            supervisor:which_children(?OWNER)
        ).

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
the name is kept, so the next start reuses it. Best-effort under a concurrent
crash and start: if the scope dies on its own just before this stops it and
another caller starts a new one meanwhile, that start reads the crash as this
stop (no warning), and this answers `ok` with the new scope running.
""".
-spec stop() -> ok.
stop() ->
    Scope = whereis_scope(),
    %% Matched by pid, not id, so a scope started under another id (an
    %% earlier version of this module's fixed `beamtalk_local_pg`) is found too.
    case
        [
            Id
         || {Id, Pid, _, _} <- supervisor:which_children(?OWNER),
            is_pid(Pid),
            Pid =:= Scope
        ]
    of
        [Id] ->
            %% Marked before the scope goes, so a start racing this stop
            %% (it runs in the owner, after `terminate_child/2`) sees the
            %% stop and does not warn. Only a stop that really stopped a
            %% child is deliberate: with nothing stopped, a later crash must
            %% still warn.
            WasMarked = persistent_term:get(?STOPPED_KEY, false),
            persistent_term:put(?STOPPED_KEY, true),
            case supervisor:terminate_child(?OWNER, Id) of
                ok ->
                    ok;
                {error, not_found} when not WasMarked ->
                    %% Nothing stopped here; a concurrent stop that did
                    %% keeps the mark it set.
                    _ = persistent_term:erase(?STOPPED_KEY),
                    ok;
                {error, not_found} ->
                    ok
            end;
        [] ->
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
-spec join(term(), pid()) -> ok.
join(Group, Pid) ->
    pg:join(scope(), Group, Pid).

-doc """
Remove `Pid` from `Group`. `not_joined` when it is not a member, including
when the scope is not running.
""".
-spec leave(term(), pid()) -> ok | not_joined.
leave(Group, Pid) ->
    case whereis_scope() of
        undefined -> not_joined;
        _ -> pg:leave(persistent_term:get(?SCOPE_KEY), Group, Pid)
    end.

-doc """
This node's members of `Group`. `[]` when the scope has never started or is
not running; starts nothing.
""".
-spec local_members(term()) -> [pid()].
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
    {Scope, Fresh} =
        case persistent_term:get(?SCOPE_KEY, undefined) of
            undefined ->
                New = new_scope_name(),
                persistent_term:put(?SCOPE_KEY, New),
                {New, true};
            Existing ->
                {Existing, false}
        end,
    case pg:start_link(Scope) of
        {ok, _Pid} = Started ->
            %% Only a start that started the scope says why it was down: a
            %% concurrent start that found it running answers
            %% `{already_started, Pid}` below and says nothing.
            Stopped = persistent_term:erase(?STOPPED_KEY),
            case Fresh orelse Stopped of
                true -> ok;
                false -> warn_restarted(Scope)
            end,
            Started;
        Other ->
            Other
    end.

%% A scope that stopped without `stop/0` (it crashed or was killed) comes back
%% empty: say so. The scope running now is healthy.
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

%% Start the scope under `kernel_safe_sup`, or find the one already running
%% (`{already_started, Pid}`). No lock and no retry: see the moduledoc for why
%% a fresh child id per start makes a dead child the owner still lists harmless
%% (BT-5816).
-spec start_child() -> {ok, pid()} | {error, {already_started, pid()}}.
start_child() ->
    case start_owned(scope, {?MODULE, start_link, []}) of
        {ok, Pid} -> {ok, Pid};
        {error, {already_started, _Pid}} = Already -> Already;
        {error, Reason} -> erlang:error({scope_not_started, Reason})
    end.

%% Add `Start` as a `temporary` child of `kernel_safe_sup` under an id of its
%% own (`{beamtalk_local_pg, Kind, Ref}`), so a dead child the owner has not
%% dropped yet never answers for the new start.
-spec start_owned(scope | default_pg, {module(), atom(), [term()]}) ->
    {ok, pid()} | {error, term()}.
start_owned(Kind, Start) ->
    supervisor:start_child(?OWNER, #{
        id => {?MODULE, Kind, make_ref()},
        start => Start,
        restart => temporary,
        shutdown => 5000,
        type => worker,
        modules => [pg]
    }).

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
