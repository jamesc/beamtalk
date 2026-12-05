%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_local_pg).
-behaviour(gen_server).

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

This scope's name is unique to the running VM (`scope/0`), so no peer runs a
scope of the same name and nothing is ever replicated: `pg`'s discovery
messages to `{Scope, Peer}` find no process and are dropped. Members are this
node's processes only, and `pg` still removes a member when it exits.

## The name, and why choosing it is race-free

The name is `beamtalk_local_pg_<hex>`, the hex a hash of random bytes
(`rand:bytes/1`, whose state is seeded from the system time in nanoseconds,
the node and the process) together with the host name, the OS pid, the node
name, the system time and the time offset. Nothing in it is shared by two VMs:
two containers with the same host name and the same OS pid still get
different names. (`erlang:system_info(start_time)` is not used: it is the same
constant in every VM.)

Only one process ever chooses it: the anchor, a small `gen_server` registered
locally as `beamtalk_local_pg`. Registering a name is atomic, so when two
processes start the anchor at once exactly one start succeeds; the other gets
`{already_started, Pid}`. The winner chooses the name in `init/1` and stores
it in `persistent_term` before `init/1` returns. A caller that finds no name
there asks the anchor (`gen_server:call/3`), and a call is only served after
`init/1` has finished, so every caller gets the one name. The name stays in
`persistent_term` for the life of the VM; a restarted anchor reuses it.

## Who owns the scope

The scope process is linked to the anchor only, never to the process that
first needed it (a class gen_server, a REPL shell, a test fixture): the anchor
is started unlinked from its caller (`gen_server:start/4`), so the scope
outlives whoever triggered it. The anchor traps exits: if the scope stops, the
anchor stays and the next `ensure_started/0` starts the scope again.

Only this module names the scope: join, leave and read through it.
""".

-export([
    scope/0,
    ensure_started/0,
    ensure_default_started/0,
    start/0,
    whereis_scope/0,
    join/2,
    leave/2,
    local_members/1
]).

%% gen_server callbacks
-export([init/1, handle_call/3, handle_cast/2, handle_info/2]).

-define(SCOPE_KEY, {?MODULE, scope}).

-doc "This VM's node-local `pg` scope name (an atom no other VM uses).".
-spec scope() -> atom().
scope() ->
    case persistent_term:get(?SCOPE_KEY, undefined) of
        undefined ->
            ok = ensure_anchor(),
            gen_server:call(?MODULE, scope, infinity);
        Scope ->
            Scope
    end.

-doc """
Start the scope unless it is already running. The scope is owned by the
anchor, not by the caller, so it survives the caller's exit. Idempotent and
safe to call concurrently.
""".
-spec ensure_started() -> ok.
ensure_started() ->
    case whereis_scope() of
        undefined ->
            ok = ensure_anchor(),
            gen_server:call(?MODULE, ensure_scope, infinity);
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
Start the scope if it is not running (as `ensure_started/0`) and say whether
this call started it: `{ok, Pid}`, or `{error, {already_started, Pid}}` when
it was already running. For a test fixture that stops only what it started.
""".
-spec start() -> {ok, pid()} | {error, {already_started, pid()}}.
start() ->
    case whereis_scope() of
        undefined ->
            ok = ensure_started(),
            {ok, whereis_scope()};
        Pid ->
            {error, {already_started, Pid}}
    end.

-doc "The scope process, or `undefined` if it is not running.".
-spec whereis_scope() -> pid() | undefined.
whereis_scope() ->
    whereis(scope()).

-doc "Join `Pid` (a local process) to `Group` in the node-local scope.".
-spec join(atom(), pid()) -> ok.
join(Group, Pid) ->
    pg:join(scope(), Group, Pid).

-doc "Remove `Pid` from `Group` in the node-local scope.".
-spec leave(atom(), pid()) -> ok | not_joined.
leave(Group, Pid) ->
    pg:leave(scope(), Group, Pid).

-doc """
This node's members of `Group`. `[]` when the scope is not running
(`pg:get_local_members/2` returns `[]` for an unstarted scope).
""".
-spec local_members(atom()) -> [pid()].
local_members(Group) ->
    pg:get_local_members(scope(), Group).

%%====================================================================
%% Anchor
%%====================================================================

-spec ensure_anchor() -> ok.
ensure_anchor() ->
    case whereis(?MODULE) of
        undefined ->
            case gen_server:start({local, ?MODULE}, ?MODULE, [], []) of
                {ok, _Pid} -> ok;
                {error, {already_started, _}} -> ok
            end;
        _Pid ->
            ok
    end.

-doc false.
init([]) ->
    logger:set_process_metadata(#{domain => [beamtalk, runtime]}),
    process_flag(trap_exit, true),
    Scope =
        case persistent_term:get(?SCOPE_KEY, undefined) of
            undefined ->
                New = new_scope_name(),
                persistent_term:put(?SCOPE_KEY, New),
                New;
            Existing ->
                Existing
        end,
    ok = start_scope(Scope),
    {ok, Scope}.

-doc false.
handle_call(scope, _From, Scope) ->
    {reply, Scope, Scope};
handle_call(ensure_scope, _From, Scope) ->
    {reply, start_scope(Scope), Scope}.

-doc false.
handle_cast(_Msg, Scope) ->
    {noreply, Scope}.

-doc false.
%% The scope stopped (or a stray link exited): keep running; the next
%% `ensure_started/0` starts the scope again.
handle_info({'EXIT', _Pid, _Reason}, Scope) ->
    {noreply, Scope};
handle_info(_Msg, Scope) ->
    {noreply, Scope}.

-spec start_scope(atom()) -> ok.
start_scope(Scope) ->
    case whereis(Scope) of
        undefined ->
            case pg:start_link(Scope) of
                {ok, _Pid} -> ok;
                {error, {already_started, _}} -> ok
            end;
        _Pid ->
            ok
    end.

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
