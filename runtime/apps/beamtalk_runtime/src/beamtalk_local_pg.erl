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

This scope's name is unique to the running VM (`scope/0`), so no peer runs a
scope of the same name and nothing is ever replicated: `pg`'s discovery
messages to `{Scope, Peer}` find no process and are dropped. Members are this
node's processes only, and `pg` still removes a member when it exits.

The name is derived, not random, so every process that asks for it before
the scope starts gets the same atom with no coordination: it hashes the host
name, the OS pid and the VM's start time, which together tell apart every VM
that could ever connect to this one. It is cached in `persistent_term`.

Only this module names the scope: join, leave and read through it.
""".

-export([
    scope/0,
    ensure_started/0,
    start/0,
    whereis_scope/0,
    join/2,
    leave/2,
    local_members/1
]).

-define(SCOPE_KEY, {?MODULE, scope}).

-doc "This VM's node-local `pg` scope name (an atom no other VM uses).".
-spec scope() -> atom().
scope() ->
    case persistent_term:get(?SCOPE_KEY, undefined) of
        undefined ->
            Scope = derive_scope(),
            %% Every racer derives the same atom; a repeated equal `put` is a no-op.
            persistent_term:put(?SCOPE_KEY, Scope),
            Scope;
        Scope ->
            Scope
    end.

-doc """
Start the scope, linked to the caller, unless it is already running.
Idempotent; a concurrent start that loses the race is fine.
""".
-spec ensure_started() -> ok.
ensure_started() ->
    case whereis_scope() of
        undefined ->
            case pg:start_link(scope()) of
                {ok, _Pid} -> ok;
                {error, {already_started, _}} -> ok
            end;
        _Pid ->
            ok
    end.

-doc """
Start the scope unlinked (a test fixture that must not tie the scope to its
own short-lived process). `pg:start/1`'s result.
""".
-spec start() -> {ok, pid()} | {error, {already_started, pid()}}.
start() ->
    pg:start(scope()).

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
%% Internal
%%====================================================================

-spec derive_scope() -> atom().
derive_scope() ->
    {ok, Host} = inet:gethostname(),
    Seed = term_to_binary({Host, os:getpid(), erlang:system_info(start_time)}),
    <<Prefix:8/binary, _/binary>> = erlang:md5(Seed),
    Hex = binary:encode_hex(Prefix, lowercase),
    % elp:fixme W0023 intentional atom creation: one atom per VM
    binary_to_atom(<<"beamtalk_local_pg_", Hex/binary>>, utf8).
