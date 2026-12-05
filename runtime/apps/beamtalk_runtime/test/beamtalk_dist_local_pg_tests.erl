%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_dist_local_pg_tests).

%%% **DDD Context:** Runtime Context

-moduledoc """
Tests for the node-local `pg` scope's lifecycle and name (BT-5729), run on a
throwaway peer node: each test stops the peer's scope and forgets its name, which would drop every class registration on
a shared test node.

1. The scope outlives the process that first started it, even when that
   process crashes (before: `ensure_started/0` linked the scope to its caller,
   so a crashing class gen_server or shell took the scope with it; now
   `kernel_safe_sup` owns it).
2. Choosing the name is race-free and not reproducible: 50 processes asking at
   once all get one name, one scope runs under it, and it differs from the
   name the same VM chose before (before: the name was a hash of the host
   name, OS pid and `erlang:system_info(start_time)`, a constant, so the same
   VM, or any VM with the same host name and OS pid, got the same name).
3. A scope that `kernel_safe_sup` still lists after it died is replaced
   (before: `start_child/2` answered `{already_started, DeadPid}`, so
   `ensure_started/0` said `ok` and the caller's `pg:join` exited `noproc`).
   The test makes the window permanent by unlinking the scope from its owner
   before killing it, so the owner never hears of the death.
""".

-include_lib("eunit/include/eunit.hrl").

-export([
    crashing_first_caller/0,
    concurrent_first_callers/0,
    killed_scope_comes_back/0,
    stale_child_is_replaced/0
]).

%% The `persistent_term` key `beamtalk_local_pg` caches the name under.
-define(SCOPE_KEY, {beamtalk_local_pg, scope}).

setup() ->
    {ok, Peer, PeerNode} = beamtalk_dist_test_helper:start_peer("bt5729_local_pg"),
    {Peer, PeerNode}.

cleanup({Peer, _PeerNode}) ->
    beamtalk_dist_test_helper:stop_peer(Peer).

local_pg_test_() ->
    {timeout, 60,
        {setup, fun setup/0, fun cleanup/1, fun({_Peer, PeerNode}) ->
            [
                {"the scope survives a crashing first caller", fun() ->
                    ?assertEqual(alive, rpc:call(PeerNode, ?MODULE, crashing_first_caller, []))
                end},
                {"concurrent first callers agree on one fresh name", fun() ->
                    {Old, Names, Registered} =
                        rpc:call(PeerNode, ?MODULE, concurrent_first_callers, []),
                    ?assertMatch([_], lists:usort(Names)),
                    [New] = lists:usort(Names),
                    ?assertNotEqual(Old, New),
                    ?assert(is_pid(Registered))
                end},
                {"a killed scope comes back under the same name and owner", fun() ->
                    {Name, Name, Owner, Owner} =
                        rpc:call(PeerNode, ?MODULE, killed_scope_comes_back, []),
                    ?assert(is_pid(Owner))
                end},
                {"a dead scope its owner still lists is replaced", fun() ->
                    ?assertEqual(
                        {ok, ok, alive, [joined], ok, alive},
                        rpc:call(PeerNode, ?MODULE, stale_child_is_replaced, [])
                    )
                end}
            ]
        end}}.

%%====================================================================
%% Run on the peer
%%====================================================================

-doc """
Stop the scope, start it again from a process that then crashes, and report
whether the scope is still running half a second later.
""".
-spec crashing_first_caller() -> alive | dead.
crashing_first_caller() ->
    stop_scope(),
    Parent = self(),
    {Caller, CallerRef} = spawn_monitor(fun() ->
        ok = beamtalk_local_pg:ensure_started(),
        Parent ! {started, beamtalk_local_pg:whereis_scope()},
        receive
            crash -> exit(crash)
        end
    end),
    Scope =
        receive
            {started, S} -> S
        end,
    ScopeRef = monitor(process, Scope),
    Caller ! crash,
    receive
        {'DOWN', CallerRef, process, Caller, crash} -> ok
    end,
    %% The caller's exit signal reaches a linked scope independently of the
    %% 'DOWN' above, so give it time to arrive.
    receive
        {'DOWN', ScopeRef, process, Scope, _} -> dead
    after 500 -> alive
    end.

-doc """
Stop the scope, forget its name, and have 50 processes ask for the name and
start the scope at once. Returns the old name, every name they got, and the
process registered under the name.
""".
-spec concurrent_first_callers() -> {atom(), [atom()], pid() | undefined}.
concurrent_first_callers() ->
    Old = beamtalk_local_pg:scope(),
    stop_scope(),
    persistent_term:erase(?SCOPE_KEY),
    Parent = self(),
    Pids = [
        spawn(fun() ->
            ok = beamtalk_local_pg:ensure_started(),
            Parent ! {name, self(), beamtalk_local_pg:scope()}
        end)
     || _ <- lists:seq(1, 50)
    ],
    Names = [
        receive
            {name, P, N} -> N
        end
     || P <- Pids
    ],
    {Old, Names, whereis(hd(Names))}.

-doc """
Kill the scope; the next `ensure_started/0` brings it back. Returns the name
before and after, and the scope's owner (first `$ancestors` entry) before and
after: `kernel_safe_sup` both times.
""".
-spec killed_scope_comes_back() -> {atom(), atom(), pid(), pid()}.
killed_scope_comes_back() ->
    ok = beamtalk_local_pg:ensure_started(),
    Name = beamtalk_local_pg:scope(),
    Scope = beamtalk_local_pg:whereis_scope(),
    Owner = owner(Scope),
    Ref = monitor(process, Scope),
    exit(Scope, kill),
    receive
        {'DOWN', Ref, process, Scope, killed} -> ok
    end,
    ok = beamtalk_local_pg:ensure_started(),
    {Name, beamtalk_local_pg:scope(), Owner, owner(beamtalk_local_pg:whereis_scope())}.

-doc """
Leave `kernel_safe_sup` holding a dead scope pid, then ask for the scope:
first through `ensure_started/0` and a join, then (stale again) through
`start/0`. Returns what each step answered.
""".
-spec stale_child_is_replaced() -> tuple().
stale_child_is_replaced() ->
    Dead1 = leave_stale_child(),
    Ensure = beamtalk_local_pg:ensure_started(),
    Join =
        try beamtalk_local_pg:join(bt5729_stale, self()) of
            ok -> ok
        catch
            exit:Reason -> {exit, Reason}
        end,
    Live1 = liveness(beamtalk_local_pg:whereis_scope(), Dead1),
    Members = [joined || Pid <- beamtalk_local_pg:local_members(bt5729_stale), Pid =:= self()],
    Dead2 = leave_stale_child(),
    Start =
        case beamtalk_local_pg:start() of
            {ok, Pid2} when Pid2 =/= Dead2 -> ok;
            Other -> Other
        end,
    Live2 = liveness(beamtalk_local_pg:whereis_scope(), Dead2),
    {Ensure, Join, Live1, Members, Start, Live2}.

%% Unlink a freshly started scope from kernel_safe_sup, then kill it: the owner
%% never gets its 'EXIT', so it keeps listing the dead pid as the running child.
%% Starts from a clean child list so an earlier step's leftover stale child
%% cannot affect this one.
leave_stale_child() ->
    _ = supervisor:terminate_child(kernel_safe_sup, beamtalk_local_pg),
    ok = beamtalk_local_pg:ensure_started(),
    Scope = beamtalk_local_pg:whereis_scope(),
    Sup = whereis(kernel_safe_sup),
    _ = sys:replace_state(Scope, fun(State) ->
        true = unlink(Sup),
        State
    end),
    Ref = monitor(process, Scope),
    exit(Scope, kill),
    receive
        {'DOWN', Ref, process, Scope, killed} -> ok
    end,
    {beamtalk_local_pg, Scope, worker, _} =
        lists:keyfind(beamtalk_local_pg, 1, supervisor:which_children(kernel_safe_sup)),
    Scope.

liveness(Pid, Dead) when is_pid(Pid), Pid =/= Dead ->
    case is_process_alive(Pid) of
        true -> alive;
        false -> dead
    end;
liveness(Other, _Dead) ->
    Other.

owner(Pid) ->
    {dictionary, D} = process_info(Pid, dictionary),
    %% proc_lib records a registered parent by name.
    [kernel_safe_sup | _] = proplists:get_value('$ancestors', D),
    whereis(kernel_safe_sup).

stop_scope() ->
    ok = beamtalk_local_pg:stop().
