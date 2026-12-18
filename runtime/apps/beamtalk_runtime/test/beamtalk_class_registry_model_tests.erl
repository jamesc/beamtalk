%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%% **DDD Context:** Object System Context

-module(beamtalk_class_registry_model_tests).

-moduledoc """
ADR 0162 phase 0 (BT-6422): a MEASUREMENT module, not for merging. It calls
PropEr directly, which decision 1 allows only in `beamtalk_test_model`.

The throwaway class-registry model of ADR 0162 decision 2, rebuilt as an EUnit
module with the fixture rules (unique class names, stubs from
`beamtalk_test_module`, kills with `beamtalk_test_proc:kill_and_wait/1`, a
per-case reset by name the way the runtime removes a class, a per-case
`quietly/1`, a settled kill).
""".
-include_lib("proper/include/proper.hrl").
-include_lib("eunit/include/eunit.hrl").

-export([initial_state/0, command/1, precondition/2, next_state/3, postcondition/3]).
-export([define/2, redefine/2, remove/1, kill/1, lookup/1, methods/1, responds/2]).

-define(NAMES, ['BT0162ModelA', 'BT0162ModelB', 'BT0162ModelC']).
-define(MODS, #{
    'BT0162ModelA' => bt0162_model_a,
    'BT0162ModelB' => bt0162_model_b
}).
%% A module-backed class takes its selectors from the module, never from the
%% ClassInfo it is started or updated with (measured: update_class/2 with
%% instance_methods leaves them alone).
-define(FIXED, #{'BT0162ModelA' => [alpha], 'BT0162ModelB' => []}).
-define(RETRY, os:getenv("BT0162_RETRY", "false") =:= "true").
-define(SELS, [alpha, beta, gamma]).
-define(CASES, list_to_integer(os:getenv("BT0162_CASES", "100"))).
-define(SETTLE, os:getenv("BT0162_SETTLE", "true") =:= "true").

%%% ===========================================================================
%%% Fixture
%%% ===========================================================================

setup() ->
    beamtalk_test_boot:registry(),
    Sup = beamtalk_test_boot:ensure_server(beamtalk_class_sup),
    Mon = beamtalk_test_boot:ensure_server(beamtalk_class_monitor),
    lists:foreach(
        fun({Name, Mod}) ->
            beamtalk_test_module:meta_module(Mod, #{
                module_abi => beamtalk_module_abi:abi(),
                superclass => nil,
                fields => [],
                method_info => maps:from_list([
                    {S, #{arity => 0}}
                 || S <- maps:get(Name, ?FIXED)
                ])
            })
        end,
        maps:to_list(?MODS)
    ),
    #{sup => Sup, mon => Mon}.

teardown(#{sup := Sup, mon := Mon}) ->
    reset(),
    beamtalk_test_wait:sync(beamtalk_class_monitor),
    lists:foreach(fun beamtalk_test_module:unload/1, maps:values(?MODS)),
    beamtalk_test_boot:stop_server(Mon),
    beamtalk_test_boot:stop_server(Sup).

%% Remove each model class by name, the way the runtime removes a class.
reset() ->
    lists:foreach(fun reset_class/1, ?NAMES).

reset_class(Name) ->
    ok = beamtalk_class_monitor:unwatch(Name),
    case beamtalk_class_registry:whereis_class(Name) of
        Pid when is_pid(Pid) ->
            gen_server:stop(Pid);
        undefined ->
            %% Dead with its row left behind: remove the registration directly.
            _ = beamtalk_object_class_teardown:remove_dead_class_registration(
                Name, maps:get(Name, ?MODS, undefined)
            ),
            ok
    end.

%%% ===========================================================================
%%% Model
%%% ===========================================================================

backed(N) -> maps:is_key(N, ?MODS).
sels_of(N, Sels) -> maps:get(N, ?FIXED, Sels).

name() -> elements(?NAMES).
sels() -> ?LET(L, list(elements(?SELS)), lists:usort(L)).

initial_state() -> #{}.

command(_S) ->
    frequency([
        {4, {call, ?MODULE, define, [name(), sels()]}},
        {2, {call, ?MODULE, redefine, [name(), sels()]}},
        {2, {call, ?MODULE, remove, [name()]}},
        {2, {call, ?MODULE, kill, [name()]}},
        {2, {call, ?MODULE, lookup, [name()]}},
        {3, {call, ?MODULE, methods, [name()]}},
        {2, {call, ?MODULE, responds, [name(), elements(?SELS)]}}
    ]).

%% At most two kills of one class per case, under the restart limit of three.
precondition(S, {call, _, kill, [N]}) ->
    maps:get({kills, N}, S, 0) < 2;
precondition(_, _) ->
    true.

next_state(S, _R, {call, _, define, [N, Sels]}) ->
    S#{N => sels_of(N, Sels)};
next_state(S, _R, {call, _, redefine, [N, Sels]}) ->
    case S of
        #{N := _} -> S#{N => sels_of(N, Sels)};
        _ -> S
    end;
next_state(S, _R, {call, _, remove, [N]}) ->
    maps:remove(N, S);
next_state(S, _R, {call, _, kill, [N]}) ->
    S1 = S#{{kills, N} => maps:get({kills, N}, S, 0) + 1},
    case {S, backed(N)} of
        {#{N := _}, true} -> S1#{N => maps:get(N, ?FIXED)};
        {#{N := _}, false} -> maps:remove(N, S1);
        _ -> S1
    end;
next_state(S, _R, _) ->
    S.

postcondition(_S, {call, _, define, _}, R) ->
    R =:= ok;
postcondition(S, {call, _, redefine, [N, _]}, R) ->
    case S of
        #{N := _} -> R =:= ok;
        _ -> R =:= not_found
    end;
postcondition(_S, {call, _, remove, _}, R) ->
    R =:= ok;
postcondition(S, {call, _, lookup, [N]}, R) ->
    is_pid(R) =:= maps:is_key(N, S);
postcondition(S, {call, _, methods, [N]}, R) ->
    case S of
        #{N := Sels} -> R =:= {ok, Sels};
        _ -> R =:= not_found
    end;
postcondition(S, {call, _, responds, [N, Sel]}, R) ->
    case S of
        #{N := Sels} -> R =:= {ok, lists:member(Sel, Sels)};
        _ -> R =:= not_found
    end;
postcondition(_, _, _) ->
    true.

%%% ===========================================================================
%%% Wrappers around the runtime calls
%%% ===========================================================================

info(Name, Sels) ->
    Base = #{
        superclass => 'Object',
        instance_methods => maps:from_list([{S, #{arity => 0}} || S <- Sels]),
        class_methods => #{}
    },
    case maps:find(Name, ?MODS) of
        {ok, Mod} -> Base#{module => Mod};
        error -> Base
    end.

retry(Fun) -> retry(Fun, 20).
retry(Fun, N) ->
    R =
        try
            Fun()
        catch
            exit:{noproc, _} -> {bt6419, noproc};
            exit:{normal, _} -> {bt6419, normal}
        end,
    case {?RETRY, R, N} of
        {true, {update, {error, {class_not_found, _}}}, N} when N > 0 ->
            timer:sleep(2),
            retry(Fun, N - 1);
        {true, {update, {'EXIT', _}}, N} when N > 0 ->
            timer:sleep(2),
            retry(Fun, N - 1);
        {true, {bt6419, _}, N} when N > 0 ->
            timer:sleep(2),
            retry(Fun, N - 1);
        {true, not_found_retry, N} when N > 0 ->
            timer:sleep(2),
            retry(Fun, N - 1);
        _ ->
            R
    end.

define(Name, Sels) -> retry(fun() -> define1(Name, Sels) end).

define1(Name, Sels) ->
    Info = info(Name, Sels),
    case beamtalk_object_class:start(Name, Info) of
        {ok, _} ->
            ok;
        {error, {already_started, _}} ->
            case beamtalk_object_class:update_class(Name, maps:remove(module, Info)) of
                {ok, _} -> ok;
                Other -> {update, Other}
            end;
        Other ->
            {start, Other}
    end.

redefine(Name, Sels) -> retry(fun() -> redefine1(Name, Sels) end).

redefine1(Name, Sels) ->
    case catch beamtalk_object_class:update_class(Name, maps:remove(module, info(Name, Sels))) of
        {ok, _} -> ok;
        {error, {class_not_found, Name}} -> not_found;
        Other -> {update, Other}
    end.

remove(Name) ->
    ok = beamtalk_class_monitor:unwatch(Name),
    case beamtalk_class_registry:whereis_class(Name) of
        Pid when is_pid(Pid) ->
            catch gen_server:stop(Pid),
            ok;
        undefined ->
            _ = beamtalk_object_class_teardown:remove_dead_class_registration(
                Name, maps:get(Name, ?MODS, undefined)
            ),
            ok
    end.

kill(Name) ->
    case beamtalk_class_registry:whereis_class(Name) of
        Pid when is_pid(Pid) ->
            beamtalk_test_proc:kill_and_wait(Pid),
            ?SETTLE andalso settle(Name, Pid),
            ok;
        undefined ->
            ok
    end.

%% Return once the class is a live (new) process again, or its row is gone.
settle(Name, Old) ->
    beamtalk_test_wait:until(fun() ->
        case beamtalk_class_registry:whereis_class(Name) of
            Pid when is_pid(Pid) -> Pid =/= Old;
            undefined -> not class_row(Name)
        end
    end).

class_row(Name) ->
    try
        beamtalk_class_registry:ensure_class(Name) =/= undefined
    catch
        _:_ -> false
    end.

lookup(Name) ->
    beamtalk_class_registry:ensure_class(Name).

methods(Name) ->
    case beamtalk_class_registry:ensure_class(Name) of
        undefined -> not_found;
        Pid -> {ok, lists:usort(beamtalk_object_class:methods(Pid))}
    end.

responds(Name, Sel) ->
    case beamtalk_class_registry:ensure_class(Name) of
        undefined -> not_found;
        Pid -> {ok, beamtalk_object_class:has_method(Pid, Sel)}
    end.

%%% ===========================================================================
%%% Properties
%%% ===========================================================================

sequential_prop() ->
    ?FORALL(
        Cmds,
        proper_statem:commands(?MODULE),
        begin
            reset(),
            {H, S, Res} = beamtalk_test_log:quietly(fun() ->
                proper_statem:run_commands(?MODULE, Cmds)
            end),
            ?WHENFAIL(
                io:format("History: ~p~nState: ~p~nRes: ~p~n", [H, S, Res]),
                Res =:= ok
            )
        end
    ).

parallel_prop() ->
    ?FORALL(
        Cmds,
        proper_statem:parallel_commands(?MODULE),
        begin
            reset(),
            {H, S, Res} = beamtalk_test_log:quietly(fun() ->
                proper_statem:run_parallel_commands(?MODULE, Cmds)
            end),
            ?WHENFAIL(
                io:format("History: ~p~nState: ~p~nRes: ~p~n", [H, S, Res]),
                Res =:= ok
            )
        end
    ).

%%% ===========================================================================
%%% EUnit
%%% ===========================================================================

model_test_() ->
    {setup, fun setup/0, fun teardown/1, [
        {timeout, 600, fun() -> timed(sequential, sequential_prop()) end},
        {timeout, 600, fun() ->
            case os:getenv("BT0162_PARALLEL") of
                "true" -> timed(parallel, parallel_prop());
                _ -> ok
            end
        end}
    ]}.

timed(Label, Prop) ->
    N = ?CASES,
    {Us, Result} = timer:tc(fun() ->
        proper:quickcheck(Prop, [{numtests, N}, noshrink, {to_file, user}, {max_size, 40}])
    end),
    io:format(
        user,
        "BT0162 ~p cases=~p settle=~p ~p ms (~p ms/100) => ~p~n",
        [Label, N, ?SETTLE, Us div 1000, (Us div 1000) * 100 div N, Result]
    ),
    ?assertEqual(true, Result).
