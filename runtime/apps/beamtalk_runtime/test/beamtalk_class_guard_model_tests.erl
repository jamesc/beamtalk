%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_guard_model_tests).

%%% **DDD Context:** Runtime Context

-moduledoc """
Model of compiled code that relies on recorded facts about a class while its guard says that it has not
changed (BT-7120, ADR 0162).

The classes, their changes, the sends and the ordinary look-up are those of
`beamtalk_class_side_model_tests`; each of its commands runs here inside `step/2`. On top of them,
`caller/2` loads a module that was compiled when a class had some method or some superclasses, now or
in an earlier state: it records what it relies on (`beamtalk_class_assumptions`) and stays loaded.

After every command each caller runs. While the guard of its class answers `false`, its fact must be
what the class rows say (`broken_facts/0`), and what the call answers must be what the ordinary look-up
answers. Every caller's class must have a guard. Every case starts without guards and facts.

In a parallel case the callers race with the changes. They are judged at the end of the case, when
nothing runs. A caller runs there only once its facts are recorded: a compiled module records them in
its `-on_load`, and until that returns every call of the module waits
(`beamtalk_class_assumptions_tests`, "a call while the facts are recorded").
""".

-include_lib("eunit/include/eunit.hrl").

-define(MODEL, beamtalk_class_side_model_tests).
-define(FACTS, beamtalk_class_assumptions).
%% The facts of the callers that are loaded.
-define(LOADED, beamtalk_class_guard_model_loaded).
-define(COMPILED, ['BT6614SideA', 'BT6614SideB', 'BT6614SideC']).
-define(CHAINS, [['Object', 'ProtoObject'], ['BT6614SideA', 'Object', 'ProtoObject']]).

%% PropEr callbacks
-export([initial_state/0, command/1, precondition/2, next_state/3, postcondition/3]).
-export([reset/0, around_case/1, real_time_order/0, pull_request_enabled/0, soak_divisor/0]).
%% Commands
-export([step/2, caller/2]).
%% For `beamtalk_class_assumptions_tests` and `beamtalk_class_guard_parallel_model_tests`
-export([setup/0, teardown/1, watched/1]).

%% Eight tests, so that each keeps within the 5 seconds of a test on a busy machine and in a node with
%% many modules, where a load takes several times longer.
sequential_test_() ->
    {setup, fun setup/0, fun teardown/1, beamtalk_test_model:sequential_parts(?MODULE, 64, 8)}.

%% Only when BT_MODEL_CASES is set (the nightly run and `just test-models-soak`). The parallel
%% property is in `beamtalk_class_guard_parallel_model_tests`.
soak_test_() ->
    beamtalk_test_model:soak([sequential], ?MODULE, fun setup/0, fun teardown/1).

%% The nightly's counterexample of 2026-12-26: a caller that relies on a class that isn't there,
%% while another branch runs the callers. Its fact is in the table before it is compared, and the
%% guard still answers `false` then. The model ran it from there, which no compiled module can.
caller_that_is_not_loaded_yet_test_() ->
    {setup, fun setup/0, fun teardown/1, fun() ->
        ok = reset(),
        Class = 'BT6614SideB',
        Args = [Class, alpha, 'BT6614SideC'],
        [] = caller(getter, [Class]),
        {ok, {Loader, Ref}} = beamtalk_fifo_lock:with_lock(beamtalk_class_guard, infinity, fun() ->
            Loading = spawn_monitor(fun() -> exit({loaded, caller(class_side, Args)}) end),
            %% The registrar has compared the fact and wants to change the guard.
            ok = beamtalk_test_wait:until(fun() ->
                length(beamtalk_fifo_lock:queue(beamtalk_class_guard)) > 1
            end),
            ?assert(lists:keymember({class_side, Class}, 1, facts())),
            ?assertNot(beamtalk_class_guard:has_changed(Class)),
            ok = run_callers(),
            Loading
        end),
        receive
            {'DOWN', Ref, process, Loader, Loaded} -> ?assertEqual({loaded, []}, Loaded)
        end,
        ?assert(beamtalk_class_guard:has_changed(Class)),
        ?assertEqual(class_not_found, run_caller(fact(class_side, Args)))
    end}.

setup() ->
    ?LOADED = ets:new(?LOADED, [named_table, public, set]),
    ?MODEL:setup().

teardown(Setup) ->
    true = ets:delete(?LOADED),
    ok = forget_facts(),
    ok = beamtalk_test_class_guard:forget(?MODEL:names()),
    ?MODEL:teardown(Setup).

pull_request_enabled() -> true.

real_time_order() -> true.

%% 4,000 of the 20,000 cases. A case loads about ten modules, and a load waits for every scheduler: a
%% case takes 32 ms on a quiet machine but 73 ms beside three other soaks, as in the nightly. There
%% 10,000 cases outran the 900 seconds of a node.
soak_divisor() -> 5.

%%% ===========================================================================
%%% Cases
%%% ===========================================================================

reset() ->
    true = ets:delete_all_objects(?LOADED),
    ok = ?MODEL:reset(),
    ok = forget_facts(),
    %% A class that comes back after it was removed has moved.
    ok = beamtalk_test_class:forget_moves(?MODEL:names()),
    beamtalk_test_class_guard:forget(?MODEL:names()).

forget_facts() ->
    %% White-box: a case must not see the facts of the one before, and nothing removes a fact.
    _ = [ets:delete_all_objects(?FACTS) || ets:whereis(?FACTS) =/= undefined],
    ok.

around_case(Fun) ->
    ?MODEL:around_case(fun() ->
        Result = Fun(),
        case {Result, broken_facts()} of
            {_, []} -> Result;
            {{History, State, ok}, Found} -> {History, State, {broken, Found}};
            {{ok, History}, Found} -> {{broken, Found}, History};
            _ -> Result
        end
    end).

%%% ===========================================================================
%%% Commands
%%% ===========================================================================

%% A command of the class-side model, and the callers after it.
step(Command, Args) ->
    Change = fun() -> apply(?MODEL, Command, Args) end,
    {Answer, Early} =
        case beamtalk_test_model:concurrent() of
            true -> {Change(), []};
            false -> watched(Change)
        end,
    {Answer, Early ++ after_command()}.

%% `Change()`, and what could be seen of it before a guard said so. Whoever changes a guard waits
%% for the lock under which guards are loaded. So each time somebody waits for it, every fact whose
%% guard still answers `false` must still hold.
watched(Change) ->
    Changer = self(),
    {Watcher, Ref} = spawn_monitor(fun() -> watch(Changer, first) end),
    receive
        {Watcher, watching} -> ok
    end,
    Answer = Change(),
    Watcher ! stop,
    receive
        {'DOWN', Ref, process, Watcher, {seen, Early}} -> {Answer, Early};
        {'DOWN', Ref, process, Watcher, Why} -> {Answer, [{watcher, Why}]}
    end.

watch(Changer, Seen) ->
    {ok, Next} = beamtalk_fifo_lock:with_lock(beamtalk_class_guard, infinity, fun() ->
        _ = Seen =:= first andalso (Changer ! {self(), watching}),
        case somebody_waits() of
            true -> [{early, Fact} || Fact <- broken_facts()];
            false -> stop
        end
    end),
    case Next of
        stop -> exit({seen, found(Seen)});
        Early -> watch(Changer, Early ++ found(Seen))
    end.

found(first) -> [];
found(Seen) -> Seen.

somebody_waits() ->
    case beamtalk_fifo_lock:queue(beamtalk_class_guard) of
        [_, _ | _] ->
            true;
        _ ->
            receive
                stop -> false
            after 0 ->
                erlang:yield(),
                somebody_waits()
            end
    end.

%% A module is loaded that relies on `Fact`.
caller(Kind, Args) ->
    Fact = fact(Kind, Args),
    ok = beamtalk_class_assumptions:record([Fact]),
    true = ets:insert(?LOADED, {Fact}),
    after_command().

after_command() ->
    case beamtalk_test_model:concurrent() of
        true ->
            ok = run_callers(),
            [];
        false ->
            broken_facts()
    end.

run_callers() ->
    lists:foreach(fun({Fact}) -> run_caller(Fact) end, ets:tab2list(?LOADED)).

fact(class_side, [Class, Selector, Owner]) ->
    {class_side, Class, Selector, ?MODEL:module_of(Owner), ?MODEL:function(Selector)};
fact(getter, [Class]) ->
    {getter, Class, value};
%% The superclasses that the class has now.
fact(chain, [Class, now]) ->
    {chain, Class, chain_of(Class)};
fact(chain, [Class, Supers]) ->
    {chain, Class, beamtalk_superclass_chain:encode(Supers)}.

%% What the rows say, without the key that `beamtalk_superclass_chain` keeps.
chain_of(Class) ->
    case ?MODEL:ancestors(Class) of
        {Above, object} ->
            Names = lists:reverse(Above) ++ ['Object', 'ProtoObject'],
            beamtalk_superclass_chain:encode(tl(Names));
        {Above, outside} ->
            beamtalk_superclass_chain:encode(tl(lists:reverse(Above)) ++ ['ProtoObject']);
        {_, missing} ->
            missing;
        {_, gone} ->
            gone
    end.

%% White-box: the facts are what the callers of a case are.
facts() ->
    case ets:whereis(?FACTS) of
        undefined -> [];
        _ -> ets:tab2list(?FACTS)
    end.

%% The callers that rely on something that isn't so, or whose call goes wrong.
broken_facts() ->
    [
        {Fact, Now}
     || Fact <- facts(),
        {false, Now} <- [
            case changed(Fact) of
                true -> true;
                false -> holds(Fact);
                none -> {false, no_guard}
            end
        ]
    ].

changed({{_Kind, Class}, _}) -> beamtalk_class_guard:has_changed(Class).

holds({{chain, Class}, Chain}) ->
    case chain_of(Class) of
        Chain -> true;
        %% There is no value of the class.
        gone -> true;
        Other -> {false, Other}
    end;
%% From the module that is loaded, not from the row.
holds({{getter, Class}, Selector}) ->
    case beamtalk_class_metadata:lookup_module(Class) of
        not_found ->
            true;
        {ok, Class} ->
            {false, no_module};
        {ok, Module} ->
            #{slot_getters := Getters} = Module:'__beamtalk_meta'(),
            lists:member(Selector, Getters) orelse {false, Getters}
    end;
%% Where a method runs does not show in what it answers, so the look-up is asked too.
holds({{class_side, Class}, {Selector, Module, Function}}) ->
    Expected = ?MODEL:run(?MODEL:ordinary(Class, Selector), Class, Selector),
    Answer = run_caller({class_side, Class, Selector, Module, Function}),
    case {Answer, beamtalk_class_shadow_flags:class_side_target(Class, Selector)} of
        {Expected, unknown} -> true;
        {Expected, {Module, Function}} -> true;
        Other -> {false, {Other, Expected}}
    end.

%% The compiled send: a direct call while the class has not changed.
run_caller({class_side, Class, Selector, Module, Function}) ->
    case beamtalk_class_guard:has_changed(Class) of
        false -> ?MODEL:outcome(fun() -> Module:Function(beamtalk_class_object:new(Class)) end);
        true -> ?MODEL:dynamic(Class, Selector)
    end;
run_caller(ReadsNoCode) ->
    beamtalk_class_guard:has_changed(element(2, ReadsNoCode)).

%%% ===========================================================================
%%% Model
%%% ===========================================================================

%% The state is that of the class-side model: a caller changes no class.
initial_state() -> ?MODEL:initial_state().

%% Few callers rely on something that isn't so, and few commands are changes that always swap the
%% guard (a class that moves or goes): after either, a case tests nothing more about that class.
%%
%% The draw comes first, so that only the generator that is used is built: that took most of the
%% time of a case.
command(State) ->
    beamtalk_test_model:bind(beamtalk_test_model:integer(1, 24), fun
        (N) when N =< 9 -> steps(?MODEL:loading(State));
        (N) when N =< 17 -> holding_caller(State);
        (N) when N =< 19 ->
            steps(?MODEL:change(install_fun, [?MODEL:known(State), ?MODEL:any_selector(), 1]));
        (N) when N =< 23 -> steps(?MODEL:command(State));
        (_) ->
            any_caller(State)
    end).

steps(Command) ->
    beamtalk_test_model:bind(Command, fun({call, ?MODEL, Name, Args}) ->
        {call, ?MODULE, step, [Name, Args]}
    end).

%% A caller that relies on what is so in this state, if there is such a fact.
holding_caller(State) ->
    Known = [
        Class
     || Class <- lists:sort(maps:keys(State)), ?MODEL:ending(Class, State) =/= missing
    ],
    Sends = [
        [class_side, [Class, Selector, Definer]]
     || Class <- Known,
        Selector <- [alpha, beta],
        {Definer, compiled} <- [definer(?MODEL:chain(Class, State), Selector, State)]
    ],
    Chains = [
        [chain, [Class, now]]
     || Class <- Known, not lists:member(lists:last(?MODEL:names()), tl(?MODEL:chain(Class, State)))
    ],
    Getters = [
        [getter, [Class]]
     || Class := #{built := false, methods := #{alpha := {method, _}}} <- State
    ],
    case Sends ++ Sends ++ Chains ++ Getters of
        [] ->
            any_caller(State);
        %% By index: PropEr makes a type of each element.
        Facts ->
            beamtalk_test_model:bind(
                beamtalk_test_model:integer(1, length(Facts)),
                fun(Index) -> {call, ?MODULE, caller, lists:nth(Index, Facts)} end
            )
    end.

definer([], _Selector, _State) ->
    none;
definer([Class | Above], Selector, State) ->
    case State of
        #{Class := #{funs := #{Selector := _}}} -> {Class, 'fun'};
        #{Class := #{built := false, methods := #{Selector := _}}} -> {Class, compiled};
        #{Class := #{methods := #{Selector := _}}} -> {Class, 'fun'};
        #{} -> definer(Above, Selector, State)
    end.

any_caller(State) ->
    Class = ?MODEL:known(State),
    Owner = beamtalk_test_model:elements(?COMPILED),
    beamtalk_test_model:bind(
        beamtalk_test_model:oneof([
            {class_side, [Class, ?MODEL:any_selector(), Owner]},
            {chain, [Class, beamtalk_test_model:elements(?CHAINS)]},
            {getter, [Class]}
        ]),
        fun({Kind, Args}) -> {call, ?MODULE, caller, [Kind, Args]} end
    ).

precondition(State, {call, ?MODULE, step, [Command, Args]}) ->
    ?MODEL:precondition(State, {call, ?MODEL, Command, Args});
precondition(State, {call, ?MODULE, caller, [chain, [Class, now]]}) ->
    is_map_key(Class, State) andalso ?MODEL:ending(Class, State) =/= missing;
precondition(_State, _Caller) ->
    true.

next_state(State, Result, {call, ?MODULE, step, [Command, Args]}) ->
    ?MODEL:next_state(State, Result, {call, ?MODEL, Command, Args});
next_state(State, _Result, _Caller) ->
    State.

postcondition(State, {call, ?MODULE, step, [Command, Args]}, {Answer, Broken}) ->
    Broken =:= [] andalso ?MODEL:postcondition(State, {call, ?MODEL, Command, Args}, Answer);
postcondition(_State, _Caller, Broken) ->
    Broken =:= [].
