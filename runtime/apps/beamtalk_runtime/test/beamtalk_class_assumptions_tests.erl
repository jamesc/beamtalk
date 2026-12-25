%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_assumptions_tests).

%%% **DDD Context:** Runtime Context

-moduledoc """
What makes the runtime stop relying on recorded facts about a class, case by case, and changes that race with running
callers (BT-7120). `beamtalk_class_guard_model_tests` runs the same classes through random histories.
""".

-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").

-export([race/2, changes/0]).

-define(MODEL, beamtalk_class_side_model_tests).
-define(GUARD_MODEL, beamtalk_class_guard_model_tests).
-define(FACTS, beamtalk_class_assumptions).
-define(A, 'BT6614SideA').
-define(B, 'BT6614SideB').
-define(FACT, {class_side, ?B, alpha, bt6614_side_a, class_alpha}).
-define(C, 'BT6614SideC').
-define(CHAIN, 'BT6614SideA<Object<ProtoObject').
-define(CHAIN_C, 'BT6614SideB<BT6614SideA<Object<ProtoObject').

facts_test_() ->
    {setup, fun ?MODEL:setup/0, fun ?GUARD_MODEL:teardown/1,
        {foreach, fun two_classes/0, fun(_) -> ok end, [
            {"facts that hold", fun holding/0},
            {"a change of one class leaves the others", fun only_that_class/0},
            {"a superclass changes, and each class below it", fun all_below/0},
            {"a class above goes", fun class_above_goes/0},
            {"a new body breaks nothing", fun new_body/0},
            {"a caller compiled against other classes", fun other_classes/0},
            {"a class whose module isn't there", fun no_module/0},
            {"a missing module, called in a class method", fun no_module_in_a_method/0},
            {"a class without its superclass", fun no_superclass/0},
            {"a class that is refused", fun refused/0},
            {"the registrar was killed before the comparison", fun registrar_restarts/0},
            {"the facts are lost", fun facts_lost/0},
            {"the registrar doesn't answer", fun no_registrar/0},
            {"a change between the comparison and the guard", fun change_while_recording/0},
            {"changes while callers run", {timeout, 30, fun races/0}}
        ]}}.

%% `B` inherits `alpha` from `A`.
two_classes() ->
    ok = ?GUARD_MODEL:reset(),
    ok = beamtalk_test_class_guard:forget(['ClassFactsFx']),
    {ok, []} = ?MODEL:load(?A, 2, 'Object'),
    {ok, []} = ?MODEL:load(?B, 1, ?A),
    ok = beamtalk_class_assumptions:record([?FACT, {chain, ?B, ?CHAIN}]).

changed() -> changed(?B).

changed(Class) -> beamtalk_class_guard:has_changed(Class).

holding() -> ?assertNot(changed()).

%% `A` is above `B`, and nothing about it changes.
only_that_class() ->
    ok = beamtalk_class_assumptions:record([
        {class_side, ?A, alpha, bt6614_side_a, class_alpha}, {module, ?A}
    ]),
    {ok, []} = ?MODEL:install_fun(?B, alpha, 1),
    ?assertEqual({false, true}, {changed(?A), changed(?B)}).

all_below() ->
    {ok, []} = ?MODEL:load(?C, 1, ?B),
    ok = beamtalk_class_assumptions:record([{chain, ?C, ?CHAIN_C}, {module, 'ClassFactsFx'}]),
    ?assertEqual({false, false}, {changed(?B), changed(?C)}),
    {ok, []} = ?MODEL:load(?B, 1, 'Object'),
    ?assertEqual({true, true}, {changed(?B), changed(?C)}),
    ?assertNot(changed('ClassFactsFx')).

%% Nothing sets the chain of the class below again, so only clearing it can change the guard.
class_above_goes() ->
    {ok, []} = ?MODEL:load(?C, 1, ?B),
    ok = beamtalk_class_assumptions:record([{chain, ?C, ?CHAIN_C}]),
    ?assertNot(changed(?C)),
    ok = beamtalk_class_registrar:remove(?B),
    ?assertEqual(undefined, beamtalk_superclass_chain:of_class(?C)),
    ?assert(changed(?C)).

new_body() ->
    {ok, []} = ?MODEL:load(?A, 3, 'Object'),
    ?assertNot(changed()),
    ?assertEqual({?A, alpha, 2, ?B}, call(?FACT)).

other_classes() ->
    ok = beamtalk_class_assumptions:record([{class_side, ?B, beta, bt6614_side_b, class_beta}]),
    ?assert(changed()).

no_module() ->
    Fact = {class_side, 'ClassFactsFx', make, 'bt@class_facts_fx', class_make},
    %% The call itself, before anything is recorded.
    ?assertMatch(
        #{error := #beamtalk_error{kind = class_not_found, selector = make}},
        try
            'bt@class_facts_fx':class_make(beamtalk_class_object:new('ClassFactsFx'))
        catch
            Type:Why:Stack -> beamtalk_exception_handler:ensure_wrapped(Type, Why, Stack)
        end
    ),
    ok = beamtalk_class_assumptions:record([Fact]),
    ?assert(changed('ClassFactsFx')),
    ?assertEqual(class_not_found, ?MODEL:outcome(fun() -> call(Fact) end)).

%% The same error on both paths, with the hint of a send that looks the class up.
no_module_in_a_method() ->
    Name = 'ClassFactsCaller',
    Missing = fun(Class, Module) ->
        fun(_ClassSelf) -> Module:class_make(beamtalk_class_object:new(Class)) end
    end,
    ok = code_gone(?B, bt6614_side_b),
    {ok, Name} = beamtalk_class_builder:register(#{
        className => Name,
        superclassRef => 'Object',
        fieldSpecs => #{},
        methodSpecs => #{},
        classMethods => #{
            absent => Missing('ClassFactsFx', 'bt@class_facts_fx'),
            unloaded => Missing(?B, bt6614_side_b),
            foreign => fun(_ClassSelf) -> class_facts_no_module:make(1) end
        }
    }),
    try
        ?assertMatch(
            {class_not_found, 'ClassFactsFx', make, <<"No class has this name", _/binary>>},
            raised(Name, absent)
        ),
        ?assertMatch(
            {class_not_found, ?B, make, <<"Class 'BT6614SideB' is not registered", _/binary>>},
            raised(Name, unloaded)
        ),
        ?assertMatch({runtime_error, _, _, _}, raised(Name, foreign))
    after
        beamtalk_class_registrar:remove(Name)
    end.

code_gone(Class, Module) ->
    true = beamtalk_class_registry:class_exists(Class),
    _ = code:purge(Module),
    true = code:delete(Module),
    _ = code:purge(Module),
    ok.

raised(Class, Selector) ->
    try beamtalk_class_dispatch:class_send(Class, Selector, []) of
        Answer -> {answered, Answer}
    catch
        Type:Why:Stack ->
            #{error := Error} = beamtalk_exception_handler:ensure_wrapped(Type, Why, Stack),
            #beamtalk_error{kind = Kind, class = Of, selector = Sel, hint = Hint} = Error,
            {Kind, Of, Sel, text(Hint)}
    end.

text({beamtalk_string, Text}) -> Text;
text(Other) -> Other.

no_superclass() ->
    {ok, []} = ?MODEL:load(?C, 1, 'BT6614SideR'),
    %% Nobody relies on that class yet.
    ?assertEqual(none, changed(?C)),
    ok = beamtalk_class_assumptions:record([{chain, ?C, 'Object<ProtoObject'}]),
    ?assertEqual({true, false}, {changed(?C), changed(?B)}).

refused() ->
    ok = beamtalk_class_assumptions:record([{module, 'ClassFactsFx'}]),
    ?assertNot(changed('ClassFactsFx')),
    ?assertMatch(
        {error, #beamtalk_error{}},
        beamtalk_class_builder:register(#{
            className => 'ClassFactsFx',
            superclassRef => 'Object',
            moduleName => 'bt@class_facts_fx',
            meta => #{
                class => 'ClassFactsFx', module_abi => 1, superclass => 'Object', fields => []
            }
        })
    ),
    ?assert(changed('ClassFactsFx')).

%% Found by the parallel model: `beamtalk_class_shadow_flags:mark_ready/0` compares outside the
%% registrar. When a module that records is about to load the guard, such a change must not find the
%% fact without its guard, which would then say that nothing changed.
change_while_recording() ->
    {ok, []} = ?MODEL:load(?C, 1, ?B),
    ok = beamtalk_test_class_guard:forget([?C]),
    Fact = {class_side, ?C, alpha, bt6614_side_a, class_alpha},
    Lock = {beamtalk_class_guard, self()},
    true = global:set_lock(Lock, [node()]),
    {Recorder, Ref} = spawn_monitor(fun() -> ok = beamtalk_class_assumptions:record([Fact]) end),
    try
        ok = beamtalk_test_wait:until(fun loads_a_guard/0),
        ok = beamtalk_test_class_row:install_class_fun(?C, alpha, fun(_Self) -> new end)
    after
        true = global:del_lock(Lock, [node()])
    end,
    receive
        {'DOWN', Ref, process, Recorder, Reason} -> ?assertEqual(normal, Reason)
    end,
    ?assert(changed(?C)).

%% It waits for the lock under which guards are loaded.
loads_a_guard() ->
    {current_stacktrace, Frames} = process_info(
        whereis(beamtalk_class_registrar), current_stacktrace
    ),
    lists:any(fun({Module, _, _, _}) -> Module =:= global end, Frames).

registrar_restarts() ->
    %% White-box: what a registrar leaves that is killed after it wrote a row.
    true = ets:insert(?FACTS, {{class_side, ?B}, {alpha, bt6614_side_b, class_alpha}}),
    ?assertNot(changed()),
    ok = beamtalk_class_assumptions:start(),
    ?assert(changed()).

facts_lost() ->
    %% White-box: the table goes when the registrar and the heir both die.
    true = ets:delete(?FACTS),
    ok = beamtalk_class_assumptions:start(),
    ?assert(changed()).

no_registrar() ->
    Registrar = whereis(beamtalk_class_registrar),
    true = unregister(beamtalk_class_registrar),
    %% It dies while the module waits for it.
    Dying = spawn(fun() ->
        receive
            _ -> ok
        end
    end),
    true = register(beamtalk_class_registrar, Dying),
    try
        ok = beamtalk_class_assumptions:record([?FACT])
    after
        ok = beamtalk_test_wait:dead(Dying),
        true = register(beamtalk_class_registrar, Registrar)
    end,
    ?assert(changed()).

%%% ===========================================================================
%%% Changes while callers run
%%% ===========================================================================

races() ->
    [?assertEqual({Name, []}, {Name, race(Change, 5)}) || {Name, Change} <- changes()].

%% Each with what the send answers afterwards.
changes() ->
    [
        {override, {fun() -> ?MODEL:load(?B, 3, ?A) end, {?B, alpha, 2, ?B}}},
        {body, {fun() -> ?MODEL:load(?A, 3, 'Object') end, {?A, alpha, 2, ?B}}},
        {literal, {fun() -> ?MODEL:load(?A, 5, 'Object') end, 'BT6614SideA_alpha_1'}},
        {method_gone, {fun() -> ?MODEL:load(?A, 4, 'Object') end, does_not_understand}},
        {other_superclass, {fun() -> ?MODEL:load(?B, 1, 'Object') end, does_not_understand}},
        {runtime_fun, {fun() -> ?MODEL:install_fun(?A, alpha, 1) end, {?A, alpha, {'fun', 1}, ?B}}},
        {rebuilt, {fun() -> ?MODEL:build(?B, ?A, #{alpha => 3}) end, {?B, alpha, {'fun', 3}, ?B}}},
        {removed, {fun() -> ?MODEL:remove(?B) end, class_not_found}}
    ].

%% Callers send `B alpha` without a pause while the class changes, `Times` over. A send that starts
%% after the change has returned must give the new answer, any other the old or the new one.
race({Change, New}, Times) ->
    lists:append([race_once(Change, New) || _ <- lists:seq(1, Times)]).

race_once(Change, New) ->
    ok = two_classes(),
    Old = call(?FACT),
    State = atomics:new(1, []),
    Callers = [
        spawn_monitor(fun() -> exit({answers, call_until_stopped(State, Old, New, 0)}) end)
     || _ <- lists:seq(1, 3)
    ],
    _ = Change(),
    ok = atomics:put(State, 1, 1),
    Late = call(?FACT),
    [
        receive
            {'DOWN', Ref, process, Pid, {answers, Wrong}} -> Wrong;
            {'DOWN', Ref, process, Pid, Why} -> [{died, Why}]
        end
     || {Pid, Ref} <- Callers
    ] -- [[], [], []] ++ [{late, Late} || Late =/= New].

call_until_stopped(State, Old, New, After) ->
    Changed = atomics:get(State, 1),
    case call(?FACT) of
        New when Changed =:= 1, After >= 200 -> [];
        New -> call_until_stopped(State, Old, New, After + Changed);
        Old when Changed =:= 0 -> call_until_stopped(State, Old, New, After);
        Other -> [{Changed, Other}]
    end.

%% The compiled send.
call({class_side, Class, Selector, Module, Function}) ->
    case changed(Class) of
        false -> Module:Function(beamtalk_class_object:new(Class));
        true -> ?MODEL:outcome(fun() -> ?MODEL:dynamic(Class, Selector) end)
    end.
