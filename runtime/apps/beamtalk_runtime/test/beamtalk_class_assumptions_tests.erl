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
%% Called by the modules of `caller_between/0`
-export([package_class/4]).

-define(MODEL, beamtalk_class_side_model_tests).
-define(GUARD_MODEL, beamtalk_class_guard_model_tests).
-define(FACTS, beamtalk_class_assumptions).
-define(A, 'BT6614SideA').
-define(B, 'BT6614SideB').
-define(FACT, {class_side, ?B, alpha, bt6614_side_a, class_alpha}).
-define(C, 'BT6614SideC').
-define(RENAMED, 'BT6614SideN').
-define(CHAIN, 'BT6614SideA<Object<ProtoObject').
-define(CHAIN_C, 'BT6614SideB<BT6614SideA<Object<ProtoObject').

facts_test_() ->
    {setup, fun ?GUARD_MODEL:setup/0, fun ?GUARD_MODEL:teardown/1,
        {foreach, fun two_classes/0, fun(_) -> ok end, [
            {"facts that hold", fun holding/0},
            {"a change of one class leaves the others", fun only_that_class/0},
            {"a superclass changes, and each class below it", fun all_below/0},
            {"a class above goes", fun class_above_goes/0},
            {"a new body breaks nothing", fun new_body/0},
            {"a caller compiled against other classes", fun other_classes/0},
            {"a class whose module isn't there", fun no_module/0},
            {"a package loads a caller between a class and its superclass", fun caller_between/0},
            {"a missing module, called in a class method", fun no_module_in_a_method/0},
            {"a class without its superclass", fun no_superclass/0},
            {"a class that is refused", fun refused/0},
            {"a class that the builder refuses", fun refused_by_builder/0},
            {"the registrar was killed before the comparison", fun registrar_restarts/0},
            {"the facts are lost", fun facts_lost/0},
            {"the registrar doesn't answer", fun no_registrar/0},
            {"a change between the comparison and the guard", fun change_while_recording/0},
            {"a call while the facts are recorded", fun call_while_recording/0},
            {"superclasses that no atom can hold", fun chain_too_long/0},
            {"a fun over a compiled class method", fun fun_over_compiled/0},
            {"somebody else loaded the guard", fun foreign_guard/0},
            {"a guard that can't be changed", fun stuck_guard/0},
            {"a rename that a guard cut short", fun stuck_rename/0},
            {"nothing is seen before the guard", fun nothing_early/0},
            {"a class becomes a supervisor", fun becomes_supervisor/0},
            {"a row that a test writes without selectors", fun row_without_selectors/0},
            {"changes while callers run", {timeout, 30, fun races/0}}
        ]}}.

two_classes() -> two_classes([?FACT, {chain, ?B, ?CHAIN}]).

%% `B` inherits `alpha` from `A`.
two_classes(Facts) ->
    ok = ?GUARD_MODEL:reset(),
    ok = beamtalk_test_class_guard:forget(['ClassFactsFx']),
    {ok, []} = ?MODEL:load(?A, 2, 'Object'),
    {ok, []} = ?MODEL:load(?B, 1, ?A),
    ok = beamtalk_class_assumptions:record(Facts).

%% The row helpers of the tests write a class that loaded code relies on, as `match_subclasses_test`
%% does with `Timer` once the stdlib is loaded.
row_without_selectors() ->
    ok = beamtalk_test_class_row:insert(?B, undefined, undefined, ?A, undefined),
    ?assertMatch({ok, #{selectors := []}}, beamtalk_class_metadata:snapshot(?B)),
    ok = beamtalk_test_class_row:merge_identity(?B, bt6614_side_b, undefined, ?A, undefined),
    ?assertEqual({ok, bt6614_side_b, []}, beamtalk_class_metadata:lookup_methods(?B)).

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

%% The caller's class is loaded after the superclass that defines the method, and before the class it
%% sends to. The module of the superclass is loaded then, and the one of the class isn't.
caller_between() ->
    App = bt7120_order,
    Classes = [
        {'BT7120Root', 'bt@bt7120_order@a', 'Object', []},
        {'BT7120Caller', 'bt@bt7120_order@b', 'BT7120Root', [
            {class_side, 'BT7120Below', make, 'bt@bt7120_order@a', class_make}
        ]},
        {'BT7120Below', 'bt@bt7120_order@c', 'BT7120Root', []},
        %% Its class is in no file.
        {'BT7120Other', 'bt@bt7120_order@d', 'Object', [
            {class_side, 'BT7120Gone', make, 'bt@bt7120_order@a', class_make}
        ]}
    ],
    Entries = [
        #{name => Name, module => Module, parent => Super, package => App}
     || {Name, Module, Super, _} <- Classes
    ],
    Gone = #{name => 'BT7120Gone', module => 'bt@bt7120_order@e', package => App},
    Dir = beamtalk_test_fs:tmp_dir("order"),
    try
        [beamtalk_test_module:write_beam(Dir, package_module(Class)) || Class <- Classes],
        ok = file:write_file(
            filename:join(Dir, "bt7120_order.app"),
            io_lib:format("~0p.~n", [
                {application, App, [{vsn, "0.1.0"}, {env, [{classes, [Gone | Entries]}]}]}
            ])
        ),
        true = register(?MODULE, self()),
        {ok, []} = beamtalk_module_activation:activate_ebin(Dir),
        true = unregister(?MODULE),
        ?assertEqual(
            ['BT7120Root', 'BT7120Caller', 'BT7120Below'],
            [Name || Name <- loaded(), Name =/= 'BT7120Other'],
            "the order is what this test is about"
        ),
        ?assertEqual(
            [
                {'BT7120Root', false},
                {'BT7120Caller', false},
                {'BT7120Below', false},
                {'BT7120Gone', true}
            ],
            [
                {Name, changed(Name)}
             || Name <- ['BT7120Root', 'BT7120Caller', 'BT7120Below', 'BT7120Gone']
            ]
        ),
        %% The facts were compared when the class came, and are compared from then on.
        {ok, _} = ?MODEL:install_fun('BT7120Root', make, 1),
        ?assert(changed('BT7120Below'))
    after
        lists:foreach(
            fun({Name, Module, _, _}) ->
                _ = beamtalk_class_registrar:remove(Name),
                beamtalk_test_module:unload(Module)
            end,
            lists:reverse(Classes)
        ),
        _ = application:unload(App),
        _ = code:del_path(Dir),
        beamtalk_test_fs:rm_rf(Dir)
    end.

loaded() ->
    receive
        {loaded, Name} -> [Name | loaded()]
    after 0 -> []
    end.

package_module({Name, Module, Super, Facts}) ->
    io_lib:format(
        "-module(~p).\n"
        "-beamtalk_class([{~p, ~p}]).\n"
        "-on_load(register_class/0).\n"
        "-export([class_make/1]).\n"
        "class_make(Self) -> {made, element(2, Self)}.\n"
        "register_class() -> ~p:package_class(~p, ~p, ~p, ~0p).\n",
        [Module, Name, Super, ?MODULE, Name, Module, Super, Facts]
    ).

%% The `-on_load` of a module of `caller_between/0`.
package_class(Name, Module, Super, Facts) ->
    ?MODULE ! {loaded, Name},
    ok = beamtalk_class_assumptions:record(Facts),
    {ok, Name} = beamtalk_class_builder:register(#{
        className => Name,
        superclassRef => Super,
        moduleName => Module,
        meta => #{
            superclass => Super,
            module_abi => beamtalk_module_abi:abi(),
            fields => [],
            method_info => #{},
            class_method_info => maps:from_list([{make, #{arity => 0}} || Super =:= 'Object']),
            process_bound_class_selectors => [new, spawn]
        }
    }),
    ok.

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
        register_compiled(1, 'Object')
    ),
    ?assert(changed('ClassFactsFx')).

%% Before the registrar is asked. Only a compiled module is missing then; a definition by
%% `ClassBuilder` that is refused leaves the class as it was.
refused_by_builder() ->
    Compiled = #{moduleName => bt6614_side_b},
    OtherPackage = #{superclassRef => 'Object', superclassPackage => <<"no_such_package">>},
    Refusals = [
        {compiled, maps:merge(Compiled, OtherPackage), true},
        {other_package, OtherPackage, false},
        {missing_superclass, #{superclassRef => 'NoSuchClassFactsFx'}, false}
    ],
    [
        begin
            ok = two_classes(),
            {Name, {error, #beamtalk_error{}}} =
                {Name, beamtalk_class_builder:register(State#{className => ?B})},
            ?assertEqual({Name, Changed}, {Name, changed()})
        end
     || {Name, State, Changed} <- Refusals
    ].

register_compiled(ModuleAbi, Superclass) ->
    beamtalk_class_builder:register(#{
        className => 'ClassFactsFx',
        superclassRef => Superclass,
        moduleName => 'bt@class_facts_fx',
        meta => #{
            class => 'ClassFactsFx',
            module_abi => ModuleAbi,
            superclass => Superclass,
            fields => []
        }
    }).

%% The class wasn't loaded when the fact was recorded, and then comes with other superclasses.
chain_too_long() ->
    [Upper, Lower] = [list_to_atom([C | lists:duplicate(130, $x)]) || C <- "UL"],
    ok = beamtalk_class_assumptions:record([{chain, 'ClassFactsFx', ?CHAIN}]),
    ?assertNot(changed('ClassFactsFx')),
    try
        {ok, []} = ?MODEL:build(Upper, 'Object', #{}),
        {ok, []} = ?MODEL:build(Lower, Upper, #{}),
        %% A compiled class: one of funs changes its guard because it has no module.
        {ok, 'ClassFactsFx'} = register_compiled(beamtalk_module_abi:abi(), Lower),
        ?assertEqual(undefined, beamtalk_superclass_chain:of_class('ClassFactsFx')),
        ?assert(changed('ClassFactsFx'))
    after
        [beamtalk_class_registrar:remove(C) || C <- ['ClassFactsFx', Lower, Upper]]
    end.

%% `B` inherits `alpha`. While the guard of `B` still says `false`, no send may run the fun.
fun_over_compiled() ->
    Compiled = send_alpha(),
    {Builder, Ref} = guards_locked(
        fun() -> ?MODEL:build(?A, 'Object', #{alpha => 1}) end,
        fun() -> ?assertEqual({false, Compiled}, {changed(), send_alpha()}) end
    ),
    receive
        {'DOWN', Ref, process, Builder, Reason} -> ?assertEqual(normal, Reason)
    end,
    ?assertEqual({true, {?A, alpha, {'fun', 1}, ?B}}, {changed(), send_alpha()}).

send_alpha() ->
    beamtalk_message_dispatch:send(beamtalk_class_object:new(?B), alpha, []).

%% `Check` runs while the registrar, in a change made by `Change`, waits to load a guard.
guards_locked(Change, Check) ->
    {ok, Changer} = beamtalk_fifo_lock:with_lock(beamtalk_class_guard, infinity, fun() ->
        Changer = spawn_monitor(Change),
        ok = beamtalk_test_wait:until(fun loads_a_guard/0),
        _ = Check(),
        Changer
    end),
    Changer.

%% The version before it is old then, and nothing can be loaded over that.
foreign_guard() ->
    ok = load_foreign_guard(),
    ok = beamtalk_class_registrar:remove(?B),
    ?assert(changed()).

%% With a process in the old version it stays. The registrar must not go on, and its caller must not
%% take the change for made.
stuck_guard() ->
    ok = load_foreign_guard(),
    ok = ends_registrar({remove, ?B}),
    %% A new registrar compares the facts again.
    ok = beamtalk_class_registrar:remove(?B),
    ?assert(changed()).

%% The next registrar finishes it.
stuck_rename() ->
    ok = load_foreign_guard(),
    ok = ends_registrar({rename, ?B, ?RENAMED}),
    try
        ?assert(beamtalk_class_registry:class_exists(?B)),
        {ok, _} = beamtalk_class_registrar:init([]),
        ?assertEqual(
            {false, true},
            {
                beamtalk_class_registry:class_exists(?B),
                beamtalk_class_registry:class_exists(?RENAMED)
            }
        ),
        ?assert(changed())
    after
        _ = beamtalk_class_registrar:remove(?RENAMED)
    end.

%% `Request` ends the registrar that runs it, because a process stays in the old version of `B`'s
%% guard.
ends_registrar(Request) ->
    Guard = beamtalk_class_guard:name(?B),
    {Inside, Ref} = spawn_monitor(fun() -> Guard:stay() end),
    try
        ok = beamtalk_test_wait:until(fun() ->
            process_info(Inside, current_function) =:= {current_function, {Guard, stay, 0}}
        end),
        ok = load_foreign_guard(),
        {Registrar, Ended} = spawn_monitor(fun() ->
            beamtalk_class_registrar:handle_call(Request, {self(), make_ref()}, no_state)
        end),
        receive
            {'DOWN', Ended, process, Registrar, Why} ->
                ?assertEqual({guard_not_loaded, [{Guard, not_purged}]}, Why)
        end,
        ?assert(is_process_alive(Inside))
    after
        exit(Inside, kill)
    end,
    receive
        {'DOWN', Ref, process, Inside, _} -> ok
    end.

%% `supervise` starts the tree then, and no longer runs the class's own method.
becomes_supervisor() ->
    Made =
        beamtalk_class_registry:class_exists('Supervisor') orelse
            beamtalk_class_registrar:register('Supervisor', #{superclass => 'Object'}),
    try
        %% White-box: no class of the pool has a method `supervise`.
        true = ets:delete(?FACTS, {class_side, ?B}),
        true = ets:insert(?FACTS, {{class_side, ?B}, {supervise, bt6614_side_b, class_supervise}}),
        Next = #{
            module => bt6614_side_b, selectors => [supervise], funs => [], process_bound => [new]
        },
        ok = ?FACTS:class_side_changes(?B, Next#{superclass => 'Object'}),
        ?assertNot(changed()),
        ok = ?FACTS:class_side_changes(?B, Next#{superclass => 'Supervisor'}),
        ?assert(changed()),
        %% The class above becomes one: `B`'s own method does not win then.
        ok = beamtalk_test_class_guard:forget([?B]),
        ok = beamtalk_class_guard:set([{?B, unchanged}]),
        Above = Next#{module => bt6614_side_a, selectors => []},
        ok = ?FACTS:class_side_changes(?A, Above#{superclass => 'Object'}),
        ?assertNot(changed()),
        ok = ?FACTS:class_side_changes(?A, Above#{superclass => 'Supervisor'}),
        ?assert(changed())
    after
        Made =:= true orelse beamtalk_class_registrar:remove('Supervisor')
    end.

%% The model checks this for its commands. It removes no class that has subclasses. Each fact alone:
%% they share the guard, so one would hide that the other comes too late.
nothing_early() ->
    Changes = [{superclass_removed, {fun() -> ?MODEL:remove(?A) end, none}} | changes()],
    Early = [
        {Name, Seen}
     || Fact <- [?FACT, {chain, ?B, ?CHAIN}],
        {Name, {Change, _}} <- Changes,
        ok <- [two_classes([Fact])],
        {_, Seen} <- [?GUARD_MODEL:watched(Change)],
        Seen =/= []
    ],
    ?assertEqual([], Early).

load_foreign_guard() ->
    Guard = beamtalk_class_guard:name(?B),
    Guard = beamtalk_test_module:load(
        io_lib:format(
            "-module('~ts').\n-export([changed/0, stay/0]).\nchanged() -> false.\n"
            "stay() -> receive stop -> ok end.\n",
            [Guard]
        )
    ),
    ok.

%% Found by the parallel model: `beamtalk_class_shadow_flags:mark_ready/0` compares outside the
%% registrar. When a module that records is about to load the guard, such a change must not find the
%% fact without its guard, which would then say that nothing changed.
change_while_recording() ->
    {ok, []} = ?MODEL:load(?C, 1, ?B),
    ok = beamtalk_test_class_guard:forget([?C]),
    Fact = {class_side, ?C, alpha, bt6614_side_a, class_alpha},
    {Recorder, Ref} = guards_locked(
        fun() -> ok = beamtalk_class_assumptions:record([Fact]) end,
        fun() ->
            ok = beamtalk_test_class_row:install_class_fun(?C, alpha, fun(_Self) -> new end)
        end
    ),
    receive
        {'DOWN', Ref, process, Recorder, Reason} -> ?assertEqual(normal, Reason)
    end,
    ?assert(changed(?C)).

%% A fact about a class that isn't there is in the table, and the guard still says that nothing changed.
%% A call of the module that gives the fact would be undefined now, so it has to wait for the `-on_load`.
call_while_recording() ->
    Fact = {class_side, ?C, alpha, bt6614_side_c, class_alpha},
    Caller = bt6614_side_caller,
    ok = beamtalk_class_assumptions:record([{getter, ?C, value}]),
    Test = self(),
    {Loader, Ref} = guards_locked(
        fun() ->
            Caller = beamtalk_test_module:load(
                io_lib:format(
                    "-module(~p).\n-export([send/0]).\n-on_load(facts/0).\n"
                    "facts() -> beamtalk_class_assumptions:record([~0p]).\n"
                    "send() -> case ~p:changed() of\n"
                    "  false -> bt6614_side_c:class_alpha(self);\n"
                    "  true -> ~p:dynamic(~p, alpha)\n"
                    "end.\n",
                    [Caller, Fact, beamtalk_class_guard:name(?C), ?MODEL, ?C]
                )
            )
        end,
        fun() ->
            %% White-box: what a send of another process could go by.
            ?assertMatch([_], ets:lookup(?FACTS, {class_side, ?C})),
            ?assertNot(changed(?C)),
            Sender = spawn_link(fun() -> Test ! {sent, Caller:send()} end),
            ok = beamtalk_test_wait:until(fun() ->
                erlang:process_info(Sender, status) =:= {status, waiting}
            end)
        end
    ),
    try
        receive
            {'DOWN', Ref, process, Loader, Reason} -> ?assertEqual(normal, Reason)
        end,
        receive
            {sent, Answer} -> ?assertEqual(class_not_found, Answer)
        end
    after
        ok = beamtalk_test_module:unload(Caller)
    end.

loads_a_guard() ->
    lists:member(whereis(beamtalk_class_registrar), beamtalk_fifo_lock:queue(beamtalk_class_guard)).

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
