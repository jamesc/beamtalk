%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%% **DDD Context:** Object System Context

-module(beamtalk_class_registrar_tests).

-moduledoc """
The one writer of class metadata (`beamtalk_class_registrar`, ADR 0167 §1).

A test that needs a request to be running holds the registrar inside one of the
`beamtalk_class_publish` calls it makes (`hold_at/2`).
""".

-include_lib("eunit/include/eunit.hrl").

-define(XREF, register_xref).

%% The tests kill the registrar more often than `beamtalk_runtime_sup` allows (five restarts in
%% ten seconds), and would take a runtime that an earlier module left running down with it.
setup() ->
    _ = application:stop(beamtalk_runtime),
    beamtalk_test_boot:registry(),
    ok = beamtalk_protocol_registry:init(),
    StopOwners = beamtalk_test_boot:constructor_owners(),
    ClassSup = beamtalk_test_boot:ensure_server(beamtalk_class_sup, [], #{unlink => true}),
    Monitor = beamtalk_test_boot:ensure_server(beamtalk_class_monitor, [], #{unlink => true}),
    Registrar = beamtalk_test_boot:ensure_server(beamtalk_class_registrar, [], #{unlink => true}),
    ok = meck:new(beamtalk_class_publish, [passthrough]),
    {StopOwners, ClassSup, Monitor, Registrar}.

teardown({StopOwners, ClassSup, Monitor, Registrar}) ->
    _ = meck:unload(),
    ok = beamtalk_test_boot:stop_server(Registrar),
    ok = beamtalk_test_boot:stop_server(Monitor),
    ok = beamtalk_test_boot:stop_server(ClassSup),
    StopOwners().

registrar_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        {"defines of one name at once: one class, the last definition's, and every caller is answered",
            fun concurrent_defines/0},
        {"a class is not there until its row is", fun invisible_until_published/0},
        {"a define whose caller dies is completed, announced once and watched", fun caller_dies/0},
        {"a definition that cannot be published leaves no class and no dead registrar",
            fun failed_define/0},
        {"a redefinition that cannot be published keeps the class", fun failed_redefine/0},
        {"a class killed while it is defined is restarted", fun killed_while_defined/0},
        {"a process that holds the name without a row is adopted", fun adopts_unpublished/0},
        {"a first registration only adds persistent_term keys", fun create_only_adds_terms/0},
        {"the late removal of an earlier process keeps the class defined since",
            fun late_removal/0},
        {"an update of a class that has no process changes nothing", fun update_not_running/0},
        {"a write does not wait for the class process", fun busy_class/0},
        {"a definition that names a renamed superclass gets the renamed class",
            fun renamed_superclass/0},
        {"an in-place rename keeps the class's facts and its explicit constructible",
            fun rename_keeps_facts/0},
        {"a class redefined by its module's own reload takes the new module's metadata",
            fun redefined_on_load/0},
        {"a crash restart that cannot be published keeps the class", fun failed_restart/0},
        {"a crash restart whose registrar is killed leaves a class that can be recovered",
            fun interrupted_restart/0},
        {"a rename whose registrar is killed before the new row is finished by the next one",
            fun() ->
                interrupted_rename(publish_class)
            end},
        {"a rename whose registrar is killed after the new row is finished by the next one",
            fun() ->
                interrupted_rename(published)
            end},
        {"a rename whose registrar and class are both killed leaves one class",
            fun interrupted_rename_of_killed/0},
        {"a class that a killed rename left without a name gets its old one back",
            fun rename_without_name/0},
        {"a rename whose registrar is killed after the old row went is settled",
            fun rename_not_settled/0},
        {"what a renamed class's constructors made does not go to the class defined next",
            fun rename_takes_constructed/0},
        {"a class whose registrar is killed right after its row is watched", fun() ->
            interrupted_define(published)
        end},
        {"a class whose registrar is killed before its row is completed by the same define",
            fun() -> interrupted_define(publish_class) end},
        {"a class whose registrar is killed while it removes it leaves no constructor owner",
            fun interrupted_removal/0},
        {"a new registrar does not bring back the classes that are down", fun crashed_stays_down/0},
        {"a class defined right after its predecessor crashed gets none of its owners",
            fun crash_takes_constructed/0},
        {"an index that dies during a definition does not undo it", fun index_dies/0},
        {"a class method is found while its class is renamed", fun send_during_rename/0},
        {"a class method is found when the rename ends during its lookup",
            fun send_across_rename/0},
        {"startLink: sent while the class is renamed runs, once the old row is gone", fun() ->
            construct_across_rename('startLink:', [arg], dropped)
        end},
        {"new sent while the class is renamed runs, once the old row is gone", fun() ->
            construct_across_rename(new, [], dropped)
        end},
        {"startLink: runs when the rename ends after its lookup", fun() ->
            construct_across_rename('startLink:', [arg], found)
        end},
        {"new runs when the rename ends after its lookup", fun() ->
            construct_across_rename(new, [], found)
        end}
    ]}.

%% A running runtime whose registrar is being restarted refuses a change; it does not let a
%% second writer do it.
missing_registrar_test_() ->
    beamtalk_test_boot:skip_if_runtime_supervised(
        "skipped: the runtime is running", fun() -> ?_test(missing_registrar()) end
    ).

missing_registrar() ->
    Name = beamtalk_test_unique:atom("BT5940Missing"),
    Sup = beamtalk_test_proc:spawn_idle(),
    true = erlang:register(beamtalk_runtime_sup, Sup),
    try
        ?assertEqual(
            {error, {registrar_down, noproc}},
            beamtalk_class_registrar:register(Name, info())
        ),
        ?assertEqual(undefined, beamtalk_class_registry:whereis_class(Name))
    after
        beamtalk_test_proc:kill_and_wait(Sup)
    end.

%%% ============================================================================
%%% Tests
%%% ============================================================================

concurrent_defines() ->
    Name = beamtalk_test_unique:atom("BT5940Many"),
    Held = beamtalk_test_unique:atom("BT5940Held"),
    ok = hold_at(?XREF, Held),
    %% All of them wait behind one request that is running.
    First = define(Held, info()),
    Registrar = held(),
    Defines = [
        define(Name, (info())#{class_methods => #{list_to_atom([$m, C]) => method()}})
     || C <- "abcdefgh"
    ],
    [ok = await_waiting(Pid) || {Pid, _} <- Defines],
    ?assertEqual(undefined, beamtalk_class_registry:whereis_class(Name)),
    Registrar ! release,
    ?assertMatch({ok, _}, answer(First)),
    [{ok, Class} | _] = Answers = [answer(D) || D <- Defines],
    ?assertEqual([{ok, Class}], lists:usort(Answers)),
    ?assertEqual(Class, beamtalk_class_registry:whereis_class(Name)),
    {ok, _, Selectors} = beamtalk_class_metadata:lookup_methods(Name),
    ?assertMatch([_], Selectors),
    stop([Name, Held]).

invisible_until_published() ->
    Name = beamtalk_test_unique:atom("BT5940Unseen"),
    ok = hold_at(publish_class, Name),
    Define = define(Name, info()),
    Registrar = held(),
    ?assert(is_pid(beamtalk_class_registry:whereis_class(Name))),
    ?assertEqual(undefined, beamtalk_class_registry:ensure_class(Name)),
    ?assertEqual({error, not_registered}, beamtalk_class_registry:recover_class(Name)),
    ?assertEqual(none, beamtalk_object_class_read:named_superclass(Name)),
    Registrar ! release,
    {ok, Class} = answer(Define),
    ?assertEqual(Class, beamtalk_class_registry:ensure_class(Name)),
    stop([Name]).

caller_dies() ->
    Name = beamtalk_test_unique:atom("BT5940Orphan"),
    ok = hold_at(?XREF, Name),
    {Caller, _Ref} = define(Name, info()),
    Registrar = held(),
    ok = beamtalk_test_proc:kill_and_wait(Caller),
    Registrar ! release,
    ok = beamtalk_class_registrar:sync(4000),
    Class = beamtalk_class_registry:ensure_class(Name),
    ?assert(is_pid(Class)),
    ?assertEqual(1, announced(Name)),
    ok = beamtalk_test_wait:monitored_by(Class, beamtalk_class_monitor),
    stop([Name]).

failed_define() ->
    Name = beamtalk_test_unique:atom("BT5940Fails"),
    ok = fail_at(publish_class, Name),
    Registrar = whereis(beamtalk_class_registrar),
    ?assertMatch({error, {bt5940_broken, _}}, beamtalk_class_registrar:register(Name, info())),
    ?assertEqual(undefined, beamtalk_class_registry:whereis_class(Name)),
    ?assertEqual(not_found, beamtalk_class_metadata:lookup_owner(Name)),
    ?assertEqual(0, announced(Name)),
    ?assertEqual(Registrar, whereis(beamtalk_class_registrar)),
    ok = meck:expect(beamtalk_class_publish, publish_class, fun(A, B, C, D, E) ->
        meck:passthrough([A, B, C, D, E])
    end),
    ?assertMatch({ok, _}, beamtalk_class_registrar:register(Name, info())),
    stop([Name]).

failed_redefine() ->
    Name = beamtalk_test_unique:atom("BT5940KeepsOld"),
    {ok, Class} = beamtalk_class_registrar:register(Name, (info())#{fields => [old]}),
    ok = fail_at(publish_class, Name),
    ?assertMatch(
        {error, {bt5940_broken, _}},
        beamtalk_class_registrar:register(Name, (info())#{fields => [new]})
    ),
    ?assertEqual(Class, beamtalk_class_registry:ensure_class(Name)),
    ?assertEqual({ok, [old]}, beamtalk_class_metadata:lookup_instance_variables(Name)),
    stop([Name]).

%% The class exists once its row does, so this is a crash like any other: the monitor
%% restarts the class from its module.
killed_while_defined() ->
    Name = beamtalk_test_unique:atom("BT5940Killed"),
    Module = beamtalk_test_unique:atom("bt5940_killed"),
    Module = beamtalk_test_module:meta_module(Module, #{
        module_abi => beamtalk_module_abi:abi(),
        superclass => nil,
        fields => [],
        method_info => #{}
    }),
    ok = hold_at(?XREF, Name),
    Define = define(Name, (info())#{module => Module}),
    Registrar = held(),
    Killed = beamtalk_class_registry:whereis_class(Name),
    ok = beamtalk_test_proc:kill_and_wait(Killed),
    Registrar ! release,
    ?assertEqual({ok, Killed}, answer(Define)),
    ok = beamtalk_test_wait:until(fun() ->
        is_pid(beamtalk_class_registry:whereis_class(Name))
    end),
    ?assertNotEqual(Killed, beamtalk_class_registry:ensure_class(Name)),
    stop([Name]),
    beamtalk_test_module:unload(Module).

%% What a registrar killed between the start of the process and the row leaves behind.
adopts_unpublished() ->
    Name = beamtalk_test_unique:atom("BT5940Adopt"),
    {ok, Pid} = beamtalk_object_class:start_process(nolink, Name),
    ?assertEqual(undefined, beamtalk_class_registry:ensure_class(Name)),
    ?assertEqual({ok, Pid}, beamtalk_class_registrar:register(Name, info())),
    ?assertEqual(Pid, beamtalk_class_registry:ensure_class(Name)),
    stop([Name]).

%% Replacing or erasing a key can cost a scan of every process on the node, so only a
%% redefinition may.
create_only_adds_terms() ->
    Name = beamtalk_test_unique:atom("BT5940Terms"),
    Info = (info())#{
        class_methods => #{
            make => #{block => fun(_Self) -> made end, arity => 1},
            new => #{block => fun(_Self) -> made end, arity => 1}
        }
    },
    Before = maps:from_list(persistent_term:get()),
    Calls = term_writes(fun() ->
        {ok, _} = beamtalk_class_registrar:register(Name, Info)
    end),
    Written = [Key || {put, [Key, _Value]} <- Calls],
    ?assertEqual([], [Key || {erase, [Key]} <- Calls]),
    ?assertEqual([], [Key || Key <- Written, is_map_key(Key, Before)]),
    ?assertEqual(lists:usort(Written), lists:sort(Written)),
    %% The trace sees such a write: the redefinition drops the class's funs.
    Again = term_writes(fun() -> {ok, _} = beamtalk_class_registrar:register(Name, info()) end),
    ?assertNotEqual([], [Key || {erase, [Key]} <- Again]),
    stop([Name]).

late_removal() ->
    Name = beamtalk_test_unique:atom("BT5940Late"),
    {ok, Old} = beamtalk_class_registrar:register(Name, info()),
    ok = beamtalk_class_registrar:remove(Name, Old),
    ?assertEqual(undefined, beamtalk_class_registry:whereis_class(Name)),
    {ok, New} = beamtalk_class_registrar:register(Name, info()),
    ?assertNotEqual(Old, New),
    ok = beamtalk_class_registrar:remove(Name, Old),
    ?assertEqual(New, beamtalk_class_registry:ensure_class(Name)),
    ?assertEqual({alive, New}, beamtalk_class_registrar:remove_dead(Name)),
    ok = beamtalk_test_proc:kill_and_wait(Old),
    ?assertEqual(New, beamtalk_class_registry:ensure_class(Name)),
    stop([Name]).

update_not_running() ->
    Name = beamtalk_test_unique:atom("BT5940Absent"),
    ?assertEqual({error, not_running}, beamtalk_class_registrar:update(Name, info())),
    ?assertEqual({error, not_running}, beamtalk_class_registrar:rename(Name, 'BT5940Other')),
    ?assertEqual({error, class_not_found}, beamtalk_class_registrar:set_doc(Name, <<"doc">>)),
    ?assertEqual(absent, beamtalk_class_registrar:remove_class_method(Name, foo)),
    ?assertEqual(gone, beamtalk_class_registrar:remove_dead(Name)),
    ?assertEqual(not_found, beamtalk_class_metadata:lookup_owner(Name)).

busy_class() ->
    Name = beamtalk_test_unique:atom("BT5940Busy"),
    Renamed = beamtalk_test_unique:atom("BT5940BusyToo"),
    Info = (info())#{class_methods => #{extra => method()}},
    {ok, Class} = beamtalk_class_registrar:register(Name, Info),
    ok = sys:suspend(Class),
    ?assertEqual({ok, Class}, beamtalk_class_registrar:register(Name, Info)),
    ?assertEqual(ok, beamtalk_class_registrar:set_doc(Name, <<"doc">>)),
    ?assertEqual(removed, beamtalk_class_registrar:remove_class_method(Name, extra)),
    ?assertEqual({ok, Class}, beamtalk_class_registrar:rename(Name, Renamed)),
    ok = sys:resume(Class),
    ?assertEqual(Renamed, beamtalk_object_class:class_name(Class)),
    ?assertEqual({ok, <<"doc">>}, beamtalk_class_metadata:lookup_class_doc(Renamed)),
    stop([Renamed]).

renamed_superclass() ->
    Old = beamtalk_test_unique:atom("BT5940Super"),
    New = beamtalk_test_unique:atom("BT5940SuperNow"),
    Sub = beamtalk_test_unique:atom("BT5940Sub"),
    {ok, _} = beamtalk_class_registrar:register(Old, info()),
    {ok, _} = beamtalk_class_registrar:rename(Old, New),
    {ok, _} = beamtalk_class_registrar:register(Sub, (info())#{superclass => Old}),
    ?assertEqual({ok, New}, beamtalk_class_metadata:lookup_superclass(Sub)),
    %% A class that took the name since is the superclass.
    {ok, _} = beamtalk_class_registrar:register(Old, info()),
    {ok, _} = beamtalk_class_registrar:register(Sub, (info())#{superclass => Old}),
    ?assertEqual({ok, New}, beamtalk_class_metadata:lookup_superclass(Sub)),
    stop([Sub]),
    {ok, _} = beamtalk_class_registrar:register(Sub, (info())#{superclass => Old}),
    ?assertEqual({ok, Old}, beamtalk_class_metadata:lookup_superclass(Sub)),
    stop([Sub, Old, New]).

rename_keeps_facts() ->
    Old = beamtalk_test_unique:atom("BT5940Facts"),
    New = beamtalk_test_unique:atom("BT5940FactsNow"),
    Info = (info())#{
        fields => [x],
        field_defaults => #{x => <<"1">>},
        instance_methods => #{x => #{arity => 0}},
        method_source => #{x => <<"x => 1">>},
        method_return_types => #{x => 'Integer'},
        class_methods => #{make => #{block => fun(_Self) -> made end, arity => 1}},
        doc => <<"doc">>,
        is_constructible => false
    },
    {ok, Class} = beamtalk_class_registrar:register(Old, Info),
    {ok, Before} = beamtalk_class_facts:current_view(Old),
    {ok, RowBefore} = beamtalk_class_metadata:snapshot(Old),
    ?assertEqual({ok, Class}, beamtalk_class_registrar:rename(Old, New)),
    {ok, After} = beamtalk_class_facts:current_view(New),
    {ok, RowAfter} = beamtalk_class_metadata:snapshot(New),
    ?assertEqual(Before#{name := New}, After),
    ?assertEqual(maps:remove(name, RowBefore), maps:remove(name, RowAfter)),
    ?assertEqual(not_found, beamtalk_class_facts:current_view(Old)),
    ?assertEqual(made, beamtalk_object_class:class_send(Class, make, [])),
    stop([New]).

%% While a module's `-on_load` runs, its new code cannot be called: `__beamtalk_meta/0` is
%% the old code's, or missing in a module that is loaded for the first time. So a class
%% that is live already takes its `uses:` list, and what the compiler server is told, from
%% the metadata in the definition. The second reload is another package's module.
redefined_on_load() ->
    Name = beamtalk_test_unique:atom("BT5940Reloaded"),
    Module = beamtalk_test_unique:atom("bt5940_reloaded"),
    Other = beamtalk_test_unique:atom("bt5940_other_package"),
    try
        [
            begin
                ok = beamtalk_test_module:load(M, on_load_source(M, Name, Field, Uses)),
                Class = beamtalk_class_registry:ensure_class(Name),
                ?assert(is_pid(Class)),
                ?assertEqual({ok, M}, beamtalk_class_metadata:lookup_module(Name)),
                ?assertEqual(
                    {ok, [Field]}, beamtalk_class_metadata:lookup_instance_variables(Name)
                ),
                ?assertEqual(Uses, beamtalk_protocol_registry:used_protocols(Name)),
                ?assertMatch(
                    #{fields := [Field], uses := Uses},
                    meck:capture(
                        last,
                        beamtalk_class_publish,
                        notify_compiler_server_register,
                        [Name, '_'],
                        2
                    )
                )
            end
         || {M, Field, Uses} <- [
                {Module, first, ['BT5940P']},
                {Module, second, ['BT5940Q', 'BT5940R']},
                {Other, third, ['BT5940S']}
            ]
        ]
    after
        stop([Name]),
        beamtalk_test_module:unload(Module),
        beamtalk_test_module:unload(Other)
    end.

%% The row stays, with a dead owner, so the next restart brings the class back. The failed
%% attempt counts against the restart limit.
failed_restart() ->
    {Name, Module, Info} = compiled_class("BT5940Restart"),
    {ok, Class} = beamtalk_class_registrar:register(Name, Info),
    %% The monitor would restart it at once.
    ok = beamtalk_class_monitor:unwatch(Name),
    ok = meck:expect(beamtalk_class_publish, notify_compiler_server_register, fun(_, _) ->
        meck:exception(error, bt5940_broken)
    end),
    ok = beamtalk_test_proc:kill_and_wait(Class),
    ?assertMatch({error, {bt5940_broken, _}}, beamtalk_class_registry:restart_class(Name)),
    ?assertEqual(undefined, beamtalk_class_registry:whereis_class(Name)),
    ?assertEqual({ok, Module}, beamtalk_class_metadata:lookup_module(Name)),
    ?assertMatch({error, {bt5940_broken, _}}, beamtalk_class_registry:restart_class(Name)),
    ok = meck:expect(beamtalk_class_publish, notify_compiler_server_register, fun(_, _) -> ok end),
    ?assert(is_pid(beamtalk_class_registry:ensure_class(Name))),
    %% Three attempts were made, which is the limit.
    ?assertNotEqual(ok, beamtalk_class_restart_limit:check(Name)),
    stop([Name]),
    beamtalk_test_module:unload(Module).

%% The new process holds the name, and the row still names the dead one.
interrupted_restart() ->
    {Name, Module, Info} = compiled_class("BT5940Interrupted"),
    {ok, Class} = beamtalk_class_registrar:register(Name, Info),
    %% The monitor would restart it at once.
    ok = beamtalk_class_monitor:unwatch(Name),
    ok = beamtalk_test_proc:kill_and_wait(Class),
    ok = hold_at(publish_class, Name),
    Restart = spawn_monitor(fun() ->
        exit({answer, beamtalk_class_registry:restart_class(Name)})
    end),
    Registrar = held(),
    ok = beamtalk_test_proc:kill_and_wait(Registrar),
    ?assertEqual({error, {registrar_down, killed}}, answer(Restart)),
    ?assertEqual({ok, Class}, beamtalk_class_metadata:lookup_owner(Name)),
    Next = next_registrar(),
    New = beamtalk_class_registry:ensure_class(Name),
    ?assertEqual({ok, New}, beamtalk_class_metadata:lookup_owner(Name)),
    ?assertEqual(Name, beamtalk_object_class:class_name(New)),
    stop([Name]),
    beamtalk_test_module:unload(Module),
    beamtalk_test_boot:stop_server(Next).

%% The rename takes effect as a whole, whatever the caller was told.
interrupted_rename(At) ->
    Old = beamtalk_test_unique:atom("BT6711Old"),
    New = beamtalk_test_unique:atom("BT6711New"),
    Sub = beamtalk_test_unique:atom("BT6711Sub"),
    Meta = #{uses => ['BT6711Protocol']},
    {ok, Class} = beamtalk_class_registrar:register(Old, (info())#{meta => Meta}),
    ?assertEqual(['BT6711Protocol'], beamtalk_protocol_registry:used_protocols(Old)),
    {ok, _} = beamtalk_class_registrar:register(Sub, (info())#{superclass => Old}),
    {ok, Owner} = beamtalk_constructor_owner:ensure(Old),
    ok = hold_at(At, New),
    Rename = spawn_monitor(fun() -> exit({answer, beamtalk_class_registrar:rename(Old, New)}) end),
    ok = beamtalk_test_proc:kill_and_wait(held()),
    ?assertEqual({error, {registrar_down, killed}}, answer(Rename)),
    Next = next_registrar(),
    ?assertEqual({ok, Class}, beamtalk_class_metadata:lookup_owner(New)),
    ?assertEqual(Class, beamtalk_class_registry:ensure_class(New)),
    ?assertEqual(New, beamtalk_object_class:class_name(Class)),
    ?assertEqual(not_found, beamtalk_class_metadata:lookup_owner(Old)),
    ?assertEqual({ok, New}, beamtalk_class_registry:current_name(Old)),
    ?assertEqual({ok, New}, beamtalk_class_metadata:lookup_superclass(Sub)),
    ?assertEqual(['BT6711Protocol'], beamtalk_protocol_registry:used_protocols(New)),
    ?assertEqual([], beamtalk_protocol_registry:used_protocols(Old)),
    ?assertEqual({ok, Owner}, beamtalk_constructor_owner:lookup(New)),
    ?assertEqual([], beamtalk_class_registry:unfinished_renames()),
    ?assertEqual({error, not_running}, beamtalk_class_registrar:rename(Old, New)),
    stop([Sub, New]),
    ok = beamtalk_constructor_owner:stop_all(New),
    beamtalk_test_boot:stop_server(Next).

interrupted_rename_of_killed() ->
    {Old, Module, Info} = compiled_class("BT6711OldKilled"),
    New = beamtalk_test_unique:atom("BT6711NewKilled"),
    {ok, Class} = beamtalk_class_registrar:register(Old, Info),
    ok = beamtalk_class_monitor:unwatch(Old),
    ok = hold_at(published, New),
    Rename = spawn_monitor(fun() -> exit({answer, beamtalk_class_registrar:rename(Old, New)}) end),
    Registrar = held(),
    ok = beamtalk_test_proc:kill_and_wait(Class),
    ok = beamtalk_test_proc:kill_and_wait(Registrar),
    ?assertEqual({error, {registrar_down, killed}}, answer(Rename)),
    Next = next_registrar(),
    ?assertEqual(not_found, beamtalk_class_metadata:lookup_owner(Old)),
    ?assertEqual(undefined, beamtalk_class_registry:ensure_class(Old)),
    ?assert(is_pid(beamtalk_class_registry:ensure_class(New))),
    stop([New]),
    beamtalk_test_module:unload(Module),
    beamtalk_test_boot:stop_server(Next).

%% The two steps between which nothing can hold the registrar, done by hand.
rename_without_name() ->
    Name = beamtalk_test_unique:atom("BT6711Nameless"),
    {ok, Class} = beamtalk_class_registrar:register(Name, info()),
    ok = beamtalk_class_registry:mark_renaming(Name, dead_registrar()),
    true = erlang:unregister(beamtalk_class_registry:registry_name(Name)),
    ?assertEqual({error, unregistered_alive}, beamtalk_class_registry:recover_class(Name)),
    Next = kill_registrar(),
    ?assertEqual({ok, Class}, beamtalk_class_registry:recover_class(Name)),
    ?assertEqual([], beamtalk_class_registry:unfinished_renames()),
    stop([Name]),
    beamtalk_test_boot:stop_server(Next).

rename_not_settled() ->
    Old = beamtalk_test_unique:atom("BT6711Unsettled"),
    New = beamtalk_test_unique:atom("BT6711Settled"),
    {ok, Class} = beamtalk_class_registrar:register(Old, info()),
    {ok, Class} = beamtalk_class_registrar:rename(Old, New),
    ok = beamtalk_protocol_registry:register_uses(Old, ['BT6711Protocol']),
    ok = beamtalk_class_registry:mark_renaming(Old, dead_registrar()),
    Next = kill_registrar(),
    ?assertEqual([], beamtalk_protocol_registry:used_protocols(Old)),
    ?assertEqual([], beamtalk_class_registry:unfinished_renames()),
    ?assertEqual(Class, beamtalk_class_registry:ensure_class(New)),
    stop([New]),
    beamtalk_test_boot:stop_server(Next).

%% The define waits behind the rename, so it runs before the renamer has its answer.
rename_takes_constructed() ->
    Old = beamtalk_test_unique:atom("BT6711Maker"),
    New = beamtalk_test_unique:atom("BT6711MakerNow"),
    {ok, _} = beamtalk_class_registrar:register(Old, info()),
    {ok, Owner} = beamtalk_constructor_owner:ensure(Old),
    ok = hold_at(publish_class, New),
    {Renamer, _} =
        Rename = spawn_monitor(fun() ->
            exit({answer, beamtalk_object_class:rename(Old, New)})
        end),
    Registrar = held(),
    {Definer, _} = Define = define(Old, info()),
    ok = await_waiting(Definer),
    true = erlang:suspend_process(Renamer),
    Registrar ! release,
    ?assertMatch({ok, _}, answer(Define)),
    true = erlang:resume_process(Renamer),
    ?assertMatch({ok, _}, answer(Rename)),
    ?assertEqual({ok, Owner}, beamtalk_constructor_owner:lookup(New)),
    ?assertEqual(not_found, beamtalk_constructor_owner:lookup(Old)),
    stop([Old, New]),
    ok = beamtalk_constructor_owner:stop_all(New).

%% After a stop and start of the runtime there is a row for every class of before. The new
%% registrar leaves them alone.
crashed_stays_down() ->
    {Name, Module, Info} = compiled_class("BT6711Down"),
    {ok, Class} = beamtalk_class_registrar:register(Name, Info),
    ok = beamtalk_class_monitor:unwatch(Name),
    ok = beamtalk_test_proc:kill_and_wait(Class),
    Next = kill_registrar(),
    ok = beamtalk_test_wait:sync(beamtalk_class_monitor),
    ?assertEqual(undefined, beamtalk_class_registry:whereis_class(Name)),
    ?assert(is_pid(beamtalk_class_registry:ensure_class(Name))),
    stop([Name]),
    beamtalk_test_module:unload(Module),
    beamtalk_test_boot:stop_server(Next).

%% Found by the model test. A crashed class without a module is removed by the first process that
%% sees it, and a second one finds no class to remove.
interrupted_removal() ->
    {Name, Owner} = crashed_with_owner(),
    ok = meck:new(beamtalk_constructor_owner, [passthrough]),
    ok = meck:expect(
        beamtalk_constructor_owner,
        class_gone,
        fun(Gone) ->
            Gone =:= Name andalso exit(self(), kill),
            meck:passthrough([Gone])
        end
    ),
    ?assertEqual({error, {registrar_down, killed}}, beamtalk_class_registrar:remove_dead(Name)),
    ok = meck:unload(beamtalk_constructor_owner),
    Next = next_registrar(),
    ok = beamtalk_test_wait:dead(Owner),
    ?assertEqual(gone, beamtalk_class_registrar:remove_dead(Name)),
    ?assertEqual([], beamtalk_constructor_owner:owners(Name)),
    ok = beamtalk_test_boot:stop_server(Next).

%% The registrar takes them within the removal, so a define that follows it at once is late.
crash_takes_constructed() ->
    {Name, Owner} = crashed_with_owner(),
    ?assertEqual(ok, beamtalk_class_registrar:remove_dead(Name)),
    ?assertMatch({ok, _}, beamtalk_class_registrar:register(Name, info())),
    ok = beamtalk_test_wait:dead(Owner),
    ?assertEqual(not_found, beamtalk_constructor_owner:lookup(Name)),
    stop([Name]).

crashed_with_owner() ->
    Name = beamtalk_test_unique:atom("BT6711Crashed"),
    {ok, Class} = beamtalk_class_registrar:register(Name, info()),
    {ok, Owner} = beamtalk_constructor_owner:ensure(Name),
    ok = beamtalk_class_monitor:unwatch(Name),
    ok = beamtalk_test_wait:sync(beamtalk_class_monitor),
    ok = beamtalk_test_proc:kill_and_wait(Class),
    {Name, Owner}.

%% The caller is told that the define failed. With a row the class is there, and is restarted
%% after a crash; without one it is not. Defined again, it is complete in both cases.
interrupted_define(At) ->
    {Name, Module, Info} = compiled_class("BT6711Defined"),
    ok = hold_at(At, Name),
    Define = define(Name, Info),
    ok = beamtalk_test_proc:kill_and_wait(held()),
    ?assertEqual({error, {registrar_down, killed}}, answer(Define)),
    Next = next_registrar(),
    case At of
        published ->
            Killed = beamtalk_class_registry:ensure_class(Name),
            ok = beamtalk_test_wait:monitored_by(Killed, beamtalk_class_monitor),
            ok = beamtalk_test_proc:kill_and_wait(Killed),
            ok = beamtalk_test_wait:until(fun() ->
                is_pid(beamtalk_class_registry:whereis_class(Name))
            end);
        publish_class ->
            ?assertEqual(undefined, beamtalk_class_registry:whereis_class(Name))
    end,
    ?assertMatch({ok, _}, beamtalk_class_registrar:register(Name, Info)),
    ?assert(is_pid(beamtalk_class_registry:ensure_class(Name))),
    ?assertEqual(1, announced(Name) - restarts(At)),
    stop([Name]),
    beamtalk_test_module:unload(Module),
    beamtalk_test_boot:stop_server(Next).

restarts(published) -> 1;
restarts(publish_class) -> 0.

dead_registrar() ->
    Pid = beamtalk_test_proc:spawn_idle(),
    ok = beamtalk_test_proc:kill_and_wait(Pid),
    Pid.

kill_registrar() ->
    ok = beamtalk_test_proc:kill_and_wait(whereis(beamtalk_class_registrar)),
    next_registrar().

%% The runtime is stopped (`setup/0`), so the test starts the next registrar.
next_registrar() ->
    beamtalk_test_boot:ensure_server(beamtalk_class_registrar, [], #{unlink => true}).

index_dies() ->
    {Name, Module, Info0} = compiled_class("BT5940NoIndex"),
    Info = Info0#{
        method_xref => [#{selector => foo}],
        state_var_xref => [#{name => x, line => 1}]
    },
    Real = whereis(beamtalk_xref),
    is_pid(Real) andalso erlang:unregister(beamtalk_xref),
    try
        {ok, Class} = with_dying_index(fun() -> beamtalk_class_registrar:register(Name, Info) end),
        ?assertEqual(Class, beamtalk_class_registry:ensure_class(Name)),
        ?assertEqual(
            {ok, Class},
            with_dying_index(fun() -> beamtalk_class_registrar:register(Name, Info) end)
        ),
        ?assertEqual(Class, beamtalk_class_registry:ensure_class(Name))
    after
        is_pid(Real) andalso erlang:register(beamtalk_xref, Real),
        stop([Name]),
        beamtalk_test_module:unload(Module)
    end.

%% `beamtalk_xref` is a process that dies of the first write it gets.
with_dying_index(Fun) ->
    {Index, Ref} = spawn_monitor(fun() ->
        true = erlang:register(beamtalk_xref, self()),
        receive
            {'$gen_call', _From, _Write} -> exit(bt5940_index_died)
        end
    end),
    ok = beamtalk_test_wait:until(fun() -> whereis(beamtalk_xref) =:= Index end),
    Answer = Fun(),
    receive
        {'DOWN', Ref, process, Index, Reason} -> ?assertEqual(bt5940_index_died, Reason)
    after 4000 -> error(index_not_written)
    end,
    Answer.

compiled_class(Prefix) ->
    Name = beamtalk_test_unique:atom(Prefix),
    Module = beamtalk_test_unique:atom("bt5940_compiled"),
    Meta = #{
        module_abi => beamtalk_module_abi:abi(),
        superclass => nil,
        fields => [],
        method_info => #{}
    },
    Module = beamtalk_test_module:meta_module(Module, Meta),
    {Name, Module, (info())#{module => Module, meta => Meta}}.

%% The class process runs the method, while the registrar is about to write the new row.
send_during_rename() ->
    Old = beamtalk_test_unique:atom("BT5940Moving"),
    New = beamtalk_test_unique:atom("BT5940Moved"),
    {ok, Class} = beamtalk_class_registrar:register(Old, making()),
    ok = hold_at(publish_class, New),
    {Renamer, Ref} = spawn_monitor(fun() ->
        exit({answer, beamtalk_class_registrar:rename(Old, New)})
    end),
    Registrar = held(),
    ?assertEqual(made, call_method(Class)),
    Registrar ! release,
    ?assertEqual({ok, Class}, answer({Renamer, Ref})),
    ?assertEqual(made, call_method(Class)),
    stop([New]).

%% The class is renamed after the class process has read its name, and before it looks the
%% method up. The registrar does not wait for a class process, so this one can ask it.
send_across_rename() ->
    Old = beamtalk_test_unique:atom("BT5940Crossing"),
    New = beamtalk_test_unique:atom("BT5940Crossed"),
    {ok, Class} = beamtalk_class_registrar:register(Old, making()),
    ok = meck:new(beamtalk_class_dispatch, [passthrough]),
    ok = meck:expect(beamtalk_class_dispatch, handle_class_method_call, fun(S, A, Name, M, _) ->
        Name =:= Old andalso ({ok, Class} = beamtalk_class_registrar:rename(Old, New)),
        Methods =
            case beamtalk_class_metadata:lookup_method_records(Name, class) of
                Records when is_map(Records) -> Records;
                _ -> #{}
            end,
        meck:passthrough([S, A, Name, M, Methods])
    end),
    ?assertEqual(made, call_method(Class)),
    ?assertEqual(New, beamtalk_object_class:class_name(Class)),
    stop([New]).

%% BT-6711, found by the model test: `rename(D, E)` beside a constructor of the class answered
%% `does_not_understand` or `class_not_found`, and `new` an instance that the class's own `new`
%% had not made. The class exists all the time.
%%
%% The class has an owner, which takes its class's name before the rename and looks the
%% constructor up after it (`dropped`), or finds the constructor before it, and reads its
%% body after it (`found`).
construct_across_rename(Selector, Args, At) ->
    Old = beamtalk_test_unique:atom("BT6711Building"),
    New = beamtalk_test_unique:atom("BT6711Built"),
    {ok, Class} = beamtalk_class_registrar:register(Old, constructing()),
    {ok, Owner} = beamtalk_constructor_owner:ensure(Old),
    Rename = fun(Name) ->
        self() =:= Owner andalso Name =:= Old andalso
            ({ok, Class} = beamtalk_class_registrar:rename(Old, New))
    end,
    case At of
        dropped ->
            ok = meck:new(beamtalk_class_dispatch, [passthrough]),
            ok = meck:expect(beamtalk_class_dispatch, run_class_method, fun(
                S, A, {_, Name, _} = Self
            ) ->
                Rename(Name),
                meck:passthrough([S, A, Self])
            end);
        found ->
            %% Asked when the lookup has found the constructor in the row.
            ok = meck:new(beamtalk_class_registry, [passthrough]),
            ok = meck:expect(beamtalk_class_registry, raise_if_down, fun(Name) ->
                Rename(Name),
                meck:passthrough([Name])
            end)
    end,
    ?assertEqual(
        {made, Args},
        beamtalk_message_dispatch:send(beamtalk_class_object:new(Old, Class), Selector, Args)
    ),
    ?assertEqual({ok, New}, beamtalk_class_registry:class_name_for_pid(Class)),
    stop([New]),
    ok = beamtalk_constructor_owner:stop_all(New).

constructing() ->
    (info())#{
        class_methods => #{
            new => #{block => fun(_Self) -> {made, []} end, arity => 1},
            'startLink:' => #{block => fun(_Self, Arg) -> {made, [Arg]} end, arity => 2}
        }
    }.

making() ->
    (info())#{class_methods => #{make => #{block => fun(_Self) -> made end, arity => 1}}}.

%% As a process-bound send does, so that the method runs in the class process.
call_method(Class) ->
    case
        gen_server:call(
            Class, {class_method_call, make, [], {undefined, undefined, undefined, undefined}}, 4000
        )
    of
        {ok, Answer} -> Answer;
        Other -> Other
    end.

%% As the compiler generates it: the definition carries the metadata.
on_load_source(Module, Name, Field, Uses) ->
    Meta = #{
        module_abi => beamtalk_module_abi:abi(),
        superclass => nil,
        fields => [Field],
        method_info => #{},
        uses => Uses
    },
    io_lib:format(
        "-module(~p).\n"
        "-export(['__beamtalk_meta'/0, register_class/0]).\n"
        "-on_load(register_class/0).\n"
        "'__beamtalk_meta'() -> ~p.\n"
        "register_class() ->\n"
        "    {ok, _} = beamtalk_class_registrar:register(~p, #{module => ~p, meta => ~p,\n"
        "        superclass => none, instance_methods => #{}, class_methods => #{}}),\n"
        "    ok.\n",
        [Module, Meta, Name, Module, Meta]
    ).

%%% ============================================================================
%%% Helpers
%%% ============================================================================

info() ->
    #{superclass => none, instance_methods => #{}, class_methods => #{}}.

method() ->
    #{block => fun(_Self) -> ok end, arity => 1}.

define(Name, Info) ->
    spawn_monitor(fun() -> exit({answer, beamtalk_class_registrar:register(Name, Info)}) end).

answer({Pid, Ref}) ->
    receive
        {'DOWN', Ref, process, Pid, {answer, Answer}} -> Answer
    after 4000 -> error({no_answer, erlang:process_info(Pid, current_stacktrace)})
    end.

await_waiting(Pid) ->
    beamtalk_test_wait:until(fun() ->
        erlang:process_info(Pid, status) =:= {status, waiting}
    end).

stop(Names) ->
    lists:foreach(fun beamtalk_test_class:stop_graceful/1, Names).

announced(Name) ->
    meck:num_calls(beamtalk_class_publish, announce_class_lifecycle, ['ClassLoaded', Name]).

%% The registrar stops once where it calls `beamtalk_class_publish:Fun` for `Name`.
hold_at(Fun, Name) ->
    Test = self(),
    Once = atomics:new(1, []),
    at(Fun, Name, fun() ->
        case atomics:compare_exchange(Once, 1, 0, 1) of
            ok ->
                Test ! {held, self()},
                %% sleep: bounded, so a failed test does not hold every later request.
                receive
                    release -> ok
                after 4500 -> ok
                end;
            _ ->
                ok
        end
    end).

held() ->
    receive
        {held, Pid} -> Pid
    after 4000 -> error(registrar_not_held)
    end.

fail_at(Fun, Name) ->
    at(Fun, Name, fun() -> meck:exception(error, bt5940_broken) end).

at(?XREF, Name, Do) ->
    meck:expect(beamtalk_class_publish, ?XREF, fun(N, Xref) ->
        N =:= Name andalso Do(),
        meck:passthrough([N, Xref])
    end);
at(publish_class, Name, Do) ->
    meck:expect(beamtalk_class_publish, publish_class, fun(Mode, #{name := N} = View, M, C, X) ->
        N =:= Name andalso Do(),
        meck:passthrough([Mode, View, M, C, X])
    end);
%% Right after the row is written.
at(published, Name, Do) ->
    meck:expect(beamtalk_class_publish, publish_class, fun(Mode, #{name := N} = View, M, C, X) ->
        ok = meck:passthrough([Mode, View, M, C, X]),
        N =:= Name andalso Do(),
        ok
    end).

%% The `persistent_term` writes the registrar makes while `Fun` runs.
term_writes(Fun) ->
    Registrar = whereis(beamtalk_class_registrar),
    Session = trace:session_create(?MODULE, self(), []),
    try
        1 = trace:process(Session, Registrar, true, [call]),
        1 = trace:function(Session, {persistent_term, put, 2}, true, []),
        1 = trace:function(Session, {persistent_term, erase, 1}, true, []),
        Fun(),
        Delivered = trace:delivered(Session, Registrar),
        receive
            {trace_delivered, Registrar, Delivered} -> ok
        after 4000 -> error(trace_not_delivered)
        end,
        collect(Registrar)
    after
        true = trace:session_destroy(Session)
    end.

collect(Registrar) ->
    receive
        {trace, Registrar, call, {persistent_term, Write, Args}} ->
            [{Write, Args} | collect(Registrar)]
    after 0 -> []
    end.
