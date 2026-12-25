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
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

-define(XREF, register_xref).

%% The tests kill the registrar more often than `beamtalk_runtime_sup` allows (five restarts in
%% ten seconds), and would take a runtime that an earlier module left running down with it.
setup() ->
    _ = application:stop(beamtalk_runtime),
    beamtalk_test_boot:registry(),
    ok = beamtalk_protocol_registry:init(),
    StopOwners = beamtalk_test_boot:constructor_owners(),
    Registrar = beamtalk_test_boot:ensure_server(beamtalk_class_registrar, [], #{unlink => true}),
    ok = meck:new(beamtalk_class_publish, [passthrough]),
    {StopOwners, Registrar}.

teardown({StopOwners, Registrar}) ->
    _ = meck:unload(),
    ok = beamtalk_test_boot:stop_server(Registrar),
    StopOwners().

registrar_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        {"defines of one name at once: one class, the last definition's, and every caller is answered",
            fun concurrent_defines/0},
        {"a class is not there until its row is", fun invisible_until_published/0},
        {"a define whose caller dies is completed, and announced once", fun caller_dies/0},
        {"a definition that cannot be published leaves no class and no dead registrar",
            fun failed_define/0},
        {"a redefinition that cannot be published keeps the class", fun failed_redefine/0},
        {"a first registration only adds persistent_term keys", fun create_only_adds_terms/0},
        {"a change of a class that is not there changes nothing", fun update_absent/0},
        {"a definition that names a renamed superclass gets the renamed class",
            fun renamed_superclass/0},
        {"no class gets a superclass that is the class or below it", fun no_cycle/0},
        {"a class without a module still has none under its new name", fun module_less_rename/0},
        {"subclasses that have only a row follow a class that was compiled again",
            fun reparented_subclasses/0},
        {"an in-place rename keeps the class's facts and its explicit constructible",
            fun rename_keeps_facts/0},
        {"a class redefined by its module's own reload takes the new module's metadata",
            fun redefined_on_load/0},
        {"a rename whose registrar is killed before the new row changes nothing",
            fun rename_not_begun/0},
        {"a rename whose registrar is killed after the new row is finished by the next one",
            fun interrupted_rename/0},
        {"a rename whose registrar is killed after the old row went is settled",
            fun rename_not_settled/0},
        {"what a renamed class's constructors made does not go to the class defined next",
            fun rename_takes_constructed/0},
        {"a class whose registrar is killed right after its row is there", fun() ->
            interrupted_define(published)
        end},
        {"a class whose registrar is killed before its row is completed by the same define",
            fun() -> interrupted_define(publish_class) end},
        {"a removal whose registrar is killed is finished by the next one",
            fun interrupted_removal/0},
        {"a removal whose registrar is killed right after the row leaves nothing behind",
            fun interrupted_removal_at_the_row/0},
        {"a class whose registrar is killed between its row and its flag exists",
            fun killed_before_the_flag/0},
        {"a class whose registrar is killed before its flag is cleared exists until it is removed",
            fun() -> killed_in_a_removal(before) end},
        {"a class whose registrar is killed before its row is dropped exists until it is removed",
            fun() -> killed_in_a_removal('after') end},
        {"a class whose move to another superclass was killed is a subclass of one class only",
            fun killed_while_it_moved/0},
        {"a class defined right after its predecessor was removed gets none of its owners",
            fun removal_takes_constructed/0},
        {"an index that dies during a definition does not undo it", fun index_dies/0},
        {"a class method is found while its class is renamed", fun send_during_rename/0},
        {"a send whose class is renamed during its lookup finds no class", fun() ->
            send_across_rename(make, [])
        end},
        {"startLink: whose class is renamed during its lookup finds no class", fun() ->
            send_across_rename('startLink:', [arg])
        end},
        {"new whose class is renamed during its lookup finds no class", fun() ->
            send_across_rename(new, [])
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
        ?assertNot(beamtalk_class_registry:class_exists(Name))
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
    ?assertNot(beamtalk_class_registry:class_exists(Name)),
    Registrar ! release,
    ?assertMatch({ok, _}, answer(First)),
    [{ok, Class} | _] = Answers = [answer(D) || D <- Defines],
    ?assertEqual([{ok, Class}], lists:usort(Answers)),
    ?assertEqual(Name, Class),
    {ok, _, Selectors} = beamtalk_class_metadata:lookup_methods(Name),
    ?assertMatch([_], Selectors),
    stop([Name, Held]).

invisible_until_published() ->
    Name = beamtalk_test_unique:atom("BT5940Unseen"),
    ok = hold_at(publish_class, Name),
    Define = define(Name, info()),
    Registrar = held(),
    ?assertNot(beamtalk_class_registry:class_exists(Name)),
    ?assertEqual(none, beamtalk_object_class_read:named_superclass(Name)),
    Registrar ! release,
    ?assertEqual({ok, Name}, answer(Define)),
    ?assert(beamtalk_class_registry:class_exists(Name)),
    stop([Name]).

caller_dies() ->
    Name = beamtalk_test_unique:atom("BT5940Orphan"),
    ok = hold_at(?XREF, Name),
    {Caller, _Ref} = define(Name, info()),
    Registrar = held(),
    ok = beamtalk_test_proc:kill_and_wait(Caller),
    Registrar ! release,
    ok = beamtalk_class_registrar:sync(4000),
    ?assert(beamtalk_class_registry:class_exists(Name)),
    ?assertEqual(1, announced(Name)),
    stop([Name]).

failed_define() ->
    Name = beamtalk_test_unique:atom("BT5940Fails"),
    ok = fail_at(publish_class, Name),
    Registrar = whereis(beamtalk_class_registrar),
    ?assertMatch({error, {bt5940_broken, _}}, beamtalk_class_registrar:register(Name, info())),
    ?assertNot(beamtalk_class_registry:class_exists(Name)),
    ?assertNot(beamtalk_class_registry:class_exists(Name)),
    ?assertEqual(0, announced(Name)),
    ?assertEqual(Registrar, whereis(beamtalk_class_registrar)),
    ok = meck:expect(beamtalk_class_publish, publish_class, fun(A, B, C, D, E) ->
        meck:passthrough([A, B, C, D, E])
    end),
    ?assertMatch({ok, _}, beamtalk_class_registrar:register(Name, info())),
    stop([Name]).

failed_redefine() ->
    Name = beamtalk_test_unique:atom("BT5940KeepsOld"),
    {ok, Name} = beamtalk_class_registrar:register(Name, (info())#{fields => [old]}),
    ok = fail_at(publish_class, Name),
    ?assertMatch(
        {error, {bt5940_broken, _}},
        beamtalk_class_registrar:register(Name, (info())#{fields => [new]})
    ),
    ?assertEqual({ok, [old]}, beamtalk_class_metadata:lookup_instance_variables(Name)),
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

update_absent() ->
    Name = beamtalk_test_unique:atom("BT5940Absent"),
    ?assertEqual({error, class_not_found}, beamtalk_class_registrar:update(Name, info())),
    ?assertEqual({error, class_not_found}, beamtalk_class_registrar:rename(Name, 'BT5940Other')),
    ?assertEqual({error, class_not_found}, beamtalk_class_registrar:set_doc(Name, <<"doc">>)),
    ?assertEqual(absent, beamtalk_class_registrar:remove_class_method(Name, foo)),
    ?assertEqual(gone, beamtalk_class_registrar:remove(Name)),
    ?assertNot(beamtalk_class_registry:class_exists(Name)).

no_cycle() ->
    [A, B, C, D, Missing] =
        Names = [
            beamtalk_test_unique:atom(P)
         || P <- ["BT6614A", "BT6614B", "BT6614C", "BT6614D", "BT6614Missing"]
        ],
    Under = fun(Super) -> (info())#{superclass => Super} end,
    {ok, _} = beamtalk_class_registrar:register(A, info()),
    {ok, _} = beamtalk_class_registrar:register(B, Under(A)),
    {ok, _} = beamtalk_class_registrar:register(C, Under(B)),
    Refused = fun(Answer) ->
        ?assertMatch(
            {error, #beamtalk_error{kind = type_error, selector = 'superclass:'}}, Answer
        )
    end,
    [Refused(beamtalk_class_registrar:register(A, Under(S))) || S <- [A, B, C]],
    Refused(beamtalk_class_registrar:update(A, Under(C))),
    ?assertEqual({ok, none}, beamtalk_class_metadata:lookup_superclass(A)),
    %% The old name of a renamed class is the class.
    {ok, _} = beamtalk_class_registrar:rename(A, D),
    Refused(beamtalk_class_registrar:register(D, Under(A))),
    ?assertEqual({ok, none}, beamtalk_class_metadata:lookup_superclass(D)),
    %% The chain ends at a class that is not there: neither a definition nor a rename closes it.
    {ok, _} = beamtalk_class_registrar:register(D, Under(Missing)),
    Refused(beamtalk_class_registrar:create(Missing, Under(C))),
    Refused(beamtalk_class_registrar:rename(C, Missing)),
    ?assertNot(beamtalk_class_registry:class_exists(Missing)),
    ?assertEqual({ok, B}, beamtalk_class_metadata:lookup_superclass(C)),
    %% A class made without a module parks nothing for the loaders.
    ?assertEqual([], beamtalk_class_registry:drain_pending_load_errors_by_names(Names)),
    stop([C, B, D]).

module_less_rename() ->
    Old = beamtalk_test_unique:atom("BT7105Built"),
    New = beamtalk_test_unique:atom("BT7105BuiltNow"),
    {ok, _} = beamtalk_class_registrar:register(Old, info()),
    ?assert(beamtalk_class_metadata:is_module_less(Old)),
    {ok, _} = beamtalk_class_registrar:rename(Old, New),
    ?assert(beamtalk_class_metadata:is_module_less(New)),
    stop([New]).

reparented_subclasses() ->
    Old = beamtalk_test_unique:atom("BT7105Super"),
    New = beamtalk_test_unique:atom("BT7105SuperNow"),
    Other = beamtalk_test_unique:atom("BT7105Other"),
    Sub = beamtalk_test_unique:atom("BT7105Sub"),
    Apart = beamtalk_test_unique:atom("BT7105Apart"),
    [{ok, _} = beamtalk_class_registrar:register(C, info()) || C <- [Old, New, Other]],
    {ok, _} = beamtalk_class_registrar:register(Sub, (info())#{superclass => Old}),
    {ok, _} = beamtalk_class_registrar:register(Apart, (info())#{superclass => Other}),
    ?assertEqual(ok, beamtalk_class_registrar:reparent_subclasses_of(Old, New)),
    ?assertEqual({ok, New}, beamtalk_class_metadata:lookup_superclass(Sub)),
    ?assertEqual({ok, Other}, beamtalk_class_metadata:lookup_superclass(Apart)),
    ?assertEqual([Sub], beamtalk_class_metadata:match_subclasses(New)),
    ?assertEqual([], beamtalk_class_metadata:match_subclasses(Old)),
    stop([Sub, Apart, Old, New, Other]).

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
    ?assertEqual({ok, New}, beamtalk_class_metadata:lookup_superclass(Sub)),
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
    {ok, Old} = beamtalk_class_registrar:register(Old, Info),
    {ok, Before} = beamtalk_class_facts:current_view(Old),
    {ok, RowBefore} = beamtalk_class_metadata:snapshot(Old),
    ?assertEqual({ok, New}, beamtalk_class_registrar:rename(Old, New)),
    {ok, After} = beamtalk_class_facts:current_view(New),
    {ok, RowAfter} = beamtalk_class_metadata:snapshot(New),
    %% A class without a module has its own name for one.
    ?assertEqual(Before#{name := New, module := New}, After),
    ?assertEqual(maps:without([name, module], RowBefore), maps:without([name, module], RowAfter)),
    ?assertEqual(not_found, beamtalk_class_facts:current_view(Old)),
    ?assertEqual(made, call_method(New)),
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
                ?assert(beamtalk_class_registry:class_exists(Name)),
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

%% The rename takes effect as a whole, whatever the caller was told.
interrupted_rename() ->
    Old = beamtalk_test_unique:atom("BT6711Old"),
    New = beamtalk_test_unique:atom("BT6711New"),
    Sub = beamtalk_test_unique:atom("BT6711Sub"),
    Meta = #{uses => ['BT6711Protocol']},
    {ok, Old} = beamtalk_class_registrar:register(Old, (info())#{meta => Meta}),
    ?assertEqual(['BT6711Protocol'], beamtalk_protocol_registry:used_protocols(Old)),
    {ok, _} = beamtalk_class_registrar:register(Sub, (info())#{superclass => Old}),
    {ok, Owner} = beamtalk_constructor_owner:ensure(Old),
    ok = hold_at(published, New),
    Rename = spawn_monitor(fun() -> exit({answer, beamtalk_class_registrar:rename(Old, New)}) end),
    ok = beamtalk_test_proc:kill_and_wait(held()),
    ?assertEqual({error, {registrar_down, killed}}, answer(Rename)),
    Next = next_registrar(),
    ?assert(beamtalk_class_registry:class_exists(New)),
    ?assertNot(beamtalk_class_registry:class_exists(Old)),
    ?assertEqual({ok, New}, beamtalk_class_registry:current_name(Old)),
    ?assertEqual({ok, New}, beamtalk_class_metadata:lookup_superclass(Sub)),
    ?assertEqual(['BT6711Protocol'], beamtalk_protocol_registry:used_protocols(New)),
    ?assertEqual([], beamtalk_protocol_registry:used_protocols(Old)),
    ?assertEqual({ok, Owner}, beamtalk_constructor_owner:lookup(New)),
    ?assertEqual([], beamtalk_class_registry:unfinished_renames()),
    ?assertEqual({error, class_not_found}, beamtalk_class_registrar:rename(Old, New)),
    stop([Sub, New]),
    ok = beamtalk_constructor_owner:stop_all(New),
    beamtalk_test_boot:stop_server(Next).

rename_not_begun() ->
    Old = beamtalk_test_unique:atom("BT6714Old"),
    New = beamtalk_test_unique:atom("BT6714New"),
    {ok, Old} = beamtalk_class_registrar:register(Old, info()),
    ok = hold_at(publish_class, New),
    Rename = spawn_monitor(fun() -> exit({answer, beamtalk_class_registrar:rename(Old, New)}) end),
    ok = beamtalk_test_proc:kill_and_wait(held()),
    ?assertEqual({error, {registrar_down, killed}}, answer(Rename)),
    Next = next_registrar(),
    ?assert(beamtalk_class_registry:class_exists(Old)),
    ?assertNot(beamtalk_class_registry:class_exists(New)),
    ?assertEqual({ok, Old}, beamtalk_class_registry:current_name(Old)),
    ?assertEqual([], beamtalk_class_registry:unfinished_renames()),
    ?assertEqual({ok, New}, beamtalk_class_registrar:rename(Old, New)),
    stop([New]),
    beamtalk_test_boot:stop_server(Next).

rename_not_settled() ->
    Old = beamtalk_test_unique:atom("BT6711Unsettled"),
    New = beamtalk_test_unique:atom("BT6711Settled"),
    {ok, Old} = beamtalk_class_registrar:register(Old, info()),
    {ok, New} = beamtalk_class_registrar:rename(Old, New),
    ok = beamtalk_protocol_registry:register_uses(Old, ['BT6711Protocol']),
    ok = beamtalk_class_registry:mark_renaming(Old, New, dead_registrar()),
    Next = kill_registrar(),
    ?assertEqual([], beamtalk_protocol_registry:used_protocols(Old)),
    ?assertEqual([], beamtalk_class_registry:unfinished_renames()),
    ?assert(beamtalk_class_registry:class_exists(New)),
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

%% The row is gone when the registrar dies, and what hangs off it is not.
interrupted_removal() ->
    {Name, Owner} = class_with_owner(),
    Registrar = whereis(beamtalk_class_registrar),
    ok = meck:new(beamtalk_constructor_owner, [passthrough]),
    ok = meck:expect(
        beamtalk_constructor_owner,
        class_gone,
        fun(Gone) ->
            Gone =:= Name andalso self() =:= Registrar andalso exit(self(), kill),
            meck:passthrough([Gone])
        end
    ),
    ?assertEqual(ok, beamtalk_class_registrar:remove(Name)),
    ok = meck:unload(beamtalk_constructor_owner),
    ?assertNot(is_process_alive(Registrar)),
    ?assertEqual(
        1, meck:num_calls(beamtalk_class_publish, announce_class_lifecycle, ['ClassRemoved', Name])
    ),
    Next = next_registrar(),
    ok = beamtalk_test_wait:dead(Owner),
    ?assertEqual(gone, beamtalk_class_registrar:remove(Name)),
    ?assertEqual([], beamtalk_constructor_owner:owners(Name)),
    ok = beamtalk_test_boot:stop_server(Next).

interrupted_removal_at_the_row() ->
    {Name, Module, Info} = compiled_class("BT6714Half"),
    {ok, Name} = beamtalk_class_registrar:register(Name, Info),
    Earlier = beamtalk_test_unique:atom("BT6714Earlier"),
    ok = beamtalk_class_registry:record_rename(Earlier, Name),
    Registrar = whereis(beamtalk_class_registrar),
    ok = meck:new(beamtalk_class_shadow_flags, [passthrough]),
    ok = meck:expect(beamtalk_class_shadow_flags, clear, fun(Kind, N) ->
        N =:= Name andalso self() =:= Registrar andalso exit(self(), kill),
        meck:passthrough([Kind, N])
    end),
    ?assertEqual(ok, beamtalk_class_registrar:remove(Name)),
    ok = meck:unload(beamtalk_class_shadow_flags),
    ?assert(lists:member(Name, beamtalk_class_metadata:unfinished())),
    Next = next_registrar(),
    ?assertNot(lists:member(Name, beamtalk_class_metadata:unfinished())),
    ?assertEqual(#{}, beamtalk_class_metadata:lookup_method_records(Name, instance)),
    ?assertNot(lists:member(Name, beamtalk_class_metadata:match_subclasses('Object'))),
    %% A class defined under the name next is not what the earlier one was renamed to.
    {ok, Name} = beamtalk_class_registrar:register(Name, Info),
    ?assertEqual(not_found, beamtalk_class_registry:current_name(Earlier)),
    stop([Name]),
    beamtalk_test_module:unload(Module),
    ok = beamtalk_test_boot:stop_server(Next).

%% BT-7069: a set flag implies a row, and the row alone says that the class exists. The next
%% registrar sets the flag that is missing.
killed_before_the_flag() ->
    Name = beamtalk_test_unique:atom("BT7069Defined"),
    ok = kill_at_flag(set, before, Name),
    ?assertEqual({error, {registrar_down, killed}}, answer(define(Name, info()))),
    ok = meck:unload(beamtalk_class_exists_flag),
    ?assertNot(beamtalk_class_exists_flag:is_set(Name)),
    ?assert(beamtalk_class_registry:class_exists(Name)),
    Next = next_registrar(),
    ?assert(beamtalk_class_exists_flag:is_set(Name)),
    stop([Name]),
    ?assertNot(beamtalk_class_registry:class_exists(Name)),
    beamtalk_test_boot:stop_server(Next).

killed_in_a_removal(Point) ->
    Name = beamtalk_test_unique:atom("BT7069Removed"),
    {ok, Name} = beamtalk_class_registrar:register(Name, info()),
    ok = kill_at_flag(clear, Point, Name),
    Remove = spawn_monitor(fun() -> exit({answer, beamtalk_class_registrar:remove(Name)}) end),
    ?assertMatch({error, {registrar_down, _}}, answer(Remove)),
    ok = meck:unload(beamtalk_class_exists_flag),
    ?assertEqual(Point =:= before, beamtalk_class_exists_flag:is_set(Name)),
    ?assert(beamtalk_class_registry:class_exists(Name)),
    Next = next_registrar(),
    ?assert(beamtalk_class_exists_flag:is_set(Name)),
    ?assertEqual(ok, beamtalk_class_registrar:remove(Name)),
    ?assertNot(beamtalk_class_exists_flag:is_set(Name)),
    ?assertNot(beamtalk_class_registry:class_exists(Name)),
    beamtalk_test_boot:stop_server(Next).

%% A class that gets another superclass has an edge to both for a moment. The one its row does not
%% name must go, or that superclass could never be removed.
killed_while_it_moved() ->
    [Named, Other, Sub] =
        [beamtalk_test_unique:atom(Prefix) || Prefix <- ["MovedNamed", "MovedOther", "MovedSub"]],
    [{ok, Name} = beamtalk_class_registrar:register(Name, info()) || Name <- [Named, Other]],
    {ok, Sub} = beamtalk_class_registrar:register(Sub, (info())#{superclass => Named}),
    ok = beamtalk_test_proc:kill_and_wait(whereis(beamtalk_class_registrar)),
    %% The row changes right after its chain is cleared.
    ok = meck:new(beamtalk_superclass_chain, [passthrough]),
    ok = meck:expect(beamtalk_superclass_chain, clear, fun(_) -> exit(self(), kill) end),
    {Mover, Ref} = spawn_monitor(fun() -> beamtalk_class_metadata:reparent(Sub, Named, Other) end),
    receive
        {'DOWN', Ref, process, Mover, Reason} -> ?assertEqual(killed, Reason)
    after 4000 -> error(mover_not_killed)
    end,
    ok = meck:unload(beamtalk_superclass_chain),
    ?assertEqual([Sub], beamtalk_class_registry:direct_subclasses(Other)),
    Next = next_registrar(),
    ?assertEqual([], beamtalk_class_registry:direct_subclasses(Other)),
    ?assertEqual([Sub], beamtalk_class_registry:direct_subclasses(Named)),
    stop([Named, Other, Sub]),
    beamtalk_test_boot:stop_server(Next).

%% Kills the registrar when it is about to write the flag of `Name`, or has just written it.
kill_at_flag(Write, Point, Name) ->
    Registrar = whereis(beamtalk_class_registrar),
    Kill = fun(At, N) ->
        At =:= Point andalso N =:= Name andalso self() =:= Registrar andalso exit(self(), kill)
    end,
    ok = meck:new(beamtalk_class_exists_flag, [passthrough]),
    meck:expect(beamtalk_class_exists_flag, Write, fun(N) ->
        Kill(before, N),
        ok = meck:passthrough([N]),
        Kill('after', N),
        ok
    end).

%% The registrar takes them within the removal, so a define that follows it at once is late.
removal_takes_constructed() ->
    {Name, Owner} = class_with_owner(),
    ?assertEqual(ok, beamtalk_class_registrar:remove(Name)),
    ?assertMatch({ok, _}, beamtalk_class_registrar:register(Name, info())),
    ok = beamtalk_test_wait:dead(Owner),
    ?assertEqual(not_found, beamtalk_constructor_owner:lookup(Name)),
    stop([Name]).

class_with_owner() ->
    Name = beamtalk_test_unique:atom("BT6711Removed"),
    {ok, Name} = beamtalk_class_registrar:register(Name, info()),
    {ok, Owner} = beamtalk_constructor_owner:ensure(Name),
    {Name, Owner}.

%% The caller is told that the define failed. With a row the class is there; without one it is
%% not. Defined again, it is complete in both cases.
interrupted_define(At) ->
    {Name, Module, Info} = compiled_class("BT6711Defined"),
    ok = hold_at(At, Name),
    Define = define(Name, Info),
    ok = beamtalk_test_proc:kill_and_wait(held()),
    ?assertEqual({error, {registrar_down, killed}}, answer(Define)),
    Next = next_registrar(),
    ?assertEqual(At =:= published, beamtalk_class_registry:class_exists(Name)),
    ?assertEqual({ok, Name}, beamtalk_class_registrar:register(Name, Info)),
    ?assert(beamtalk_class_registry:class_exists(Name)),
    ?assertEqual(1, announced(Name)),
    stop([Name]),
    beamtalk_test_module:unload(Module),
    beamtalk_test_boot:stop_server(Next).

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
        {ok, Name} = with_dying_index(fun() -> beamtalk_class_registrar:register(Name, Info) end),
        ?assert(beamtalk_class_registry:class_exists(Name)),
        ?assertEqual(
            {ok, Name},
            with_dying_index(fun() -> beamtalk_class_registrar:register(Name, Info) end)
        ),
        ?assert(beamtalk_class_registry:class_exists(Name))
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

%% The method runs while the registrar is about to write the new row.
send_during_rename() ->
    Old = beamtalk_test_unique:atom("BT5940Moving"),
    New = beamtalk_test_unique:atom("BT5940Moved"),
    {ok, Old} = beamtalk_class_registrar:register(Old, making()),
    ok = hold_at(publish_class, New),
    {Renamer, Ref} = spawn_monitor(fun() ->
        exit({answer, beamtalk_class_registrar:rename(Old, New)})
    end),
    Registrar = held(),
    ?assertEqual(made, call_method(Old)),
    Registrar ! release,
    ?assertEqual({ok, New}, answer({Renamer, Ref})),
    ?assertEqual(made, call_method(New)),
    stop([New]).

%% The class is renamed after the send has read its name, and before it looks the method up. The
%% old name has no class then, so the send raises `class_not_found` (BT-6714). It never answers
%% `does_not_understand`, or an instance that the class's own `new` did not make (BT-6711).
send_across_rename(Selector, Args) ->
    Old = beamtalk_test_unique:atom("BT6711Crossing"),
    New = beamtalk_test_unique:atom("BT6711Crossed"),
    {ok, Old} = beamtalk_class_registrar:register(Old, constructing()),
    {ok, _Owner} = beamtalk_constructor_owner:ensure(Old),
    ok = meck:new(beamtalk_class_dispatch, [passthrough]),
    ok = meck:expect(beamtalk_class_dispatch, run_class_method, fun(S, A, Name) ->
        Name =:= Old andalso ({ok, New} = beamtalk_class_registrar:rename(Old, New)),
        meck:passthrough([S, A, Name])
    end),
    Send = fun(Name) ->
        beamtalk_message_dispatch:send(beamtalk_class_object:new(Name), Selector, Args)
    end,
    ?assertBtError(class_not_found, Old, Selector, Send(Old)),
    ?assertEqual({made, Args}, Send(New)),
    stop([New]),
    ok = beamtalk_constructor_owner:stop_all(New).

constructing() ->
    (info())#{
        class_methods => #{
            make => #{block => fun(_Self) -> {made, []} end, arity => 1},
            new => #{block => fun(_Self) -> {made, []} end, arity => 1},
            'startLink:' => #{block => fun(_Self, Arg) -> {made, [Arg]} end, arity => 2}
        }
    }.

making() ->
    (info())#{class_methods => #{make => #{block => fun(_Self) -> made end, arity => 1}}}.

call_method(Class) ->
    beamtalk_class_dispatch:class_send(Class, make, []).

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
    lists:foreach(fun beamtalk_test_class:stop/1, Names).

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
