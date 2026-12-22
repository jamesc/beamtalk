%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%% **DDD Context:** Object System Context

-module(beamtalk_class_object_read_tests).

-moduledoc """
What a class object answers once the process it holds is gone (BT-6432).

A class object stands for its class name, not for one process. `classMethods/1`,
`classLocalMethods/1` and `classIncludesSelector/2` resolve the name with
`beamtalk_class_registry:ensure_class/1` and answer for whichever class holds the
name now (`class_not_found` when none does, BT-6466). They never exit `noproc`, whether the
process crashed or was removed on purpose, and whether or not the monitor has purged
the pid's reverse-index entry yet.

Each state is made deterministic by waiting until the dead pid is out of the reverse
index, the state that used to exit `noproc`.
""".

-include("beamtalk.hrl").
-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

-define(NAME, 'BT6432ReadClass').
-define(PARENT, 'BT6432ReadParent').
-define(RENAMED, 'BT6479Renamed').
-define(RENAMED2, 'BT6479Renamed2').

class_object_read_test_() ->
    {setup, fun setup/0, fun teardown/1, [
        {"crashed and removed raises class_not_found", fun crashed_and_removed/0},
        {"crashed and redefined answers the new class", fun crashed_and_redefined/0},
        {"deliberately removed raises class_not_found", fun deliberately_removed/0},
        {"removed and redefined answers the new class", fun removed_and_redefined/0},
        {"a removed ancestor ends the walk", fun ancestor_removed/0},
        {"a live class answers its own selectors", fun live/0},
        {"a row is answered while ensure_class cannot reach the class", fun unregistered_alive/0},
        {"compiled_includes_selector survives a crash", fun compiled_includes_after_crash/0},
        {"classAllSuperclasses survives a crash", fun supers_after_crash/0},
        {"classAllSubclasses survives a crash", fun subs_after_crash/0},
        {"name and superclass read by name", fun name_and_superclass/0},
        {"a metaclass object answers by name too", fun metaclass_removed/0},
        {"edits on a crashed-and-removed class raise class_not_found",
            fun edit_crashed_and_removed/0},
        {"edits on a deliberately removed class raise class_not_found", fun edit_removed/0},
        {"edits on a removed-and-redefined class act on the new class", fun edit_redefined/0},
        {"a held object follows a rename: reads", fun renamed_reads/0},
        {"a held object follows a rename: edits", fun renamed_edits/0},
        {"a held object follows a chain of renames", fun renamed_twice/0},
        {"the old name reused after a rename wins (step 1)", fun renamed_old_name_reused/0},
        {"a class removed after the rename is gone", fun renamed_then_removed/0},
        {"a rename back lands on the held name", fun renamed_back/0},
        {"a metaclass object follows a rename", fun renamed_metaclass/0},
        {"the rename record resolves across processes", fun rename_record_across_processes/0},
        {"a removed rename target is not resurrected by a later class",
            fun renamed_removed_reused/0},
        {"a chain survives the removal of its middle", fun renamed_chain_middle_removed/0},
        {"repointing survives an unrelated class taking the old name",
            fun repoint_with_unrelated_holder/0},
        {"a late teardown keeps the records to a live holder",
            fun late_teardown_keeps_live_holder/0}
    ]}.

setup() ->
    beamtalk_test_boot:registry(),
    Sup = beamtalk_test_boot:ensure_server(beamtalk_class_sup),
    Mon = beamtalk_test_boot:ensure_server(beamtalk_class_monitor),
    #{sup => Sup, mon => Mon}.

teardown(#{sup := Sup, mon := Mon}) ->
    clear(),
    beamtalk_test_boot:stop_server(Mon),
    beamtalk_test_boot:stop_server(Sup),
    ok.

live() ->
    Obj = fresh([alpha, beta]),
    ?assertEqual([alpha, beta], lists:usort(beamtalk_behaviour_intrinsics:classMethods(Obj))),
    ?assertEqual([alpha, beta], lists:usort(beamtalk_behaviour_intrinsics:classLocalMethods(Obj))),
    ?assert(beamtalk_behaviour_intrinsics:classIncludesSelector(Obj, alpha)),
    ?assertNot(beamtalk_behaviour_intrinsics:classIncludesSelector(Obj, gamma)),
    clear().

crashed_and_removed() ->
    Obj = fresh([alpha, beta]),
    crash_until_gone(Obj),
    assert_empty(Obj),
    clear().

crashed_and_redefined() ->
    Obj = fresh([alpha, beta]),
    crash_until_gone(Obj),
    define([gamma]),
    assert_selectors(Obj, [gamma]),
    clear().

deliberately_removed() ->
    Obj = fresh([alpha, beta]),
    remove(),
    assert_empty(Obj),
    clear().

removed_and_redefined() ->
    Obj = fresh([alpha, beta]),
    remove(),
    define([gamma]),
    assert_selectors(Obj, [gamma]),
    clear().

metaclass_removed() ->
    Obj = fresh([alpha]),
    Meta = beamtalk_class_object:to_meta(Obj),
    remove(),
    ?assertBtError(class_not_found, beamtalk_behaviour_intrinsics:classMethods(Meta)),
    ?assertBtError(class_not_found, beamtalk_behaviour_intrinsics:classLocalMethods(Meta)),
    ?assertBtError(
        class_not_found, beamtalk_behaviour_intrinsics:classIncludesSelector(Meta, alpha)
    ),
    clear().

%% `classMethods/1` walks up by name: an ancestor that is gone ends the walk, it does
%% not exit.
ancestor_removed() ->
    clear(),
    ok = define(?PARENT, none, [alpha]),
    ok = define(?NAME, ?PARENT, [beta]),
    Obj = beamtalk_class_object:new(?NAME, beamtalk_class_registry:whereis_class(?NAME)),
    ?assertEqual([alpha, beta], lists:usort(beamtalk_behaviour_intrinsics:classMethods(Obj))),
    remove(?PARENT),
    ?assertEqual([beta], lists:usort(beamtalk_behaviour_intrinsics:classMethods(Obj))),
    clear().

%% BT-6468: `ensure_class/1` answers `undefined` for a live class that holds no registered
%% name (a rename or reload in flight, `unregistered_alive`), yet its row is there: the
%% read answers the row, not `[]` / `false`.
unregistered_alive() ->
    Obj = fresh([alpha, beta]),
    Pid = beamtalk_class_object:pid(Obj),
    RegName = beamtalk_class_registry:registry_name(?NAME),
    true = erlang:unregister(RegName),
    try
        ?assertEqual(undefined, beamtalk_class_registry:ensure_class(?NAME)),
        assert_selectors_alpha_beta(Obj)
    after
        true = erlang:register(RegName, Pid)
    end,
    clear().

assert_selectors_alpha_beta(Obj) ->
    ?assertEqual([alpha, beta], lists:usort(beamtalk_behaviour_intrinsics:classLocalMethods(Obj))),
    ?assert(beamtalk_behaviour_intrinsics:classIncludesSelector(Obj, alpha)),
    ?assert(beamtalk_behaviour_intrinsics:compiled_includes_selector(Obj, alpha)).

compiled_includes_after_crash() ->
    Obj = fresh([alpha]),
    ?assert(beamtalk_behaviour_intrinsics:compiled_includes_selector(Obj, alpha)),
    crash_until_gone(Obj),
    ?assertNot(beamtalk_behaviour_intrinsics:compiled_includes_selector(Obj, alpha)),
    define([alpha]),
    ?assert(beamtalk_behaviour_intrinsics:compiled_includes_selector(Obj, alpha)),
    Meta = beamtalk_class_object:to_meta(Obj),
    remove(),
    ?assertNot(beamtalk_behaviour_intrinsics:compiled_includes_selector(Meta, alpha)),
    clear().

supers_after_crash() ->
    clear(),
    ok = define(?PARENT, none, [alpha]),
    ok = define(?NAME, ?PARENT, [beta]),
    Obj = beamtalk_class_object:new(?NAME, beamtalk_class_registry:whereis_class(?NAME)),
    Meta = beamtalk_class_object:to_meta(Obj),
    Names = fun(L) -> [beamtalk_class_object:name(O) || O <- L] end,
    ?assertMatch([?PARENT | _], Names(beamtalk_behaviour_intrinsics:classAllSuperclasses(Obj))),
    crash_until_gone(Obj),
    ?assertEqual([], Names(beamtalk_behaviour_intrinsics:classAllSuperclasses(Obj))),
    %% The metaclass chain is grounded in the `Class` tower when that is loaded, so it
    %% need not be empty: the parallel metaclass part of a gone chain is empty, so every
    %% answer is an instance-side class object, and the call does not exit.
    MetaSupers = beamtalk_behaviour_intrinsics:classAllSuperclasses(Meta),
    ?assertEqual([], [O || O <- MetaSupers, ?IS_METACLASS_OBJECT(O)]),
    ?assertEqual([], [N || N <- Names(MetaSupers), N =:= ?PARENT]),
    ok = define(?NAME, ?PARENT, [beta]),
    ?assertMatch([?PARENT | _], Names(beamtalk_behaviour_intrinsics:classAllSuperclasses(Obj))),
    clear().

subs_after_crash() ->
    clear(),
    ok = define(?PARENT, none, [alpha]),
    ok = define(?NAME, ?PARENT, [beta]),
    Parent = beamtalk_class_object:new(?PARENT, beamtalk_class_registry:whereis_class(?PARENT)),
    Child = beamtalk_class_object:new(?NAME, beamtalk_class_registry:whereis_class(?NAME)),
    Names = fun(L) -> [beamtalk_class_object:name(O) || O <- L] end,
    ?assertEqual([?NAME], Names(beamtalk_behaviour_intrinsics:classAllSubclasses(Parent))),
    crash_until_gone(Child),
    %% A held object of a class that is gone reads its (empty) subclass set.
    ?assertEqual([], Names(beamtalk_behaviour_intrinsics:classAllSubclasses(Child))),
    ?assertEqual([], Names(beamtalk_behaviour_intrinsics:classSubclasses(Child))),
    ?assertEqual([], Names(beamtalk_behaviour_intrinsics:classAllSubclasses(Parent))),
    clear().

%% BT-6443: `removeSelector:` and `renameSelector:to:` are edits. With no class holding the
%% name they raise a structured `class_not_found` naming it, not `noproc`.
edit_crashed_and_removed() ->
    Obj = fresh([alpha]),
    crash_until_gone(Obj),
    assert_edits_raise_class_not_found(Obj),
    assert_edits_raise_class_not_found(beamtalk_class_object:to_meta(Obj)),
    clear().

edit_removed() ->
    Obj = fresh([alpha]),
    remove(),
    assert_edits_raise_class_not_found(Obj),
    assert_edits_raise_class_not_found(beamtalk_class_object:to_meta(Obj)),
    clear().

%% The new class has `gamma` only: an edit looks in its table (`alpha` is
%% `selector_not_found` on it), and `renameSelector:` of its own selector gets past the
%% class lookup to the method checks (the new name is refused as already defined).
edit_redefined() ->
    Obj = fresh([alpha]),
    remove(),
    define([gamma, delta]),
    ?assertBtError(
        selector_not_found,
        beamtalk_class_refactor:classRemoveSelector(Obj, alpha, {<<"t">>, human})
    ),
    ?assertBtError(
        selector_already_exists,
        beamtalk_selector_refactor:classRenameSelector(Obj, gamma, delta, {<<"t">>, human})
    ),
    clear().

assert_edits_raise_class_not_found(Obj) ->
    ?assertBtError(
        class_not_found,
        ?NAME,
        beamtalk_class_refactor:classRemoveSelector(Obj, alpha, {<<"t">>, human})
    ),
    ?assertBtError(
        class_not_found,
        ?NAME,
        beamtalk_selector_refactor:classRenameSelector(Obj, alpha, beta, {<<"t">>, human})
    ),
    %% BT-6468: the ifAbsent: variants, compile:source: / tryCompile:source: and
    %% renameTo: also resolve the name, so a gone class is `class_not_found`, not
    %% `noproc` and not the absent block.
    Absent = fun() -> absent_block_ran end,
    ?assertBtError(
        class_not_found,
        ?NAME,
        beamtalk_class_refactor:classRemoveSelectorIfAbsent(Obj, alpha, Absent)
    ),
    ?assertBtError(
        class_not_found,
        ?NAME,
        beamtalk_selector_refactor:classRenameSelectorIfAbsent(Obj, alpha, beta, Absent)
    ),
    ?assertBtError(
        class_not_found,
        ?NAME,
        beamtalk_class_refactor:classCompileSource(Obj, alpha, <<"alpha => 1">>)
    ),
    ?assertBtError(
        class_not_found,
        ?NAME,
        beamtalk_class_refactor:classTryCompileSource(Obj, alpha, <<"alpha => 1">>)
    ),
    ?assertBtError(
        class_not_found,
        ?NAME,
        beamtalk_class_refactor:classRenameTo(Obj, 'BT6468Renamed')
    ).

%% BT-6468: `className/1`, `classSuperclass/1` and `metaclassSuperclass/1` read by name: a
%% held object of a removed class keeps its name and has no superclass, and after a
%% redefinition under another superclass it answers the new one.
name_and_superclass() ->
    clear(),
    ok = define(?PARENT, none, [alpha]),
    ok = define(?NAME, ?PARENT, [beta]),
    Obj = beamtalk_class_object:new(?NAME, beamtalk_class_registry:whereis_class(?NAME)),
    Meta = beamtalk_class_object:to_meta(Obj),
    ?assertEqual(?NAME, beamtalk_behaviour_intrinsics:className(Obj)),
    ?assertEqual(
        ?PARENT, beamtalk_class_object:name(beamtalk_behaviour_intrinsics:classSuperclass(Obj))
    ),
    remove(),
    ?assertEqual(?NAME, beamtalk_behaviour_intrinsics:className(Obj)),
    ?assertEqual(nil, beamtalk_behaviour_intrinsics:classSuperclass(Obj)),
    MetaSuper = beamtalk_behaviour_intrinsics:metaclassSuperclass(Meta),
    %% The grounding `Class` when loaded, else `nil`; never the removed parent.
    case MetaSuper of
        nil -> ok;
        _ -> ?assertEqual('Class', beamtalk_class_object:name(MetaSuper))
    end,
    ok = define(?NAME, none, [gamma]),
    ?assertEqual(nil, beamtalk_behaviour_intrinsics:classSuperclass(Obj)),
    clear().

%% BT-6479: a held class object follows `renameTo:`. Resolution order: the held name, then
%% the rename record, then `class_not_found`.
renamed_reads() ->
    Obj = fresh([alpha, beta]),
    rename(?NAME, ?RENAMED),
    ?assertEqual(?RENAMED, beamtalk_behaviour_intrinsics:className(Obj)),
    ?assertEqual([alpha, beta], lists:usort(beamtalk_behaviour_intrinsics:classMethods(Obj))),
    ?assertEqual(
        [alpha, beta], lists:usort(beamtalk_behaviour_intrinsics:classLocalMethods(Obj))
    ),
    ?assert(beamtalk_behaviour_intrinsics:classIncludesSelector(Obj, alpha)),
    ?assert(beamtalk_behaviour_intrinsics:compiled_includes_selector(Obj, alpha)),
    ?assertEqual(nil, beamtalk_behaviour_intrinsics:classSuperclass(Obj)),
    ?assertEqual([], beamtalk_behaviour_intrinsics:classFieldNames(Obj)),
    clear().

renamed_edits() ->
    Obj = fresh([alpha]),
    rename(?NAME, ?RENAMED),
    %% The edits reach the renamed class: its own error, never `class_not_found`.
    ?assertBtError(
        selector_not_found,
        ?RENAMED,
        beamtalk_class_refactor:classRemoveSelector(Obj, nosuch, {<<"t">>, human})
    ),
    ?assertBtError(
        selector_not_found,
        ?RENAMED,
        beamtalk_selector_refactor:classRenameSelector(Obj, nosuch, other, {<<"t">>, human})
    ),
    %% Past the class lookup, with no workspace in this unit test: it names the renamed class.
    ?assertBtError(
        no_workspace,
        ?RENAMED,
        beamtalk_class_refactor:classCompileSource(Obj, alpha, <<"alpha => 1">>)
    ),
    ?assertBtError(
        no_workspace,
        ?RENAMED,
        beamtalk_class_refactor:classRenameTo(Obj, 'BT6479Other')
    ),
    clear().

renamed_twice() ->
    Obj = fresh([alpha]),
    rename(?NAME, ?RENAMED),
    rename(?RENAMED, ?RENAMED2),
    ?assertEqual(?RENAMED2, beamtalk_behaviour_intrinsics:className(Obj)),
    ?assertEqual([alpha], beamtalk_behaviour_intrinsics:classLocalMethods(Obj)),
    clear().

%% A different class defined under the old name wins: a class object stands for its name.
renamed_old_name_reused() ->
    Obj = fresh([alpha]),
    rename(?NAME, ?RENAMED),
    define([gamma]),
    ?assertEqual(?NAME, beamtalk_behaviour_intrinsics:className(Obj)),
    assert_selectors(Obj, [gamma]),
    %% and when that class goes, the stale record does not resurrect the renamed one
    remove(),
    assert_empty(Obj),
    clear().

renamed_then_removed() ->
    Obj = fresh([alpha]),
    rename(?NAME, ?RENAMED),
    remove(?RENAMED),
    assert_empty(Obj),
    assert_edits_raise_class_not_found(Obj),
    clear().

%% `A renameTo: #B`, `B` removed, then an unrelated `B` defined: the old object stays gone.
renamed_removed_reused() ->
    Obj = fresh([alpha]),
    rename(?NAME, ?RENAMED),
    remove(?RENAMED),
    ok = define(?RENAMED, none, [gamma]),
    assert_empty(Obj),
    assert_edits_raise_class_not_found(Obj),
    clear().

%% `A -> B -> C` with `B` removed: `A` still reaches `C`.
renamed_chain_middle_removed() ->
    Obj = fresh([alpha]),
    rename(?NAME, ?RENAMED),
    rename(?RENAMED, ?RENAMED2),
    ?assertEqual(?RENAMED2, beamtalk_behaviour_intrinsics:className(Obj)),
    ok = define(?RENAMED, none, [gamma]),
    remove(?RENAMED),
    ?assertEqual(?RENAMED2, beamtalk_behaviour_intrinsics:className(Obj)),
    clear().

%% A caller-side teardown of a dead class can run after another class took the name: the
%% records that lead to the live holder stay.
late_teardown_keeps_live_holder() ->
    Obj = fresh([alpha]),
    rename(?NAME, ?RENAMED),
    ok = beamtalk_class_registry:forget_dead_incarnations(?RENAMED),
    ?assertEqual(?RENAMED, beamtalk_behaviour_intrinsics:className(Obj)),
    clear().

%% `Obj` holds `A`; `A -> B`; an unrelated `B` is defined while `B` is renamed to `C`. The define
%% waits for the rename (BT-6520), so the earlier record has moved on to `C` when `B` starts (a
%% first start drops the records that lead to its name, BT-6814), and `Obj` reaches `C`, not the
%% unrelated `B`.
repoint_with_unrelated_holder() ->
    Obj = fresh([alpha]),
    remove(),
    ok = beamtalk_class_registry:record_rename(?NAME, ?RENAMED),
    ok = define(?RENAMED2, none, [alpha]),
    ok = beamtalk_class_registry:mark_renaming(?RENAMED, self()),
    {Definer, Ref} = spawn_monitor(fun() -> exit({defined, define(?RENAMED, none, [gamma])}) end),
    ok = beamtalk_test_wait:until(fun() -> waits_for_rename(Definer) end),
    ok = beamtalk_class_registry:repoint_renames(?RENAMED, ?RENAMED2),
    ok = beamtalk_class_registry:clear_renaming(?RENAMED, self()),
    receive
        {'DOWN', Ref, process, Definer, Reason} -> ?assertEqual({defined, ok}, Reason)
    after 4000 -> error(define_never_ended)
    end,
    ?assert(is_pid(beamtalk_class_registry:whereis_class(?RENAMED))),
    ?assertEqual(?RENAMED2, beamtalk_behaviour_intrinsics:className(Obj)),
    ?assertEqual([alpha], beamtalk_behaviour_intrinsics:classLocalMethods(Obj)),
    clear().

waits_for_rename(Pid) ->
    case erlang:process_info(Pid, current_stacktrace) of
        {current_stacktrace, Frames} ->
            lists:any(fun({Mod, _, _, _}) -> Mod =:= beamtalk_class_removal end, Frames);
        undefined ->
            error(define_did_not_wait)
    end.

renamed_back() ->
    Obj = fresh([alpha]),
    rename(?NAME, ?RENAMED),
    rename(?RENAMED, ?NAME),
    ?assertEqual(?NAME, beamtalk_behaviour_intrinsics:className(Obj)),
    assert_selectors_alpha(Obj),
    clear().

renamed_metaclass() ->
    Obj = fresh([alpha]),
    Meta = beamtalk_class_object:to_meta(Obj),
    rename(?NAME, ?RENAMED),
    ?assertBtError(
        selector_not_found,
        ?RENAMED,
        beamtalk_class_refactor:classRemoveSelector(Meta, nosuch, {<<"t">>, human})
    ),
    clear().

%% `renameTo:` of an ordinary class installs the class under the new name with a new process
%% and stops the old one. This covers the resolution over such a pair, with the record written
%% by hand; the write in `install_class_rename/3` is covered by the workspace rename tests.
rename_record_across_processes() ->
    Obj = fresh([alpha]),
    ok = define(?RENAMED, none, [alpha]),
    remove(),
    ?assertEqual(?NAME, beamtalk_behaviour_intrinsics:className(Obj)),
    assert_empty(Obj),
    ok = beamtalk_class_registry:record_rename(?NAME, ?RENAMED),
    ?assertEqual(?RENAMED, beamtalk_behaviour_intrinsics:className(Obj)),
    ?assertEqual([alpha], beamtalk_behaviour_intrinsics:classLocalMethods(Obj)),
    clear().

assert_selectors_alpha(Obj) ->
    ?assertEqual([alpha], lists:usort(beamtalk_behaviour_intrinsics:classLocalMethods(Obj))).

rename(Old, New) ->
    {ok, _} = beamtalk_object_class:rename(Old, New),
    ok.

assert_empty(Obj) ->
    ?assertBtError(class_not_found, beamtalk_behaviour_intrinsics:classMethods(Obj)),
    ?assertBtError(class_not_found, beamtalk_behaviour_intrinsics:classLocalMethods(Obj)),
    ?assertBtError(
        class_not_found, beamtalk_behaviour_intrinsics:classIncludesSelector(Obj, alpha)
    ).

assert_selectors(Obj, Sels) ->
    ?assertEqual(Sels, lists:usort(beamtalk_behaviour_intrinsics:classMethods(Obj))),
    ?assertEqual(Sels, lists:usort(beamtalk_behaviour_intrinsics:classLocalMethods(Obj))),
    [?assert(beamtalk_behaviour_intrinsics:classIncludesSelector(Obj, S)) || S <- Sels],
    ?assertNot(beamtalk_behaviour_intrinsics:classIncludesSelector(Obj, alpha)).

%% A class with no backing module, so the monitor removes it when it crashes (BT-4646).
define(Sels) ->
    define(?NAME, none, Sels).

define(Name, Super, Sels) ->
    Info = #{
        superclass => Super,
        instance_methods => maps:from_list([{S, #{arity => 0}} || S <- Sels]),
        class_methods => #{}
    },
    {ok, _} = beamtalk_class_builder:start_or_update(Name, Info),
    ok.

fresh(Sels) ->
    clear(),
    ok = define(Sels),
    beamtalk_class_object:new(?NAME, beamtalk_class_registry:whereis_class(?NAME)).

%% Kill the class process, then wait until the monitor has removed the class and the
%% dead pid is out of the reverse index: the state that exited `noproc`.
crash_until_gone(Obj) ->
    Pid = beamtalk_class_object:pid(Obj),
    ok = beamtalk_test_proc:kill_and_wait(Pid),
    beamtalk_test_wait:until(fun() ->
        beamtalk_class_registry:whereis_class(?NAME) =:= undefined andalso
            beamtalk_class_registry:class_name_for_pid(Pid) =:= not_found andalso
            beamtalk_class_metadata:lookup_owner(?NAME) =:= not_found
    end).

remove() ->
    remove(?NAME).

remove(Name) ->
    ok = beamtalk_class_removal:mark(Name),
    try
        ok = beamtalk_class_monitor:unwatch(Name),
        case beamtalk_class_registry:whereis_class(Name) of
            Pid when is_pid(Pid) -> beamtalk_behaviour_intrinsics:stop_class_gen_server(Name, Pid);
            undefined -> ok
        end
    after
        beamtalk_class_removal:unmark(Name)
    end.

clear() ->
    [
        begin
            case beamtalk_class_registry:whereis_class(Name) of
                Pid when is_pid(Pid) -> remove(Name);
                undefined -> ok
            end,
            beamtalk_class_restart_limit:forget(Name)
        end
     || Name <- [?NAME, ?PARENT, ?RENAMED, ?RENAMED2]
    ],
    ok.
