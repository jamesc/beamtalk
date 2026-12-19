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

class_object_read_test_() ->
    {setup, fun setup/0, fun teardown/1, [
        {"crashed and removed raises class_not_found", fun crashed_and_removed/0},
        {"crashed and redefined answers the new class", fun crashed_and_redefined/0},
        {"deliberately removed raises class_not_found", fun deliberately_removed/0},
        {"removed and redefined answers the new class", fun removed_and_redefined/0},
        {"a removed ancestor ends the walk", fun ancestor_removed/0},
        {"a live class answers its own selectors", fun live/0},
        {"a metaclass object answers by name too", fun metaclass_removed/0},
        {"edits on a crashed-and-removed class raise class_not_found",
            fun edit_crashed_and_removed/0},
        {"edits on a deliberately removed class raise class_not_found", fun edit_removed/0},
        {"edits on a removed-and-redefined class act on the new class", fun edit_redefined/0}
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
    ).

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
     || Name <- [?NAME, ?PARENT]
    ],
    ok.
