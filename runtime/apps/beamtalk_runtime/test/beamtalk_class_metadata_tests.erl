%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_metadata_tests).

%% Unified class metadata table tests.

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

-define(TABLE, beamtalk_class_metadata).
%% Sibling table holding runtime class-method funs.
-define(FUN_TABLE, beamtalk_class_method_funs).
%% Reverse-edge index backing match_subclasses/1.
-define(SUBCLASS_INDEX, beamtalk_class_subclass_index).

%% Save/clear/restore the shared table around each test so the live runtime's
%% rows (if any) are not disturbed. insert/5 and friends also write
%% ?SUBCLASS_INDEX, so it must be cleared/restored in lockstep with ?TABLE —
%% otherwise edges from one test's classes (e.g. 'Object' -> 'Actor') leak
%% into the next test's match_subclasses/1 assertions via the index table,
%% which dropping the rows alone does not touch.
with_clean_table(Fun) ->
    beamtalk_class_metadata:new(),
    Saved = beamtalk_test_class_row:snapshot_tables(),
    beamtalk_test_class_row:drop_rows(),
    ets:delete_all_objects(?SUBCLASS_INDEX),
    try
        Fun()
    after
        beamtalk_test_class_row:restore_tables(Saved)
    end.

%% Clean the metadata table, the funs sibling table, and
%% the subclass index together.
with_clean_tables(Fun) ->
    beamtalk_class_metadata:new(),
    Saved = beamtalk_test_class_row:snapshot_tables(),
    beamtalk_test_class_row:drop_rows(),
    ets:delete_all_objects(?FUN_TABLE),
    ets:delete_all_objects(?SUBCLASS_INDEX),
    try
        Fun()
    after
        beamtalk_test_class_row:restore_tables(Saved)
    end.

%%====================================================================
%% Table lifecycle
%%====================================================================

%% `new/0` asks for each of its tables on every call, also when they exist. The helpers that
%% save, restore or drop the class tables have to know them all.
the_helpers_know_every_table_that_new_makes_test() ->
    beamtalk_class_metadata:new(),
    MFA = {beamtalk_class_metadata, ensure_table, 2},
    {Pid, Ref} = spawn_monitor(fun() ->
        receive
            go -> beamtalk_class_metadata:new()
        end
    end),
    1 = erlang:trace(Pid, true, [call]),
    1 = erlang:trace_pattern(MFA, true, [local]),
    try
        Pid ! go,
        receive
            {'DOWN', Ref, process, Pid, Reason} -> ?assertEqual(normal, Reason)
        end,
        Delivered = erlang:trace_delivered(Pid),
        receive
            {trace_delivered, Pid, Delivered} -> ok
        end
    after
        erlang:trace_pattern(MFA, false, [local])
    end,
    ?assertEqual(
        lists:sort(beamtalk_test_class_row:class_tables()), lists:sort(traced_tables(Pid))
    ).

traced_tables(Pid) ->
    receive
        {trace, Pid, call, {beamtalk_class_metadata, ensure_table, [Table, _]}} ->
            [Table | traced_tables(Pid)]
    after 0 -> []
    end.

%% The tests here write and delete classes under the names of real ones. What hung off the
%% real one has to come back with its row.
the_helper_restores_the_method_records_of_a_class_test() ->
    'bt@counter' = beamtalk_test_class:fixture('bt@counter'),
    Records = beamtalk_class_metadata:lookup_method_records('Counter', instance),
    ?assertMatch(#{increment := #{source := _}}, Records),
    with_clean_table(fun() ->
        ok = beamtalk_test_class_row:insert('Counter', m, [], 'Object', undefined),
        ok = beamtalk_test_class_row:delete('Counter')
    end),
    %% White-box: the delete marked `Counter` as removed, which no table holds.
    ok = beamtalk_test_class:forget_moves(['Counter']),
    ?assertEqual({ok, 'bt@counter'}, beamtalk_class_metadata:lookup_module('Counter')),
    ?assertEqual(Records, beamtalk_class_metadata:lookup_method_records('Counter', instance)).

new_is_idempotent_test() ->
    beamtalk_class_metadata:new(),
    ?assertNotEqual(undefined, ets:info(?TABLE, id)),
    beamtalk_class_metadata:new(),
    ?assertNotEqual(undefined, ets:info(?TABLE, id)).

%%====================================================================
%% Full-row insert + typed lookups
%%====================================================================

insert_and_lookup_all_fields_test() ->
    with_clean_table(fun() ->
        ok = beamtalk_test_class_row:insert(
            'Counter', counter_mod, [increment, reset], 'Actor', undefined
        ),
        ?assertEqual({ok, counter_mod}, beamtalk_class_metadata:lookup_module('Counter')),
        ?assertEqual(
            {ok, counter_mod, [increment, reset]},
            beamtalk_class_metadata:lookup_methods('Counter')
        ),
        ?assertEqual({ok, 'Actor'}, beamtalk_class_metadata:lookup_superclass('Counter'))
    end).

lookup_missing_class_test() ->
    with_clean_table(fun() ->
        ?assertEqual(not_found, beamtalk_class_metadata:lookup_module('Nope')),
        ?assertEqual(not_found, beamtalk_class_metadata:lookup_methods('Nope')),
        ?assertEqual(not_found, beamtalk_class_metadata:lookup_superclass('Nope'))
    end).

insert_overwrites_test() ->
    with_clean_table(fun() ->
        ok = beamtalk_test_class_row:insert('Hot', old_mod, [a], 'Object', undefined),
        ok = beamtalk_test_class_row:insert('Hot', new_mod, [a, b], 'Value', undefined),
        ?assertEqual({ok, new_mod}, beamtalk_class_metadata:lookup_module('Hot')),
        ?assertEqual({ok, new_mod, [a, b]}, beamtalk_class_metadata:lookup_methods('Hot')),
        ?assertEqual({ok, 'Value'}, beamtalk_class_metadata:lookup_superclass('Hot'))
    end).

%%====================================================================
%% Per-field sentinel semantics (`undefined` = unset, behaves like the
%% old per-table absence of the other fields)
%%====================================================================

partial_superclass_only_test() ->
    with_clean_table(fun() ->
        ok = beamtalk_test_class_row:insert('Leaf', undefined, undefined, 'Object', undefined),
        ?assertEqual(not_found, beamtalk_class_metadata:lookup_module('Leaf')),
        ?assertEqual(not_found, beamtalk_class_metadata:lookup_methods('Leaf')),
        ?assertEqual({ok, 'Object'}, beamtalk_class_metadata:lookup_superclass('Leaf'))
    end).

partial_module_only_test() ->
    with_clean_table(fun() ->
        ok = beamtalk_test_class_row:insert('Reg', some_mod, undefined, undefined, undefined),
        ?assertEqual({ok, some_mod}, beamtalk_class_metadata:lookup_module('Reg')),
        %% The selectors have no such sentinel: a definition always publishes a list.
        ?assertEqual({ok, some_mod, []}, beamtalk_class_metadata:lookup_methods('Reg')),
        ?assertEqual(not_found, beamtalk_class_metadata:lookup_superclass('Reg'))
    end).

%% `none` is a real root-class superclass, distinct from the `undefined` sentinel.
superclass_none_is_not_unset_test() ->
    with_clean_table(fun() ->
        ok = beamtalk_test_class_row:insert('Root', root_mod, [], none, undefined),
        ?assertEqual({ok, none}, beamtalk_class_metadata:lookup_superclass('Root'))
    end).

%% An empty selector list is a real value.
empty_selectors_is_not_unset_test() ->
    with_clean_table(fun() ->
        ok = beamtalk_test_class_row:insert('NoClassMethods', m, [], 'Object', undefined),
        ?assertEqual({ok, m, []}, beamtalk_class_metadata:lookup_methods('NoClassMethods'))
    end).

%% lookup_methods/1 must not return a module() of `undefined`: selectors without a
%% module is an incomplete row, so it reads as not_found (keeps the spec honest).
lookup_methods_requires_module_test() ->
    with_clean_table(fun() ->
        ok = beamtalk_test_class_row:insert('SelectorsOnly', undefined, [foo], 'Object', undefined),
        ?assertEqual(not_found, beamtalk_class_metadata:lookup_methods('SelectorsOnly'))
    end).

%%====================================================================
%% is_abstract (ADR 0109 amendment)
%%====================================================================

%% Round-trips both booleans — not_found is a distinct case (tested below),
%% not a defaulted `false`.
lookup_is_abstract_round_trips_test() ->
    with_clean_table(fun() ->
        ok = beamtalk_test_class_row:insert('Abstract1', m, [], 'Object', true),
        ok = beamtalk_test_class_row:insert('Concrete1', m, [], 'Object', false),
        ?assertEqual({ok, true}, beamtalk_class_metadata:lookup_is_abstract('Abstract1')),
        ?assertEqual({ok, false}, beamtalk_class_metadata:lookup_is_abstract('Concrete1'))
    end).

%% An absent row, and a row whose is_abstract field was never written, both
%% read as not_found — never a silently defaulted boolean in either direction
%% (see the function's own doc for why: a `false` default could let a
%% genuinely abstract class construct successfully).
lookup_is_abstract_not_found_test() ->
    with_clean_table(fun() ->
        ?assertEqual(not_found, beamtalk_class_metadata:lookup_is_abstract('NoSuchClass')),
        ok = beamtalk_test_class_row:insert('NoAbstractField', m, [], 'Object', undefined),
        ?assertEqual(not_found, beamtalk_class_metadata:lookup_is_abstract('NoAbstractField'))
    end).

insert_overwrites_is_abstract_test() ->
    with_clean_table(fun() ->
        ok = beamtalk_test_class_row:insert('Flippy', m, [], 'Object', true),
        ?assertEqual({ok, true}, beamtalk_class_metadata:lookup_is_abstract('Flippy')),
        ok = beamtalk_test_class_row:insert('Flippy', m, [], 'Object', false),
        ?assertEqual({ok, false}, beamtalk_class_metadata:lookup_is_abstract('Flippy'))
    end).

%%====================================================================
%% Delete
%%====================================================================

delete_removes_whole_row_test() ->
    with_clean_table(fun() ->
        ok = beamtalk_test_class_row:insert('Gone', m, [], 'Object', undefined),
        ok = beamtalk_test_class_row:delete('Gone'),
        ?assertEqual(not_found, beamtalk_class_metadata:lookup_module('Gone')),
        ?assertEqual(not_found, beamtalk_class_metadata:lookup_methods('Gone')),
        ?assertEqual(not_found, beamtalk_class_metadata:lookup_superclass('Gone'))
    end).

delete_missing_is_ok_test() ->
    with_clean_table(fun() ->
        ?assertEqual(ok, beamtalk_test_class_row:delete('NeverInserted'))
    end).

%%====================================================================
%% match_subclasses / foldl
%%====================================================================

match_subclasses_test() ->
    with_clean_table(fun() ->
        ok = beamtalk_test_class_row:insert('Object', undefined, undefined, none, undefined),
        ok = beamtalk_test_class_row:insert('Actor', undefined, undefined, 'Object', undefined),
        ok = beamtalk_test_class_row:insert('Counter', undefined, undefined, 'Actor', undefined),
        ok = beamtalk_test_class_row:insert('Timer', undefined, undefined, 'Actor', undefined),
        ?assertEqual(['Actor'], beamtalk_class_metadata:match_subclasses('Object')),
        ?assertEqual([], beamtalk_class_metadata:match_subclasses('Counter')),
        ?assertEqual(
            ['Counter', 'Timer'], lists:sort(beamtalk_class_metadata:match_subclasses('Actor'))
        )
    end).

%%====================================================================
%% Subclass index invalidation — register, re-register (same and
%% changed superclass), and removal.
%%====================================================================

%% insert/5 (row creation) publishes a
%% reverse edge immediately.
match_subclasses_reflects_insert_test() ->
    with_clean_table(fun() ->
        ?assertEqual([], beamtalk_class_metadata:match_subclasses('Object')),
        ok = beamtalk_test_class_row:insert('Widget', m, [], 'Object', undefined),
        ?assertEqual(['Widget'], beamtalk_class_metadata:match_subclasses('Object'))
    end).

%% BT-4840: many subclasses of one hot superclass stay distinct, repeated
%% re-inserts of the same class never duplicate its edge, an unrelated
%% superclass is not matched, and a superclass change moves the edge.
match_subclasses_many_under_hot_superclass_test() ->
    with_clean_tables(fun() ->
        Names = [list_to_atom("HotSub" ++ integer_to_list(I)) || I <- lists:seq(1, 500)],
        [ok = beamtalk_test_class_row:insert(N, m, [], 'Hot', undefined) || N <- Names],
        [ok = beamtalk_test_class_row:insert(N, m, [], 'Hot', undefined) || N <- Names],
        ok = beamtalk_test_class_row:insert('HotSibling', m, [], 'Hotter', undefined),
        ?assertEqual(
            lists:sort(Names), lists:sort(beamtalk_class_metadata:match_subclasses('Hot'))
        ),
        ?assertEqual(500, ets:select_count(?SUBCLASS_INDEX, [{{{'Hot', '_'}}, [], [true]}])),
        ?assertEqual(['HotSibling'], beamtalk_class_metadata:match_subclasses('Hotter')),
        ok = beamtalk_test_class_row:insert('HotSub1', m, [], 'Hotter', undefined),
        ?assertEqual(
            ['HotSibling', 'HotSub1'],
            lists:sort(beamtalk_class_metadata:match_subclasses('Hotter'))
        ),
        ?assertNot(lists:member('HotSub1', beamtalk_class_metadata:match_subclasses('Hot')))
    end).

%% merge_identity/5 (the reload path) re-registering a class under the SAME
%% superclass must not duplicate the edge or disturb it.
match_subclasses_reflects_reregister_same_superclass_test() ->
    with_clean_table(fun() ->
        ok = beamtalk_test_class_row:insert('Widget', m, [], 'Object', undefined),
        ok = beamtalk_test_class_row:merge_identity('Widget', m2, [], 'Object', true),
        ?assertEqual(['Widget'], beamtalk_class_metadata:match_subclasses('Object')),
        %% Field update still landed.
        ?assertEqual({ok, m2}, beamtalk_class_metadata:lookup_module('Widget'))
    end).

%% merge_identity/5 re-registering a class under a DIFFERENT superclass must
%% drop the stale edge from the old superclass and publish one under the new
%% superclass — the core invalidation case a naive cache would get wrong.
match_subclasses_reflects_reregister_changed_superclass_test() ->
    with_clean_table(fun() ->
        ok = beamtalk_test_class_row:insert('Object', undefined, undefined, none, undefined),
        ok = beamtalk_test_class_row:insert('Value', undefined, undefined, none, undefined),
        ok = beamtalk_test_class_row:insert('Widget', m, [], 'Object', undefined),
        ?assertEqual(['Widget'], beamtalk_class_metadata:match_subclasses('Object')),
        ?assertEqual([], beamtalk_class_metadata:match_subclasses('Value')),

        ok = beamtalk_test_class_row:merge_identity('Widget', m, [], 'Value', undefined),

        ?assertEqual(
            [], beamtalk_class_metadata:match_subclasses('Object')
        ),
        ?assertEqual(['Widget'], beamtalk_class_metadata:match_subclasses('Value'))
    end).

%% insert/5 called on an already-existing row (a full-row overwrite, not the
%% documented usage but defensively covered — e.g. a crash-recovery re-init)
%% must also invalidate a stale edge from the row's previous superclass.
match_subclasses_reflects_insert_changed_superclass_test() ->
    with_clean_table(fun() ->
        ok = beamtalk_test_class_row:insert('Widget', m, [], 'Object', undefined),
        ?assertEqual(['Widget'], beamtalk_class_metadata:match_subclasses('Object')),
        ok = beamtalk_test_class_row:insert('Widget', m, [], 'Value', undefined),
        ?assertEqual([], beamtalk_class_metadata:match_subclasses('Object')),
        ?assertEqual(['Widget'], beamtalk_class_metadata:match_subclasses('Value'))
    end).

%% delete/1 (class teardown / classRemoveFromSystem) removes the edge from
%% its (former) superclass so the deleted class stops appearing as a subclass.
match_subclasses_reflects_delete_test() ->
    with_clean_table(fun() ->
        ok = beamtalk_test_class_row:insert('Widget', m, [], 'Object', undefined),
        ?assertEqual(['Widget'], beamtalk_class_metadata:match_subclasses('Object')),
        ok = beamtalk_test_class_row:delete('Widget'),
        ?assertEqual([], beamtalk_class_metadata:match_subclasses('Object'))
    end).

%% delete/1 on a class that itself has (still-registered) subclasses must not
%% disturb the edges those children published — deleting a row only removes
%% the row's own out-edge to its superclass, never edges keyed on the row's
%% own name. (classRemoveFromSystem already refuses removal while direct
%% subclasses exist, but the index must not rely on that guard for
%% correctness — see beamtalk_class_metadata module doc.)
match_subclasses_survives_parent_delete_test() ->
    with_clean_table(fun() ->
        ok = beamtalk_test_class_row:insert('Object', undefined, undefined, none, undefined),
        ok = beamtalk_test_class_row:insert('Widget', m, [], 'Object', undefined),
        ok = beamtalk_test_class_row:delete('Object'),
        ?assertEqual(['Widget'], beamtalk_class_metadata:match_subclasses('Object'))
    end).

%% delete/1 on a class with no row (never registered, or already deleted) is
%% a no-op on the index too.
match_subclasses_delete_missing_is_ok_test() ->
    with_clean_table(fun() ->
        ?assertEqual(ok, beamtalk_test_class_row:delete('NeverRegistered')),
        ?assertEqual([], beamtalk_class_metadata:match_subclasses('Object'))
    end).

foldl_collects_entries_with_superclass_test() ->
    with_clean_table(fun() ->
        ok = beamtalk_test_class_row:insert('Object', undefined, undefined, none, undefined),
        ok = beamtalk_test_class_row:insert('Actor', undefined, undefined, 'Object', undefined),
        Result = beamtalk_class_metadata:foldl(fun({C, S}, Acc) -> Acc#{C => S} end, #{}),
        ?assertEqual(#{'Object' => none, 'Actor' => 'Object'}, Result)
    end).

%% Module-only rows (no superclass) are skipped, matching the old hierarchy
%% table which only ever held rows that had a superclass written.
foldl_skips_rows_without_superclass_test() ->
    with_clean_table(fun() ->
        ok = beamtalk_test_class_row:insert('Actor', undefined, undefined, 'Object', undefined),
        ok = beamtalk_test_class_row:insert(
            'ModuleOnly', some_mod, undefined, undefined, undefined
        ),
        Result = beamtalk_class_metadata:foldl(fun({C, S}, Acc) -> Acc#{C => S} end, #{}),
        ?assertEqual(#{'Actor' => 'Object'}, Result)
    end).

foldl_empty_returns_acc_test() ->
    with_clean_table(fun() ->
        ?assertEqual(sentinel, beamtalk_class_metadata:foldl(fun(_, Acc) -> Acc end, sentinel))
    end).

%% foldl_modules/2 collects {ClassName, Module} for every row with a
%% module written, regardless of superclass.
foldl_modules_collects_entries_with_module_test() ->
    with_clean_table(fun() ->
        ok = beamtalk_test_class_row:insert('Object', bt@object, undefined, none, undefined),
        ok = beamtalk_test_class_row:insert('Actor', bt@actor, undefined, 'Object', undefined),
        Result = beamtalk_class_metadata:foldl_modules(fun({C, M}, Acc) -> Acc#{C => M} end, #{}),
        ?assertEqual(#{'Object' => bt@object, 'Actor' => bt@actor}, Result)
    end).

%% A row with no module written (module = undefined) is skipped, even if it
%% has a superclass — mirrors foldl_skips_rows_without_superclass_test's
%% coverage of the opposite field.
foldl_modules_skips_rows_without_module_test() ->
    with_clean_table(fun() ->
        ok = beamtalk_test_class_row:insert('Actor', bt@actor, undefined, 'Object', undefined),
        ok = beamtalk_test_class_row:insert(
            'SuperclassOnly', undefined, undefined, 'Object', undefined
        ),
        Result = beamtalk_class_metadata:foldl_modules(fun({C, M}, Acc) -> Acc#{C => M} end, #{}),
        ?assertEqual(#{'Actor' => bt@actor}, Result)
    end).

foldl_modules_empty_returns_acc_test() ->
    with_clean_table(fun() ->
        ?assertEqual(
            sentinel, beamtalk_class_metadata:foldl_modules(fun(_, Acc) -> Acc end, sentinel)
        )
    end).

%% foldl_modules/2 returns the initial accumulator when the metadata table
%% does not exist — mirrors foldl_when_table_absent_test.
foldl_modules_when_table_absent_test() ->
    with_no_main_table(fun() ->
        Result = beamtalk_class_metadata:foldl_modules(fun({_, _}, Acc) -> Acc end, sentinel),
        ?assertEqual(sentinel, Result)
    end).

%%====================================================================
%% Runtime class-method funs + gate flag (ADR 0084)
%%====================================================================

%% Default: a freshly inserted compiled-class row has the gate flag off.
has_runtime_class_methods_defaults_false_test() ->
    with_clean_tables(fun() ->
        ok = beamtalk_test_class_row:insert('CompileOnly', m, [foo], 'Object', undefined),
        ?assertNot(beamtalk_class_metadata:has_runtime_class_methods('CompileOnly')),
        %% Unknown class is also false (no row).
        ?assertNot(beamtalk_class_metadata:has_runtime_class_methods('NeverSeen'))
    end).

%% Round-trip: write a fun, set the gate flag, fetch it back.
put_and_lookup_class_method_fun_test() ->
    with_clean_tables(fun() ->
        ok = beamtalk_test_class_row:insert('Tally', m, [], 'Object', undefined),
        Fun = fun(_CS, CV) -> CV end,
        Info = #{block => Fun, arity => 2},
        ok = beamtalk_class_metadata:put_class_method_fun('Tally', bump, Info),
        ok = beamtalk_test_class_row:set_runtime_class_methods('Tally', [bump]),
        ?assert(beamtalk_class_metadata:has_runtime_class_methods('Tally')),
        ?assertEqual({ok, Info}, beamtalk_class_metadata:lookup_class_method_fun('Tally', bump)),
        %% set_runtime_class_methods also published the selector for chain discovery.
        ?assertEqual({ok, m, [bump]}, beamtalk_class_metadata:lookup_methods('Tally'))
    end).

%% The gate: with the flag unset, a present fun is NOT returned (funs table
%% never consulted). This is the compile-time-only skip guarantee.
lookup_class_method_fun_is_gated_test() ->
    with_clean_tables(fun() ->
        ok = beamtalk_test_class_row:insert('Gated', m, [], 'Object', undefined),
        Info = #{block => fun(_, CV) -> CV end, arity => 2},
        %% Write the fun directly but leave the gate flag false.
        ok = beamtalk_class_metadata:put_class_method_fun('Gated', bump, Info),
        ?assertNot(beamtalk_class_metadata:has_runtime_class_methods('Gated')),
        ?assertEqual(error, beamtalk_class_metadata:lookup_class_method_fun('Gated', bump))
    end).

%% A missing selector returns error even when the gate is open.
lookup_class_method_fun_missing_selector_test() ->
    with_clean_tables(fun() ->
        ok = beamtalk_test_class_row:insert('Tally', m, [], 'Object', undefined),
        Info = #{block => fun(_, CV) -> CV end, arity => 2},
        ok = beamtalk_class_metadata:put_class_method_fun('Tally', bump, Info),
        ok = beamtalk_test_class_row:set_runtime_class_methods('Tally', [bump]),
        ?assertEqual(error, beamtalk_class_metadata:lookup_class_method_fun('Tally', notThere))
    end).

%% Republishing a class with no runtime funs removes only that class's funs.
republish_without_funs_removes_only_target_class_funs_test() ->
    with_clean_tables(fun() ->
        ok = beamtalk_test_class_row:insert('A', m, [], 'Object', undefined),
        ok = beamtalk_test_class_row:insert('B', m, [], 'Object', undefined),
        InfoA = #{block => fun(_, CV) -> CV end, arity => 2},
        InfoB = #{block => fun(_, CV) -> CV end, arity => 2},
        ok = beamtalk_class_metadata:put_class_method_fun('A', f, InfoA),
        ok = beamtalk_test_class_row:set_runtime_class_methods('A', [f]),
        ok = beamtalk_class_metadata:put_class_method_fun('B', g, InfoB),
        ok = beamtalk_test_class_row:set_runtime_class_methods('B', [g]),
        ok = beamtalk_test_class_row:put_facts('A', #{runtime_funs => #{}}),
        %% A's fun is gone (flag still set, but the entry was purged).
        ?assertEqual(error, beamtalk_class_metadata:lookup_class_method_fun('A', f)),
        %% B is untouched.
        ?assertEqual({ok, InfoB}, beamtalk_class_metadata:lookup_class_method_fun('B', g))
    end).

%% delete/1 (class teardown) also purges the funs sibling table.
delete_row_purges_funs_test() ->
    with_clean_tables(fun() ->
        ok = beamtalk_test_class_row:insert('Gone', m, [], 'Object', undefined),
        Info = #{block => fun(_, CV) -> CV end, arity => 2},
        ok = beamtalk_class_metadata:put_class_method_fun('Gone', f, Info),
        ok = beamtalk_test_class_row:set_runtime_class_methods('Gone', [f]),
        ok = beamtalk_test_class_row:delete('Gone'),
        ?assertNot(beamtalk_class_metadata:has_runtime_class_methods('Gone')),
        ?assertEqual(error, beamtalk_class_metadata:lookup_class_method_fun('Gone', f))
    end).

%%====================================================================
%% merge_identity/5 + reset_runtime_class_methods/1
%%====================================================================

%% merge_identity/5 updates the identity fields exactly like insert/5 would.
merge_identity_updates_identity_fields_test() ->
    with_clean_tables(fun() ->
        ok = beamtalk_test_class_row:insert('Reload', old_mod, [a], 'Object', undefined),
        ok = beamtalk_test_class_row:merge_identity('Reload', new_mod, [a, b], 'Value', true),
        ?assertEqual({ok, new_mod}, beamtalk_class_metadata:lookup_module('Reload')),
        ?assertEqual({ok, new_mod, [a, b]}, beamtalk_class_metadata:lookup_methods('Reload')),
        ?assertEqual({ok, 'Value'}, beamtalk_class_metadata:lookup_superclass('Reload')),
        ?assertEqual({ok, true}, beamtalk_class_metadata:lookup_is_abstract('Reload'))
    end).

%% Unlike insert/5, merge_identity/5 never resets has_runtime_class_methods —
%% this is the core guarantee: a reload that goes through merge_identity/5
%% cannot silently drop runtime class methods just because it
%% forgot to re-seed them afterward.
merge_identity_preserves_runtime_class_methods_gate_test() ->
    with_clean_tables(fun() ->
        ok = beamtalk_test_class_row:insert('Preserved', m, [], 'Object', undefined),
        Info = #{block => fun(_, CV) -> CV end, arity => 2},
        ok = beamtalk_class_metadata:put_class_method_fun('Preserved', bump, Info),
        ok = beamtalk_test_class_row:set_runtime_class_methods('Preserved', [bump]),
        ?assert(beamtalk_class_metadata:has_runtime_class_methods('Preserved')),
        %% Update identity fields only — no re-seed call at all.
        ok = beamtalk_test_class_row:merge_identity('Preserved', m2, [bump], 'Value', false),
        ?assert(beamtalk_class_metadata:has_runtime_class_methods('Preserved')),
        ?assertEqual(
            {ok, Info}, beamtalk_class_metadata:lookup_class_method_fun('Preserved', bump)
        ),
        ?assertEqual({ok, m2}, beamtalk_class_metadata:lookup_module('Preserved')),
        ?assertEqual({ok, 'Value'}, beamtalk_class_metadata:lookup_superclass('Preserved'))
    end).

%% merge_identity/5 falls back to a full-row create when no row exists yet.
merge_identity_creates_row_when_absent_test() ->
    with_clean_tables(fun() ->
        ?assertEqual(not_found, beamtalk_class_metadata:lookup_module('Fresh')),
        ok = beamtalk_test_class_row:merge_identity('Fresh', m, [a], 'Object', false),
        ?assertEqual({ok, m}, beamtalk_class_metadata:lookup_module('Fresh')),
        ?assertEqual({ok, m, [a]}, beamtalk_class_metadata:lookup_methods('Fresh')),
        ?assertNot(beamtalk_class_metadata:has_runtime_class_methods('Fresh')),
        %% The create-fallback path also publishes the subclass
        %% index edge — it must not require a row to have pre-existed.
        ?assertEqual(['Fresh'], beamtalk_class_metadata:match_subclasses('Object'))
    end).

%% Republishing a class with no runtime funs closes the gate without touching
%% the identity fields.
republish_without_funs_clears_gate_only_test() ->
    with_clean_tables(fun() ->
        ok = beamtalk_test_class_row:insert('Reset', m, [], 'Object', true),
        Info = #{block => fun(_, CV) -> CV end, arity => 2},
        ok = beamtalk_class_metadata:put_class_method_fun('Reset', bump, Info),
        ok = beamtalk_test_class_row:set_runtime_class_methods('Reset', [bump]),
        ?assert(beamtalk_class_metadata:has_runtime_class_methods('Reset')),
        ok = beamtalk_test_class_row:put_facts('Reset', #{runtime_funs => #{}}),
        ?assertNot(beamtalk_class_metadata:has_runtime_class_methods('Reset')),
        %% Other fields are untouched by the reset.
        ?assertEqual({ok, m}, beamtalk_class_metadata:lookup_module('Reset')),
        ?assertEqual({ok, 'Object'}, beamtalk_class_metadata:lookup_superclass('Reset')),
        ?assertEqual({ok, true}, beamtalk_class_metadata:lookup_is_abstract('Reset'))
    end).

%% publish_update/2 is a no-op when the row is absent (a class torn down while
%% its process still publishes).
publish_update_when_row_absent_test() ->
    with_clean_tables(fun() ->
        Facts = #{
            selectors => [],
            instance_methods => [],
            instance_variables => [],
            method_return_types => #{},
            class_method_return_types => #{},
            is_sealed => false,
            is_typed => false,
            is_internal => false,
            shape_version => 1,
            doc => none,
            method_records => #{instance => #{}, class => #{}},
            runtime_funs => #{}
        },
        ?assertEqual(ok, beamtalk_class_metadata:publish_update('NeverSeen', Facts)),
        ?assertEqual(not_found, beamtalk_class_metadata:snapshot('NeverSeen'))
    end).

%% Removing a class whose funs table is gone (torn down mid-removal) still
%% removes the row. Exercises the ets:info(?FUN_TABLE) =:= undefined branch of
%% the teardown's fun drop.
delete_when_fun_table_absent_test() ->
    with_clean_tables(fun() ->
        ok = beamtalk_test_class_row:insert('NoFunTable', m, [], 'Object', undefined),
        %% White-box: drops the class-method-fun table after setup to reach the table-absent branch.
        ets:delete(?FUN_TABLE),
        ?assert(beamtalk_class_metadata:delete('NoFunTable')),
        ?assertEqual(not_found, beamtalk_class_metadata:snapshot('NoFunTable'))
    end).

%% publish/3 maintains the backing-module reverse index (ADR 0056): a create
%% indexes the class under its backing module, a reload that changes the module
%% moves it rather than duplicating it, and a reload to `none` drops it.
publish_maintains_backing_module_index_test() ->
    with_clean_tables(fun() ->
        ets:delete_all_objects(beamtalk_backing_module_index),
        Facts = publish_facts(1),
        ok = beamtalk_class_metadata:publish('Bt6238', create, Facts#{backing_module => bm_old}),
        ?assertEqual(['Bt6238'], beamtalk_class_metadata:classes_backing_module(bm_old)),
        ok = beamtalk_class_metadata:publish('Bt6238', reload, Facts#{backing_module => bm_new}),
        ?assertEqual([], beamtalk_class_metadata:classes_backing_module(bm_old)),
        ?assertEqual(['Bt6238'], beamtalk_class_metadata:classes_backing_module(bm_new)),
        ok = beamtalk_class_metadata:publish('Bt6238', reload, Facts#{backing_module => none}),
        ?assertEqual([], beamtalk_class_metadata:classes_backing_module(bm_new)),
        ok = beamtalk_class_metadata:publish('Bt6238', reload, Facts#{backing_module => bm_new}),
        ?assert(beamtalk_class_metadata:delete('Bt6238')),
        ?assertEqual([], beamtalk_class_metadata:classes_backing_module(bm_new))
    end).

%% The reload sequence: republish with the new identity and the new runtime
%% fun for the same selector, as apply_class_info/2 does. Verifies the reload
%% path replaces runtime class methods.
reload_sequence_preserves_and_replaces_runtime_class_methods_test() ->
    with_clean_tables(fun() ->
        ok = beamtalk_test_class_row:insert('Live', m, [bump], 'Object', undefined),
        OldInfo = #{block => fun(_, CV) -> CV end, arity => 2},
        ok = beamtalk_class_metadata:put_class_method_fun('Live', bump, OldInfo),
        ok = beamtalk_test_class_row:set_runtime_class_methods('Live', [bump]),
        ?assert(beamtalk_class_metadata:has_runtime_class_methods('Live')),

        %% Reload with a *new* runtime fun for the same selector (as
        %% seed_runtime_class_methods/2 would do from beamtalk_object_class).
        NewInfo = #{block => fun(_, CV) -> CV end, arity => 2},
        ok = beamtalk_test_class_row:put_facts('Live', #{
            module => m2,
            selectors => [bump],
            is_abstract => false,
            runtime_funs => #{bump => NewInfo}
        }),

        ?assert(beamtalk_class_metadata:has_runtime_class_methods('Live')),
        ?assertEqual({ok, NewInfo}, beamtalk_class_metadata:lookup_class_method_fun('Live', bump)),
        ?assertEqual({ok, m2}, beamtalk_class_metadata:lookup_module('Live'))
    end).

%% A reload with no runtime funs in the new definition drops the gate.
reload_sequence_drops_gate_when_no_new_funs_test() ->
    with_clean_tables(fun() ->
        ok = beamtalk_test_class_row:insert('WasRuntime', m, [bump], 'Object', undefined),
        OldInfo = #{block => fun(_, CV) -> CV end, arity => 2},
        ok = beamtalk_class_metadata:put_class_method_fun('WasRuntime', bump, OldInfo),
        ok = beamtalk_test_class_row:set_runtime_class_methods('WasRuntime', [bump]),
        ?assert(beamtalk_class_metadata:has_runtime_class_methods('WasRuntime')),

        %% Reload with a pure compiled class method (no `block` — not a
        %% runtime fun), so nothing re-seeds the gate.
        ok = beamtalk_test_class_row:put_facts('WasRuntime', #{
            module => m2, selectors => [bump], is_abstract => false, runtime_funs => #{}
        }),

        ?assertNot(beamtalk_class_metadata:has_runtime_class_methods('WasRuntime')),
        ?assertEqual(error, beamtalk_class_metadata:lookup_class_method_fun('WasRuntime', bump)),
        ?assertEqual({ok, m2}, beamtalk_class_metadata:lookup_module('WasRuntime'))
    end).

%%====================================================================
%% all_builtins
%%====================================================================

all_builtins_includes_core_classes_test() ->
    Builtins = beamtalk_class_metadata:all_builtins(),
    ?assert(lists:member('Object', Builtins)),
    ?assert(lists:member('Actor', Builtins)),
    ?assert(lists:member('Integer', Builtins)).

%%====================================================================
%% Table-absent paths
%%
%% Existing tests use with_clean_table/with_clean_tables which always
%% call new/0 first, ensuring both tables exist before each assertion.
%% These tests exercise the ets:info(Table) =:= undefined branches that
%% are reached when the tables have not yet been initialised — real
%% behaviour during early boot or tests that run before new/0 is called.
%%====================================================================

%% Helper: delete the main metadata table, run Fun, restore state.
%% Used by the tests below that exercise the "table absent" return
%% values of foldl/2, foldl_modules/2, and lookup_methods/1. Also
%% clears/restores ?SUBCLASS_INDEX for isolation, even though none of these
%% read it, since it is populated by the same insert/5 calls that seed ?TABLE.
with_no_main_table(Fun) ->
    beamtalk_class_metadata:new(),
    Saved = beamtalk_test_class_row:snapshot_tables(),
    %% White-box: drops the metadata table to reach the table-absent branches.
    ets:delete(?TABLE),
    beamtalk_class_metadata:sync_exists_flags(),
    ets:delete_all_objects(?SUBCLASS_INDEX),
    try
        Fun()
    after
        beamtalk_test_class_row:restore_tables(Saved)
    end.

%% Helper: delete the subclass index table, run Fun, restore state.
%% match_subclasses/1 reads ?SUBCLASS_INDEX, not ?TABLE, so its
%% "table absent" contract is exercised against the table it actually reads.
with_no_subclass_index_table(Fun) ->
    beamtalk_class_metadata:new(),
    Saved = beamtalk_test_class_row:snapshot_tables(),
    %% White-box: drops the subclass index to reach the table-absent branches.
    ets:delete(?SUBCLASS_INDEX),
    try
        Fun()
    after
        beamtalk_test_class_row:restore_tables(Saved)
    end.

%% match_subclasses/1 returns [] when the subclass index table does not exist.
match_subclasses_when_table_absent_test() ->
    with_no_subclass_index_table(fun() ->
        ?assertEqual([], beamtalk_class_metadata:match_subclasses('Object'))
    end).

%% foldl/2 returns the initial accumulator when the metadata table does not exist.
foldl_when_table_absent_test() ->
    with_no_main_table(fun() ->
        Result = beamtalk_class_metadata:foldl(fun({_, _}, Acc) -> Acc end, sentinel),
        ?assertEqual(sentinel, Result)
    end).

%% lookup_methods/1 returns not_found when the metadata table does not exist
%% (exercises the undefined-table branch inside the internal row/1 function).
lookup_methods_when_table_absent_test() ->
    with_no_main_table(fun() ->
        ?assertEqual(not_found, beamtalk_class_metadata:lookup_methods('AnyClass'))
    end).

%% lookup_class_method_fun/2 returns error when the fun table does not exist,
%% even when the class's has_runtime_class_methods gate flag is true.
%% Exercises the ets:info(?FUN_TABLE) =:= undefined branch (line ~409).
lookup_class_method_fun_when_fun_table_absent_test() ->
    beamtalk_class_metadata:new(),
    Saved = beamtalk_test_class_row:snapshot_tables(),
    beamtalk_test_class_row:drop_rows(),
    ets:delete_all_objects(?FUN_TABLE),
    try
        %% Set up a class with the gate flag enabled while both tables exist.
        ok = beamtalk_test_class_row:insert('GateClass', m, [], 'Object', undefined),
        Info = #{block => fun(_, V) -> V end, arity => 2},
        ok = beamtalk_class_metadata:put_class_method_fun('GateClass', f, Info),
        ok = beamtalk_test_class_row:set_runtime_class_methods('GateClass', [f]),
        ?assert(beamtalk_class_metadata:has_runtime_class_methods('GateClass')),
        %% Delete the fun table to simulate it being absent.
        %% White-box: drops the fun table after setup, a two-phase case `with_no_fun_table/1` cannot express.
        ets:delete(?FUN_TABLE),
        %% Gate is open but fun table is gone: must return error.
        ?assertEqual(error, beamtalk_class_metadata:lookup_class_method_fun('GateClass', f))
    after
        beamtalk_test_class_row:restore_tables(Saved)
    end.

%%====================================================================
%% flatten_ancestor_map/2 (ADR 0125 §2.2/§3.4) — the shared ancestor
%% walk-and-merge primitive beamtalk_workspace_shape_store and
%% beamtalk_release_shapes both call.
%%====================================================================

%% A root class (no superclass) contributes an empty ancestor map — there is
%% nothing above it to merge.
flatten_ancestor_map_root_class_is_empty_test() ->
    with_clean_table(fun() ->
        ok = beamtalk_test_class_row:insert('Root', m, [], none, undefined),
        Reader = fun(_) -> #{unexpected => called} end,
        ?assertEqual(#{}, beamtalk_class_metadata:flatten_ancestor_map('Root', Reader))
    end).

%% An unregistered class also has no ancestors to walk.
flatten_ancestor_map_unregistered_class_is_empty_test() ->
    with_clean_table(fun() ->
        Reader = fun(_) -> #{unexpected => called} end,
        ?assertEqual(#{}, beamtalk_class_metadata:flatten_ancestor_map('Ghost', Reader))
    end).

%% A two-level chain: `Root <- Mid <- Leaf`. Leaf's ancestor map merges
%% Mid's and Root's own contributions, with Mid (closer) winning a
%% same-key conflict.
flatten_ancestor_map_merges_closer_ancestor_wins_test() ->
    with_clean_table(fun() ->
        ok = beamtalk_test_class_row:insert('Root', m, [], none, undefined),
        ok = beamtalk_test_class_row:insert('Mid', m, [], 'Root', undefined),
        ok = beamtalk_test_class_row:insert('Leaf', m, [], 'Mid', undefined),
        OwnMaps = #{
            'Root' => #{a => root_a, b => root_b},
            'Mid' => #{b => mid_b, c => mid_c}
        },
        Reader = fun(Class) -> maps:get(Class, OwnMaps, #{}) end,
        ?assertEqual(
            #{a => root_a, b => mid_b, c => mid_c},
            beamtalk_class_metadata:flatten_ancestor_map('Leaf', Reader)
        )
    end).

%% Never folds in the starting class's own contribution — only its
%% ancestors'.
flatten_ancestor_map_excludes_starting_class_own_map_test() ->
    with_clean_table(fun() ->
        ok = beamtalk_test_class_row:insert('Root', m, [], none, undefined),
        ok = beamtalk_test_class_row:insert('Leaf', m, [], 'Root', undefined),
        Reader = fun
            ('Root') -> #{a => root_a};
            ('Leaf') -> #{a => leaf_a}
        end,
        ?assertEqual(#{a => root_a}, beamtalk_class_metadata:flatten_ancestor_map('Leaf', Reader))
    end).

%% An ancestor whose own map cannot be read (the reader raises) contributes
%% nothing at its level rather than failing the whole flatten.
flatten_ancestor_map_tolerates_a_raising_reader_test() ->
    with_clean_table(fun() ->
        ok = beamtalk_test_class_row:insert('Root', m, [], none, undefined),
        ok = beamtalk_test_class_row:insert('Mid', m, [], 'Root', undefined),
        ok = beamtalk_test_class_row:insert('Leaf', m, [], 'Mid', undefined),
        Reader = fun
            ('Root') -> #{a => root_a};
            ('Mid') -> error(boom)
        end,
        ?assertEqual(
            #{a => root_a}, beamtalk_class_metadata:flatten_ancestor_map('Leaf', Reader)
        )
    end).

%%====================================================================
%% Meta-module helpers
%%====================================================================

%% Compile and load a module whose `__beamtalk_meta/0` returns `Meta`.
load_meta_module(Mod, Meta) ->
    beamtalk_test_module:meta_module(Mod, Meta).

unload_module(Mod) ->
    beamtalk_test_module:unload(Mod).

%%====================================================================
%% read_meta/1, read_meta_detailed/1 (BT-3764) — the one guarded
%% `__beamtalk_meta/0` read.
%%====================================================================

%% Compile and load a module whose `__beamtalk_meta/0` body is `BodyExpr`.
load_meta_body_module(Mod, BodyExpr) ->
    ok = beamtalk_test_module:load(Mod, [
        {attribute, 1, module, Mod},
        {attribute, 2, export, [{'__beamtalk_meta', 0}]},
        {function, 3, '__beamtalk_meta', 0, [{clause, 3, [], [], [BodyExpr]}]}
    ]),
    Mod.

read_meta_test_() ->
    {setup,
        fun() ->
            {
                load_meta_module(bt3764_meta_ok, #{class => 'MetaOk'}),
                load_meta_body_module(
                    bt3764_meta_not_map, erl_parse:abstract(not_a_map, [{line, 3}])
                ),
                load_meta_body_module(
                    bt3764_meta_crash,
                    {call, 3, {remote, 3, {atom, 3, erlang}, {atom, 3, error}}, [{atom, 3, boom}]}
                )
            }
        end,
        fun({Ok, NotMap, Crash}) ->
            unload_module(Ok),
            unload_module(NotMap),
            unload_module(Crash)
        end,
        fun({Ok, NotMap, Crash}) ->
            [
                ?_assertEqual({ok, #{class => 'MetaOk'}}, beamtalk_class_metadata:read_meta(Ok)),
                ?_assertEqual(not_available, beamtalk_class_metadata:read_meta(NotMap)),
                ?_assertEqual(not_available, beamtalk_class_metadata:read_meta(Crash)),
                ?_assertEqual(
                    not_available, beamtalk_class_metadata:read_meta(bt3764_no_such_module)
                ),
                ?_assertEqual(
                    {ok, #{class => 'MetaOk'}}, beamtalk_class_metadata:read_meta_detailed(Ok)
                ),
                ?_assertEqual(
                    {invalid, {not_a_map, not_a_map}},
                    beamtalk_class_metadata:read_meta_detailed(NotMap)
                ),
                ?_assertEqual(
                    {invalid, {crashed, error, boom}},
                    beamtalk_class_metadata:read_meta_detailed(Crash)
                ),
                ?_assertEqual(
                    none, beamtalk_class_metadata:read_meta_detailed(bt3764_no_such_module)
                ),
                ?_assertEqual(none, beamtalk_class_metadata:read_meta_detailed("not an atom"))
            ]
        end}.

%%====================================================================
%% read_meta_autoload/1 (BT-3792) — reads a not-yet-loaded class module.
%%====================================================================

read_meta_autoload_loads_unloaded_module_test() ->
    Mod = bt3792_autoload_mod,
    Dir = "bt3792_autoload_ebin",
    ok = filelib:ensure_dir(filename:join(Dir, "x")),
    Forms = [
        {attribute, 1, module, Mod},
        {attribute, 2, export, [{'__beamtalk_meta', 0}]},
        {function, 3, '__beamtalk_meta', 0, [
            {clause, 3, [], [], [
                {map, 3, [{map_field_assoc, 3, {atom, 3, class}, {atom, 3, 'Auto'}}]}
            ]}
        ]}
    ],
    Mod = beamtalk_test_module:write_beam(Dir, Forms),
    BeamFile = filename:join(Dir, atom_to_list(Mod) ++ ".beam"),
    true = code:add_patha(Dir),
    try
        beamtalk_test_module:unload(Mod),
        ?assertNot(erlang:module_loaded(Mod)),
        %% The guarded reads cannot see a module nobody has loaded yet ...
        ?assertEqual(none, beamtalk_class_metadata:read_meta_detailed(Mod)),
        ?assertEqual(not_available, beamtalk_class_metadata:read_meta(Mod)),
        %% ... the auto-loading read does.
        ?assertEqual({ok, #{class => 'Auto'}}, beamtalk_class_metadata:read_meta_autoload(Mod))
    after
        code:del_path(Dir),
        beamtalk_test_module:unload(Mod),
        file:delete(BeamFile),
        file:del_dir(Dir)
    end.

read_meta_autoload_unavailable_test() ->
    ?assertEqual(none, beamtalk_class_metadata:read_meta_autoload(bt3792_no_such_module)),
    ?assertEqual(none, beamtalk_class_metadata:read_meta_autoload("not an atom")).

%%====================================================================
%% BT-4831: class load must not scan the whole funs table
%%====================================================================

%% `publish/3` drops a class's stale funs with a `{Class, '_'}` match; on a `set` that is a
%% full-table scan, on an `ordered_set` the bound class prefix limits the walk
%% to that class's key range. The table type is the invariant that keeps class
%% load proportional to the class, so pin it.
funs_table_is_ordered_set_test() ->
    beamtalk_class_metadata:new(),
    ?assertEqual(ordered_set, ets:info(?FUN_TABLE, type)).

%% Funs that a definition does not name go; every other class's funs (including a class
%% whose name merely shares a prefix) are untouched.
insert_drops_only_the_funs_of_that_class_test() ->
    with_clean_tables(fun() ->
        Info = #{block => fun() -> ok end, arity => 0},
        ok = beamtalk_class_metadata:put_class_method_fun('Bt4831', old, Info),
        ok = beamtalk_class_metadata:put_class_method_fun('Bt4831Sub', keep, Info),
        ok = beamtalk_class_metadata:put_class_method_fun('Bt4831', old2, Info),
        ok = beamtalk_class_metadata:put_class_method_fun('Other', keep, Info),
        ok = beamtalk_test_class_row:insert('Bt4831', mod, [], 'Object', false),
        ok = beamtalk_class_metadata:put_class_method_fun('Bt4831', fresh, Info),
        Keys = lists:sort([K || {K, _} <- ets:tab2list(?FUN_TABLE)]),
        ?assertEqual(
            [{'Bt4831', fresh}, {'Bt4831Sub', keep}, {'Other', keep}],
            Keys
        )
    end).

%%====================================================================
%% BT-5908: publish/3 writes a class's whole row in one insert
%%====================================================================

%% Facts for a class whose every published field depends on `Tag`, so two tags
%% give two rows that differ in every field.
publish_facts(Tag) ->
    Sel = fun(Base) -> list_to_atom(Base ++ "_" ++ integer_to_list(Tag)) end,
    #{
        module => Sel("mod"),
        selectors => [Sel("cm")],
        superclass => Sel("super"),
        is_abstract => Tag rem 2 =:= 0,
        instance_methods => [Sel("im")],
        instance_variables => [Sel("iv")],
        method_return_types => #{Sel("im") => Sel("ret")},
        class_method_return_types => #{Sel("cm") => Sel("cret")},
        is_sealed => Tag rem 2 =:= 0,
        is_typed => Tag rem 2 =:= 1,
        is_internal => Tag rem 2 =:= 0,
        shape_version => Tag,
        direct_constructors => [new],
        defines_user_class_new1 => Tag rem 2 =:= 0,
        defines_user_class_new0 => Tag rem 2 =:= 1,
        process_bound_selectors => [Sel("pb")],
        constant_class_methods => #{Sel("cm") => Tag},
        caller_safe_primitives => #{Sel("cm") => Sel("prim")},
        slot_getters => [Sel("sg")],
        doc => list_to_binary("doc " ++ integer_to_list(Tag)),
        field_defaults => #{Sel("iv") => Tag},
        is_constructible => Tag rem 2 =:= 0,
        backing_module => list_to_atom("backing_" ++ integer_to_list(Tag)),
        method_records => #{
            instance => #{
                Sel("im") => #{
                    info => #{arity => Tag}, source => <<"s">>, signature => nil, doc => nil
                }
            },
            class => #{}
        },
        runtime_funs => #{}
    }.

publish_create_writes_every_field_test() ->
    with_clean_tables(fun() ->
        ok = beamtalk_class_metadata:publish('Bt5908', create, publish_facts(1)),
        ?assertEqual({ok, mod_1, [cm_1]}, beamtalk_class_metadata:lookup_methods('Bt5908')),
        ?assertEqual({ok, super_1}, beamtalk_class_metadata:lookup_superclass('Bt5908')),
        ?assertEqual({ok, false}, beamtalk_class_metadata:lookup_is_abstract('Bt5908')),
        ?assertEqual({ok, [im_1]}, beamtalk_class_metadata:lookup_instance_methods('Bt5908')),
        ?assertEqual({ok, [iv_1]}, beamtalk_class_metadata:lookup_instance_variables('Bt5908')),
        ?assertEqual({ok, 1}, beamtalk_class_metadata:lookup_flag('Bt5908', shape_version)),
        ?assertEqual({ok, <<"doc 1">>}, beamtalk_class_metadata:lookup_class_doc('Bt5908')),
        ?assertEqual(
            {ok, [pb_1]}, beamtalk_class_metadata:lookup_process_bound_selectors('Bt5908')
        ),
        ?assertEqual(#{cm_1 => 1}, beamtalk_class_metadata:lookup_constant_class_methods('Bt5908')),
        ?assertEqual([new], beamtalk_class_metadata:lookup_direct_constructors('Bt5908')),
        ?assertEqual(#{iv_1 => 1}, beamtalk_class_metadata:lookup_field_defaults('Bt5908')),
        ?assertMatch(
            {ok, #{source := <<"s">>}},
            beamtalk_class_metadata:lookup_method_record('Bt5908', instance, im_1)
        ),
        ?assertEqual(['Bt5908'], beamtalk_class_metadata:match_subclasses(super_1))
    end).

publish_reload_replaces_every_field_test() ->
    with_clean_tables(fun() ->
        ok = beamtalk_class_metadata:publish('Bt5908', create, publish_facts(1)),
        ok = beamtalk_class_metadata:publish('Bt5908', reload, publish_facts(2)),
        ?assertEqual({ok, mod_2, [cm_2]}, beamtalk_class_metadata:lookup_methods('Bt5908')),
        ?assertEqual({ok, [im_2]}, beamtalk_class_metadata:lookup_instance_methods('Bt5908')),
        ?assertEqual({ok, <<"doc 2">>}, beamtalk_class_metadata:lookup_class_doc('Bt5908')),
        %% The re-parent moved the reverse edge, and the stale record is gone.
        ?assertEqual([], beamtalk_class_metadata:match_subclasses(super_1)),
        ?assertEqual(['Bt5908'], beamtalk_class_metadata:match_subclasses(super_2)),
        ?assertEqual(
            not_found, beamtalk_class_metadata:lookup_method_record('Bt5908', instance, im_1)
        )
    end).

publish_gate_follows_the_runtime_funs_test() ->
    with_clean_tables(fun() ->
        Info = #{block => fun() -> ok end, arity => 0},
        With = (publish_facts(1))#{selectors := [cm_1, built], runtime_funs => #{built => Info}},
        ok = beamtalk_class_metadata:publish('Bt5908', create, With),
        ?assertEqual(true, beamtalk_class_metadata:has_runtime_class_methods('Bt5908')),
        ?assertMatch({ok, _}, beamtalk_class_metadata:lookup_class_method_fun('Bt5908', built)),
        %% A reload without funs closes the gate and purges them.
        ok = beamtalk_class_metadata:publish('Bt5908', reload, publish_facts(2)),
        ?assertEqual(false, beamtalk_class_metadata:has_runtime_class_methods('Bt5908')),
        ?assertEqual(error, beamtalk_class_metadata:lookup_class_method_fun('Bt5908', built))
    end).

%% One process republishes a class in a loop, flipping between two rows that
%% differ in every field, while others read the raw row. A reader must only ever
%% see one of the two whole rows, never a mix, and never a row with unset
%% reflection fields (BT-5908).
publish_reload_is_atomic_for_concurrent_readers_test_() ->
    {timeout, 60, fun() ->
        with_clean_tables(fun() ->
            Name = 'Bt5908Atomic',
            Parent = self(),
            %% The two
            %% whole rows are snapshotted from it.
            Writer = spawn_link(fun() ->
                Snapshot = fun(Tag) ->
                    Mode =
                        case Tag of
                            1 -> create;
                            _ -> reload
                        end,
                    ok = beamtalk_class_metadata:publish(Name, Mode, publish_facts(Tag)),
                    %% White-box on purpose: snapshots the whole stored row to compare with what readers see (torn-read test).
                    [Row] = ets:lookup(?TABLE, Name),
                    Row
                end,
                RowA = Snapshot(1),
                RowB = Snapshot(2),
                Parent ! {rows, RowA, RowB},
                writer_loop(Name, 1)
            end),
            ?awaitMessage({rows, RowA, RowB}),
            ?assertNotEqual(RowA, RowB),
            Readers = [
                spawn_monitor(fun() -> reader_loop(Name, [RowA, RowB], 20000) end)
             || _ <- lists:seq(1, 4)
            ],
            lists:foreach(
                fun({Pid, Ref}) -> ?awaitMessage({'DOWN', Ref, process, Pid, normal}) end,
                Readers
            ),
            unlink(Writer),
            exit(Writer, kill)
        end)
    end}.

%% The explicit `isConstructible:` value is a field of the one whole-row insert
%% (BT-6240), not a second update after it. The writer flips between a row naming
%% `mod_1` with the flag `false` and one naming `mod_2` with `true`; a reader that
%% takes the row whole (one `ets:lookup`) must find each module with its own flag,
%% never a new row with the previous flag or an unset one.
publish_row_never_lacks_its_is_constructible_flag_test() ->
    with_clean_tables(fun() ->
        Name = 'Bt6240Flag',
        ok = beamtalk_class_metadata:publish(Name, create, publish_facts(2)),
        ?assertMatch({ok, #{is_constructible := true}}, beamtalk_class_metadata:snapshot(Name)),
        Writer = spawn_link(fun() -> writer_loop(Name, 1) end),
        Readers = [
            spawn_monitor(fun() -> flag_reader_loop(Name, 2000) end)
         || _ <- lists:seq(1, 4)
        ],
        lists:foreach(
            fun({Pid, Ref}) ->
                receive
                    {'DOWN', Ref, process, Pid, Reason} -> ?assertEqual(normal, Reason)
                end
            end,
            Readers
        ),
        unlink(Writer),
        exit(Writer, kill)
    end).

flag_reader_loop(_Name, 0) ->
    ok;
flag_reader_loop(Name, N) ->
    {ok, Row} = beamtalk_class_metadata:snapshot(Name),
    case Row of
        #{module := mod_1, is_constructible := false} -> flag_reader_loop(Name, N - 1);
        #{module := mod_2, is_constructible := true} -> flag_reader_loop(Name, N - 1);
        _ -> exit({row_without_its_flag, Row})
    end.

writer_loop(Name, Tag) ->
    ok = beamtalk_class_metadata:publish(Name, reload, publish_facts(Tag)),
    writer_loop(Name, 3 - Tag).

reader_loop(_Name, _Allowed, 0) ->
    ok;
reader_loop(Name, Allowed, N) ->
    %% White-box on purpose: reads the raw row to check a concurrent publish is never observed half-written.
    [Row] = ets:lookup(?TABLE, Name),
    case lists:member(Row, Allowed) of
        true -> reader_loop(Name, Allowed, N - 1);
        false -> exit({torn_row, Row})
    end.

%%====================================================================
%% The flag `is_published/1` reads first (`beamtalk_class_exists_flag`, BT-7069)
%%====================================================================

published_flag_follows_the_row_test() ->
    Name = beamtalk_test_unique:atom("BT7069Flag"),
    ?assertNot(beamtalk_class_metadata:is_published(Name)),
    lists:foreach(
        fun(_) ->
            ok = beamtalk_class_metadata:publish(Name, create, publish_facts(1)),
            ?assert(beamtalk_class_exists_flag:is_set(Name)),
            ?assert(beamtalk_class_metadata:is_published(Name)),
            true = beamtalk_class_metadata:delete(Name),
            ?assertNot(beamtalk_class_exists_flag:is_set(Name)),
            ?assertNot(beamtalk_class_metadata:is_published(Name))
        end,
        [first, defined_again]
    ).

%% What a writer killed between the row and its flag leaves: the class exists.
row_without_its_flag_is_published_test() ->
    Name = beamtalk_test_unique:atom("BT7069Row"),
    ok = beamtalk_class_metadata:publish(Name, create, publish_facts(1)),
    ok = beamtalk_class_exists_flag:clear(Name),
    ?assert(beamtalk_class_metadata:is_published(Name)),
    ok = beamtalk_class_metadata:sync_exists_flags(),
    ?assert(beamtalk_class_exists_flag:is_set(Name)),
    true = beamtalk_class_metadata:delete(Name).

%% The order of the two writes: a set flag implies a row at each point.
flag_is_set_after_the_row_and_cleared_before_it_test() ->
    Name = beamtalk_test_unique:atom("BT7069Order"),
    Self = self(),
    Seen = fun(Write, N) -> N =:= Name andalso (Self ! {Write, has_row(Name)}) end,
    ok = meck:new(beamtalk_class_exists_flag, [passthrough]),
    ok = meck:expect(beamtalk_class_exists_flag, set, fun(N) ->
        Seen(set, N),
        meck:passthrough([N])
    end),
    ok = meck:expect(beamtalk_class_exists_flag, clear, fun(N) ->
        ok = meck:passthrough([N]),
        Seen(cleared, N),
        ok
    end),
    try
        ok = beamtalk_class_metadata:publish(Name, create, publish_facts(1)),
        ?awaitMessage({set, true}),
        true = beamtalk_class_metadata:delete(Name),
        ?awaitMessage({cleared, true}),
        ?assertNot(beamtalk_class_metadata:is_published(Name))
    after
        meck:unload(beamtalk_class_exists_flag)
    end.

has_row(Name) -> beamtalk_class_metadata:lookup_module(Name) =/= not_found.

%% A table that is created again has no rows, so no flag of the earlier one may stay.
new_table_keeps_no_flag_test() ->
    Name = beamtalk_test_unique:atom("BT7069Gone"),
    with_no_main_table(fun() ->
        ok = beamtalk_class_exists_flag:set(Name),
        ok = beamtalk_class_metadata:new(),
        ?assertNot(beamtalk_class_exists_flag:is_set(Name))
    end).

%%====================================================================
%% BT-6998: publish/3 notes the classes that do not inherit `Object`
%%====================================================================

%% The names are new per test: a flag is never cleared.
publish_notes_a_class_that_leaves_object_test() ->
    with_clean_tables(fun() ->
        [Top, Mid, Low, Other, New] = [
            beamtalk_test_unique:atom("BT6998")
         || _ <- lists:seq(1, 5)
        ],
        Outside = fun beamtalk_class_outside_object:is_set/1,
        [ok = publish_under(C, S) || {C, S} <- [{'ProtoObject', none}, {'Object', 'ProtoObject'}]],
        ok = publish_under(Top, 'Object'),
        ok = publish_under(Mid, Top),
        ok = publish_under(Low, Mid),
        ok = publish_under(Other, 'Object'),
        Names = [Top, Mid, Low, Other, 'Object'],
        ?assertEqual([], lists:filter(Outside, Names)),
        ok = publish_under(Mid, 'ProtoObject'),
        ?assertEqual([Mid, Low], lists:filter(Outside, Names)),
        %% `ProtoObject` published again: what is below `Object` stays inside.
        ok = publish_under('ProtoObject', none),
        ?assertEqual([Mid, Low], lists:filter(Outside, Names)),
        %% A rename publishes the row under the new name.
        ok = beamtalk_class_metadata:publish(
            New, create, (publish_facts(1))#{
                superclass => Mid, backing_module => none
            }
        ),
        ?assert(Outside(New)),
        %% Back under `Object`: the flag stays, and the call site asks the object.
        ok = publish_under(Mid, 'Object'),
        ?assert(Outside(Mid))
    end).

%% A class published before its superclass is noted when the superclass arrives.
publish_notes_a_class_below_a_late_superclass_test() ->
    with_clean_tables(fun() ->
        Early = beamtalk_test_unique:atom("BT6998Early"),
        Late = beamtalk_test_unique:atom("BT6998Late"),
        ok = publish_under('ProtoObject', none),
        ok = publish_under(Early, Late),
        ?assertNot(beamtalk_class_outside_object:is_set(Early)),
        ok = publish_under(Late, 'ProtoObject'),
        ?assert(beamtalk_class_outside_object:is_set(Early))
    end).

publish_under(Name, Superclass) ->
    beamtalk_class_metadata:publish(Name, reload, (publish_facts(1))#{
        superclass => Superclass, backing_module => none
    }).

%%====================================================================
%% BT-7097: the superclasses compiled `match:` arms rely on (`beamtalk_superclass_chain`)
%%====================================================================

chain_follows_the_superclasses_test() ->
    with_clean_tables(fun() ->
        ok = publish_bases(),
        ok = publish_under('Bt7097Mid', 'Object'),
        ok = publish_under('Bt7097Low', 'Bt7097Mid'),
        ?assertEqual('Object<ProtoObject', chain('Bt7097Mid')),
        ?assertEqual('Bt7097Mid<Object<ProtoObject', chain('Bt7097Low')),
        %% The same superclass again changes nothing.
        ok = publish_under('Bt7097Mid', 'Object'),
        ?assertEqual('Bt7097Mid<Object<ProtoObject', chain('Bt7097Low')),
        %% Another superclass changes the class and what is below it.
        ok = publish_under('Bt7097Other', 'Object'),
        ok = publish_under('Bt7097Mid', 'Bt7097Other'),
        ?assertEqual('Bt7097Other<Object<ProtoObject', chain('Bt7097Mid')),
        ?assertEqual('Bt7097Mid<Bt7097Other<Object<ProtoObject', chain('Bt7097Low')),
        ?assertEqual('Object<ProtoObject', chain('Bt7097Other'))
    end).

chain_is_unknown_while_a_superclass_is_missing_test() ->
    with_clean_tables(fun() ->
        ok = publish_bases(),
        Names = ['Bt7097Top', 'Bt7097Mid', 'Bt7097Low'],
        ok = publish_under('Bt7097Low', 'Bt7097Mid'),
        ok = publish_under('Bt7097Mid', 'Bt7097Top'),
        ?assertEqual([undefined, undefined, undefined], [chain(N) || N <- Names]),
        %% The last of them arrives.
        ok = publish_under('Bt7097Top', 'Object'),
        ?assertEqual('Bt7097Mid<Bt7097Top<Object<ProtoObject', chain('Bt7097Low')),
        %% And goes again.
        true = beamtalk_class_metadata:delete('Bt7097Top'),
        ?assertEqual([undefined, undefined, undefined], [chain(N) || N <- Names]),
        ?assertEqual('ProtoObject', chain('Object'))
    end).

chain_follows_a_renamed_superclass_test() ->
    with_clean_tables(fun() ->
        ok = publish_bases(),
        ok = publish_under('Bt7097Old', 'Object'),
        ok = publish_under('Bt7097Mid', 'Bt7097Old'),
        ok = publish_under('Bt7097Low', 'Bt7097Mid'),
        ok = publish_under('Bt7097New', 'Object'),
        ok = beamtalk_class_metadata:reparent('Bt7097Mid', 'Bt7097Old', 'Bt7097New'),
        true = beamtalk_class_metadata:delete('Bt7097Old'),
        ?assertEqual('Bt7097Mid<Bt7097New<Object<ProtoObject', chain('Bt7097Low')),
        %% A row that names another superclass is left as it is, and so is its chain.
        unchanged = beamtalk_class_metadata:reparent('Bt7097Mid', 'Bt7097Old', 'Object'),
        ?assertEqual('Bt7097New<Object<ProtoObject', chain('Bt7097Mid'))
    end).

%% A chain that can be read is the chain of the rows, also while a class is written.
chain_is_cleared_before_the_row_and_set_after_it_test() ->
    Self = self(),
    ok = meck:new(beamtalk_superclass_chain, [passthrough]),
    try
        with_clean_tables(fun() ->
            ok = publish_bases(),
            ok = publish_under('Bt7097Mid', 'Object'),
            ok = publish_under('Bt7097Low', 'Bt7097Mid'),
            Super = fun() -> beamtalk_class_metadata:lookup_superclass('Bt7097Mid') end,
            Cleared = fun(Args) ->
                ok = meck:passthrough(Args),
                Self ! {cleared, hd(Args), Super(), chain('Bt7097Low')},
                ok
            end,
            ok = meck:expect(beamtalk_superclass_chain, note_publish, fun(N, S) ->
                Cleared([N, S])
            end),
            ok = meck:expect(beamtalk_superclass_chain, clear, fun(N) -> Cleared([N]) end),
            ok = meck:expect(beamtalk_superclass_chain, set, fun(N) ->
                Self ! {set, N, Super()},
                meck:passthrough([N])
            end),
            ok = publish_under('Bt7097Mid', 'ProtoObject'),
            ?awaitMessage({cleared, 'Bt7097Mid', {ok, 'Object'}, undefined}),
            ?awaitMessage({set, 'Bt7097Mid', {ok, 'ProtoObject'}}),
            true = beamtalk_class_metadata:delete('Bt7097Mid'),
            ?awaitMessage({cleared, 'Bt7097Mid', {ok, 'ProtoObject'}, undefined})
        end)
    after
        meck:unload(beamtalk_superclass_chain)
    end.

%% A registrar that was killed between the row and the chain: the next one sets it, and drops
%% one that has no row.
chains_are_made_to_agree_with_the_rows_test() ->
    with_clean_tables(fun() ->
        ok = publish_bases(),
        ok = publish_under('Bt7097Mid', 'Object'),
        ok = beamtalk_superclass_chain:clear('Bt7097Mid'),
        ok = persistent_term:put(beamtalk_superclass_chain:key('Bt7097Gone'), 'Object<ProtoObject'),
        ok = beamtalk_class_metadata:sync_exists_flags(),
        ?assertEqual('Object<ProtoObject', chain('Bt7097Mid')),
        ?assertEqual(undefined, chain('Bt7097Gone'))
    end).

%% A registrar that was killed between the row and its subclass edge: without the edge, a later
%% change of the superclass would leave the chain of the class as it was.
a_missing_subclass_edge_is_restored_before_the_chains_test() ->
    with_clean_tables(fun() ->
        ok = publish_bases(),
        ok = publish_under('Bt7097Mid', 'Object'),
        ok = publish_under('Bt7097Low', 'Bt7097Mid'),
        %% White-box: no call leaves a row without its edge, only a kill does.
        ets:delete_all_objects(?SUBCLASS_INDEX),
        ok = beamtalk_class_metadata:sync_exists_flags(),
        ?assertEqual(['Bt7097Low'], beamtalk_class_metadata:match_subclasses('Bt7097Mid')),
        ok = publish_under('Bt7097Mid', 'ProtoObject'),
        ?assertEqual('Bt7097Mid<ProtoObject', chain('Bt7097Low'))
    end).

publish_bases() ->
    ok = publish_under('ProtoObject', none),
    publish_under('Object', 'ProtoObject').

chain(Name) -> beamtalk_superclass_chain:of_class(Name).
