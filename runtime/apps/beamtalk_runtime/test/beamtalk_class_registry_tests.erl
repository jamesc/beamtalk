%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%% **DDD Context:** Object System Context

-module(beamtalk_class_registry_tests).

-moduledoc """
EUnit tests for beamtalk_class_registry.

Tests class lookup, hierarchy queries, process group management,
and class object identity functions.
""".
-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%%% ============================================================================
%%% registry_name tests
%%% ============================================================================

registry_name_test() ->
    ?assertEqual(
        beamtalk_class_Counter,
        beamtalk_class_registry:registry_name('Counter')
    ).

%% `registered_class_name/1` reads back what `registry_name/1` builds.
registered_class_name_test() ->
    Name = beamtalk_test_unique:atom("BT6781Registered"),
    Registered = beamtalk_class_registry:registry_name(Name),
    ?assertEqual(unknown, beamtalk_class_registry:registered_class_name(self())),
    true = erlang:register(Registered, self()),
    try
        ?assertEqual(Name, beamtalk_class_registry:registered_class_name(self()))
    after
        erlang:unregister(Registered)
    end.

registry_name_object_test() ->
    ?assertEqual(
        beamtalk_class_Object,
        beamtalk_class_registry:registry_name('Object')
    ).

%% BT-4754: the memoised name is the same atom the unmemoised computation
%% produced, on first call and on repeat calls, for several names (including
%% metaclass-style and non-identifier names).
registry_name_memo_matches_unmemoised_test() ->
    Names = ['Counter', 'Object', 'Point class', 'BT4754Memo', 'Foo Bar'],
    lists:foreach(
        fun(Name) ->
            Expected = binary_to_atom(
                <<"beamtalk_class_", (atom_to_binary(Name, utf8))/binary>>, utf8
            ),
            ?assertEqual(Expected, beamtalk_class_registry:registry_name(Name)),
            ?assertEqual(Expected, beamtalk_class_registry:registry_name(Name)),
            ?assertEqual(
                Expected,
                persistent_term:get({beamtalk_class_registry, registry_name, Name})
            )
        end,
        Names
    ).

%% BT-4301: codegen bakes a class's registered name and metaclass tag into the
%% guarded direct call of a static class send (`util::class_registered_name` /
%% `util::metaclass_tag` in beamtalk-codegen). The shared fixture is the single
%% source both sides are pinned to; the Rust side asserts the identical cases
%% in `util::tests::class_registered_name_matches_shared_fixture`.
class_registered_name_matches_shared_fixture_test() ->
    Cases = beamtalk_test_corpus:load_json_fixture([
        "runtime",
        "apps",
        "beamtalk_runtime",
        "test",
        "fixtures",
        "class_registered_name_conformance.json"
    ]),
    ?assert(length(Cases) > 0),
    lists:foreach(
        fun(#{<<"class">> := Class, <<"registered">> := Registered, <<"tag">> := Tag}) ->
            Name = binary_to_atom(Class, utf8),
            ?assertEqual(
                binary_to_atom(Registered, utf8), beamtalk_class_registry:registry_name(Name)
            ),
            ?assertEqual(
                binary_to_atom(Tag, utf8), beamtalk_class_registry:class_object_tag(Name)
            )
        end,
        Cases
    ).

%%% ============================================================================
%%% class_object_tag tests
%%% ============================================================================

class_object_tag_test() ->
    ?assertEqual('Point class', beamtalk_class_registry:class_object_tag('Point')).

class_object_tag_object_test() ->
    ?assertEqual('Object class', beamtalk_class_registry:class_object_tag('Object')).

%%% ============================================================================
%%% class_side_key_parse tests (the one reader of the opaque `'Foo class'` key)
%%% ============================================================================

class_side_key_parse_atom_test() ->
    ?assertEqual(
        {'Integer', true}, beamtalk_class_registry:class_side_key_parse('Integer class')
    ),
    ?assertEqual({'Object', true}, beamtalk_class_registry:class_side_key_parse('Object class')),
    ?assertEqual({'Integer', false}, beamtalk_class_registry:class_side_key_parse('Integer')),
    ?assertEqual({ab, false}, beamtalk_class_registry:class_side_key_parse(ab)).

class_side_key_parse_binary_test() ->
    ?assertEqual(
        {'Integer', true}, beamtalk_class_registry:class_side_key_parse(<<"Integer class">>)
    ),
    ?assertEqual(
        {'Integer', false}, beamtalk_class_registry:class_side_key_parse(<<"Integer">>)
    ),
    %% An unknown name is `error`: a binary never mints an atom.
    ?assertEqual(
        error,
        beamtalk_class_registry:class_side_key_parse(<<"Bt5939NeverInterned class">>)
    ).

%% BT-4265: pin the boundaries (the suffix alone, one byte short, the suffix
%% mid-name).
class_side_key_parse_boundaries_test() ->
    ?assertEqual({' class', false}, beamtalk_class_registry:class_side_key_parse(' class')),
    ?assertEqual({class, false}, beamtalk_class_registry:class_side_key_parse(class)),
    ?assertEqual(
        {'Foo classy', false}, beamtalk_class_registry:class_side_key_parse('Foo classy')
    ),
    ?assertEqual({'Metaclass', false}, beamtalk_class_registry:class_side_key_parse('Metaclass')).

%%% ============================================================================
%%% class object predicate tests (formerly `is_class_object/1`)
%%% ============================================================================

class_object_predicate_true_test() ->
    Obj = {?BT_CLASS_OBJECT_TAG, 'Counter', self()},
    ?assertEqual(true, beamtalk_class_object:is_class(Obj)).

class_object_predicate_false_instance_test() ->
    Obj = {beamtalk_object, 'Counter', counter, self()},
    ?assertEqual(false, beamtalk_class_object:is_class(Obj)).

class_object_predicate_non_tuple_test() ->
    ?assertEqual(false, beamtalk_class_object:is_class(42)).

class_object_predicate_wrong_tuple_test() ->
    ?assertEqual(false, beamtalk_class_object:is_class({wrong, tuple})).

%%% ============================================================================
%%% ensure_pg_started tests
%%% ============================================================================

ensure_pg_started_test() ->
    ?assertEqual(ok, beamtalk_class_registry:ensure_pg_started()),
    %% Calling again should also succeed (idempotent)
    ?assertEqual(ok, beamtalk_class_registry:ensure_pg_started()).

%%% ============================================================================
%%% beamtalk_class_metadata:new/0 tests
%%% ============================================================================

class_metadata_new_test_() ->
    {setup, fun beamtalk_test_class_row:save_metadata_rows/0,
        fun beamtalk_test_class_row:restore_metadata_rows/1, fun() ->
            ?assertEqual(ok, beamtalk_class_metadata:new()),
            ?assertNotEqual(undefined, ets:info(beamtalk_class_metadata)),
            %% Idempotent
            ?assertEqual(ok, beamtalk_class_metadata:new())
        end}.

%%% ============================================================================
%%% class_name_for_module / module_to_class_map (BT-4892: memoised, O(1))
%%% ============================================================================

module_to_class_lookup_test_() ->
    {setup,
        fun() ->
            beamtalk_class_metadata:new(),
            Saved = beamtalk_test_class_row:snapshot_tables(),
            ets:delete_all_objects(beamtalk_class_metadata),
            Saved
        end,
        fun(Saved) ->
            %% The test inserts write subclass edges too; restore the index.
            beamtalk_test_class_row:restore_tables(Saved)
        end,
        [
            {"known and unknown modules", fun() ->
                beamtalk_test_class_row:insert('BT4892A', bt4892_mod_a, [], 'Object', false),
                ?assertEqual(
                    {ok, 'BT4892A'}, beamtalk_class_registry:class_name_for_module(bt4892_mod_a)
                ),
                ?assertEqual(not_found, beamtalk_class_registry:class_name_for_module(bt4892_nope)),
                ?assertEqual(not_found, beamtalk_class_registry:class_name_for_module("string"))
            end},
            {"the map is served from the cache until a class write", fun() ->
                beamtalk_test_class_row:insert('BT4892B', bt4892_mod_b, [], 'Object', false),
                Map = beamtalk_class_registry:module_to_class_map(),
                ?assertEqual('BT4892B', maps:get(bt4892_mod_b, Map)),
                Gen = beamtalk_class_derived_cache:generation(),
                %% A raw row wipe bypasses the metadata API, so it does not
                %% flush the cache: the memoised map is still served. Skip the
                %% check if another process (a class from an earlier test
                %% terminating late) flushed the cache in between.
                ets:delete_all_objects(beamtalk_class_metadata),
                Map2 = beamtalk_class_registry:module_to_class_map(),
                %% Checked after the fetch: an unchanged generation means the
                %% fetch hit the entry stored at `Gen`.
                case beamtalk_class_derived_cache:generation() of
                    Gen -> ?assertEqual(Map, Map2);
                    _ -> ok
                end
            end},
            {"insert, module change and delete are seen on the next call", fun() ->
                beamtalk_class_derived_cache:invalidate(),
                beamtalk_test_class_row:insert('BT4892C', bt4892_mod_c1, [], 'Object', false),
                ?assertEqual(
                    {ok, 'BT4892C'}, beamtalk_class_registry:class_name_for_module(bt4892_mod_c1)
                ),
                %% A reload moving the class to another module.
                beamtalk_test_class_row:merge_identity(
                    'BT4892C', bt4892_mod_c2, [], 'Object', false
                ),
                ?assertEqual(
                    not_found, beamtalk_class_registry:class_name_for_module(bt4892_mod_c1)
                ),
                ?assertEqual(
                    {ok, 'BT4892C'}, beamtalk_class_registry:class_name_for_module(bt4892_mod_c2)
                ),
                beamtalk_test_class_row:delete('BT4892C'),
                ?assertEqual(
                    not_found, beamtalk_class_registry:class_name_for_module(bt4892_mod_c2)
                )
            end}
        ]}.

%%% ============================================================================
%%% inherits_from tests
%%% ============================================================================

inherits_from_test_() ->
    {setup,
        fun() ->
            beamtalk_class_metadata:new(),
            Saved = beamtalk_test_class_row:snapshot_tables(),
            ets:delete_all_objects(beamtalk_class_metadata),
            beamtalk_test_class_row:insert('Object', undefined, undefined, none, undefined),
            beamtalk_test_class_row:insert('Actor', undefined, undefined, 'Object', undefined),
            beamtalk_test_class_row:insert('Counter', undefined, undefined, 'Actor', undefined),
            Saved
        end,
        fun(Saved) ->
            beamtalk_test_class_row:restore_tables(Saved)
        end,
        [
            {"same class", fun() ->
                ?assertEqual(true, beamtalk_class_registry:inherits_from('Counter', 'Counter'))
            end},
            {"direct parent", fun() ->
                ?assertEqual(true, beamtalk_class_registry:inherits_from('Counter', 'Actor'))
            end},
            {"grandparent", fun() ->
                ?assertEqual(true, beamtalk_class_registry:inherits_from('Counter', 'Object'))
            end},
            {"not related", fun() ->
                ?assertEqual(false, beamtalk_class_registry:inherits_from('Object', 'Counter'))
            end},
            {"none ancestor", fun() ->
                ?assertEqual(false, beamtalk_class_registry:inherits_from(none, 'Object'))
            end},
            {"unknown class", fun() ->
                ?assertEqual(false, beamtalk_class_registry:inherits_from('Unknown', 'Object'))
            end}
        ]}.

%%% ============================================================================
%%% direct_subclasses tests
%%% ============================================================================

direct_subclasses_test_() ->
    {setup,
        fun() ->
            beamtalk_class_metadata:new(),
            Saved = beamtalk_test_class_row:snapshot_tables(),
            %% direct_subclasses/1 reads beamtalk_class_subclass_index,
            %% a table separate from beamtalk_class_metadata. Wiping only the main
            %% table (as before) leaves this test's real, currently-loaded classes
            %% still indexed, so 'Object'/'Actor' would resolve to their genuine
            %% subclasses instead of this fixture's synthetic ones — must be
            %% cleared/restored in lockstep with the main table.
            ets:delete_all_objects(beamtalk_class_metadata),
            ets:delete_all_objects(beamtalk_class_subclass_index),
            beamtalk_test_class_row:insert('Object', undefined, undefined, none, undefined),
            beamtalk_test_class_row:insert('Actor', undefined, undefined, 'Object', undefined),
            beamtalk_test_class_row:insert('Counter', undefined, undefined, 'Actor', undefined),
            beamtalk_test_class_row:insert('Timer', undefined, undefined, 'Actor', undefined),
            Saved
        end,
        fun(Saved) ->
            beamtalk_test_class_row:restore_tables(Saved)
        end,
        [
            {"direct children of Actor", fun() ->
                Result = beamtalk_class_registry:direct_subclasses('Actor'),
                ?assertEqual(['Counter', 'Timer'], Result)
            end},
            {"direct children of Object", fun() ->
                ?assertEqual(['Actor'], beamtalk_class_registry:direct_subclasses('Object'))
            end},
            {"leaf class has no children", fun() ->
                ?assertEqual([], beamtalk_class_registry:direct_subclasses('Counter'))
            end},
            {"unknown class", fun() ->
                ?assertEqual([], beamtalk_class_registry:direct_subclasses('Unknown'))
            end}
        ]}.

%%% ============================================================================
%%% all_subclasses tests
%%% ============================================================================

all_subclasses_test_() ->
    {setup,
        fun() ->
            beamtalk_class_metadata:new(),
            Saved = beamtalk_test_class_row:snapshot_tables(),
            %% See direct_subclasses_test_/0's setup for why the
            %% subclass index must be cleared/restored alongside the main table.
            ets:delete_all_objects(beamtalk_class_metadata),
            ets:delete_all_objects(beamtalk_class_subclass_index),
            beamtalk_test_class_row:insert('Object', undefined, undefined, none, undefined),
            beamtalk_test_class_row:insert('Actor', undefined, undefined, 'Object', undefined),
            beamtalk_test_class_row:insert('Counter', undefined, undefined, 'Actor', undefined),
            beamtalk_test_class_row:insert('Timer', undefined, undefined, 'Actor', undefined),
            Saved
        end,
        fun(Saved) ->
            beamtalk_test_class_row:restore_tables(Saved)
        end,
        [
            {"all subclasses of Object", fun() ->
                Result = beamtalk_class_registry:all_subclasses('Object'),
                ?assertEqual(['Actor', 'Counter', 'Timer'], Result)
            end},
            {"all subclasses of Actor", fun() ->
                Result = beamtalk_class_registry:all_subclasses('Actor'),
                ?assertEqual(['Counter', 'Timer'], Result)
            end},
            {"leaf class has no subclasses", fun() ->
                ?assertEqual([], beamtalk_class_registry:all_subclasses('Counter'))
            end},
            {"a superclass cycle terminates, each class listed once", fun() ->
                beamtalk_test_class_row:insert('CycA', undefined, undefined, 'CycB', undefined),
                beamtalk_test_class_row:insert('CycB', undefined, undefined, 'CycA', undefined),
                ?assertEqual(['CycB'], beamtalk_class_registry:all_subclasses('CycA'))
            end}
        ]}.

%%% ============================================================================
%%% whereis_class tests
%%% ============================================================================

whereis_class_unregistered_test() ->
    ?assertEqual(
        undefined,
        beamtalk_class_registry:whereis_class('NonExistentClass12345')
    ).

whereis_class_registered_test() ->
    RegName = beamtalk_class_registry:registry_name('TestClassBT708'),
    register(RegName, self()),
    ?assertEqual(self(), beamtalk_class_registry:whereis_class('TestClassBT708')),
    unregister(RegName).

%%% ============================================================================
%%% all_classes tests
%%% ============================================================================

all_classes_test() ->
    %% all_classes returns the owners of this node's class rows (BT-5192, BT-6238).
    %% BT-6325: other EUnit tests define and remove classes while this one runs, so
    %% two separate reads can legitimately differ. Bracket the call with two
    %% snapshots of the owners instead: every registered class owner present in
    %% both snapshots (it was there throughout) must be listed. Upper bound: a
    %% class born and removed between the snapshots can legitimately appear, so
    %% here the listing is held to this node's pids; the stress test below
    %% controls every mutator and pins the exact upper bound.
    %% When the snapshots are identical no class came or went during the call and
    %% the check is the old exact equality (`all_classes/0` is exactly the owners
    %% of the rows, on a registry with no half-registered row); the bounds only
    %% apply when they differ.
    _ = assert_all_classes_bracketed(fun(_) -> false end, fun() -> 0 end).

%% BT-6325 stress: classes appear and disappear continuously while the
%% bracketed check runs; it must hold on every iteration. A plain
%% `owners() =:= all_classes()` two-read comparison fails this loop.
all_classes_under_concurrent_churn_test() ->
    begin
        %% BT-6618: held by this process, not by the first churned class process (its
        %% owner), so the rows the churn records outlive their pids as they do on a
        %% running node and the cleanup below has something to prove.
        ok = beamtalk_class_registry:ensure_pid_table(),
        Seen = ets:new(bt6325_churn_pids, [public, set]),
        true = ets:insert(Seen, {churn_events, 0}),
        %% The witness counts the churner's kills (bumped just before each one), so
        %% a class born and removed between two identical snapshots still counts as
        %% churn: its removal falls inside the call.
        Check = fun() ->
            assert_all_classes_bracketed(
                fun(P) -> ets:member(Seen, P) end, fun() ->
                    ets:lookup_element(Seen, churn_events, 2)
                end
            )
        end,
        Churner = spawn_link(fun() -> all_classes_churn_loop(self(), Seen, 0) end),
        try
            {Exact, Bracketed} = all_classes_check_for(Check, 1000),
            ?debugFmt("BT-6325 churn loop: ~p exact, ~p bracketed iterations", [Exact, Bracketed]),
            %% The loop must have taken the bracketed branch (a differing
            %% snapshot) at least once, or it proved nothing about the bounds.
            ?assert(Bracketed >= 1),
            Churner ! {stop, self()},
            Churned =
                receive
                    {churned, N} -> N
                after 5000 -> error(churner_did_not_stop)
                end,
            %% The loop only proves something if classes really came and went.
            ?assert(Churned > 0)
        after
            ets:delete(Seen),
            unlink(Churner),
            exit(Churner, kill),
            all_classes_churn_cleanup()
        end
    end.

%% BT-6618: the churner kills each class process, which is not a deliberate stop, so
%% its `beamtalk_class_pids` row (kept for crash recovery) outlives it. Left there, the
%% row answers `class_name_for_pid/1` for any later process that is given the dead
%% pid's number, and breaks every other test that reads that table. Remove the rows,
%% then fail the test if one is still there.
all_classes_churn_cleanup() ->
    Names = [all_classes_churn_name(I) || I <- lists:seq(0, 7)],
    lists:foreach(
        fun(Name) ->
            beamtalk_test_class_row:delete(Name),
            ok = beamtalk_class_registry:forget_dead_incarnations(Name)
        end,
        Names
    ),
    %% White-box: the leak is a row in the runtime's own pid table.
    Leaked =
        case ets:info(beamtalk_class_pids) of
            undefined -> [];
            _ -> [Row || Name <- Names, Row <- ets:match_object(beamtalk_class_pids, {'_', Name})]
        end,
    ?assertEqual([], Leaked).

%% Run `Check` back to back for `Millis` ms, so it overlaps the churn. Returns
%% how many iterations took the exact branch and how many the bracketed one.
all_classes_check_for(Check, Millis) ->
    Deadline = erlang:monotonic_time(millisecond) + Millis,
    all_classes_check_until(Check, Deadline, {0, 0}).

all_classes_check_until(Check, Deadline, {Exact, Bracketed}) ->
    Counts =
        case Check() of
            exact -> {Exact + 1, Bracketed};
            bracketed -> {Exact, Bracketed + 1}
        end,
    case erlang:monotonic_time(millisecond) < Deadline of
        true -> all_classes_check_until(Check, Deadline, Counts);
        false -> Counts
    end.

%% `Created(Pid)` is true for a pid the test itself knows to have existed during
%% the run (a transient class between the two snapshots). `Witness()` returns a
%% term that changes whenever the test knows a class was created.
%%
%% Returns `exact` when nothing changed across the call (identical snapshots,
%% same witness): `all_classes/0` must then be exactly the owners of the rows.
%% Otherwise `bracketed`: the lower and upper bounds below.
assert_all_classes_bracketed(Created, Witness) ->
    W0 = Witness(),
    Before = all_classes_snapshot(),
    Result = beamtalk_class_registry:all_classes(),
    After = all_classes_snapshot(),
    W1 = Witness(),
    %% Lower bound: registered class owners present in both snapshots.
    Stable = [P || {P, true} <- Before, lists:member({P, true}, After)],
    %% Upper bound: a row owner seen in either snapshot, or a class the test knows
    %% was created meanwhile; and always a pid of this node (BT-5192).
    Seen = lists:usort([P || {P, _} <- Before ++ After]),
    ?assertEqual([], Stable -- Result),
    ?assertEqual([], [P || P <- Result, node(P) =/= node()]),
    ?assertEqual([], [P || P <- Result -- Seen, not Created(P)]),
    case lists:sort(Before) =:= lists:sort(After) andalso W0 =:= W1 of
        true ->
            %% A row whose owner is not (yet) a registered class is rightly not
            %% listed (`loaded_class_entries/0`); on a registry with no such
            %% row this is exactly `owners/0`, as the old test asserted.
            ?assertEqual(lists:sort([P || {P, true} <- After]), lists:sort(Result)),
            exact;
        false ->
            bracketed
    end.

%% Row owners, each flagged with whether it is a fully registered class
%% (`class_name_for_pid/1` names its row; a row seeded or still inside `init/1`
%% is not a loaded class, so `all_classes/0` rightly omits it).
all_classes_snapshot() ->
    [
        {Pid, beamtalk_class_registry:class_name_for_pid(Pid) =:= {ok, Name}}
     || {Name, Pid} <- beamtalk_class_metadata:owners()
    ].

all_classes_churn_name(I) ->
    list_to_atom("BT6325Churn" ++ integer_to_list(I)).

all_classes_churn_loop(Self, Seen, Count) ->
    receive
        {stop, From} -> From ! {churned, Count}
    after 0 ->
        Name = all_classes_churn_name(Count rem 8),
        Pid = spawn(fun() ->
            try
                true = ets:insert(Seen, {self()}),
                ok = beamtalk_test_class_row:insert(Name, undefined, [], 'Object', false),
                ok = beamtalk_class_registry:record_class_pid(self(), Name),
                Self ! {registered, self()}
            catch
                Class:Reason -> Self ! {register_failed, self(), {Class, Reason}}
            end,
            receive
                stop -> ok
            end
        end),
        receive
            {registered, Pid} -> ok;
            {register_failed, Pid, Why} -> error({churn_class_not_registered, Why})
        after 2000 -> error(churn_class_register_timeout)
        end,
        Ref = monitor(process, Pid),
        ets:update_counter(Seen, churn_events, 1),
        exit(Pid, kill),
        receive
            {'DOWN', Ref, process, Pid, _} -> ok
        end,
        beamtalk_test_class_row:delete(Name),
        all_classes_churn_loop(Self, Seen, Count + 1)
    end.

%%% ============================================================================
%%% live_class_entries tests
%%% ============================================================================

live_class_entries_test_() ->
    {setup,
        fun() ->
            beamtalk_class_registry:ensure_pg_started(),
            ClassInfo = #{superclass => none, methods => #{}, class_methods => #{}},
            {ok, Pid} = beamtalk_object_class:start_link('LiveEntriesTestClass1090', ClassInfo),
            Pid
        end,
        fun(Pid) ->
            (try
                gen_server:stop(Pid)
            catch
                _:_ -> ok
            end)
        end,
        [
            {"returns a list", fun() ->
                Result = beamtalk_class_registry:live_class_entries(),
                ?assert(is_list(Result))
            end},
            {"entries are {Name, Module, Pid} tuples", fun() ->
                Result = beamtalk_class_registry:live_class_entries(),
                lists:foreach(
                    fun({Name, Mod, Pid}) ->
                        ?assert(is_atom(Name)),
                        ?assert(is_atom(Mod)),
                        ?assert(is_pid(Pid))
                    end,
                    Result
                )
            end},
            {"includes the started class", fun() ->
                Result = beamtalk_class_registry:live_class_entries(),
                Names = [Name || {Name, _Mod, _Pid} <- Result],
                ?assert(lists:member('LiveEntriesTestClass1090', Names))
            end}
        ]}.

live_class_entries_skips_class_dying_mid_call_test() ->
    beamtalk_class_registry:ensure_pg_started(),
    %% Owns a row but would answer the first call by exiting `shutdown` (not
    %% noproc/timeout); it has no reverse-index row, so the read skips it
    %% without messaging it.
    Name = 'DyingMidCall3820',
    Pid = spawn(fun() ->
        ok = beamtalk_test_class_row:insert(Name, undefined, [], 'Object', false),
        receive
            {'$gen_call', _From, _Req} -> exit(shutdown)
        end
    end),
    ok = beamtalk_test_wait:until(fun() ->
        beamtalk_class_metadata:lookup_owner(Name) =:= {ok, Pid}
    end),
    try
        Pids = [P || {_, _, P} <- beamtalk_class_registry:live_class_entries()],
        ?assertNot(lists:member(Pid, Pids))
    after
        exit(Pid, kill),
        beamtalk_test_class_row:delete(Name)
    end.

%% BT-3820 regression: two class processes whose class-side handlers each run
%% `live_class_entries/0` concurrently must not deadlock. Both handlers are held
%% at a barrier until both are inside their `class_method_call`, so each is
%% occupied serving a call when it asks the registry for the other's name. If
%% `live_class_entries/0` reads names with `gen_server:call(Pid, class_name)`,
%% each handler waits on the other's (busy) mailbox until the 5s call timeout
%% (`{timeout, {gen_server, call, [_, class_name]}}`, swallowed by the registry's
%% `exit:_ -> false` filter) and the peer is silently missing from the result.
live_class_entries_no_cross_class_deadlock_test_() ->
    {timeout, 30, fun() ->
        beamtalk_class_registry:ensure_pg_started(),
        Coord = self(),
        NameA = 'BT3820DeadlockA',
        NameB = 'BT3820DeadlockB',
        Probe = fun(_ClassSelf) ->
            Coord ! {in_handler, self()},
            receive
                {go, Me} when Me =:= self() -> ok
            after 10000 -> exit(barrier_timeout)
            end,
            [Name || {Name, _Mod, _Pid} <- beamtalk_class_registry:live_class_entries()]
        end,
        Info = fun() ->
            #{
                superclass => none,
                module => bt3820_no_module,
                class_methods => #{bt3820Probe => #{block => Probe, arity => 1}}
            }
        end,
        {ok, PidA} = beamtalk_object_class:start_link(NameA, Info()),
        {ok, PidB} = beamtalk_object_class:start_link(NameB, Info()),
        try
            Callers = [
                spawn_link(fun() ->
                    Coord ! {result, P, beamtalk_class_dispatch:class_send(P, bt3820Probe, [])}
                end)
             || P <- [PidA, PidB]
            ],
            %% Wait until both class processes are inside their handlers, then release.
            InHandler = [
                begin
                    ?awaitMessage({in_handler, H}, 10000),
                    H
                end
             || _ <- Callers
            ],
            [H ! {go, H} || H <- InHandler],
            Start = erlang:monotonic_time(millisecond),
            Results = [
                begin
                    ?awaitMessage({result, P, Names}, 15000),
                    {P, Names}
                end
             || P <- [PidA, PidB]
            ],
            Elapsed = erlang:monotonic_time(millisecond) - Start,
            lists:foreach(
                fun({_P, Names}) ->
                    ?assert(lists:member(NameA, Names)),
                    ?assert(lists:member(NameB, Names))
                end,
                Results
            ),
            %% Far below the 5s gen_server:call timeout the deadlock would burn.
            ?assert(Elapsed < 4000)
        after
            [
                try
                    gen_server:stop(P, normal, 5000)
                catch
                    _:_ -> ok
                end
             || P <- [PidA, PidB]
            ]
        end
    end}.

%% BT-3820 review: a class whose process died but whose row is still there (a
%% crash keeps the row for recovery) must be filtered, not crash
%% `live_class_entries/0` / `user_classes/0`.
live_class_entries_skips_dead_owner_test() ->
    Name = 'DeadOwnerRow3820',
    Pid = spawn(fun() ->
        ok = beamtalk_test_class_row:insert(Name, undefined, [], 'Object', false),
        ok = beamtalk_class_registry:record_class_pid(self(), Name),
        receive
            stop -> ok
        end
    end),
    ok = beamtalk_test_wait:until(fun() ->
        beamtalk_class_registry:class_name_for_pid(Pid) =:= {ok, Name}
    end),
    ?assert(lists:member(Pid, beamtalk_class_registry:all_classes())),
    Ref = monitor(process, Pid),
    exit(Pid, kill),
    ?awaitMessage({'DOWN', Ref, process, Pid, _}),
    try
        ?assertNot(lists:member(Pid, beamtalk_class_registry:all_classes())),
        ?assertNot(
            lists:member(Pid, [P || {_, _, P} <- beamtalk_class_registry:live_class_entries()])
        ),
        ?assertNot(
            lists:member(Pid, [
                P
             || {beamtalk_object, _, _, P} <- beamtalk_class_registry:user_classes()
            ])
        )
    after
        beamtalk_class_registry:forget_class_pids(Pid, Name),
        beamtalk_test_class_row:delete(Name)
    end.

%% BT-3820 review: `class_identity/1` (what `live_class_entries/0` and
%% `user_classes/0` filter class pids through) must *skip* -- never crash on, nor
%% message -- a dead pid, a remote pid, and a live pid that
%% has not registered (the window inside `init/1` before the
%% identity writes). A `true = ...` match here would raise `badmatch`, which the
%% callers' `exit:_` filter does not catch.
class_identity_skips_unregistered_dead_and_remote_pids_test() ->
    beamtalk_class_registry:ensure_pg_started(),
    %% Dead pid.
    Dead = spawn(fun() -> ok end),
    Ref = monitor(process, Dead),
    ?awaitMessage({'DOWN', Ref, process, Dead, _}),
    ?assertEqual(skip, beamtalk_class_registry:class_identity(Dead)),
    %% Live pid with no reverse-index row (stands in for the init/1 window).
    Live = spawn(fun() ->
        receive
            stop -> ok
        end
    end),
    try
        ?assertEqual(skip, beamtalk_class_registry:class_identity(Live))
    after
        Live ! stop
    end,
    %% Remote pid (different node).
    Remote = beamtalk_dist_test_helper:unreachable_pid(bt3820_other),
    ?assertNotEqual(node(), node(Remote)),
    ?assertEqual(skip, beamtalk_class_registry:class_identity(Remote)),
    %% A genuinely registered class resolves.
    ClassInfo = #{superclass => none, methods => #{}, class_methods => #{}},
    {ok, Pid} = beamtalk_object_class:start_link('BT3820IdentityClass', ClassInfo),
    try
        ?assertMatch(
            {ok, 'BT3820IdentityClass', _}, beamtalk_class_registry:class_identity(Pid)
        )
    after
        gen_server:stop(Pid)
    end.

%%% ============================================================================
%%% loaded-class name index tests
%%% ============================================================================

%% A class started through the normal lifecycle records itself in the fast
%% loaded-class index (init hook); stopping it removes the row (terminate hook).
%% This is the cache-coherence contract the xref miss-policy depends on.
loaded_class_index_lifecycle_test_() ->
    {setup,
        fun() ->
            beamtalk_class_registry:ensure_pg_started()
        end,
        fun(_) -> ok end, [
            {"started class appears, stopped class disappears", fun() ->
                Class = 'LoadedIndexLifecycle2384',
                ?assertNot(sets:is_element(Class, beamtalk_class_registry:loaded_class_names())),
                ClassInfo = #{superclass => none, methods => #{}, class_methods => #{}},
                {ok, Pid} = beamtalk_object_class:start_link(Class, ClassInfo),
                ?assert(sets:is_element(Class, beamtalk_class_registry:loaded_class_names())),
                ok = gen_server:stop(Pid),
                ?assertNot(sets:is_element(Class, beamtalk_class_registry:loaded_class_names()))
            end},
            {"loaded_class_entries carries the live pid", fun() ->
                Class = 'LoadedIndexEntries2384',
                ClassInfo = #{superclass => none, methods => #{}, class_methods => #{}},
                {ok, Pid} = beamtalk_object_class:start_link(Class, ClassInfo),
                try
                    Entries = beamtalk_class_registry:loaded_class_entries(),
                    ?assert(lists:member({Class, Pid}, Entries))
                after
                    gen_server:stop(Pid)
                end
            end}
        ]}.

%% A class that crashes (its terminate/1 never runs) leaves its row naming a
%% dead owner, but the reader filters dead pids out via is_process_alive/1 — so
%% the loaded set stays coherent without a gen_server round-trip.
loaded_class_index_drops_dead_pid_test() ->
    Class = 'LoadedIndexDeadPid2384',
    %% A row whose owner is already dead (mimics a crash that skipped terminate/1).
    DeadPid = spawn(fun() ->
        ok = beamtalk_test_class_row:insert(Class, undefined, [], 'Object', false),
        ok = beamtalk_class_registry:record_class_pid(self(), Class)
    end),
    %% Wait for the spawned process to exit so the pid is reliably dead.
    ok = beamtalk_test_wait:dead(DeadPid, 1000),
    try
        ?assertEqual({ok, DeadPid}, beamtalk_class_metadata:lookup_owner(Class)),
        ?assertNot(sets:is_element(Class, beamtalk_class_registry:loaded_class_names())),
        ?assertNot(lists:keymember(Class, 1, beamtalk_class_registry:loaded_class_entries()))
    after
        beamtalk_test_class_row:delete(Class)
    end.

%%% ============================================================================
%%% backing-module reverse index tests
%%% ============================================================================

meta_backing_module_test_() ->
    [
        {"a real atom is returned as-is", fun() ->
            ?assertEqual(
                bt_native_mod,
                beamtalk_class_registry:meta_backing_module(#{backing_module => bt_native_mod})
            )
        end},
        {"a missing backing_module key is none", fun() ->
            ?assertEqual(none, beamtalk_class_registry:meta_backing_module(#{}))
        end},
        {"an explicit `none` value is none", fun() ->
            ?assertEqual(
                none, beamtalk_class_registry:meta_backing_module(#{backing_module => none})
            )
        end},
        {"an explicit `undefined` value is none", fun() ->
            ?assertEqual(
                none, beamtalk_class_registry:meta_backing_module(#{backing_module => undefined})
            )
        end},
        {"a non-atom value is none", fun() ->
            ?assertEqual(
                none, beamtalk_class_registry:meta_backing_module(#{backing_module => "lists"})
            )
        end}
    ].

%% A class started through the normal lifecycle (init/1) with a `meta` map
%% carrying `backing_module` shows up in the reverse index (write side); a
%% class with no backing module never does. Passing `meta` directly in
%% ClassInfo (rather than compiling a fake module) exercises the exact same
%% code path init/1 uses for a real ADR 0056 `native:` facade, since init/1
%% only consults `Module:'__beamtalk_meta'()` when `meta` is absent.
backing_module_index_lifecycle_test_() ->
    {setup,
        fun() ->
            beamtalk_class_metadata:new()
        end,
        fun(_) -> ok end, [
            {"native-backed class appears under its backing module", fun() ->
                Class = 'BackingIndexLifecycle2736',
                Backing = bt_backing_lifecycle_2736,
                ?assertNot(
                    lists:member(Class, beamtalk_class_metadata:classes_backing_module(Backing))
                ),
                ClassInfo = #{
                    superclass => none,
                    methods => #{},
                    class_methods => #{},
                    meta => #{backing_module => Backing}
                },
                {ok, Pid} = beamtalk_object_class:start_link(Class, ClassInfo),
                ?assert(
                    lists:member(Class, beamtalk_class_metadata:classes_backing_module(Backing))
                ),
                ok = gen_server:stop(Pid),
                ?assertNot(
                    lists:member(Class, beamtalk_class_metadata:classes_backing_module(Backing))
                )
            end},
            {"a class with no backing module is never indexed", fun() ->
                Class = 'BackingIndexNoNative2736',
                ClassInfo = #{superclass => none, methods => #{}, class_methods => #{}},
                {ok, Pid} = beamtalk_object_class:start_link(Class, ClassInfo),
                try
                    %% There is no module-less "none" bucket to check membership
                    %% against directly; instead confirm the class never appears
                    %% under a module name it was never given.
                    ?assertNot(
                        lists:member(
                            Class,
                            beamtalk_class_metadata:classes_backing_module(
                                bt_backing_never_assigned_2736
                            )
                        )
                    )
                after
                    gen_server:stop(Pid)
                end
            end},
            {"reload to a new backing module moves the class, not duplicates it", fun() ->
                Class = 'BackingIndexReload2736',
                OldBacking = bt_backing_reload_old_2736,
                NewBacking = bt_backing_reload_new_2736,
                ClassInfo = #{
                    superclass => none,
                    methods => #{},
                    class_methods => #{},
                    meta => #{backing_module => OldBacking}
                },
                {ok, Pid} = beamtalk_object_class:start_link(Class, ClassInfo),
                try
                    ?assert(
                        lists:member(
                            Class, beamtalk_class_metadata:classes_backing_module(OldBacking)
                        )
                    ),
                    {ok, _} = beamtalk_object_class:update_class(Class, #{
                        meta => #{backing_module => NewBacking}
                    }),
                    ?assertNot(
                        lists:member(
                            Class, beamtalk_class_metadata:classes_backing_module(OldBacking)
                        )
                    ),
                    ?assertEqual(
                        [Class], beamtalk_class_metadata:classes_backing_module(NewBacking)
                    ),
                    %% Reloading to "no backing module" drops the class entirely
                    %% rather than leaving a stale row under NewBacking.
                    {ok, _} = beamtalk_object_class:update_class(Class, #{meta => #{}}),
                    ?assertNot(
                        lists:member(
                            Class, beamtalk_class_metadata:classes_backing_module(NewBacking)
                        )
                    )
                after
                    gen_server:stop(Pid)
                end
            end}
        ]}.

%% A rebuild (same name, new owner) replaces the old owner's row and index rows;
%% the old owner's late removal must not clobber the replacement: the removal is
%% scoped to the owner, so it leaves the new owner's rows alone.
backing_module_index_reload_keeps_new_pid_test() ->
    Class = 'BackingIndexPidGuard2736',
    Backing = bt_backing_pid_guard_2736,
    OldPid = spawn(fun() ->
        ok = beamtalk_test_class_row:put_backing_module(Class, Backing)
    end),
    ok = beamtalk_test_wait:dead(OldPid, 1000),
    ?assertEqual([Class], beamtalk_class_metadata:classes_backing_module(Backing)),
    %% The rebuild (this process) takes the row over, restamping the index row.
    ok = beamtalk_test_class_row:insert(Class, undefined, [], 'Object', false),
    ok = beamtalk_test_class_row:put_backing_module(Class, Backing),
    try
        ?assertNot(beamtalk_class_metadata:delete_if_owner(Class, OldPid)),
        ?assertEqual([Class], beamtalk_class_metadata:classes_backing_module(Backing)),
        ?assert(beamtalk_class_metadata:delete_if_owner(Class, self())),
        ?assertEqual([], beamtalk_class_metadata:classes_backing_module(Backing))
    after
        beamtalk_test_class_row:delete(Class)
    end.

%%% ============================================================================
%%% get_method_return_type / get_class_method_return_type tests
%%% ============================================================================

get_method_return_type_test_() ->
    {setup,
        fun() ->
            beamtalk_class_registry:ensure_pg_started(),
            beamtalk_class_metadata:new(),
            %% BT-3826: return types are read from the class's published metadata
            %% row, so the hierarchy edges below are merged into it (`insert/5`
            %% would overwrite the whole row, wiping the published reflection).
            Saved = beamtalk_test_class_row:snapshot_tables(),
            ets:delete_all_objects(beamtalk_class_metadata),
            %% Create a simple hierarchy: Child -> Parent -> Object
            {ok, ObjPid} = beamtalk_object_class:start('TestObject1002', #{
                superclass => none,
                method_return_types => #{getValue => 'Integer'}
            }),
            beamtalk_test_class_row:merge_identity(
                'TestObject1002', undefined, undefined, none, undefined
            ),
            {ok, ParentPid} = beamtalk_object_class:start('TestParent1002', #{
                superclass => 'TestObject1002',
                method_return_types => #{name => 'String'},
                class_method_return_types => #{'from:' => 'TestParent1002'}
            }),
            beamtalk_test_class_row:merge_identity(
                'TestParent1002', undefined, undefined, 'TestObject1002', undefined
            ),
            {ok, ChildPid} = beamtalk_object_class:start('TestChild1002', #{
                superclass => 'TestParent1002',
                method_return_types => #{size => 'Integer'}
            }),
            beamtalk_test_class_row:merge_identity(
                'TestChild1002', undefined, undefined, 'TestParent1002', undefined
            ),
            {Saved, [ObjPid, ParentPid, ChildPid]}
        end,
        fun({Saved, Pids}) ->
            lists:foreach(
                fun(Pid) ->
                    (try
                        gen_server:stop(Pid)
                    catch
                        _:_ -> ok
                    end)
                end,
                Pids
            ),
            beamtalk_test_class_row:restore_tables(Saved)
        end,
        [
            {"local hit", fun() ->
                ?assertEqual(
                    {ok, 'Integer'},
                    beamtalk_class_registry:get_method_return_type('TestChild1002', size)
                )
            end},
            {"superclass chain hit", fun() ->
                ?assertEqual(
                    {ok, 'String'},
                    beamtalk_class_registry:get_method_return_type('TestChild1002', name)
                )
            end},
            {"grandparent chain hit", fun() ->
                ?assertEqual(
                    {ok, 'Integer'},
                    beamtalk_class_registry:get_method_return_type('TestChild1002', getValue)
                )
            end},
            {"not found anywhere", fun() ->
                ?assertEqual(
                    {error, not_found},
                    beamtalk_class_registry:get_method_return_type('TestChild1002', unknown)
                )
            end},
            {"none class", fun() ->
                ?assertEqual(
                    {error, not_found},
                    beamtalk_class_registry:get_method_return_type(none, size)
                )
            end},
            {"unknown class", fun() ->
                ?assertEqual(
                    {error, not_found},
                    beamtalk_class_registry:get_method_return_type('NoSuchClass1002', size)
                )
            end},
            {"class method chain hit", fun() ->
                ?assertEqual(
                    {ok, 'TestParent1002'},
                    beamtalk_class_registry:get_class_method_return_type('TestChild1002', 'from:')
                )
            end},
            {"class method not found", fun() ->
                ?assertEqual(
                    {error, not_found},
                    beamtalk_class_registry:get_class_method_return_type('TestChild1002', unknown)
                )
            end}
        ]}.

%%% ============================================================================
%%% user_classes tests
%%% ============================================================================

user_classes_test_() ->
    {setup,
        fun() ->
            beamtalk_class_registry:ensure_pg_started(),
            ClassInfo = #{superclass => none, methods => #{}, class_methods => #{}},
            {ok, Pid} = beamtalk_object_class:start_link('UserClassesTestClass1092', ClassInfo),
            Pid
        end,
        fun(Pid) ->
            (try
                gen_server:stop(Pid)
            catch
                _:_ -> ok
            end)
        end,
        [
            {"returns a list", fun() ->
                Result = beamtalk_class_registry:user_classes(),
                ?assert(is_list(Result))
            end},
            {"excludes classes without source file", fun() ->
                %% Test class has no compiled BEAM module with beamtalk_source
                %% attribute, so it should be filtered out by user_classes/0
                Result = beamtalk_class_registry:user_classes(),
                Tags = [Tag || {beamtalk_object, Tag, _Mod, _Pid} <- Result],
                ?assertNot(lists:member('UserClassesTestClass1092 class', Tags))
            end},
            {"entries are {'$beamtalk_class', Name, Pid} class objects", fun() ->
                Result = beamtalk_class_registry:user_classes(),
                lists:foreach(
                    fun({?BT_CLASS_OBJECT_TAG, Name, Pid}) ->
                        ?assert(is_atom(Name)),
                        ?assert(is_pid(Pid))
                    end,
                    Result
                )
            end}
        ]}.

%%% ============================================================================
%%% ETS table ownership / heir tests
%%% ============================================================================

pid_table_survives_owner_death_test_() ->
    {setup,
        fun() ->
            %% The `foreign` branch below asserts the app-created table's heir; make
            %% that so even if an earlier module created the table before the app.
            ok = beamtalk_test_boot:boot_real_stdlib('Integer'),
            ok = beamtalk_test_boot:app_owned_table(beamtalk_class_pids),
            %% Save the pid rows; the test drops the table (when this process owns it)
            %% so it can be recreated from a spawned (transient) process to test heir
            %% behavior. A table a persistent process owns is left alone.
            Saved = beamtalk_test_class_row:save_class_pids(),
            case Saved of
                %% White-box on purpose: drops the pid table so it is recreated from a transient process, to test its heir.
                {owned, _} -> ets:delete(beamtalk_class_pids);
                _ -> ok
            end,
            Saved
        end,
        fun beamtalk_test_class_row:restore_class_pids/1, fun() ->
            %% When the ETS heir is alive, heir option is set and the table
            %% should survive the creating process dying.
            case whereis(beamtalk_ets_heir) of
                undefined ->
                    %% Can't test heir behavior without the heir process.
                    %% Just verify ensure_pid_table is idempotent.
                    beamtalk_class_registry:ensure_pid_table(),
                    ?assertNotEqual(undefined, ets:info(beamtalk_class_pids));
                SupPid ->
                    %% Delete existing table to recreate from a spawned process
                    case ets:info(beamtalk_class_pids) of
                        undefined ->
                            ok;
                        _ ->
                            case ets:info(beamtalk_class_pids, owner) =:= self() of
                                true ->
                                    %% White-box on purpose: drops the pid table so it is recreated from a transient process, to test its heir.
                                    ets:delete(beamtalk_class_pids);
                                false ->
                                    %% Can't delete a table we don't own;
                                    %% just test that heir is set.
                                    Heir = ets:info(beamtalk_class_pids, heir),
                                    ?assertEqual(SupPid, Heir),
                                    ok
                            end
                    end,
                    case ets:info(beamtalk_class_pids) of
                        undefined ->
                            %% Create table from a transient process
                            TestPid = self(),
                            Spawned = spawn(fun() ->
                                ok = beamtalk_class_registry:record_class_pid(
                                    self(), 'TestHeirClass'
                                ),
                                TestPid ! {table_created, ets:info(beamtalk_class_pids, heir)},
                                receive
                                    stop -> ok
                                end
                            end),
                            receive
                                {table_created, HeirPid} ->
                                    ?assertEqual(SupPid, HeirPid),
                                    %% Kill the owner process and wait for it to exit
                                    MRef = erlang:monitor(process, Spawned),
                                    Spawned ! stop,
                                    ?awaitMessage({'DOWN', MRef, process, Spawned, _}),
                                    %% Table should still exist (inherited by beamtalk_ets_heir)
                                    ?assertNotEqual(undefined, ets:info(beamtalk_class_pids))
                            after 5000 ->
                                ?assert(false)
                            end;
                        _ ->
                            %% Table already exists and we verified heir above
                            ok
                    end
            end
        end}.

heir_option_returns_empty_when_no_heir_test() ->
    %% ensure_pid_table creates the table whether or not `beamtalk_ets_heir`
    %% is running (`beamtalk_ets_heir_tests` covers heir_option/0 directly).
    beamtalk_class_registry:ensure_pid_table(),
    ?assertNotEqual(undefined, ets:info(beamtalk_class_pids)).

%%% ============================================================================
%%% restart_class tests
%%% ============================================================================

restart_class_no_module_test() ->
    %% Attempting to restart a class with no module table entry should fail.
    ?assertMatch(
        {error, {no_module_for_class, 'NonExistentRestart1888'}},
        beamtalk_class_registry:restart_class('NonExistentRestart1888')
    ).

restart_class_recovery_test_() ->
    {setup,
        fun() ->
            beamtalk_class_registry:ensure_pg_started(),
            beamtalk_class_metadata:new(),
            beamtalk_class_registry:ensure_pid_table(),
            HierSaved = beamtalk_test_class_row:snapshot_tables(),
            %% Start a class, then kill it to test recovery
            ClassInfo = #{
                module => beamtalk_class_bt,
                superclass => none,
                methods => #{},
                class_methods => #{}
            },
            {ok, Pid} = beamtalk_object_class:start('RestartTest1888', ClassInfo),
            %% Verify it's alive and registered
            ?assertNotEqual(undefined, beamtalk_class_registry:whereis_class('RestartTest1888')),
            {HierSaved, Pid}
        end,
        fun({HierSaved, _Pid}) ->
            %% Clean up the restarted class if it exists
            case beamtalk_class_registry:whereis_class('RestartTest1888') of
                undefined ->
                    ok;
                P ->
                    (try
                        gen_server:stop(P)
                    catch
                        _:_ -> ok
                    end)
            end,
            beamtalk_test_class_row:restore_tables(HierSaved)
        end,
        [
            {"kill and restart class", fun() ->
                OldPid = beamtalk_class_registry:whereis_class('RestartTest1888'),
                ?assert(is_pid(OldPid)),
                %% BT-5056: `start/2` registered the class with
                %% `beamtalk_class_monitor`, whose 'DOWN' handler restarts a
                %% killed class eagerly (BT-4622) and can re-register it before
                %% the assertion below runs. Unwatch (synchronous; no-op if
                %% the monitor is not running) so the manual `restart_class/1`
                %% path stays the one under test, as in BT-4748.
                ok = beamtalk_class_monitor:unwatch('RestartTest1888'),
                %% Kill the class process and wait for it to exit
                MRef = erlang:monitor(process, OldPid),
                exit(OldPid, kill),
                ?awaitMessage({'DOWN', MRef, process, OldPid, _}),
                %% Should be unregistered now
                ?assertEqual(undefined, beamtalk_class_registry:whereis_class('RestartTest1888')),
                %% Restart it
                {ok, NewPid} = beamtalk_class_registry:restart_class('RestartTest1888'),
                ?assert(is_pid(NewPid)),
                ?assertNotEqual(OldPid, NewPid),
                %% Should be registered again
                ?assertEqual(NewPid, beamtalk_class_registry:whereis_class('RestartTest1888')),
                %% BT-4552: the dead incarnation still names its class, so a
                %% class object holding OldPid recovers instead of raising
                %% `Class 'unknown' not found`.
                ?assertEqual(
                    {ok, 'RestartTest1888'},
                    beamtalk_class_registry:class_name_for_pid(OldPid)
                ),
                ?assertEqual(
                    {ok, 'RestartTest1888'},
                    beamtalk_class_registry:class_name_for_pid(NewPid)
                ),
                %% A graceful stop (removeFromSystem) reclaims the kept dead
                %% incarnation's row along with its own.
                ok = gen_server:stop(NewPid),
                ?assertEqual(not_found, beamtalk_class_registry:class_name_for_pid(OldPid)),
                ?assertEqual(not_found, beamtalk_class_registry:class_name_for_pid(NewPid))
            end}
        ]}.

%%% ============================================================================
%%% class_name_for_pid tests
%%% ============================================================================

class_name_for_pid_test_() ->
    {setup,
        fun() ->
            beamtalk_class_registry:ensure_pid_table(),
            ok
        end,
        fun(_) -> ok end, [
            {"record and lookup", fun() ->
                Pid = self(),
                beamtalk_class_registry:record_class_pid(Pid, 'PidLookupTest1888'),
                ?assertEqual(
                    {ok, 'PidLookupTest1888'}, beamtalk_class_registry:class_name_for_pid(Pid)
                ),
                %% Clean up
                ok = beamtalk_class_registry:forget_class_pids(Pid, 'PidLookupTest1888')
            end},
            {"not found for unknown pid", fun() ->
                %% BT-6618: a pid of a node that is not this one, so no row of the shared
                %% pid table (a dead local class process's, say) can carry its key.
                FakePid = remote_pid(),
                ?assertNotEqual(node(), node(FakePid)),
                ?assertEqual(not_found, beamtalk_class_registry:class_name_for_pid(FakePid))
            end}
        ]}.

%% A pid of the node `bt6618_absent@nowhere`, built from the external term format
%% (a local pid number could be one a dead class process once held).
remote_pid() ->
    NodeAtom = <<"bt6618_absent@nowhere">>,
    Bin =
        <<131, 88, 119, (byte_size(NodeAtom)), NodeAtom/binary, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0,
            1>>,
    binary_to_term(Bin).

%%% ============================================================================
%%% is_stdlib_module tests
%%% ============================================================================

is_stdlib_module_true_test() ->
    ?assert(beamtalk_class_registry:is_stdlib_module('bt@stdlib@Integer')).

is_stdlib_module_false_test() ->
    ?assertNot(beamtalk_class_registry:is_stdlib_module('bt@mypackage@MyClass')).

is_stdlib_module_non_atom_test() ->
    ?assertNot(beamtalk_class_registry:is_stdlib_module(<<"bt@stdlib@Integer">>)).

is_stdlib_module_plain_atom_test() ->
    ?assertNot(beamtalk_class_registry:is_stdlib_module(some_module)).

%%% ============================================================================
%%% ensure_class_warnings_table / collision warning tests
%%% ============================================================================

ensure_class_warnings_table_test() ->
    beamtalk_class_registry:ensure_class_warnings_table(),
    ?assertNotEqual(undefined, ets:info(beamtalk_class_warnings)),
    %% Idempotent
    beamtalk_class_registry:ensure_class_warnings_table(),
    ?assertNotEqual(undefined, ets:info(beamtalk_class_warnings)).

record_and_drain_warnings_by_names_test() ->
    beamtalk_class_registry:ensure_class_warnings_table(),
    %% Insert a collision warning
    beamtalk_class_registry:record_class_collision_warning(
        'TestWarningClass', 'bt@pkg1@TestWarningClass', 'bt@pkg2@TestWarningClass'
    ),
    %% Drain it
    Warnings = beamtalk_class_registry:drain_class_warnings_by_names(['TestWarningClass']),
    ?assertEqual(1, length(Warnings)),
    [{CN, OldMod, NewMod}] = Warnings,
    ?assertEqual('TestWarningClass', CN),
    ?assertEqual('bt@pkg1@TestWarningClass', OldMod),
    ?assertEqual('bt@pkg2@TestWarningClass', NewMod),
    %% Second drain should be empty (warnings consumed)
    ?assertEqual([], beamtalk_class_registry:drain_class_warnings_by_names(['TestWarningClass'])).

drain_warnings_by_names_empty_test() ->
    beamtalk_class_registry:ensure_class_warnings_table(),
    ?assertEqual(
        [],
        beamtalk_class_registry:drain_class_warnings_by_names(['NonExistentWarningClass'])
    ).

drain_warnings_by_qualified_names_test() ->
    beamtalk_class_registry:ensure_class_warnings_table(),
    beamtalk_class_registry:record_class_collision_warning(
        'QualDrainClass', 'bt@pkgA@QualDrainClass', 'bt@pkgB@QualDrainClass'
    ),
    %% Drain by the specific package of the new module (pkgB)
    Warnings = beamtalk_class_registry:drain_class_warnings_by_qualified_names(
        [{<<"pkgB">>, 'QualDrainClass'}]
    ),
    ?assertEqual(1, length(Warnings)),
    %% Draining with the wrong package should find nothing
    ?assertEqual(
        [],
        beamtalk_class_registry:drain_class_warnings_by_qualified_names(
            [{<<"pkgA">>, 'QualDrainClass'}]
        )
    ).

drain_warnings_no_table_test() ->
    %% If the table doesn't exist, drain should return []
    %% We can't easily delete the table if it's owned by another process,
    %% so we test the code path by verifying it handles both states gracefully.
    beamtalk_class_registry:ensure_class_warnings_table(),
    ?assertEqual(
        [],
        beamtalk_class_registry:drain_class_warnings_by_names([])
    ).

%%% ============================================================================
%%% pending load errors tests
%%% ============================================================================

ensure_pending_errors_table_test() ->
    beamtalk_class_registry:ensure_pending_errors_table(),
    ?assertNotEqual(undefined, ets:info(beamtalk_pending_load_errors)),
    %% Idempotent
    beamtalk_class_registry:ensure_pending_errors_table(),
    ?assertNotEqual(undefined, ets:info(beamtalk_pending_load_errors)).

record_and_drain_pending_errors_test() ->
    beamtalk_class_registry:ensure_pending_errors_table(),
    Error = beamtalk_error:new(stdlib_shadowing, 'ShadowTestClass'),
    beamtalk_class_registry:record_pending_load_error('ShadowTestClass', Error),
    Errors = beamtalk_class_registry:drain_pending_load_errors_by_names(['ShadowTestClass']),
    ?assertEqual(1, length(Errors)),
    [{CN, _Err}] = Errors,
    ?assertEqual('ShadowTestClass', CN),
    %% Second drain should be empty
    ?assertEqual(
        [],
        beamtalk_class_registry:drain_pending_load_errors_by_names(['ShadowTestClass'])
    ).

drain_pending_errors_empty_test() ->
    beamtalk_class_registry:ensure_pending_errors_table(),
    ?assertEqual(
        [],
        beamtalk_class_registry:drain_pending_load_errors_by_names(['NonExistentErrorClass'])
    ).

%%% ============================================================================
%%% validate_class_update tests
%%% ============================================================================

validate_class_update_same_module_test() ->
    beamtalk_class_registry:ensure_class_warnings_table(),
    ?assertEqual(
        ok,
        beamtalk_class_registry:validate_class_update(
            'ValTestClass', 'bt@pkg@ValTestClass', #{module => 'bt@pkg@ValTestClass'}
        )
    ).

validate_class_update_stdlib_shadowing_test() ->
    beamtalk_class_registry:ensure_class_warnings_table(),
    beamtalk_class_registry:ensure_pending_errors_table(),
    Result = beamtalk_class_registry:validate_class_update(
        'Integer', 'bt@stdlib@Integer', #{module => 'bt@user@Integer'}
    ),
    ?assertMatch({error, #beamtalk_error{}}, Result),
    %% Clean up the pending error
    beamtalk_class_registry:drain_pending_load_errors_by_names(['Integer']).

validate_class_update_cross_module_warning_test() ->
    beamtalk_class_registry:ensure_class_warnings_table(),
    %% Different non-stdlib modules should record a warning but return ok
    ok = beamtalk_class_registry:validate_class_update(
        'CrossModClass', 'bt@pkg1@CrossModClass', #{module => 'bt@pkg2@CrossModClass'}
    ),
    %% Verify the collision warning was recorded
    Warnings = beamtalk_class_registry:drain_class_warnings_by_names(['CrossModClass']),
    ?assertEqual(1, length(Warnings)).

validate_class_update_bootstrap_stub_replacement_test() ->
    beamtalk_class_registry:ensure_class_warnings_table(),
    %% Bootstrap stub being replaced by stdlib module should NOT generate a warning
    ok = beamtalk_class_registry:validate_class_update(
        'Class', beamtalk_class_bt, #{module => 'bt@stdlib@Class'}
    ),
    %% No collision warning should be recorded
    ?assertEqual(
        [],
        beamtalk_class_registry:drain_class_warnings_by_names(['Class'])
    ).

%%% ============================================================================
%%% Additional coverage
%%% ============================================================================

%% ensure_pg_started/0 is idempotent when pg is already running.
bt1982_ensure_pg_started_idempotent_test() ->
    ok = beamtalk_class_registry:ensure_pg_started(),
    ok = beamtalk_class_registry:ensure_pg_started(),
    ?assert(is_pid(beamtalk_local_pg:whereis_scope())).

%% maybe_set_heir runs when the ETS heir is alive; covers the heir-alive branch.
%% If the real heir is running (test suite with full app) we use it;
%% otherwise we register a fake pid temporarily.
bt1982_maybe_set_heir_with_heir_process_test() ->
    case whereis(beamtalk_ets_heir) of
        RealHeir when is_pid(RealHeir) ->
            %% Real heir running — exercise the branch directly.
            ok = beamtalk_class_registry:ensure_class_warnings_table(),
            ok = beamtalk_class_registry:ensure_class_warnings_table();
        undefined ->
            beamtalk_class_registry:ensure_pg_started(),
            FakeHeirPid = spawn(fun() ->
                receive
                    stop -> ok
                end
            end),
            try
                erlang:register(beamtalk_ets_heir, FakeHeirPid),
                case ets:info(beamtalk_class_warnings) of
                    undefined -> beamtalk_class_registry:ensure_class_warnings_table();
                    _ -> ok
                end,
                ok = beamtalk_class_registry:ensure_class_warnings_table()
            after
                try
                    erlang:unregister(beamtalk_ets_heir)
                catch
                    _:_ -> ok
                end,
                FakeHeirPid ! stop
            end
    end.

%% heir_option with a live heir process returns a non-empty list. Works whether
%% or not a real heir is registered.
bt1982_heir_option_with_heir_process_test() ->
    {Heir, Cleanup} =
        case whereis(beamtalk_ets_heir) of
            RealHeir when is_pid(RealHeir) ->
                {RealHeir, fun() -> ok end};
            undefined ->
                FakeHeirPid = spawn(fun() ->
                    receive
                        stop -> ok
                    end
                end),
                erlang:register(beamtalk_ets_heir, FakeHeirPid),
                {FakeHeirPid, fun() ->
                    try
                        erlang:unregister(beamtalk_ets_heir)
                    catch
                        _:_ -> ok
                    end,
                    FakeHeirPid ! stop
                end}
        end,
    try
        %% With a heir process registered, the heir option names it ...
        ?assertEqual([{heir, Heir, undefined}], beamtalk_ets_heir:heir_option()),
        %% ... and creating the shared table under it succeeds.
        ?assertEqual(ok, beamtalk_class_registry:ensure_pending_errors_table()),
        ?assertNotEqual(undefined, ets:whereis(beamtalk_pending_load_errors))
    after
        Cleanup()
    end.

%% restart_class finds module but the existing class process is already alive →
%% returns {ok, ExistingPid} via the {already_started, _} branch.
bt1982_restart_class_already_started_test_() ->
    {setup,
        fun() ->
            beamtalk_class_registry:ensure_pg_started(),
            beamtalk_class_metadata:new(),
            ClassName = 'BT1982RestartAS',
            ClassInfo = #{
                name => ClassName,
                module => beamtalk_class_bt,
                superclass => none,
                instance_methods => #{},
                class_methods => #{}
            },
            {ok, Pid} = beamtalk_object_class:start(ClassName, ClassInfo),
            %% Record in module table so restart_class can find it.
            beamtalk_test_class_row:insert(
                ClassName, beamtalk_class_bt, undefined, undefined, undefined
            ),
            {ClassName, Pid}
        end,
        fun({_Name, Pid}) ->
            try
                gen_server:stop(Pid, normal, 1000)
            catch
                _:_ -> ok
            end
        end,
        fun({ClassName, Pid}) ->
            [
                ?_test(begin
                    %% restart_class should hit the {already_started, ExistingPid} branch.
                    Result = beamtalk_class_registry:restart_class(ClassName),
                    ?assertMatch({ok, _}, Result),
                    {ok, ReturnedPid} = Result,
                    ?assertEqual(Pid, ReturnedPid)
                end)
            ]
        end}.

%% user_classes/0 is callable and returns a list when pg is running.
bt1982_user_classes_returns_list_test() ->
    beamtalk_class_registry:ensure_pg_started(),
    Classes = beamtalk_class_registry:user_classes(),
    ?assert(is_list(Classes)).

%% drain_pending_load_errors_by_names no-table returns [].
bt1982_drain_pending_errors_no_table_test() ->
    %% Delete the table first if it exists.
    case ets:info(beamtalk_pending_load_errors) of
        undefined -> ok;
        %% White-box on purpose: drops the pending-errors table to reach the no-table branch.
        _ -> ets:delete(beamtalk_pending_load_errors)
    end,
    ?assertEqual(
        [], beamtalk_class_registry:drain_pending_load_errors_by_names(['Foo'])
    ),
    %% Restore table for subsequent tests.
    beamtalk_class_registry:ensure_pending_errors_table().

%% restart_class success path: class process is dead but module exists.
%% Covers the warning log + {ok, NewPid} branch of restart_class/1.
bt1982_restart_class_recovers_dead_process_test_() ->
    {setup,
        fun() ->
            beamtalk_class_registry:ensure_pg_started(),
            beamtalk_class_metadata:new(),
            beamtalk_class_registry:ensure_pid_table(),
            ClassName = 'BT1982RestartRecover',
            ClassInfo = #{
                name => ClassName,
                module => beamtalk_class_bt,
                superclass => none,
                instance_methods => #{},
                class_methods => #{}
            },
            %% Use start/2 (unlinked) so we can kill it without taking
            %% down the EUnit test supervisor.
            {ok, Pid} = beamtalk_object_class:start(ClassName, ClassInfo),
            beamtalk_test_class_row:insert(
                ClassName, beamtalk_class_bt, undefined, undefined, undefined
            ),
            %% Kill the class process so restart_class can resurrect it.
            MRef = monitor(process, Pid),
            exit(Pid, kill),
            receive
                {'DOWN', MRef, process, Pid, _} -> ok
            after 2000 -> throw(timeout_killing_class)
            end,
            ClassName
        end,
        fun(ClassName) ->
            case beamtalk_class_registry:whereis_class(ClassName) of
                undefined ->
                    ok;
                P ->
                    try
                        gen_server:stop(P, normal, 1000)
                    catch
                        _:_ -> ok
                    end
            end
        end,
        fun(ClassName) ->
            [
                ?_test(begin
                    Result = beamtalk_class_registry:restart_class(ClassName),
                    ?assertMatch({ok, _}, Result),
                    {ok, NewPid} = Result,
                    ?assert(is_process_alive(NewPid))
                end)
            ]
        end}.

%% class_name_for_pid returns not_found when the pid table does not exist.
bt1982_class_name_for_pid_no_table_test() ->
    case ets:info(beamtalk_class_pids) of
        undefined -> ok;
        %% White-box on purpose: drops the pid table to reach the no-table branch.
        _ -> ets:delete(beamtalk_class_pids)
    end,
    ?assertEqual(
        not_found, beamtalk_class_registry:class_name_for_pid(self())
    ),
    beamtalk_class_registry:ensure_pid_table().

%% get_method_return_type walks to superclass via hierarchy lookup when the
%% class is registered but process exit during call produces `not_found` —
%% the walk-to-superclass branch.
bt1982_get_method_return_type_walks_on_process_exit_test_() ->
    {setup,
        fun() ->
            beamtalk_class_registry:ensure_pg_started(),
            beamtalk_class_metadata:new(),
            %% Set up a parent class with a known return type, then register a
            %% child with none.
            {ok, ParentPid} = beamtalk_object_class:start('BT1982RTParent', #{
                superclass => none,
                method_return_types => #{answer => 'Integer'}
            }),
            beamtalk_test_class_row:merge_identity(
                'BT1982RTParent', undefined, undefined, none, undefined
            ),
            {ok, ChildPid} = beamtalk_object_class:start('BT1982RTChild', #{
                superclass => 'BT1982RTParent',
                method_return_types => #{}
            }),
            beamtalk_test_class_row:merge_identity(
                'BT1982RTChild', undefined, undefined, 'BT1982RTParent', undefined
            ),
            [ParentPid, ChildPid]
        end,
        fun(Pids) ->
            lists:foreach(
                fun(P) ->
                    try
                        gen_server:stop(P)
                    catch
                        _:_ -> ok
                    end
                end,
                Pids
            )
        end,
        fun(_) ->
            [
                %% Child has no type but parent does — walk through hierarchy.
                ?_assertEqual(
                    {ok, 'Integer'},
                    beamtalk_class_registry:get_method_return_type(
                        'BT1982RTChild', answer
                    )
                ),
                %% Same for class-method variant.
                ?_assertEqual(
                    {error, not_found},
                    beamtalk_class_registry:get_class_method_return_type(
                        'BT1982RTChild', answer
                    )
                )
            ]
        end}.

%% drain_class_warnings_by_qualified_names returns [] when no table exists.
bt1982_drain_warnings_qualified_no_table_test() ->
    case ets:info(beamtalk_class_warnings) of
        undefined -> ok;
        %% White-box on purpose: drops the warnings table to reach the no-table branch.
        _ -> ets:delete(beamtalk_class_warnings)
    end,
    ?assertEqual(
        [],
        beamtalk_class_registry:drain_class_warnings_by_qualified_names(
            [{pkg, 'Foo'}]
        )
    ),
    beamtalk_class_registry:ensure_class_warnings_table().

%%% ============================================================================
%%% ADR 0032 Phase 1: invalidate_subclass_flattened_tables removed
%%% ============================================================================
%% The rebuild broadcast (invalidate_subclass_flattened_tables) was removed in
%% ADR 0032 Phase 1. Chain walk at dispatch time replaces the flattened table
%% cache, so no broadcast is needed when class methods change.
%%
%% Test removed: invalidate_subclass_flattened_tables_test

%%% ============================================================================
%%% BT-3826: no class-to-class blocking calls inside class handlers
%%% ============================================================================

%% BT-3826 regression harness. Starts two dynamic classes whose class-side probe
%% runs `Site(OtherName)` inside the class handler, holding both handlers at a
%% barrier until both are inside so each is busy serving a call when it reads the
%% other's state. If `Site` blocks on a `gen_server:call` into the other class,
%% each handler waits on the other's (busy) mailbox until the 5s call timeout --
%% the shape of BT-3820's `class_name` deadlock. Returns `[{Name, Outcome}]`
%% (`{ok, Result}` | `{raised, Class, Reason}`) after asserting both finished far
%% below the 5s timeout.
%%
%% `Extra` is merged into both classes' ClassInfo.
bt3826_two_busy_classes(Tag, Extra, Site) ->
    beamtalk_class_registry:ensure_pg_started(),
    Coord = self(),
    NameA = list_to_atom("BT3826" ++ Tag ++ "A"),
    NameB = list_to_atom("BT3826" ++ Tag ++ "B"),
    Info = fun(Other) ->
        Probe = fun(_ClassSelf) ->
            Coord ! {in_handler, self()},
            receive
                {go, Me} when Me =:= self() -> ok
            after 10000 -> exit(barrier_timeout)
            end,
            Site(Other)
        end,
        maps:merge(
            #{
                superclass => none,
                module => bt3826_no_module,
                class_methods => maps:merge(
                    maps:get(class_methods, Extra, #{}),
                    #{bt3826Probe => #{block => Probe, arity => 1}}
                )
            },
            maps:remove(class_methods, Extra)
        )
    end,
    {ok, PidA} = beamtalk_object_class:start_link(NameA, Info(NameB)),
    {ok, PidB} = beamtalk_object_class:start_link(NameB, Info(NameA)),
    try
        Named = [{NameA, PidA}, {NameB, PidB}],
        _Callers = [
            spawn_link(fun() ->
                Outcome =
                    try
                        {ok, beamtalk_class_dispatch:class_send(P, bt3826Probe, [])}
                    catch
                        Class:Reason -> {raised, Class, Reason}
                    end,
                Coord ! {result, N, Outcome}
            end)
         || {N, P} <- Named
        ],
        InHandler = [
            begin
                ?awaitMessage({in_handler, H}, 10000),
                H
            end
         || _ <- Named
        ],
        [H ! {go, H} || H <- InHandler],
        Start = erlang:monotonic_time(millisecond),
        Results = [
            begin
                ?awaitMessage({result, N, R}, 15000),
                {N, R}
            end
         || {N, _} <- Named
        ],
        Elapsed = erlang:monotonic_time(millisecond) - Start,
        %% Far below the 5s gen_server:call timeout a deadlock would burn.
        ?assert(Elapsed < 4000),
        Results
    after
        [
            try
                gen_server:stop(P, normal, 5000)
            catch
                _:_ -> ok
            end
         || P <- [PidA, PidB]
        ]
    end.

%% Reflection intrinsics (`Foo methods`, `fieldNames`, `allInstVarNames`,
%% `canUnderstand:`, `Foo class selectors`) read a *different* class's state from
%% inside a class handler.
bt3826_reflection_no_cross_class_deadlock_test_() ->
    {timeout, 30, fun() ->
        Extra = #{
            instance_methods => #{bt3826Foo => #{block => fun() -> ok end, arity => 0}},
            fields => [bt3826X, bt3826Y]
        },
        Site = fun(Other) ->
            Obj = beamtalk_class_registry:resolve_class_object(Other),
            Meta = beamtalk_class_object:to_meta(Obj),
            #{
                methods => beamtalk_behaviour_intrinsics:classLocalMethods(Obj),
                fields => beamtalk_behaviour_intrinsics:classFieldNames(Obj),
                all_fields => beamtalk_behaviour_intrinsics:classAllFieldNamesByName(Other),
                field_kinds => beamtalk_behaviour_intrinsics:classFieldKinds(Obj),
                includes => beamtalk_behaviour_intrinsics:classIncludesSelector(Obj, bt3826Foo),
                understands => beamtalk_behaviour_intrinsics:classCanUnderstandFromName(
                    Other, bt3826Foo
                ),
                class_side => beamtalk_behaviour_intrinsics:metaclassLocalClassMethods(Meta),
                class_side_all => beamtalk_behaviour_intrinsics:metaclassClassMethods(Meta),
                class_side_has => beamtalk_behaviour_intrinsics:metaclassIncludesSelector(
                    Meta, bt3826Probe
                )
            }
        end,
        Results = bt3826_two_busy_classes("Reflect", Extra, Site),
        lists:foreach(
            fun({_Name, Outcome}) ->
                ?assertMatch({ok, #{}}, Outcome),
                {ok, R} = Outcome,
                ?assertEqual([bt3826Foo], maps:get(methods, R)),
                ?assertEqual([bt3826X, bt3826Y], maps:get(fields, R)),
                ?assertEqual([bt3826X, bt3826Y], maps:get(all_fields, R)),
                ?assertEqual(#{bt3826X => eager, bt3826Y => eager}, maps:get(field_kinds, R)),
                ?assert(maps:get(includes, R)),
                ?assert(maps:get(understands, R)),
                ?assertEqual([bt3826Probe], maps:get(class_side, R)),
                ?assertEqual([bt3826Probe], maps:get(class_side_all, R)),
                ?assert(maps:get(class_side_has, R))
            end,
            Results
        )
    end}.

%% `get_method_return_type/2` and `get_class_method_return_type/2` (the REPL
%% type-chain walk).
bt3826_return_type_no_cross_class_deadlock_test_() ->
    {timeout, 30, fun() ->
        Extra = #{
            method_return_types => #{bt3826Foo => 'Integer'},
            class_method_return_types => #{bt3826Make => 'String'}
        },
        Site = fun(Other) ->
            {
                beamtalk_class_registry:get_method_return_type(Other, bt3826Foo),
                beamtalk_class_registry:get_class_method_return_type(Other, bt3826Make),
                beamtalk_class_registry:get_method_return_type(Other, bt3826Missing)
            }
        end,
        Results = bt3826_two_busy_classes("RetType", Extra, Site),
        lists:foreach(
            fun({_Name, Outcome}) ->
                ?assertEqual({ok, {{ok, 'Integer'}, {ok, 'String'}, {error, not_found}}}, Outcome)
            end,
            Results
        )
    end}.

%% `beamtalk_protocol_registry:conforms_to/2` (what `conformingClasses` runs
%% inside class handlers): instance-side `classCanUnderstandFromName/2` plus the
%% class-side chain check.
bt3826_conforms_to_no_cross_class_deadlock_test_() ->
    {timeout, 30, fun() ->
        beamtalk_protocol_registry:init(),
        Proto = 'BT3826Proto',
        ok = beamtalk_protocol_registry:register_protocol(#{
            name => Proto,
            required_methods => [#{selector => bt3826Foo, arity => 0}],
            required_class_methods => [#{selector => bt3826Probe, arity => 1}],
            type_params => []
        }),
        Extra = #{
            instance_methods => #{bt3826Foo => #{block => fun() -> ok end, arity => 0}}
        },
        Site = fun(Other) ->
            beamtalk_protocol_registry:invalidate_conforms_cache(),
            beamtalk_protocol_registry:conforms_to(Other, Proto)
        end,
        try
            Results = bt3826_two_busy_classes("Conforms", Extra, Site),
            lists:foreach(
                fun({_Name, Outcome}) -> ?assertEqual({ok, true}, Outcome) end,
                Results
            )
        after
            beamtalk_protocol_registry:unregister_protocol(Proto)
        end
    end}.

%% The miss path: a selector the *other* class does not define falls through the
%% local check to the module probe (`module_name_safe/1`) and up the hierarchy.
%% Every step of `has_method/2` / `canUnderstand:` / `conforms_to/2` must stay
%% message-free there too, not only on a hit.
bt3826_has_method_miss_no_cross_class_deadlock_test_() ->
    {timeout, 30, fun() ->
        Site = fun(Other) ->
            {
                beamtalk_behaviour_intrinsics:classCanUnderstandFromName(Other, bt3826Missing),
                beamtalk_object_class:has_method(
                    beamtalk_class_registry:whereis_class(Other), bt3826Missing
                ),
                beamtalk_object_class:has_method_local(
                    beamtalk_class_registry:whereis_class(Other), bt3826Missing
                )
            }
        end,
        Results = bt3826_two_busy_classes("Miss", #{}, Site),
        lists:foreach(
            fun({_Name, Outcome}) -> ?assertEqual({ok, {false, false, false}}, Outcome) end,
            Results
        )
    end}.

%% The published reflection facts follow the class through hot-patching, so the
%% ETS-backed readers never disagree with the class process's own state.
bt3826_reflection_follows_class_mutation_test() ->
    beamtalk_class_registry:ensure_pg_started(),
    Name = 'BT3826MutationClass',
    Info = #{
        superclass => none,
        module => bt3826_no_module,
        instance_methods => #{bt3826Foo => #{block => fun() -> ok end, arity => 0}},
        fields => [bt3826X],
        method_return_types => #{bt3826Foo => 'Integer'}
    },
    {ok, Pid} = beamtalk_object_class:start_link(Name, Info),
    try
        ?assertEqual([bt3826Foo], beamtalk_object_class_read:instance_methods_safe(Pid)),
        ?assertEqual([bt3826X], beamtalk_object_class_read:instance_variables_safe(Pid)),
        ?assertEqual(
            {ok, 'Integer'}, beamtalk_class_registry:get_method_return_type(Name, bt3826Foo)
        ),
        %% installing a fun adds a selector and clears that selector's return type.
        ok = beamtalk_test_class_row:install_instance_fun(Pid, bt3826Foo, fun(_Self) -> ok end),
        ok = beamtalk_test_class_row:install_instance_fun(Pid, bt3826Bar, fun(_Self) -> ok end),
        ?assertEqual(
            lists:sort([bt3826Foo, bt3826Bar]),
            lists:sort(beamtalk_object_class_read:instance_methods_safe(Pid))
        ),
        ?assertEqual(
            {error, not_found}, beamtalk_class_registry:get_method_return_type(Name, bt3826Foo)
        ),
        %% installing a class-side fun refreshes the class-side selectors.
        ok = beamtalk_test_class_row:install_class_fun(Pid, bt3826Make, fun(_ClassSelf) -> ok end),
        ?assertEqual(
            [bt3826Make], beamtalk_object_class_read:local_class_method_selectors_safe(Pid)
        ),
        %% update_class (hot reload) replaces fields and methods.
        {ok, _} = beamtalk_object_class:update_class(Name, #{
            instance_methods => #{bt3826Baz => #{block => fun() -> ok end, arity => 0}},
            fields => [bt3826Z],
            method_return_types => #{bt3826Baz => 'String'}
        }),
        ?assertEqual([bt3826Baz], beamtalk_object_class_read:instance_methods_safe(Pid)),
        ?assertEqual([bt3826Z], beamtalk_object_class_read:instance_variables_safe(Pid)),
        ?assertEqual(
            {ok, 'String'}, beamtalk_class_registry:get_method_return_type(Name, bt3826Baz)
        ),
        ?assert(beamtalk_object_class:has_method(Pid, bt3826Baz)),
        ?assertNot(beamtalk_object_class:has_method(Pid, bt3826Foo))
    after
        gen_server:stop(Pid, normal, 5000)
    end.

%%% ============================================================================
%%% BT-3832: CompiledMethod lookups, class flags and hierarchy docs without
%%% class-to-class blocking calls
%%% ============================================================================

%% `beamtalk_method_resolver:resolve/2` (`Behaviour >>`) returns a full
%% `CompiledMethod` for another class, instance side and class side.
bt3832_method_resolver_no_cross_class_deadlock_test_() ->
    {timeout, 30, fun() ->
        Extra = #{
            instance_methods => #{bt3832Foo => #{block => fun() -> ok end, arity => 0}},
            method_source => #{bt3832Foo => <<"bt3832Foo => 1">>},
            method_signatures => #{bt3832Foo => <<"bt3832Foo -> Integer">>},
            method_docs => #{bt3832Foo => <<"Foo doc.">>}
        },
        Site = fun(Other) ->
            Pid = beamtalk_class_registry:whereis_class(Other),
            Meta = beamtalk_class_object:new_meta(Other, Pid),
            {
                beamtalk_method_resolver:resolve(Other, bt3832Foo),
                beamtalk_method_resolver:resolve(Pid, bt3832Missing),
                beamtalk_method_resolver:resolve(Meta, bt3826Probe),
                beamtalk_method_resolver:resolve(Meta, bt3832Missing)
            }
        end,
        Results = bt3826_two_busy_classes("Resolver", Extra, Site),
        lists:foreach(
            fun({_Name, Outcome}) ->
                ?assertMatch({ok, {_, nil, _, nil}}, Outcome),
                {ok, {Inst, nil, ClassSide, nil}} = Outcome,
                ?assertMatch(
                    #{
                        '__selector__' := bt3832Foo,
                        '__source__' := <<"bt3832Foo => 1">>,
                        '__signature__' := <<"bt3832Foo -> Integer">>,
                        '__doc__' := <<"Foo doc.">>
                    },
                    Inst
                ),
                ?assertMatch(#{'__selector__' := bt3826Probe}, ClassSide)
            end,
            Results
        )
    end}.

%% The published record tracks hot patches, doc updates and the class-side
%% inheritance walk, and equals what the class process itself answers.
bt3832_compiled_method_records_track_class_state_test() ->
    beamtalk_class_registry:ensure_pg_started(),
    SuperName = 'BT3832RecSuper',
    SubName = 'BT3832RecSub',
    {ok, SuperPid} = beamtalk_object_class:start_link(SuperName, #{
        superclass => none,
        module => bt3832_no_module,
        class_methods => #{bt3832Make => #{block => fun(_) -> ok end, arity => 1}},
        class_method_source => #{bt3832Make => <<"class make => 1">>}
    }),
    {ok, SubPid} = beamtalk_object_class:start_link(SubName, #{
        superclass => SuperName,
        module => bt3832_no_module
    }),
    try
        %% Inherited class-side method: ETS walk == the class process's own walk.
        Inherited = beamtalk_object_class_read:compiled_method_safe(SubPid, class, bt3832Make),
        ?assertMatch(
            #{'__selector__' := bt3832Make, '__source__' := <<"class make => 1">>}, Inherited
        ),
        ?assertEqual(
            nil, beamtalk_object_class_read:compiled_method_safe(SubPid, class, bt3832Nope)
        ),
        %% A fun-backed method and a doc update are visible immediately.
        ok = beamtalk_test_class_row:install_instance_fun(
            SuperPid, bt3832Patched, fun(_Self) -> 1 end, <<"p">>
        ),
        ok = gen_server:call(SuperPid, {set_method_doc, bt3832Patched, <<"Patched doc.">>}),
        Patched = beamtalk_method_resolver:resolve(SubPid, bt3832Patched),
        ?assertMatch(
            #{
                '__selector__' := bt3832Patched,
                '__source__' := <<"p">>,
                '__doc__' := <<"Patched doc.">>
            },
            Patched
        ),
        %% Stopping the class drops its records.
        gen_server:stop(SuperPid, normal, 5000),
        ?assertEqual(
            not_found,
            beamtalk_class_metadata:lookup_method_record(SuperName, instance, bt3832Patched)
        ),
        ?assertEqual(#{}, beamtalk_class_metadata:lookup_method_records(SuperName, class))
    after
        [
            try
                gen_server:stop(P, normal, 5000)
            catch
                _:_ -> ok
            end
         || P <- [SubPid, SuperPid]
        ]
    end.

%% The class-flag accessors (`is_sealed`, `is_typed`, `is_abstract`,
%% `is_internal`, `shape_version`) read another class's flags.
bt3832_class_flags_no_cross_class_deadlock_test_() ->
    {timeout, 30, fun() ->
        Extra = #{
            is_sealed => true,
            is_typed => true,
            is_abstract => true,
            is_internal => true,
            shape_version => 3
        },
        Site = fun(Other) ->
            Pid = beamtalk_class_registry:whereis_class(Other),
            {
                beamtalk_object_class:is_sealed(Pid),
                beamtalk_object_class:is_typed(Pid),
                beamtalk_object_class:is_abstract(Pid),
                beamtalk_object_class:is_internal(Pid),
                beamtalk_object_class:shape_version(Pid)
            }
        end,
        Results = bt3826_two_busy_classes("Flags", Extra, Site),
        lists:foreach(
            fun({_Name, Outcome}) ->
                ?assertEqual({ok, {true, true, true, true, 3}}, Outcome)
            end,
            Results
        )
    end}.

%% Flags follow an `update_class` (hot reload) without a call.
bt3832_class_flags_follow_update_class_test() ->
    beamtalk_class_registry:ensure_pg_started(),
    Name = 'BT3832FlagReload',
    {ok, Pid} = beamtalk_object_class:start_link(Name, #{
        superclass => none, module => bt3832_no_module
    }),
    try
        ?assertNot(beamtalk_object_class:is_sealed(Pid)),
        ?assertEqual(1, beamtalk_object_class:shape_version(Pid)),
        {ok, _} = gen_server:call(
            Pid,
            {update_class, #{
                superclass => none,
                module => bt3832_no_module,
                is_sealed => true,
                shape_version => 2
            }}
        ),
        ?assert(beamtalk_object_class:is_sealed(Pid)),
        ?assertEqual(2, beamtalk_object_class:shape_version(Pid))
    after
        gen_server:stop(Pid, normal, 5000)
    end.

%% `beamtalk_hierarchy_docs` (`Beamtalk help:`, REPL `:help`) walks another
%% class's hierarchy from inside a class handler.
bt3832_hierarchy_docs_no_cross_class_deadlock_test_() ->
    {timeout, 30, fun() ->
        Extra = #{
            instance_methods => #{bt3832Foo => #{block => fun() -> ok end, arity => 0}}
        },
        Site = fun(Other) ->
            Pid = beamtalk_class_registry:whereis_class(Other),
            {
                beamtalk_hierarchy_docs:find_defining_class(Pid, bt3832Foo),
                beamtalk_hierarchy_docs:find_defining_class_method(Pid, bt3826Probe),
                maps:keys(beamtalk_hierarchy_docs:collect_flattened_methods(Other, Pid)),
                beamtalk_hierarchy_docs:collect_flattened_class_methods(Other, Pid)
            }
        end,
        Results = bt3826_two_busy_classes("HierDocs", Extra, Site),
        lists:foreach(
            fun({Name, Outcome}) ->
                %% Site(Other) is given the *other* class's name.
                Other =
                    case Name of
                        'BT3826HierDocsA' -> 'BT3826HierDocsB';
                        'BT3826HierDocsB' -> 'BT3826HierDocsA'
                    end,
                ?assertEqual(
                    {ok, {Other, Other, [bt3832Foo], #{bt3826Probe => Other}}},
                    Outcome
                )
            end,
            Results
        )
    end}.

%% BT-4552: restart keeps only the newest dead incarnations' reverse-index
%% rows (8), and never touches a live pid's row.
bt4552_prune_dead_class_pids_caps_dead_rows_test() ->
    beamtalk_class_registry:ensure_pid_table(),
    Name = 'BT4552PruneCap',
    Dead = [
        begin
            P = spawn(fun() -> ok end),
            MRef = monitor(process, P),
            ?awaitMessage({'DOWN', MRef, process, P, _}),
            beamtalk_class_registry:record_class_pid(P, Name),
            P
        end
     || _ <- lists:seq(1, 11)
    ],
    Live = self(),
    beamtalk_class_registry:record_class_pid(Live, Name),
    try
        ok = beamtalk_class_registry:prune_dead_class_pids(Name),
        Kept = [P || P <- Dead, beamtalk_class_registry:class_name_for_pid(P) =:= {ok, Name}],
        ?assertEqual(lists:nthtail(3, lists:sort(Dead)), lists:sort(Kept)),
        ?assertEqual({ok, Name}, beamtalk_class_registry:class_name_for_pid(Live))
    after
        ets:match_delete(beamtalk_class_pids, {'_', Name})
    end.

%% BT-4622: a callback exception is a crash, not a removal. terminate/2 keeps
%% the class's metadata and reverse-index row (as an untrappable kill does),
%% so the class restarts under its own name and a class object holding the
%% dead pid still names it; a deliberate stop then removes it fully. This
%% flips the BT-4552 pin, which expected the row gone and no restart.
bt4622_callback_crash_keeps_class_restartable_test() ->
    beamtalk_class_registry:ensure_pg_started(),
    beamtalk_class_metadata:new(),
    beamtalk_class_registry:ensure_pid_table(),
    Name = 'BT4622CallbackCrash',
    {ok, Pid} = beamtalk_object_class:start(Name, #{
        name => Name,
        module => beamtalk_class_bt,
        superclass => none,
        instance_methods => #{},
        class_methods => #{}
    }),
    ?assertEqual({ok, Name}, beamtalk_class_registry:class_name_for_pid(Pid)),
    MRef = monitor(process, Pid),
    %% No handle_call clause matches: function_clause, then terminate/2.
    ?assertExit(_, gen_server:call(Pid, bt4622_no_such_call)),
    ?awaitMessage({'DOWN', MRef, process, Pid, Reason}),
    ?assertNot(beamtalk_class_registry:is_deliberate_stop(Reason)),
    %% Metadata and the dead pid's row survive the crash.
    ?assertEqual({ok, beamtalk_class_bt}, beamtalk_class_metadata:lookup_module(Name)),
    ?assertEqual({ok, Name}, beamtalk_class_registry:class_name_for_pid(Pid)),
    %% Restart (eager, if a monitor is running, else here) keeps the name
    %% and module; the dead incarnation still names the class.
    {ok, NewPid} = beamtalk_class_registry:restart_class(Name),
    ?assertNotEqual(Pid, NewPid),
    ?assertEqual(NewPid, beamtalk_class_registry:whereis_class(Name)),
    ?assertEqual(beamtalk_class_bt, beamtalk_object_class:module_name(NewPid)),
    ?assertEqual({ok, Name}, beamtalk_class_registry:class_name_for_pid(Pid)),
    ?assertEqual({ok, Name}, beamtalk_class_registry:class_name_for_pid(NewPid)),
    %% A deliberate stop (removeFromSystem) removes the class fully.
    ok = gen_server:stop(NewPid),
    ?assertEqual(not_found, beamtalk_class_metadata:lookup_module(Name)),
    ?assertEqual(not_found, beamtalk_class_registry:class_name_for_pid(Pid)),
    ?assertEqual(not_found, beamtalk_class_registry:class_name_for_pid(NewPid)),
    ?assertMatch({error, _}, beamtalk_class_registry:restart_class(Name)).

%% BT-4622: the deliberate-stop reasons, shared by terminate/2 and
%% beamtalk_class_monitor.
is_deliberate_stop_test() ->
    ?assert(beamtalk_class_registry:is_deliberate_stop(normal)),
    ?assert(beamtalk_class_registry:is_deliberate_stop(shutdown)),
    ?assert(beamtalk_class_registry:is_deliberate_stop({shutdown, removed})),
    ?assertNot(beamtalk_class_registry:is_deliberate_stop(killed)),
    ?assertNot(beamtalk_class_registry:is_deliberate_stop({function_clause, []})),
    ?assertNot(beamtalk_class_registry:is_deliberate_stop(noproc)).

%% BT-4552: a rename moves the kept dead incarnations to the new name.
bt4552_rename_class_pids_moves_rows_test() ->
    beamtalk_class_registry:ensure_pid_table(),
    Old = 'BT4552RenameOld',
    New = 'BT4552RenameNew',
    DeadPid = spawn(fun() -> ok end),
    MRef = monitor(process, DeadPid),
    ?awaitMessage({'DOWN', MRef, process, DeadPid, _}),
    beamtalk_class_registry:record_class_pid(DeadPid, Old),
    %% A live pid naming OldName (restarted mid-rename) keeps its name.
    Live = self(),
    beamtalk_class_registry:record_class_pid(Live, Old),
    try
        ok = beamtalk_class_registry:rename_class_pids(Old, New),
        ?assertEqual({ok, New}, beamtalk_class_registry:class_name_for_pid(DeadPid)),
        ?assertEqual({ok, Old}, beamtalk_class_registry:class_name_for_pid(Live))
    after
        ok = beamtalk_class_registry:forget_class_pids(DeadPid, New),
        ok = beamtalk_class_registry:forget_class_pids(Live, Old)
    end.

%%% ============================================================================
%%% BT-4646: a crashed module-less (ClassBuilder) class is removed, not restarted
%%% ============================================================================

bt4646_builder_class(Name) ->
    bt4646_builder_class(Name, 'Object').

bt4646_builder_class(Name, Super) ->
    beamtalk_class_registry:ensure_pg_started(),
    beamtalk_class_metadata:new(),
    beamtalk_class_registry:ensure_pid_table(),
    InstFun = fun(Self, _Args, State) -> {reply, inst_ok, State, Self} end,
    ClassFun = fun(_ClassSelf) -> class_ok end,
    {ok, Pid} = beamtalk_class_builder:register(#{
        className => Name,
        superclassRef => Super,
        fieldSpecs => #{},
        methodSpecs => #{ping => InstFun},
        classMethods => #{make => ClassFun}
    }),
    Pid.

%% Counts `ClassRemoved` announcements for `Name` via a stand-in
%% `beamtalk_announcements` that forwards each one to the test process.
%%
%% BT-6144: announcements are made by class and registry processes, so one
%% can arrive after `Fun` returns, and a test that does not count them (the
%% rebuild tests) never receives its own. The mock forwards through a relay
%% process; on the way out the relay is stopped (and awaited) and what it
%% already delivered is flushed, so nothing reaches a later test sharing
%% this EUnit process.
bt4646_with_announce_spy(Name, Fun) ->
    Self = self(),
    Relay = spawn(fun() -> bt4646_relay(Self) end),
    RelayRef = monitor(process, Relay),
    Standin =
        case whereis(beamtalk_announcements) of
            undefined ->
                P = spawn(fun() ->
                    receive
                        stop -> ok
                    end
                end),
                register(beamtalk_announcements, P),
                P;
            _ ->
                undefined
        end,
    ok = meck:new(beamtalk_announcements, [passthrough, no_link]),
    ok = meck:expect(beamtalk_announcements, system_announce_running, fun
        ('ClassRemoved', #{className := N}) when N =:= Name ->
            Relay ! {bt4646_removed, N},
            ok;
        (_, _) ->
            ok
    end),
    try
        Fun()
    after
        meck:unload(beamtalk_announcements),
        case Standin of
            undefined ->
                ok;
            _ ->
                unregister(beamtalk_announcements),
                Standin ! stop
        end,
        Relay ! stop,
        receive
            {'DOWN', RelayRef, process, Relay, _} -> ok
        end,
        bt4646_flush_removed()
    end.

bt4646_relay(Owner) ->
    receive
        stop ->
            ok;
        {bt4646_removed, _} = Msg ->
            Owner ! Msg,
            bt4646_relay(Owner)
    end.

bt4646_flush_removed() ->
    receive
        {bt4646_removed, _} -> bt4646_flush_removed()
    after 0 -> ok
    end.

bt4646_assert_removed(Name, Pid) ->
    ?assertEqual(undefined, beamtalk_class_registry:whereis_class(Name)),
    ?assertEqual(not_found, beamtalk_class_metadata:lookup_module(Name)),
    ?assertNot(
        lists:member(Name, [N || {N, _, _} <- beamtalk_class_registry:live_class_entries()])
    ),
    ?assertNot(lists:member(Name, beamtalk_class_registry:all_classes())),
    ?assertNot(sets:is_element(Name, beamtalk_class_registry:loaded_class_names())),
    ?assertEqual(not_found, beamtalk_class_registry:class_name_for_pid(Pid)),
    ?assertEqual([], ets:match_object(beamtalk_class_method_funs, {{Name, '_'}, '_', '_'})).

bt4646_await_down(Pid, MRef) ->
    ?awaitMessage({'DOWN', MRef, process, Pid, Reason}),
    Reason.

bt4646_count_removed(Name, Acc) ->
    receive
        {bt4646_removed, Name} -> bt4646_count_removed(Name, Acc + 1)
    after 200 -> Acc
    end.

%% BT-6144: a spy test that does not count what it announced must not leave the
%% announcements in the shared EUnit process (the rebuild tests do not count).
bt4646_spy_leaves_no_mail_behind_test() ->
    Name = 'BT6144SpyNoMail',
    bt4646_with_announce_spy(Name, fun() ->
        ok = beamtalk_announcements:system_announce_running('ClassRemoved', #{className => Name}),
        ok = beamtalk_announcements:system_announce_running('ClassRemoved', #{className => Name})
    end),
    ?assertEqual([], [M || {bt4646_removed, _} = M <- element(2, process_info(self(), messages))]).

bt4646_module_less_kill_removes_class_test() ->
    Name = 'BT4646KillRemoved',
    bt4646_with_announce_spy(Name, fun() ->
        Pid = bt4646_builder_class(Name),
        ?assertEqual({ok, Name}, beamtalk_class_registry:class_name_for_pid(Pid)),
        MRef = monitor(process, Pid),
        exit(Pid, kill),
        bt4646_await_down(Pid, MRef),
        %% An eager monitor restart may win the race; either way the class is
        %% removed, never restarted.
        Result = beamtalk_class_registry:restart_class(Name),
        ?assert(
            Result =:= {error, {module_less_class_removed, Name}} orelse
                element(1, Result) =:= error
        ),
        ?assertNotMatch({ok, _}, Result),
        bt4646_assert_removed(Name, Pid),
        ?assertEqual(1, bt4646_count_removed(Name, 0)),
        %% A later restart attempt finds nothing to restart and announces nothing.
        ?assertMatch(
            {error, {no_module_for_class, Name}}, beamtalk_class_registry:restart_class(Name)
        ),
        ?assertEqual(0, bt4646_count_removed(Name, 0))
    end).

bt4646_module_less_callback_exception_removes_class_test() ->
    Name = 'BT4646CallbackRemoved',
    bt4646_with_announce_spy(Name, fun() ->
        Pid = bt4646_builder_class(Name),
        MRef = monitor(process, Pid),
        %% No handle_call clause matches: function_clause, then terminate/2.
        ?assertExit(_, gen_server:call(Pid, bt4646_no_such_call)),
        Reason = bt4646_await_down(Pid, MRef),
        ?assertNot(beamtalk_class_registry:is_deliberate_stop(Reason)),
        Result = beamtalk_class_registry:restart_class(Name),
        ?assertNotMatch({ok, _}, Result),
        bt4646_assert_removed(Name, Pid),
        ?assertEqual(1, bt4646_count_removed(Name, 0))
    end).

bt4646_module_less_restart_returns_removed_error_test() ->
    Name = 'BT4646ErrorShape',
    Pid = bt4646_builder_class(Name),
    %% Stop the monitor from racing us: kill, then restart immediately; if the
    %% monitor got there first the class is already gone (no_module_for_class).
    MRef = monitor(process, Pid),
    exit(Pid, kill),
    bt4646_await_down(Pid, MRef),
    case beamtalk_class_registry:restart_class(Name) of
        {error, {module_less_class_removed, Name}} -> ok;
        {error, {no_module_for_class, Name}} -> ok
    end,
    bt4646_assert_removed(Name, Pid).

%% A compiled (module-backed) class restarts exactly as before.
bt4646_compiled_class_still_restarts_test() ->
    beamtalk_class_registry:ensure_pg_started(),
    beamtalk_class_metadata:new(),
    beamtalk_class_registry:ensure_pid_table(),
    Name = 'BT4646CompiledRestart',
    {ok, Pid} = beamtalk_object_class:start(Name, #{
        name => Name,
        module => beamtalk_class_bt,
        superclass => none,
        instance_methods => #{},
        class_methods => #{}
    }),
    MRef = monitor(process, Pid),
    exit(Pid, kill),
    bt4646_await_down(Pid, MRef),
    {ok, NewPid} =
        case beamtalk_class_registry:restart_class(Name) of
            {ok, P} -> {ok, P};
            Other -> Other
        end,
    ?assert(is_process_alive(NewPid)),
    ?assertEqual(NewPid, beamtalk_class_registry:whereis_class(Name)),
    ok = gen_server:stop(NewPid).

%% The removal runs in the caller of restart_class/1. When that caller is an
%% unrelated live class process (lazy recovery from a class method) it must not
%% drop the caller from class enumeration (`all_classes/0`).
bt4646_removal_does_not_evict_caller_from_enumeration_test() ->
    Builder = 'BT4646CrashedBuilder',
    BuilderPid = bt4646_builder_class(Builder),
    %% Keep the eager monitor out of the race so the helper does the removal.
    ok = beamtalk_class_monitor:unwatch(Builder),
    MRef = monitor(process, BuilderPid),
    exit(BuilderPid, kill),
    bt4646_await_down(BuilderPid, MRef),
    Parent = self(),
    {Helper, HRef} = spawn_monitor(fun() ->
        ok = beamtalk_test_class_row:insert('BT4646Caller', undefined, [], 'Object', false),
        ok = beamtalk_class_registry:record_class_pid(self(), 'BT4646Caller'),
        Result = beamtalk_class_registry:restart_class(Builder),
        Parent !
            {bt4646_done, Result, lists:member(self(), beamtalk_class_registry:all_classes())},
        receive
            stop -> ok
        end
    end),
    ?awaitMessage({bt4646_done, Result, InGroup}),
    ?assertEqual({error, {module_less_class_removed, Builder}}, Result),
    ?assert(InGroup),
    Helper ! stop,
    erlang:demonitor(HRef, [flush]),
    ok = beamtalk_test_wait:dead(Helper, 5000),
    beamtalk_class_registry:forget_class_pids(Helper, 'BT4646Caller'),
    beamtalk_test_class_row:delete('BT4646Caller').

%% BT-4794: a class rebuilt under the same name between the removal's re-check
%% and its deletes must stay registered. The rebuild is injected right after the
%% removal reads the dead owner from the metadata row (the last step before the
%% deletes), so it lands exactly in the window.
bt4794_rebuild_during_removal_stays_registered_test() ->
    bt4794_rebuild_at(beamtalk_class_metadata, lookup_owner, after_call).

%% The rebuild lands before the removal reads the owner: the name is registered
%% before `init/1` writes the row, so the live pid is what the read returns.
bt4794_rebuild_before_owner_read_stays_registered_test() ->
    bt4794_rebuild_at(beamtalk_class_metadata, lookup_owner, before_call).

%% The rebuild lands after the claim was won, before any dependent is dropped
%% (the flag step is the first one).
bt4794_rebuild_after_claim_stays_registered_test() ->
    bt4794_rebuild_at(beamtalk_class_shadow_flags, clear_if_owner, before_call).

%% The rebuild uses another superclass: the claimed row's old subclass edge
%% must not outlive the superseded teardown.
bt4794_rebuild_after_claim_other_superclass_drops_old_edge_test() ->
    bt4794_rebuild_at(beamtalk_class_shadow_flags, clear_if_owner, before_call, 'Value'),
    ?assertNot(
        lists:member(
            'BT4794Rebuilt_clear_if_owner_before_call_Value',
            beamtalk_class_metadata:match_subclasses('Object')
        )
    ).

bt4794_rebuild_at(Mod, Fun, When) ->
    bt4794_rebuild_at(Mod, Fun, When, 'Object').

bt4794_rebuild_at(Mod, Fun, When, Super) ->
    Name = list_to_atom(
        "BT4794Rebuilt_" ++ atom_to_list(Fun) ++ "_" ++ atom_to_list(When) ++
            case Super of
                'Object' -> "";
                _ -> "_" ++ atom_to_list(Super)
            end
    ),
    bt4646_with_announce_spy(Name, fun() ->
        OldPid = bt4646_builder_class(Name),
        %% Keep the eager monitor out of the race so this process does the removal.
        ok = beamtalk_class_monitor:unwatch(Name),
        MRef = monitor(process, OldPid),
        exit(OldPid, kill),
        bt4646_await_down(OldPid, MRef),
        Test = self(),
        Rebuild = fun() ->
            NewPid = bt4646_builder_class(Name, Super),
            ok = beamtalk_class_monitor:unwatch(Name),
            Test ! {bt4794_rebuilt, NewPid}
        end,
        ok = meck:new(Mod, [passthrough, no_link]),
        Hook = fun(Args) ->
            Fire =
                self() =:= Test andalso hd(Args) =/= undefined andalso
                    (Mod =/= beamtalk_class_shadow_flags orelse
                        (hd(Args) =:= runtime_fun andalso hd(tl(Args)) =:= Name)) andalso
                    (Mod =/= beamtalk_class_metadata orelse Args =:= [Name]) andalso
                    (get({bt4794_fired, Name}) =:= undefined),
            case Fire andalso When =:= before_call of
                true ->
                    put({bt4794_fired, Name}, true),
                    Rebuild();
                false ->
                    ok
            end,
            Result = meck:passthrough(Args),
            case Fire andalso When =:= after_call of
                true ->
                    put({bt4794_fired, Name}, true),
                    Rebuild();
                false ->
                    ok
            end,
            Result
        end,
        case Mod of
            beamtalk_class_metadata ->
                ok = meck:expect(Mod, Fun, fun(N) -> Hook([N]) end);
            beamtalk_class_shadow_flags ->
                ok = meck:expect(Mod, Fun, fun(T, N, O) -> Hook([T, N, O]) end)
        end,
        try
            Result = beamtalk_class_registry:restart_class(Name),
            NewPid =
                begin
                    ?awaitMessage({bt4794_rebuilt, P}, 0),
                    P
                end,
            ?assertEqual({ok, NewPid}, Result),
            ?assertEqual(NewPid, beamtalk_class_registry:whereis_class(Name)),
            ?assertMatch({ok, _}, beamtalk_class_metadata:lookup_module(Name)),
            ?assertEqual({ok, NewPid}, beamtalk_class_metadata:lookup_owner(Name)),
            ?assertEqual({ok, Name}, beamtalk_class_registry:class_name_for_pid(NewPid)),
            ?assert(sets:is_element(Name, beamtalk_class_registry:loaded_class_names())),
            ?assertEqual(0, bt4646_count_removed(Name, 0)),
            ok = gen_server:stop(NewPid)
        after
            meck:unload(Mod)
        end
    end).

%%% BT-4808: the dependents of the claimed row carry the owner pid, so a class
%%% rebuilt under the same name inside a cleanup step keeps its funs, method
%%% records, flags and subclass edge.

%% The rebuild is injected at the first dependent step of the teardown (the
%% flag step runs first), i.e. after the row claim and before every delete of
%% a fun, method record, flag and edge: each of those deletes then runs against
%% the rebuilt class's entries and must leave them.
bt4808_rebuild_inside_cleanup_keeps_dependents_test() ->
    bt4808_rebuild_inside_cleanup('BT4808Inside', 'Object').

%% Same, rebuilt under another superclass: the old edge goes, the new stays.
bt4808_rebuild_inside_cleanup_other_superclass_test() ->
    bt4808_rebuild_inside_cleanup('BT4808InsideValue', 'Value').

bt4808_rebuild_inside_cleanup(Name, Super) ->
    bt4646_with_announce_spy(Name, fun() ->
        OldPid = bt4808_builder_class(Name, 'Object'),
        ?assert(beamtalk_class_shadow_flags:is_set(runtime_fun, Name)),
        ok = beamtalk_class_monitor:unwatch(Name),
        MRef = monitor(process, OldPid),
        exit(OldPid, kill),
        bt4646_await_down(OldPid, MRef),
        Test = self(),
        Mod = beamtalk_class_shadow_flags,
        ok = meck:new(Mod, [passthrough, no_link]),
        ok = meck:expect(Mod, clear_if_owner, fun(Kind, N, Owner) ->
            case self() =:= Test andalso Kind =:= runtime_fun andalso N =:= Name of
                true ->
                    case get({bt4808_fired, Name}) of
                        undefined ->
                            put({bt4808_fired, Name}, true),
                            NewPid = bt4808_builder_class(Name, Super),
                            ok = beamtalk_class_monitor:unwatch(Name),
                            Test ! {bt4808_rebuilt, NewPid};
                        _ ->
                            ok
                    end;
                false ->
                    ok
            end,
            meck:passthrough([Kind, N, Owner])
        end),
        try
            Result = beamtalk_class_registry:restart_class(Name),
            NewPid =
                begin
                    ?awaitMessage({bt4808_rebuilt, P}, 0),
                    P
                end,
            ?assertEqual({ok, NewPid}, Result),
            bt4808_assert_dependents_intact(Name, Super, NewPid),
            ok = gen_server:stop(NewPid)
        after
            meck:unload(Mod)
        end
    end).

bt4808_assert_dependents_intact(Name, Super, NewPid) ->
    ?assertEqual({ok, NewPid}, beamtalk_class_metadata:lookup_owner(Name)),
    ?assert(beamtalk_class_metadata:has_runtime_class_methods(Name)),
    ?assertMatch({ok, _}, beamtalk_class_metadata:lookup_class_method_fun(Name, make)),
    ?assertMatch({ok, _}, beamtalk_class_metadata:lookup_method_record(Name, instance, ping)),
    ?assertMatch({ok, _}, beamtalk_class_metadata:lookup_method_record(Name, class, make)),
    ?assert(beamtalk_class_shadow_flags:is_set(runtime_fun, Name)),
    ?assertEqual([Name], [N || N <- beamtalk_class_metadata:match_subclasses(Super), N =:= Name]),
    %% The superclass the rebuild left has no edge from the dead class.
    case Super of
        'Object' ->
            ok;
        _ ->
            ?assertNot(lists:member(Name, beamtalk_class_metadata:match_subclasses('Object')))
    end.

%% A class that dies and is rebuilt before the removal runs (the claim is lost)
%% has the dead owner's leftovers restamped or replaced, never deleted.
bt4808_claim_lost_leaves_rebuilt_dependents_test() ->
    Name = 'BT4808ClaimLost',
    OldPid = bt4808_builder_class(Name, 'Object'),
    ok = beamtalk_class_monitor:unwatch(Name),
    MRef = monitor(process, OldPid),
    exit(OldPid, kill),
    bt4646_await_down(OldPid, MRef),
    NewPid = bt4808_builder_class(Name, 'Object'),
    ok = beamtalk_class_monitor:unwatch(Name),
    ?assertNot(beamtalk_class_metadata:delete_if_owner(Name, OldPid)),
    bt4808_assert_dependents_intact(Name, 'Object', NewPid),
    %% One edge, not one per owner.
    ?assertEqual(
        1, length([N || N <- beamtalk_class_metadata:match_subclasses('Object'), N =:= Name])
    ),
    ok = gen_server:stop(NewPid).

%% The flag step compares and erases under the tag lock `set/3` takes. Hold it,
%% queue the dead owner's clear behind it, and let the rebuild's raise land
%% (as `set/3` does, under the lock) before the clear gets its turn: the clear
%% must re-read under the lock and keep the rebuilt class's flag.
bt4808_flag_clear_rechecks_under_the_tag_lock_test() ->
    Name = 'BT4808FlagRace',
    Tag = beamtalk_class_registry:class_object_tag(Name),
    Dead = spawn(fun() -> ok end),
    beamtalk_test_wait:dead(Dead),
    Live = spawn(fun() ->
        receive
            stop -> ok
        end
    end),
    Key = {beamtalk_class_shadow, runtime_fun, Name},
    persistent_term:put(Key, Dead),
    Test = self(),
    try
        beamtalk_class_shadow_flags:with_tag_lock(Tag, fun() ->
            Clearer = spawn_link(fun() ->
                ok = beamtalk_class_shadow_flags:clear_if_owner(runtime_fun, Name, Dead),
                Test ! bt4808_cleared
            end),
            %% The clearer saw its owner in the flag and now waits for the lock.
            beamtalk_test_wait:until(fun() ->
                lists:member(
                    Clearer,
                    beamtalk_fifo_lock:queue({beamtalk_class_shadow_flags, direct_flag, Tag})
                )
            end),
            persistent_term:put(Key, Live)
        end),
        ?awaitMessage(bt4808_cleared),
        ?assertEqual(Live, persistent_term:get(Key, false)),
        %% And the dead owner's own flag is erased.
        persistent_term:put(Key, Dead),
        ok = beamtalk_class_shadow_flags:clear_if_owner(runtime_fun, Name, Dead),
        ?assertNot(beamtalk_class_shadow_flags:is_set(runtime_fun, Name))
    after
        persistent_term:erase(Key),
        Live ! stop
    end.

%% A rebuild that wins the claim race drops the dead owner's funs and method
%% records it does not redefine (a later removal only matches its own).
bt4808_rebuild_drops_dead_owners_leftover_entries_test() ->
    Name = 'BT4808Orphans',
    Dead = spawn(fun() ->
        ok = beamtalk_test_class_row:insert(Name, undefined, [], 'Object', false),
        beamtalk_class_metadata:put_class_method_fun(Name, gone, #{
            block => fun() -> ok end, arity => 0
        }),
        beamtalk_test_class_row:put_facts(Name, #{
            method_records => #{
                instance => #{},
                class => #{gone => #{info => #{}, source => <<>>, signature => none, doc => none}}
            }
        })
    end),
    beamtalk_test_wait:dead(Dead),
    ?assertMatch({ok, _}, beamtalk_class_metadata:lookup_method_record(Name, class, gone)),
    ok = beamtalk_test_class_row:insert(Name, undefined, [], 'Object', false),
    ?assertEqual([], ets:match_object(beamtalk_class_method_funs, {{Name, '_'}, '_', '_'})),
    ?assertEqual(not_found, beamtalk_class_metadata:lookup_method_record(Name, class, gone)),
    true = beamtalk_class_metadata:delete_if_owner(Name, self()).

%% A class tearing itself down whose row is already gone still drops what it
%% stamped (funs, records, flags, edge); a row naming another owner is left.
bt4808_delete_if_owner_without_row_drops_own_dependents_test() ->
    Name = 'BT4808NoRow',
    Pid = bt4808_builder_class(Name, 'Object'),
    ok = beamtalk_class_monitor:unwatch(Name),
    %% White-box on purpose: removes the class row directly to reach the "row already gone" teardown path.
    true = ets:delete(beamtalk_class_metadata, Name),
    ?assertNot(beamtalk_class_metadata:delete_if_owner(Name, Pid)),
    ?assertEqual([], ets:match_object(beamtalk_class_method_funs, {{Name, '_'}, '_', '_'})),
    ?assertNot(beamtalk_class_shadow_flags:is_set(runtime_fun, Name)),
    ?assertNot(lists:member(Name, beamtalk_class_metadata:match_subclasses('Object'))),
    gen_server:stop(Pid).

%% `call_rename_class` copies the process-bound selector list (and the rest)
%% from the old name. A class defined under the old name between the unregister and
%% the copy must not supply them. The interloper's define starts while the renaming
%% class is parked at `publish_class` (just after the old name is released); since
%% BT-6520 its first start waits for the rename before it publishes anything, so the
%% facts come from the renaming class itself and the interloper's own fact stays its own.
bt4808_rename_copies_its_own_facts_not_a_same_name_class_test() ->
    Old = 'BT4808RenameOld',
    New = 'BT4808RenameNew',
    Pid = bt4808_builder_class(Old, 'Object'),
    ok = beamtalk_class_monitor:unwatch(Old),
    ok = beamtalk_test_class_row:put_facts(Old, #{process_bound_selectors => [ping]}),
    Test = self(),
    ok = meck:new(beamtalk_class_publish, [passthrough, no_link]),
    ok = meck:expect(beamtalk_class_publish, publish_class, fun(Mode, View, Meta, Explicit, Xref) ->
        case maps:get(name, View) =:= New andalso self() =:= Pid of
            true ->
                Test ! {bt4808_parked, self()},
                ?awaitMessage(bt4808_go);
            false ->
                ok
        end,
        meck:passthrough([Mode, View, Meta, Explicit, Xref])
    end),
    try
        Renamer = spawn_link(fun() ->
            Test ! {bt4808_renamed, beamtalk_object_class:rename(Old, New)}
        end),
        Parked =
            begin
                ?awaitMessage({bt4808_parked, P}),
                P
            end,
        %% The old name is free now: a define of it waits for the rename (BT-6520).
        Definer = spawn_link(fun() ->
            Test ! {bt4808_defined, bt4808_builder_class(Old, 'Object')}
        end),
        ok = beamtalk_test_wait:until(fun() -> beamtalk_test_class_row:awaits_rename(Old) end),
        ?assert(is_process_alive(Definer)),
        Parked ! bt4808_go,
        ?awaitMessage({bt4808_renamed, Result}),
        ?assertEqual({ok, Pid}, Result),
        ?awaitMessage({bt4808_defined, Interloper}),
        ok = beamtalk_class_monitor:unwatch(Old),
        ok = beamtalk_test_class_row:put_facts(Old, #{process_bound_selectors => [make]}),
        ?assertEqual({ok, [ping]}, beamtalk_class_metadata:lookup_process_bound_selectors(New)),
        %% And the same-name class keeps its own row and fact.
        ?assertEqual({ok, Interloper}, beamtalk_class_metadata:lookup_owner(Old)),
        ?assertEqual({ok, [make]}, beamtalk_class_metadata:lookup_process_bound_selectors(Old)),
        _ = Renamer,
        ok = gen_server:stop(Interloper),
        ok = gen_server:stop(Pid)
    after
        meck:unload(beamtalk_class_publish)
    end.

%% BT-6486: two renames in flight. `Old -> New` is parked at `publish_class`, just after
%% it released `Old`. A second class `Other` is renamed to the free `Old` meanwhile, which
%% writes the record `Other -> Old`. The first rename must not move that record on to `New`:
%% it moves only the records that led to `Old` when it started (`Earlier -> Old`), and only
%% while they still do: a class that registers `Earlier` meanwhile ends that record, and the
%% rename must not write it back.
bt6486_two_renames_move_only_their_own_records_test() ->
    Old = 'BT6486RenameOld',
    New = 'BT6486RenameNew',
    Other = 'BT6486RenameOther',
    Earlier = 'BT6486RenameEarlier',
    Pid = bt4808_builder_class(Old, 'Object'),
    OtherPid = bt4808_builder_class(Other, 'Object'),
    ok = beamtalk_class_monitor:unwatch(Old),
    ok = beamtalk_class_monitor:unwatch(Other),
    ok = beamtalk_class_registry:record_rename(Earlier, Old),
    Test = self(),
    ok = meck:new(beamtalk_class_publish, [passthrough, no_link]),
    ok = meck:expect(beamtalk_class_publish, publish_class, fun(Mode, View, Meta, Explicit, Xref) ->
        case maps:get(name, View) =:= New andalso self() =:= Pid of
            true ->
                Test ! {bt6486_parked, self()},
                ?awaitMessage(bt6486_go);
            false ->
                ok
        end,
        meck:passthrough([Mode, View, Meta, Explicit, Xref])
    end),
    try
        Renamer = spawn_link(fun() ->
            Test ! {bt6486_renamed, beamtalk_object_class:rename(Old, New)}
        end),
        Parked =
            begin
                ?awaitMessage({bt6486_parked, P}),
                P
            end,
        %% `Old` is free: the second rename takes it, and writes its record.
        ?assertEqual({ok, OtherPid}, beamtalk_object_class:rename(Other, Old)),
        ?assertEqual({ok, Old}, beamtalk_class_registry:current_name(Other)),
        %% A class registers `Earlier`, which ends the record `Earlier -> Old`.
        EarlierPid = bt4808_builder_class(Earlier, 'Object'),
        ok = beamtalk_class_monitor:unwatch(Earlier),
        Parked ! bt6486_go,
        ?awaitMessage({bt6486_renamed, Result}),
        ?assertEqual({ok, Pid}, Result),
        %% The record of the second rename still leads to the class that holds `Old`.
        ?assertEqual({ok, Old}, beamtalk_class_registry:current_name(Other)),
        %% The record the first rename started with stays dropped: it does not come back
        %% once the class that took `Earlier` is removed.
        ?assertEqual({ok, Earlier}, beamtalk_class_registry:current_name(Earlier)),
        ok = gen_server:stop(EarlierPid),
        ?assertEqual(not_found, beamtalk_class_registry:current_name(Earlier)),
        _ = Renamer,
        ok = gen_server:stop(OtherPid),
        ok = gen_server:stop(Pid)
    after
        meck:unload(beamtalk_class_publish)
    end.

%% BT-6486: a rename moves the record it saw, not one written again for the same name. The
%% rename `Old -> New` is parked after it released `Old` and took the record `Earlier -> Old`.
%% A class registers `Earlier` (which ends that record), then is renamed to the free `Old`
%% (which writes `Earlier -> Old` again). The parked rename must leave the new record alone.
bt6486_a_rewritten_record_is_not_moved_test() ->
    Old = 'BT6486AbaOld',
    New = 'BT6486AbaNew',
    Earlier = 'BT6486AbaEarlier',
    Pid = bt4808_builder_class(Old, 'Object'),
    ok = beamtalk_class_monitor:unwatch(Old),
    ok = beamtalk_class_registry:record_rename(Earlier, Old),
    Test = self(),
    ok = meck:new(beamtalk_class_publish, [passthrough, no_link]),
    ok = meck:expect(beamtalk_class_publish, publish_class, fun(Mode, View, Meta, Explicit, Xref) ->
        case maps:get(name, View) =:= New andalso self() =:= Pid of
            true ->
                Test ! {bt6486_aba_parked, self()},
                ?awaitMessage(bt6486_aba_go);
            false ->
                ok
        end,
        meck:passthrough([Mode, View, Meta, Explicit, Xref])
    end),
    try
        Renamer = spawn_link(fun() ->
            Test ! {bt6486_aba_renamed, beamtalk_object_class:rename(Old, New)}
        end),
        Parked =
            begin
                ?awaitMessage({bt6486_aba_parked, P}),
                P
            end,
        EarlierPid = bt4808_builder_class(Earlier, 'Object'),
        ok = beamtalk_class_monitor:unwatch(Earlier),
        ?assertEqual({ok, EarlierPid}, beamtalk_object_class:rename(Earlier, Old)),
        ?assertEqual({ok, Old}, beamtalk_class_registry:current_name(Earlier)),
        Parked ! bt6486_aba_go,
        ?awaitMessage({bt6486_aba_renamed, Result}),
        ?assertEqual({ok, Pid}, Result),
        %% `Earlier` still leads to the class that holds `Old`, not to the one moved to `New`.
        ?assertEqual({ok, Old}, beamtalk_class_registry:current_name(Earlier)),
        _ = Renamer,
        ok = gen_server:stop(EarlierPid),
        ok = gen_server:stop(Pid)
    after
        meck:unload(beamtalk_class_publish)
    end.

%% BT-6492: an `update_class/2` of the class a rename is moving. The rename `Old -> New` is
%% parked at `publish_class`, after it released `Old` and before it holds `New`: the class
%% is alive with no registered name. The update waits for the rename (it is parked on the
%% rename's mark, `beamtalk_class_removal:await_mark/3`) and
%% answers as if it ran after: the class is not at `Old` any more, `class_not_found`, and
%% not `class_unavailable ... unregistered_alive`.
bt6492_update_class_waits_for_rename_test() ->
    Old = 'BT6492RenameOld',
    New = 'BT6492RenameNew',
    Pid = bt4808_builder_class(Old, 'Object'),
    ok = beamtalk_class_monitor:unwatch(Old),
    Test = self(),
    ok = meck:new(beamtalk_class_publish, [passthrough, no_link]),
    ok = meck:expect(beamtalk_class_publish, publish_class, fun(Mode, View, Meta, Explicit, Xref) ->
        case maps:get(name, View) =:= New andalso self() =:= Pid of
            true ->
                Test ! {bt6492_parked, self()},
                ?awaitMessage(bt6492_go);
            false ->
                ok
        end,
        meck:passthrough([Mode, View, Meta, Explicit, Xref])
    end),
    try
        _Renamer = spawn_link(fun() ->
            Test ! {bt6492_renamed, beamtalk_object_class:rename(Old, New)}
        end),
        ?awaitMessage({bt6492_parked, Parked}),
        Updater = spawn_link(fun() ->
            Test ! {bt6492_updated, beamtalk_object_class:update_class(Old, #{name => Old})}
        end),
        %% The update has met the window and is waiting for it to close.
        ok = beamtalk_test_wait:until(fun() ->
            erlang:process_info(Updater, current_function) =:=
                {current_function, {beamtalk_class_removal, wait_for_mark, 4}}
        end),
        Parked ! bt6492_go,
        ?awaitMessage({bt6492_renamed, Renamed}),
        ?assertEqual({ok, Pid}, Renamed),
        ?awaitMessage({bt6492_updated, Updated}),
        ?assertEqual({error, {class_not_found, Old}}, Updated),
        ok = gen_server:stop(Pid)
    after
        meck:unload(beamtalk_class_publish)
    end.

%% BT-6501: a send's resolve (`ensure_available/1`) and a by-name read (`recover_class/1`,
%% `ensure_class/1`) of the class a rename is moving. The rename `Old -> New` is parked at
%% `publish_class`, after it released `Old` and before it holds `New`. Each reader waits for the
%% rename and answers as if it ran after: `Old` is not a class any more (`undefined`,
%% `not_registered`), never `unregistered_alive` and never a raise of `class_unavailable`.
bt6501_readers_wait_for_rename_test() ->
    Old = 'BT6501RenameOld',
    New = 'BT6501RenameNew',
    Pid = bt4808_builder_class(Old, 'Object'),
    ok = beamtalk_class_monitor:unwatch(Old),
    Test = self(),
    ok = meck:new(beamtalk_class_publish, [passthrough, no_link]),
    ok = meck:expect(beamtalk_class_publish, publish_class, fun(Mode, View, Meta, Explicit, Xref) ->
        case maps:get(name, View) =:= New andalso self() =:= Pid of
            true ->
                Test ! {bt6501_parked, self()},
                ?awaitMessage(bt6501_go);
            false ->
                ok
        end,
        meck:passthrough([Mode, View, Meta, Explicit, Xref])
    end),
    try
        _Renamer = spawn_link(fun() ->
            Test ! {bt6501_renamed, beamtalk_object_class:rename(Old, New)}
        end),
        ?awaitMessage({bt6501_parked, Parked}),
        Readers = [
            {recover, fun() -> beamtalk_class_registry:recover_class(Old) end},
            {ensure_class, fun() -> beamtalk_class_registry:ensure_class(Old) end},
            {ensure_available, fun() ->
                try
                    beamtalk_class_registry:ensure_available(Old)
                catch
                    Class:Reason -> {raised, Class, Reason}
                end
            end}
        ],
        Spawned = [
            {Tag, spawn_link(fun() -> Test ! {bt6501_read, Tag, Read()} end)}
         || {Tag, Read} <- Readers
        ],
        %% Every reader has met the window and is waiting for it to close.
        ok = beamtalk_test_wait:until(fun() ->
            lists:all(
                fun({_Tag, Reader}) ->
                    erlang:process_info(Reader, current_function) =:=
                        {current_function, {beamtalk_class_removal, wait_for_mark, 4}}
                end,
                Spawned
            )
        end),
        Parked ! bt6501_go,
        ?awaitMessage({bt6501_renamed, Renamed}),
        ?assertEqual({ok, Pid}, Renamed),
        ?awaitMessage({bt6501_read, recover, Recovered}),
        ?assertEqual({error, not_registered}, Recovered),
        ?awaitMessage({bt6501_read, ensure_class, Ensured}),
        ?assertEqual(undefined, Ensured),
        ?awaitMessage({bt6501_read, ensure_available, Available}),
        ?assertEqual(undefined, Available),
        ?assertEqual({ok, New}, beamtalk_class_registry:current_name(Old)),
        ok = gen_server:stop(Pid)
    after
        meck:unload(beamtalk_class_publish)
    end.

%% BT-6501: a by-name read that answers from the row (`ensure_available_for_row/1`) does not
%% wait for a rename in flight: the row is still the class's, so the answer is that of before
%% the rename and comes at once, while the rename is parked.
bt6501_row_reads_do_not_wait_for_rename_test() ->
    Old = 'BT6501RowOld',
    New = 'BT6501RowNew',
    Pid = bt4808_builder_class(Old, 'Object'),
    ok = beamtalk_class_monitor:unwatch(Old),
    Test = self(),
    ok = meck:new(beamtalk_class_publish, [passthrough, no_link]),
    ok = meck:expect(beamtalk_class_publish, publish_class, fun(Mode, View, Meta, Explicit, Xref) ->
        case maps:get(name, View) =:= New andalso self() =:= Pid of
            true ->
                Test ! {bt6501_row_parked, self()},
                ?awaitMessage(bt6501_row_go);
            false ->
                ok
        end,
        meck:passthrough([Mode, View, Meta, Explicit, Xref])
    end),
    try
        _Renamer = spawn_link(fun() ->
            Test ! {bt6501_row_renamed, beamtalk_object_class:rename(Old, New)}
        end),
        ?awaitMessage({bt6501_row_parked, Parked}),
        ?assertEqual(undefined, beamtalk_class_registry:ensure_available_for_row(Old)),
        ?assertMatch({ok, _}, beamtalk_class_metadata:lookup_module(Old)),
        Parked ! bt6501_row_go,
        ?awaitMessage({bt6501_row_renamed, Renamed}),
        ?assertEqual({ok, Pid}, Renamed),
        ok = gen_server:stop(Pid)
    after
        meck:unload(beamtalk_class_publish)
    end.

%% BT-6501: a rename clears only its own mark. A class that took the old name while the rename
%% was finishing, and began a rename of its own, keeps the mark it wrote.
bt6501_clear_renaming_keeps_another_marks_test() ->
    Name = 'BT6501MarkOwner',
    beamtalk_class_registry:ensure_pid_table(),
    First = spawn_link(fun() -> ?awaitMessage(bt6501_stop) end),
    Second = spawn_link(fun() -> ?awaitMessage(bt6501_stop) end),
    try
        ok = beamtalk_class_registry:mark_renaming(Name, First),
        ok = beamtalk_class_registry:mark_renaming(Name, Second),
        ok = beamtalk_class_registry:clear_renaming(Name, First),
        %% White-box: the mark is the registry's own table row; there is no reader of its owner.
        ?assertEqual([{Name, Second}], ets:lookup(beamtalk_class_renaming, Name)),
        ok = beamtalk_class_registry:clear_renaming(Name, Second),
        %% White-box: as above.
        ?assertEqual([], ets:lookup(beamtalk_class_renaming, Name))
    after
        First ! bt6501_stop,
        Second ! bt6501_stop
    end.

%% BT-6501: the reflection readers that answer from the row (`classDoc`, `classFieldKinds`,
%% `classSourceFile`) do not wait for a rename in flight. With the rename parked at
%% `publish_class` they answer at once, as before the rename: the doc the class had, not the
%% `nil` of a row the finished rename has dropped.
bt6501_reflection_readers_do_not_wait_for_rename_test() ->
    Old = 'BT6501ReflectOld',
    New = 'BT6501ReflectNew',
    beamtalk_class_registry:ensure_pg_started(),
    beamtalk_class_metadata:new(),
    beamtalk_class_registry:ensure_pid_table(),
    {ok, Pid} = beamtalk_class_builder:register(#{
        className => Old,
        superclassRef => 'Object',
        fieldSpecs => #{},
        methodSpecs => #{},
        classMethods => #{},
        classDoc => <<"Reflect doc">>
    }),
    ok = beamtalk_class_monitor:unwatch(Old),
    Self = beamtalk_class_object:new(Old, Pid),
    Before = {
        beamtalk_behaviour_intrinsics:classDoc(Self),
        beamtalk_behaviour_intrinsics:classFieldKinds(Self),
        beamtalk_behaviour_intrinsics:classSourceFile(Self)
    },
    ?assertNotEqual(nil, element(1, Before)),
    Test = self(),
    ok = meck:new(beamtalk_class_publish, [passthrough, no_link]),
    ok = meck:expect(beamtalk_class_publish, publish_class, fun(Mode, View, Meta, Explicit, Xref) ->
        case maps:get(name, View) =:= New andalso self() =:= Pid of
            true ->
                Test ! {bt6501_reflect_parked, self()},
                ?awaitMessage(bt6501_reflect_go);
            false ->
                ok
        end,
        meck:passthrough([Mode, View, Meta, Explicit, Xref])
    end),
    try
        _Renamer = spawn_link(fun() ->
            Test ! {bt6501_reflect_renamed, beamtalk_object_class:rename(Old, New)}
        end),
        ?awaitMessage({bt6501_reflect_parked, Parked}),
        _Reader = spawn_link(fun() ->
            Test !
                {
                    bt6501_reflect_read,
                    {
                        beamtalk_behaviour_intrinsics:classDoc(Self),
                        beamtalk_behaviour_intrinsics:classFieldKinds(Self),
                        beamtalk_behaviour_intrinsics:classSourceFile(Self)
                    }
                }
        end),
        %% Well under the registry's one-second rename wait: the readers did not wait.
        ?awaitMessage({bt6501_reflect_read, During}, 500),
        ?assertEqual(Before, During),
        Parked ! bt6501_reflect_go,
        ?awaitMessage({bt6501_reflect_renamed, Renamed}),
        ?assertEqual({ok, Pid}, Renamed),
        ok = gen_server:stop(Pid)
    after
        meck:unload(beamtalk_class_publish)
    end.

%% BT-6494: a class killed between `rename/2`'s look-up and its call. The call finds a dead
%% pid (`noproc`); the rename resolves again and the class, which has no module to restart
%% from, is gone (`update_class/2`'s documented answer for that case). The caller gets an
%% answer, never an exit.
bt6494_rename_of_killed_class_answers_gone_test() ->
    Old = 'BT6494RenameOld',
    New = 'BT6494RenameNew',
    Pid = bt4808_builder_class(Old, 'Object'),
    ok = beamtalk_class_monitor:unwatch(Old),
    Killed = counters:new(1, []),
    ok = meck:new(beamtalk_class_registry, [passthrough, no_link]),
    ok = meck:expect(beamtalk_class_registry, recover_class, fun(Name) ->
        Answer = meck:passthrough([Name]),
        case Name =:= Old andalso counters:get(Killed, 1) =:= 0 of
            true ->
                counters:add(Killed, 1, 1),
                Ref = erlang:monitor(process, Pid),
                exit(Pid, kill),
                ?awaitMessage({'DOWN', Ref, process, Pid, _});
            false ->
                ok
        end,
        Answer
    end),
    try
        ?assertEqual(
            {error, {class_unavailable, Old, {module_less_class_removed, Old}}},
            beamtalk_object_class:rename(Old, New)
        ),
        ?assertEqual(1, counters:get(Killed, 1))
    after
        meck:unload(beamtalk_class_registry)
    end.

bt4808_builder_class(Name, Super) ->
    beamtalk_class_registry:ensure_pg_started(),
    beamtalk_class_metadata:new(),
    beamtalk_class_registry:ensure_pid_table(),
    InstFun = fun(Self, _Args, State) -> {reply, inst_ok, State, Self} end,
    ClassFun = fun(_ClassSelf) -> class_ok end,
    {ok, Pid} = beamtalk_class_builder:register(#{
        className => Name,
        superclassRef => Super,
        fieldSpecs => #{},
        methodSpecs => #{ping => InstFun},
        classMethods => #{make => ClassFun}
    }),
    Pid.

bt4794_delete_if_owner_only_deletes_matching_owner_test() ->
    Name = 'BT4794DeleteIfOwner',
    Other = spawn(fun() ->
        receive
            stop -> ok
        end
    end),
    ok = beamtalk_test_class_row:insert(Name, undefined, [], 'Object', false),
    {ok, Owner} = beamtalk_class_metadata:lookup_owner(Name),
    ?assertEqual(self(), Owner),
    ?assertNot(beamtalk_class_metadata:delete_if_owner(Name, Other)),
    ?assertMatch({ok, _}, beamtalk_class_metadata:lookup_owner(Name)),
    ?assert(beamtalk_class_metadata:delete_if_owner(Name, Owner)),
    ?assertEqual(not_found, beamtalk_class_metadata:lookup_owner(Name)),
    %% Idempotent once the row is gone.
    ?assertNot(beamtalk_class_metadata:delete_if_owner(Name, Owner)),
    Other ! stop.

%%% ============================================================================
%%% BT-4758: memoised class_object_tag/1 and change-only snapshot writes
%%% ============================================================================

bt4758_class_object_tag_memoised_test() ->
    Name = 'BT4758TagProbe',
    Expected = list_to_atom("BT4758TagProbe class"),
    ?assertEqual(Expected, beamtalk_class_registry:class_object_tag(Name)),
    %% Second call is served from the memo and answers the same atom.
    ?assertEqual(Expected, beamtalk_class_registry:class_object_tag(Name)),
    ?assertEqual(
        Expected,
        persistent_term:get({beamtalk_class_registry, class_object_tag, Name})
    ).

%% ADR 0153 Phase 3e: the class-state snapshot rows are gone. A class has no
%% state of its own, so the registry exports no snapshot API and no
%% `beamtalk_class_state_snapshot` table exists after the runtime boots.
snapshot_rows_removed_test() ->
    Exports = beamtalk_class_registry:module_info(exports),
    [
        ?assertEqual(false, lists:keymember(F, 1, Exports))
     || F <- [
            ensure_class_state_table,
            record_class_state_snapshot,
            record_class_state_snapshot_if_changed,
            class_state_snapshot_lookup,
            forget_class_state_snapshot
        ]
    ],
    ?assertEqual(undefined, ets:info(beamtalk_class_state_snapshot)).

%% BT-6544: a rename of a superclass carries its subclasses and its `uses:` list. Before the
%% fix the subclass's row and process still named the old superclass, so `direct_subclasses/1`,
%% `all_subclasses/1` and `inherits_from/2` of the new name answered nothing, an inherited
%% send to the subclass was not understood, and the `uses:` list stayed under the old name.
bt6544_rename_carries_subclasses_and_uses_test() ->
    Old = 'BT6544RenameOld',
    New = 'BT6544RenameNew',
    Sub = 'BT6544RenameSub',
    SubSub = 'BT6544RenameSubSub',
    Proto = 'BT6544RenameProto',
    ok = beamtalk_protocol_registry:init(),
    Pid = bt6544_class(Old, 'Object', #{ping => fun(_Self) -> pong end}),
    SubPid = bt6544_class(Sub, Old, #{}),
    SubSubPid = bt6544_class(SubSub, Sub, #{}),
    ok = beamtalk_protocol_registry:register_uses(Old, [Proto]),
    try
        ?assertEqual({ok, Pid}, beamtalk_object_class:rename(Old, New)),
        ?assertEqual({ok, New}, beamtalk_class_metadata:lookup_superclass(Sub)),
        ?assertEqual([Sub], beamtalk_class_registry:direct_subclasses(New)),
        ?assertEqual([Sub, SubSub], beamtalk_class_registry:all_subclasses(New)),
        ?assertEqual([], beamtalk_class_registry:direct_subclasses(Old)),
        ?assert(beamtalk_class_registry:inherits_from(Sub, New)),
        ?assert(beamtalk_class_registry:inherits_from(SubSub, New)),
        ?assertEqual(New, beamtalk_object_class:superclass(SubPid)),
        %% `ping` is defined only on the renamed class.
        ?assertMatch(
            {reply, pong, _}, beamtalk_dispatch:lookup(ping, [], bt6544_self, #{}, SubSub)
        ),
        ?assertEqual([Proto], beamtalk_protocol_registry:used_protocols(New)),
        ?assertEqual([], beamtalk_protocol_registry:used_protocols(Old)),
        ?assertEqual([New], beamtalk_protocol_registry:users_of(Proto)),
        %% The subclass's own process follows too: a later republish of its row (an update
        %% that names no superclass keeps the process's) does not bring the old name back.
        %% The sync makes the renamer's cast handled before the update is sent.
        ok = beamtalk_test_wait:sync(SubPid),
        ?assertMatch({ok, _}, beamtalk_object_class:update_class(Sub, #{instance_methods => #{}})),
        ?assertEqual({ok, New}, beamtalk_class_metadata:lookup_superclass(Sub)),
        ?assertEqual([Sub], beamtalk_class_registry:direct_subclasses(New))
    after
        ok = beamtalk_protocol_registry:unregister_uses(New),
        ok = beamtalk_protocol_registry:unregister_uses(Old),
        lists:foreach(fun beamtalk_test_proc:stop/1, [SubSubPid, SubPid, Pid])
    end.

%% An unwatched ClassBuilder class under `Super` with the value-shaped methods `Methods`.
bt6544_class(Name, Super, Methods) ->
    {ok, Pid} = beamtalk_class_builder:register(#{
        className => Name,
        superclassRef => Super,
        fieldSpecs => #{},
        methodSpecs => Methods
    }),
    ok = beamtalk_class_monitor:unwatch(Name),
    Pid.

%% BT-6544 (review on #6808): a subclass of `Old` whose row lands while the rename is moving
%% the class (after the rename read `Old`'s subclasses, before it dropped `Old`'s row) is
%% re-pointed too. The row is published while the renaming class is parked at `publish_class`,
%% by a start that names its superclass directly (`start_or_update/2`): a ClassBuilder define
%% would wait for the rename instead (BT-6558, below).
bt6544_subclass_defined_inside_the_rename_is_reparented_test() ->
    Old = 'BT6544InsideOld',
    New = 'BT6544InsideNew',
    Sub = 'BT6544InsideSub',
    Pid = bt6544_class(Old, 'Object', #{ping => fun(_Self) -> pong end}),
    Test = self(),
    ok = meck:new(beamtalk_class_publish, [passthrough, no_link]),
    ok = meck:expect(beamtalk_class_publish, publish_class, fun(Mode, View, Meta, Explicit, Xref) ->
        case maps:get(name, View) =:= New andalso self() =:= Pid of
            true ->
                Test ! {bt6544_parked, self()},
                ?awaitMessage(bt6544_go);
            false ->
                ok
        end,
        meck:passthrough([Mode, View, Meta, Explicit, Xref])
    end),
    SubPid =
        try
            _Renamer = spawn_link(fun() ->
                Test ! {bt6544_renamed, beamtalk_object_class:rename(Old, New)}
            end),
            Parked =
                begin
                    ?awaitMessage({bt6544_parked, P}),
                    P
                end,
            {ok, Defined} = beamtalk_class_builder:start_or_update(Sub, #{
                superclass => Old, instance_methods => #{}, class_methods => #{}
            }),
            ok = beamtalk_class_monitor:unwatch(Sub),
            Parked ! bt6544_go,
            ?awaitMessage({bt6544_renamed, Result}),
            ?assertEqual({ok, Pid}, Result),
            Defined
        after
            meck:unload(beamtalk_class_publish)
        end,
    try
        ok = beamtalk_test_wait:sync(SubPid),
        ?assertEqual({ok, New}, beamtalk_class_metadata:lookup_superclass(Sub)),
        ?assertEqual([Sub], beamtalk_class_registry:direct_subclasses(New)),
        ?assertEqual([], beamtalk_class_registry:direct_subclasses(Old)),
        ?assertEqual(New, beamtalk_object_class:superclass(SubPid)),
        ?assertMatch({reply, pong, _}, beamtalk_dispatch:lookup(ping, [], bt6544_self, #{}, Sub))
    after
        lists:foreach(fun beamtalk_test_proc:stop/1, [SubPid, Pid])
    end.

%% BT-6558: a ClassBuilder define whose `superclassRef:` names a class being renamed waits for
%% the rename, then names the renamed class. The rename is parked after its second re-point
%% pass (at the class monitor's `unwatch/1` of the old name), and `Sub` is defined meanwhile.
%% Before the fix the define did not wait: `Sub`'s row landed after both passes naming `Old`,
%% and the unrelated `Old` defined next became its superclass.
bt6558_subclass_define_waits_for_superclass_rename_test() ->
    Old = 'BT6558Old',
    New = 'BT6558New',
    Sub = 'BT6558Sub',
    Pid = bt6544_class(Old, 'Object', #{ping => fun(_Self) -> pong end}),
    Test = self(),
    ok = meck:new(beamtalk_class_monitor, [passthrough, no_link]),
    ok = meck:expect(beamtalk_class_monitor, unwatch, fun(Name) ->
        case Name =:= Old andalso self() =:= Pid of
            true ->
                Test ! {bt6558_parked, self()},
                ?awaitMessage(bt6558_go);
            false ->
                ok
        end,
        meck:passthrough([Name])
    end),
    SubPid =
        try
            _Renamer = spawn_link(fun() ->
                Test ! {bt6558_renamed, beamtalk_object_class:rename(Old, New)}
            end),
            Parked =
                begin
                    ?awaitMessage({bt6558_parked, P}),
                    P
                end,
            Definer = spawn_link(fun() ->
                Test !
                    {bt6558_defined,
                        beamtalk_class_builder:register(#{
                            className => Sub,
                            superclassRef => Old,
                            fieldSpecs => #{},
                            methodSpecs => #{}
                        })}
            end),
            %% The define is waiting for the rename (it registered with the rename's waiters),
            %% or, before the fix, it has already answered.
            beamtalk_test_wait:until(fun() ->
                not is_process_alive(Definer) orelse bt6558_waits_for_rename(Old, Definer)
            end),
            Parked ! bt6558_go,
            ?awaitMessage({bt6558_renamed, Renamed}),
            ?assertEqual({ok, Pid}, Renamed),
            ?awaitMessage({bt6558_defined, Defined}),
            {ok, Defined1} = Defined,
            Defined1
        after
            meck:unload(beamtalk_class_monitor)
        end,
    ok = beamtalk_class_monitor:unwatch(Sub),
    %% An unrelated class takes the old name after the rename.
    Unrelated = bt6544_class(Old, 'Object', #{}),
    try
        ?assertEqual({ok, New}, beamtalk_class_metadata:lookup_superclass(Sub)),
        ?assertEqual(New, beamtalk_object_class:superclass(SubPid)),
        ?assertEqual([Sub], beamtalk_class_registry:direct_subclasses(New)),
        ?assertEqual([], beamtalk_class_registry:direct_subclasses(Old)),
        %% `ping` is defined only on the renamed class.
        ?assertMatch({reply, pong, _}, beamtalk_dispatch:lookup(ping, [], bt6558_self, #{}, Sub))
    after
        lists:foreach(fun beamtalk_test_proc:stop/1, [SubPid, Unrelated, Pid])
    end.

%% Whether `Waiter` waits for a rename of `Name` (`beamtalk_class_removal:await_mark/3`).
bt6558_waits_for_rename(Name, Waiter) ->
    %% White-box: the rename's waiters table is the only sign a define is parked in its wait.
    ets:whereis(beamtalk_class_removal_waiters) =/= undefined andalso
        lists:keymember(
            Waiter, 2, ets:lookup(beamtalk_class_removal_waiters, {rename, Name})
        ).
