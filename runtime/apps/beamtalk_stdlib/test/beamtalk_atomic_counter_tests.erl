%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_atomic_counter_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
EUnit tests for beamtalk_atomic_counter module.

Tests cover every class and instance method (success, stale, type error), the
64-bit range, that `new/1` leaves nothing owned by its caller (ADR 0167 §4),
and counters an older runtime made as one named ETS table each.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-define(C, beamtalk_atomic_counter).
-define(MAX, 16#7FFFFFFFFFFFFFFF).
-define(MIN, -16#8000000000000000).

%%% ============================================================================
%%% Fixture
%%% ============================================================================

counter_test_() ->
    {setup, fun() -> beamtalk_test_boot:ensure_server(beamtalk_ets_heir, [], #{unlink => true}) end,
        fun beamtalk_test_boot:stop_server/1, [
            {atom_to_list(Name), Fun}
         || {Name, Fun} <- cases()
        ]}.

cases() ->
    [
        {new_starts_at_zero, fun new_starts_at_zero/0},
        {new_already_exists, fun new_already_exists/0},
        {new_type_error_not_atom, fun new_type_error_not_atom/0},
        {new_ignores_an_unrelated_ets_table, fun new_ignores_an_unrelated_ets_table/0},
        {new_leaves_nothing_owned_by_the_caller, fun new_leaves_nothing_owned_by_the_caller/0},
        {counter_outlives_its_creator, fun counter_outlives_its_creator/0},
        {new_replaces_a_half_deleted_counter, fun new_replaces_a_half_deleted_counter/0},
        {concurrent_new_has_one_winner, fun concurrent_new_has_one_winner/0},
        {named_answers_the_same_counter, fun named_answers_the_same_counter/0},
        {named_not_found, fun named_not_found/0},
        {named_type_error, fun named_type_error/0},
        {increment_returns_new_value, fun increment_returns_new_value/0},
        {increment_by_returns_new_value, fun increment_by_returns_new_value/0},
        {decrement_returns_new_value, fun decrement_returns_new_value/0},
        {decrement_by_returns_new_value, fun decrement_by_returns_new_value/0},
        {non_integer_step_is_a_type_error, fun non_integer_step_is_a_type_error/0},
        {leaving_the_64_bit_range_raises, fun leaving_the_64_bit_range_raises/0},
        {concurrent_steps_never_wrap, fun concurrent_steps_never_wrap/0},
        {reset_sets_to_zero, fun reset_sets_to_zero/0},
        {every_method_of_a_deleted_counter_is_stale,
            fun every_method_of_a_deleted_counter_is_stale/0},
        {stale_handle_finds_a_new_counter_of_its_name,
            fun stale_handle_finds_a_new_counter_of_its_name/0},
        {stale_handle_does_not_delete_a_new_counter_of_its_name,
            fun stale_handle_does_not_delete_a_new_counter_of_its_name/0},
        {concurrent_increment, fun concurrent_increment/0},
        {legacy_counter_keeps_working, fun legacy_counter_keeps_working/0},
        {legacy_counter_step_is_checked, fun legacy_counter_step_is_checked/0},
        {legacy_counter_deleted_and_made_again, fun legacy_counter_deleted_and_made_again/0}
    ].

%%% ============================================================================
%%% Test Helpers
%%% ============================================================================

%% Run Fun(Counter) with a fresh counter, then clean up.
with_counter(Name, Fun) ->
    Counter = ?C:new(Name),
    try
        Fun(Counter)
    after
        delete_quietly(Name)
    end.

delete_quietly(Name) ->
    try
        ?C:delete(?C:named(Name))
    catch
        _:_ -> ok
    end.

%% A counter as the runtime made it before ADR 0167: a named table of its own,
%% and the handle `new:` answered then.
legacy_counter(Name, Value) ->
    Name = ets:new(Name, [set, named_table, public, {keypos, 1}]),
    true = ets:insert(Name, {value, Value}),
    #{'$beamtalk_class' => 'AtomicCounter', table => Name}.

%% Run Fun in a process of its own that has exited when this returns.
in_short_lived_process(Fun) ->
    Self = self(),
    {Pid, MRef} = spawn_monitor(fun() -> Self ! {result, self(), Fun()} end),
    ?awaitMessage({'DOWN', MRef, process, Pid, normal}),
    receive
        {result, Pid, Result} -> Result
    after 0 -> error(no_result)
    end.

assert_stale(C) ->
    ?assertBtError(stale_counter, 'AtomicCounter', ?C:increment(C)),
    ?assertBtError(stale_counter, 'AtomicCounter', ?C:incrementBy(C, 1)),
    ?assertBtError(stale_counter, 'AtomicCounter', ?C:decrement(C)),
    ?assertBtError(stale_counter, 'AtomicCounter', ?C:decrementBy(C, 1)),
    ?assertBtError(stale_counter, 'AtomicCounter', ?C:readValue(C)),
    ?assertBtError(stale_counter, 'AtomicCounter', ?C:reset(C)),
    ?assertBtError(stale_counter, 'AtomicCounter', ?C:delete(C)).

%%% ============================================================================
%%% new:
%%% ============================================================================

new_starts_at_zero() ->
    with_counter(bt_ac_test_zero, fun(C) ->
        ?assertMatch(#{'$beamtalk_class' := 'AtomicCounter'}, C),
        ?assertEqual(0, ?C:readValue(C))
    end).

new_already_exists() ->
    with_counter(bt_ac_test_dup, fun(C) ->
        ?assertBtError(already_exists, 'AtomicCounter', ?C:new(bt_ac_test_dup)),
        ?assertEqual(1, ?C:increment(C))
    end).

new_type_error_not_atom() ->
    ?assertBtError(type_error, 'AtomicCounter', ?C:new(<<"not_an_atom">>)).

%% A counter's name is no longer an ETS table name.
new_ignores_an_unrelated_ets_table() ->
    Name = bt_ac_test_unrelated,
    Name = ets:new(Name, [set, named_table, public]),
    try
        ets:insert(Name, {value, <<"not a count">>}),
        ?assertBtError(not_found, 'AtomicCounter', ?C:named(Name)),
        with_counter(Name, fun(C) -> ?assertEqual(1, ?C:increment(C)) end),
        ?assertEqual([{value, <<"not a count">>}], ets:lookup(Name, value))
    after
        ets:delete(Name)
    end.

new_leaves_nothing_owned_by_the_caller() ->
    Resources = fun() ->
        {
            process_info(self(), [links, monitors]),
            [T || T <- ets:all(), ets:info(T, owner) =:= self()]
        }
    end,
    {Before, After} = in_short_lived_process(fun() ->
        B = Resources(),
        _ = ?C:new(bt_ac_test_owned),
        {B, Resources()}
    end),
    delete_quietly(bt_ac_test_owned),
    ?assertEqual(Before, After).

counter_outlives_its_creator() ->
    C = in_short_lived_process(fun() ->
        C = ?C:new(bt_ac_test_outlives),
        1 = ?C:increment(C),
        C
    end),
    try
        ?assertEqual(2, ?C:increment(C)),
        ?assertEqual(2, ?C:readValue(?C:named(bt_ac_test_outlives)))
    after
        delete_quietly(bt_ac_test_outlives)
    end.

%% A deleter killed before it removed the counter's row must not keep the name
%% taken for ever.
%% White-box: sets the counter's deleted flag (slot 2) alone, which is all such a
%% deleter had done.
new_replaces_a_half_deleted_counter() ->
    Name = bt_ac_test_half_deleted,
    #{ref := Ref} = C = ?C:new(Name),
    ok = atomics:put(Ref, 2, 1),
    ?assertBtError(not_found, 'AtomicCounter', ?C:named(Name)),
    assert_stale(C),
    with_counter(Name, fun(C2) -> ?assertEqual(1, ?C:increment(C2)) end).

concurrent_new_has_one_winner() ->
    Name = bt_ac_test_race,
    Self = self(),
    Pids = [
        spawn(fun() ->
            Outcome =
                try ?C:new(Name) of
                    _ -> made
                catch
                    _:_ -> refused
                end,
            Self ! {outcome, Outcome}
        end)
     || _ <- lists:seq(1, 20)
    ],
    Outcomes = [
        receive
            {outcome, O} -> O
        after 2000 -> timeout
        end
     || _ <- Pids
    ],
    delete_quietly(Name),
    ?assertEqual([made | lists:duplicate(19, refused)], lists:sort(Outcomes)).

%%% ============================================================================
%%% named:
%%% ============================================================================

named_answers_the_same_counter() ->
    with_counter(bt_ac_test_named, fun(C) ->
        ?assertEqual(C, ?C:named(bt_ac_test_named)),
        ?C:increment(C),
        ?assertEqual(1, ?C:readValue(?C:named(bt_ac_test_named)))
    end).

named_not_found() ->
    ?assertBtError(not_found, 'AtomicCounter', ?C:named(bt_ac_test_no_such_xyz)).

named_type_error() ->
    ?assertBtError(type_error, 'AtomicCounter', ?C:named(<<"not_an_atom">>)).

%%% ============================================================================
%%% Counting
%%% ============================================================================

increment_returns_new_value() ->
    with_counter(bt_ac_test_incr, fun(C) ->
        ?assertEqual(1, ?C:increment(C)),
        ?assertEqual(2, ?C:increment(C)),
        ?assertEqual(3, ?C:increment(C))
    end).

increment_by_returns_new_value() ->
    with_counter(bt_ac_test_incrby, fun(C) ->
        ?assertEqual(5, ?C:incrementBy(C, 5)),
        ?assertEqual(3, ?C:incrementBy(C, -2))
    end).

decrement_returns_new_value() ->
    with_counter(bt_ac_test_decr, fun(C) ->
        ?assertEqual(-1, ?C:decrement(C)),
        ?assertEqual(-2, ?C:decrement(C))
    end).

decrement_by_returns_new_value() ->
    with_counter(bt_ac_test_decrby, fun(C) ->
        ?assertEqual(-3, ?C:decrementBy(C, 3)),
        ?assertEqual(-8, ?C:decrementBy(C, 5))
    end).

non_integer_step_is_a_type_error() ->
    with_counter(bt_ac_test_step_type, fun(C) ->
        ?assertBtError(type_error, 'AtomicCounter', ?C:incrementBy(C, 1.5)),
        ?assertBtError(type_error, 'AtomicCounter', ?C:decrementBy(C, 1.5))
    end).

leaving_the_64_bit_range_raises() ->
    with_counter(bt_ac_test_range, fun(C) ->
        ?assertEqual(?MAX, ?C:incrementBy(C, ?MAX)),
        ?assertBtError(argument_error, 'AtomicCounter', ?C:increment(C)),
        ?assertBtError(argument_error, 'AtomicCounter', ?C:incrementBy(C, ?MAX + 1)),
        ?assertEqual(?MAX, ?C:readValue(C)),
        ?assertEqual(-1, ?C:incrementBy(C, ?MIN)),
        ?assertEqual(?MIN, ?C:decrementBy(C, ?MAX)),
        ?assertBtError(argument_error, 'AtomicCounter', ?C:decrement(C)),
        ?assertEqual(?MIN, ?C:readValue(C)),
        %% A step outside the range is fine if it ends inside it.
        ?assertEqual(0, ?C:decrementBy(C, ?MIN))
    end).

%% Nobody may see, or count on from, a value that a refused step wrapped to.
concurrent_steps_never_wrap() ->
    NumProcs = 8,
    with_counter(bt_ac_test_no_wrap, fun(C) ->
        ?MAX = ?C:incrementBy(C, ?MAX),
        Parent = self(),
        [
            spawn(fun() ->
                Outcomes = [
                    {try_increment(C), ?C:readValue(C)}
                 || _ <- lists:seq(1, 2000)
                ],
                Parent ! {outcomes, lists:usort(Outcomes)}
            end)
         || _ <- lists:seq(1, NumProcs)
        ],
        [
            begin
                ?awaitMessage({outcomes, Seen}),
                ?assertEqual([{refused, ?MAX}], Seen)
            end
         || _ <- lists:seq(1, NumProcs)
        ],
        ?assertEqual(?MAX, ?C:readValue(C))
    end).

try_increment(C) ->
    try
        ?C:increment(C)
    catch
        error:_ -> refused
    end.

reset_sets_to_zero() ->
    with_counter(bt_ac_test_reset, fun(C) ->
        ?C:incrementBy(C, 10),
        ?assertEqual(nil, ?C:reset(C)),
        ?assertEqual(0, ?C:readValue(C))
    end).

concurrent_increment() ->
    %% N processes, each incrementing the counter M times.
    NumProcs = 20,
    Increments = 100,
    with_counter(bt_ac_test_concurrent, fun(C) ->
        Parent = self(),
        [
            spawn(fun() ->
                [?C:increment(C) || _ <- lists:seq(1, Increments)],
                Parent ! done
            end)
         || _ <- lists:seq(1, NumProcs)
        ],
        [?awaitMessage(done) || _ <- lists:seq(1, NumProcs)],
        ?assertEqual(NumProcs * Increments, ?C:readValue(C))
    end).

%%% ============================================================================
%%% delete
%%% ============================================================================

every_method_of_a_deleted_counter_is_stale() ->
    C = ?C:new(bt_ac_test_stale),
    Other = ?C:named(bt_ac_test_stale),
    ?assertEqual(nil, ?C:delete(C)),
    ?assertBtError(not_found, 'AtomicCounter', ?C:named(bt_ac_test_stale)),
    assert_stale(C),
    assert_stale(Other).

stale_handle_finds_a_new_counter_of_its_name() ->
    Old = ?C:new(bt_ac_test_again),
    ?C:incrementBy(Old, 7),
    nil = ?C:delete(Old),
    with_counter(bt_ac_test_again, fun(New) ->
        ?assertEqual(1, ?C:increment(Old)),
        ?assertEqual(2, ?C:increment(New))
    end).

%% A second deleter that comes late must not delete the counter that has taken
%% the name since.
stale_handle_does_not_delete_a_new_counter_of_its_name() ->
    Old = ?C:new(bt_ac_test_late_delete),
    nil = ?C:delete(Old),
    with_counter(bt_ac_test_late_delete, fun(New) ->
        ?assertBtError(stale_counter, 'AtomicCounter', ?C:delete(Old)),
        ?assertEqual(1, ?C:increment(New))
    end).

%%% ============================================================================
%%% Counters an older runtime made
%%% ============================================================================

legacy_counter_keeps_working() ->
    Name = bt_ac_test_legacy,
    Held = legacy_counter(Name, 41),
    ?assertEqual(42, ?C:increment(Held)),
    Found = ?C:named(Name),
    ?assertEqual(Held, Found),
    ?assertEqual(52, ?C:incrementBy(Found, 10)),
    ?assertEqual(51, ?C:decrement(Held)),
    ?assertEqual(50, ?C:decrementBy(Held, 1)),
    ?assertEqual(false, ?C:compareAndSet(Held, 51, 7)),
    ?assertEqual(50, ?C:readValue(Held)),
    ?assertEqual(true, ?C:compareAndSet(Held, 50, 7)),
    ?assertEqual(7, ?C:readValue(Held)),
    ?assertEqual(nil, ?C:reset(Held)),
    ?assertEqual(0, ?C:readValue(Found)),
    ?assertBtError(already_exists, 'AtomicCounter', ?C:new(Name)),
    ?assertEqual(nil, ?C:delete(Held)),
    ?assertEqual(undefined, ets:whereis(Name)),
    assert_stale(Held).

legacy_counter_step_is_checked() ->
    Held = legacy_counter(bt_ac_test_legacy_type, 0),
    ?assertBtError(type_error, 'AtomicCounter', ?C:incrementBy(Held, 1.5)),
    ?assertEqual(nil, ?C:delete(Held)).

legacy_counter_deleted_and_made_again() ->
    Name = bt_ac_test_legacy_again,
    Held = legacy_counter(Name, 5),
    nil = ?C:delete(Held),
    with_counter(Name, fun(New) ->
        ?assertEqual(1, ?C:increment(New)),
        ?assertEqual(2, ?C:increment(Held)),
        ?assertBtError(stale_counter, 'AtomicCounter', ?C:delete(Held)),
        ?assertEqual(2, ?C:readValue(New)),
        ?assertEqual(undefined, ets:whereis(Name))
    end).
