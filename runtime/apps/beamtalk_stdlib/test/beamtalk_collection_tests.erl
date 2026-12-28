%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_collection_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
EUnit tests for beamtalk_collection module.

Tests inject_into/3 and to_list/1 for list inputs.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%%% ============================================================================
%%% Test Fixtures
%%% ============================================================================

%% Load stdlib so non-list Collection classes (e.g. Interval) can dispatch do:.
%%
%% Boot through the shared beamtalk_test_boot helper rather than an
%% ad hoc pg/bootstrap/init sequence — see beamtalk_test_runner_tests's
%% live_setup/0 for the ordering this must preserve.
stdlib_setup() ->
    beamtalk_test_boot:boot_real_stdlib('Interval'),
    ok.

%% `keyed_foldl/5` runs the receiver guard for a plain map, which resolves the
%% `Dictionary` class: wait for it as well as the `Interval` canary.
dictionary_setup() ->
    stdlib_setup(),
    beamtalk_test_boot:wait_for_class('Dictionary', 50),
    ok.

%% The `to_list/1` tests send `do:` to these: wait for them as well as the
%% `Interval` canary.
set_setup() ->
    dictionary_setup(),
    beamtalk_test_boot:wait_for_class('Set', 50),
    beamtalk_test_boot:wait_for_class('Bag', 50),
    ok.

stdlib_teardown(_) -> ok.

%%% ============================================================================
%%% inject_into/3
%%% ============================================================================

inject_into_sum_test() ->
    ?assertEqual(
        10, beamtalk_collection:inject_into([1, 2, 3, 4], 0, fun(Acc, E) -> Acc + E end)
    ).

inject_into_empty_list_test() ->
    ?assertEqual(99, beamtalk_collection:inject_into([], 99, fun(Acc, _E) -> Acc end)).

inject_into_build_list_test() ->
    Result = beamtalk_collection:inject_into([1, 2, 3], [], fun(Acc, E) -> Acc ++ [E] end),
    ?assertEqual([1, 2, 3], Result).

inject_into_accumulator_order_test() ->
    %% Block receives (Acc, Elem) — accumulator first, element second
    Result = beamtalk_collection:inject_into([a, b, c], [], fun(Acc, E) -> [E | Acc] end),
    %% foldl processes left to right, so reversed result
    ?assertEqual([c, b, a], Result).

inject_into_single_element_test() ->
    ?assertEqual(42, beamtalk_collection:inject_into([42], 0, fun(_Acc, E) -> E end)).

%%% ============================================================================
%%% to_list/1 — list input (trivial path)
%%% ============================================================================

to_list_already_list_test() ->
    List = [1, 2, 3],
    ?assertEqual(List, beamtalk_collection:to_list(List)).

to_list_empty_list_test() ->
    ?assertEqual([], beamtalk_collection:to_list([])).

to_list_single_element_test() ->
    ?assertEqual([x], beamtalk_collection:to_list([x])).

to_list_nested_list_test() ->
    ?assertEqual([[1, 2], [3, 4]], beamtalk_collection:to_list([[1, 2], [3, 4]])).

to_list_mixed_types_test() ->
    ?assertEqual([1, a, <<"str">>], beamtalk_collection:to_list([1, a, <<"str">>])).

%%% ============================================================================
%%% inject_into/3 — additional coverage
%%% ============================================================================

inject_into_string_accumulator_test() ->
    %% Build a string by accumulating elements
    Result = beamtalk_collection:inject_into(
        [<<"a">>, <<"b">>, <<"c">>],
        <<>>,
        fun(Acc, E) -> <<Acc/binary, E/binary>> end
    ),
    ?assertEqual(<<"abc">>, Result).

inject_into_map_accumulator_test() ->
    %% Build a map by accumulating key-value pairs
    Result = beamtalk_collection:inject_into(
        [{a, 1}, {b, 2}],
        #{},
        fun(Acc, {K, V}) -> maps:put(K, V, Acc) end
    ),
    ?assertEqual(#{a => 1, b => 2}, Result).

inject_into_count_test() ->
    %% Count elements
    Result = beamtalk_collection:inject_into([x, y, z], 0, fun(Acc, _E) -> Acc + 1 end),
    ?assertEqual(3, Result).

%%% ============================================================================
%%% to_list/1 — non-list collection path
%%% ============================================================================
%%%
%%% These tests exercise the non-list branches of to_list/1: an Interval's
%%% native walk (BT-6595), that of a Set and of a Bag (BT-6656), and the generic
%%% branch, which dispatches `do:` on the receiver via beamtalk_primitive:send/3
%%% (a Dictionary here). Requires stdlib to be loaded so that they can respond to do:.

to_list_non_list_test_() ->
    {setup, fun set_setup/0, fun stdlib_teardown/1, [
        {"to_list on Interval yields integers in range", fun to_list_interval_test/0},
        {"to_list on empty Interval yields empty list", fun to_list_empty_interval_test/0},
        {"to_list on a stepped Interval follows the step", fun to_list_stepped_interval_test/0},
        {"to_list on Interval does not dispatch per element",
            fun to_list_interval_reductions_test/0},
        {"to_list on Interval agrees with the Interval's own do:",
            fun to_list_interval_agrees_with_do_test/0},
        {"to_list on Set lists its elements", fun to_list_set_test/0},
        {"to_list on Set and Bag agrees with their own do:",
            fun to_list_set_and_bag_agree_with_do_test/0},
        {"to_list on Set and Bag does not dispatch per element",
            fun to_list_set_and_bag_reductions_test/0},
        {"to_list on a Bag with a count that is no Integer raises as do: does",
            fun to_list_bad_bag_test/0},
        {"Interval do: does not dispatch per element", fun interval_do_does_not_dispatch_test/0},
        {"to:by:do: with a held block", fun to_by_do_held_block_test/0},
        {"inject_into on Interval sums the range", fun inject_into_interval_test/0},
        {"to_list leaves unrelated mailbox messages untouched",
            fun to_list_preserves_mailbox_test/0},
        {"to_list leaves no accumulator messages behind", fun to_list_drains_mailbox_test/0}
    ]}.

%% Build an Interval via direct map construction (matches stdlib/src/interval.bt).
make_interval(From, To) ->
    #{'$beamtalk_class' => 'Interval', from => From, to => To, step => 1}.

to_list_interval_test() ->
    Interval = make_interval(1, 5),
    Result = beamtalk_collection:to_list(Interval),
    ?assertEqual([1, 2, 3, 4, 5], Result).

to_list_empty_interval_test() ->
    %% from > to with step 1 → empty
    Interval = make_interval(5, 1),
    Result = beamtalk_collection:to_list(Interval),
    ?assertEqual([], Result).

make_interval(From, To, Step) ->
    #{'$beamtalk_class' => 'Interval', from => From, to => To, step => Step}.

make_bag(Counts) ->
    #{'$beamtalk_class' => 'Bag', counts => Counts}.

make_set(Elements) ->
    beamtalk_set:from_list(Elements).

to_list_stepped_interval_test() ->
    ?assertEqual([1, 4, 7, 10], beamtalk_collection:to_list(make_interval(1, 11, 3))),
    ?assertEqual([10, 7, 4, 1], beamtalk_collection:to_list(make_interval(10, 0, -3))),
    ?assertEqual([], beamtalk_collection:to_list(make_interval(1, 10, -1))),
    ?assertEqual([], beamtalk_collection:to_list(make_interval(1, 10, 0))).

%% BT-6595: an Interval is listed by its own native walk, not by posting each
%% element of a dispatched `do:` through the mailbox. The generic branch costs
%% hundreds of reductions an element (a send, a compare and an add per step);
%% the walk costs a few reductions in all.
to_list_interval_reductions_test() ->
    Interval = make_interval(1, 10000, 1),
    {reductions, Before} = erlang:process_info(self(), reductions),
    List = beamtalk_collection:to_list(Interval),
    {reductions, After} = erlang:process_info(self(), reductions),
    ?assertEqual(lists:seq(1, 10000), List),
    ?assert(After - Before < 10000).

%% The walk stands in for `Interval>>do:` (`runToBy:step:do:`): both list the
%% same elements in the same order, including the empty and degenerate cases.
to_list_interval_agrees_with_do_test() ->
    Cases = [
        {F, T, S}
     || F <- [-3, 0, 1, 5], T <- [-4, 0, 1, 5, 9], S <- [-3, -1, 1, 2, 4]
    ],
    lists:foreach(
        fun({F, T, S}) ->
            Interval = make_interval(F, T, S),
            ViaDo = passed_to_block(Interval, 'do:', []),
            ?assertEqual({F, T, S, ViaDo}, {F, T, S, beamtalk_collection:to_list(Interval)})
        end,
        Cases
    ).

%% What `Receiver` passes to the block that is the last argument of `Selector`.
passed_to_block(Receiver, Selector, Args) ->
    Ref = make_ref(),
    Owner = self(),
    Block = fun(Each) ->
        Owner ! {Ref, Each},
        ok
    end,
    ?assertEqual(nil, beamtalk_primitive:send(Receiver, Selector, Args ++ [Block])),
    drain_ref(Ref, []).

drain_ref(Ref, Acc) ->
    receive
        {Ref, Each} -> drain_ref(Ref, [Each | Acc])
    after 0 -> lists:reverse(Acc)
    end.

to_list_set_test() ->
    ?assertEqual([1, 2, 3], beamtalk_collection:to_list(make_set([1, 2, 3]))).

%% BT-6656: the walks stand in for `Set>>do:` and `Bag>>do:`. 1 and 1.0 are two
%% elements, and 100 is past the size where a Set and a map change their form.
to_list_set_and_bag_agree_with_do_test() ->
    lists:foreach(
        fun(Elements) ->
            Set = make_set(Elements),
            ?assertEqual(passed_to_block(Set, 'do:', []), beamtalk_collection:to_list(Set)),
            Counts = maps:from_list([{E, I rem 4} || {I, E} <- lists:enumerate(Elements)]),
            Bag = make_bag(Counts),
            Listed = beamtalk_collection:to_list(Bag),
            ?assertEqual(passed_to_block(Bag, 'do:', []), Listed),
            ?assertEqual(lists:sum(maps:values(Counts)), length(Listed))
        end,
        [[], [1], [1.0, 1, a, nil, [2]], lists:seq(1, 100)]
    ),
    ?assertEqual([a], beamtalk_collection:to_list(make_bag(#{a => 1, b => -1}))).

%% As `to_list_interval_reductions_test/0`: the generic branch costs several
%% times as many reductions an element.
to_list_set_and_bag_reductions_test() ->
    Set = make_set(lists:seq(1, 10000)),
    Bag = make_bag(#{a => 5000, b => 5000}),
    ?assert(to_list_reductions(Set) < 10000),
    ?assert(to_list_reductions(Bag) < 40000).

to_list_reductions(Collection) ->
    {reductions, Before} = erlang:process_info(self(), reductions),
    10000 = length(beamtalk_collection:to_list(Collection)),
    {reductions, After} = erlang:process_info(self(), reductions),
    After - Before.

to_list_bad_bag_test() ->
    ?assertBtError(
        does_not_understand, beamtalk_collection:to_list(make_bag(#{a => <<"two">>}))
    ).

%% BT-6656: `runToBy:step:do:` is one loop, not a send per element.
interval_do_does_not_dispatch_test() ->
    Dispatch = {'bt@stdlib@integer', dispatch, 3},
    Interval = make_interval(1, 1000),
    1 = erlang:trace_pattern(Dispatch, true, [call_count]),
    try
        nil = beamtalk_primitive:send(Interval, 'do:', [fun(E) -> E end]),
        {call_count, Calls} = erlang:trace_info(Dispatch, call_count),
        ?assert(Calls < 100)
    after
        erlang:trace_pattern(Dispatch, false, [call_count])
    end.

%% The steps `runToBy:step:do:` makes for `to:by:do:`, Float ones included.
to_by_do_held_block_test() ->
    lists:foreach(
        fun({From, To, Step, Expected}) ->
            Passed = passed_to_block(From, 'to:by:do:', [To, Step]),
            ?assert(Passed =:= Expected)
        end,
        [
            {1, 7, 3, [1, 4, 7]},
            {1, 2, 0.5, [1, 1.5, 2.0]},
            {1, 3.5, 1, [1, 2, 3]},
            {3, 1, -1, [3, 2, 1]},
            {-1, -2, -0.5, [-1, -1.5, -2.0]},
            {1, 0, 1, []},
            {0, 1, -1, []}
        ]
    ).

inject_into_interval_test() ->
    Interval = make_interval(1, 10),
    %% Sum 1..10 = 55
    Sum = beamtalk_collection:inject_into(Interval, 0, fun(Acc, E) -> Acc + E end),
    ?assertEqual(55, Sum).

%% to_list/1 accumulates through the caller's mailbox so the iteration
%% block works across a process boundary. That makes mailbox hygiene part of its
%% contract: unrelated messages must be left in place and in order, because
%% to_list may run inside an actor's callback.
to_list_preserves_mailbox_test() ->
    self() ! {decoy, 1},
    self() ! {decoy, 2},
    ?assertEqual([1, 2, 3], beamtalk_collection:to_list(make_set([1, 2, 3]))),
    ?assertEqual(
        {decoy, 1},
        receive
            M1 -> M1
        after 0 -> timeout
        end
    ),
    ?assertEqual(
        {decoy, 2},
        receive
            M2 -> M2
        after 0 -> timeout
        end
    ),
    ?assertEqual(
        empty,
        receive
            M3 -> M3
        after 0 -> empty
        end
    ).

%% The accumulator messages must all be consumed — a stray `'$bt_to_list'` tuple
%% left behind would reach the enclosing process's handle_info/2.
to_list_drains_mailbox_test() ->
    ?assertEqual([1, 2, 3, 4, 5], beamtalk_collection:to_list(make_set([1, 2, 3, 4, 5]))),
    ?assertEqual(
        empty,
        receive
            Any -> Any
        after 0 -> empty
        end
    ).

%%% ============================================================================
%%% from_list_like/2 — result reconstruction
%%% ============================================================================
%%%
%%% Reconstructs a collect:/select:/reject: fold result so its type matches the
%%% original receiver, mirroring the pure (non-mutating) list-op path.

from_list_like_binary_receiver_test() ->
    %% String (binary) receiver → binary result via iolist_to_binary.
    ?assertEqual(<<"abc">>, beamtalk_collection:from_list_like(<<"xyz">>, [$a, $b, $c])).

from_list_like_array_receiver_test() ->
    %% Array receiver → Array result (matches the pure collect: path).
    Array = beamtalk_array:from_list([1, 2, 3]),
    Result = beamtalk_collection:from_list_like(Array, [2, 4, 6]),
    ?assertEqual(beamtalk_array:from_list([2, 4, 6]), Result).

from_list_like_list_receiver_test() ->
    %% Raw Erlang list receiver → list result, unchanged.
    ?assertEqual([2, 4, 6], beamtalk_collection:from_list_like([1, 2, 3], [2, 4, 6])).

from_list_like_set_receiver_test() ->
    %% BT-3615: Set receiver → Set result (matches the pure collect:/select:
    %% path's species answer), deduplicating.
    Set = beamtalk_set:from_list([1, 2, 3]),
    ?assertEqual(
        beamtalk_set:from_list([2, 4]), beamtalk_collection:from_list_like(Set, [2, 4, 2])
    ).

from_list_like_other_receiver_test() ->
    %% Non-Array, non-Set, non-binary, non-list receiver (e.g. a Bag map) → list unchanged.
    Bag = #{'$beamtalk_class' => 'Bag', counts => #{}},
    ?assertEqual([1, 2], beamtalk_collection:from_list_like(Bag, [1, 2])).

%%% ============================================================================
%%% to_list_for_threading/2 — the receiver guard (BT-3916)
%%% ============================================================================

to_list_for_threading_test_() ->
    {setup, fun stdlib_setup/0, fun stdlib_teardown/1, [
        {"a list passes through for any selector", fun to_list_for_threading_list_test/0},
        {"do: is never guarded", fun to_list_for_threading_do_test/0},
        {"a stdlib selector folds over do:", fun to_list_for_threading_stdlib_test/0},
        {"a selector the receiver lacks is does_not_understand",
            fun to_list_for_threading_dnu_test/0}
    ]}.

to_list_for_threading_list_test() ->
    ?assertEqual([1, 2], beamtalk_collection:to_list_for_threading([1, 2], 'anySatisfy:')).

to_list_for_threading_do_test() ->
    ?assertEqual(
        [1, 2, 3],
        beamtalk_collection:to_list_for_threading(make_interval(1, 3), 'do:')
    ).

to_list_for_threading_stdlib_test() ->
    lists:foreach(
        fun(Selector) ->
            ?assertEqual(
                [1, 2, 3],
                beamtalk_collection:to_list_for_threading(make_interval(1, 3), Selector)
            )
        end,
        ['inject:into:', 'collect:', 'select:', 'anySatisfy:', 'detect:ifNone:']
    ).

to_list_for_threading_dnu_test() ->
    ?assertBtError(
        does_not_understand,
        _,
        'noSuchSelector:',
        beamtalk_collection:to_list_for_threading(make_interval(1, 3), 'noSuchSelector:')
    ).

%%% ============================================================================
%%% guard_writing_fold/2 for every receiver kind (BT-5770)
%%% ============================================================================

%% The allowlist (`foldsOverDoFromName/2`) used to be consulted only for a
%% map-backed object; any other receiver passed unchecked. A non-map receiver
%% whose class answers the selector with its own native method (here an actor
%% reference whose class is `Stream`, which answers `select:` lazily) must be
%% refused as a map-backed `Stream` is, and the non-map stdlib Collections must
%% still pass.
guard_every_receiver_kind_setup() ->
    stdlib_setup(),
    lists:foreach(
        fun(C) -> beamtalk_test_boot:wait_for_class(C, 50) end,
        ['Stream', 'Tuple', 'String', 'Binary', 'Dictionary']
    ),
    ok.

guard_writing_fold_every_receiver_kind_test_() ->
    {setup, fun guard_every_receiver_kind_setup/0, fun stdlib_teardown/1, [
        {"a non-map receiver whose class is not a fold over do: is refused",
            fun guard_non_map_native_refused/0},
        {"non-map stdlib Collections still pass", fun guard_non_map_collections_pass/0}
    ]}.

guard_non_map_native_refused() ->
    Recv = #beamtalk_object{class = 'Stream', class_mod = 'bt@stdlib@stream', pid = self()},
    ?assertBtError(
        stateful_block_dispatch,
        'Stream',
        'select:',
        beamtalk_collection:guard_writing_fold(Recv, 'select:')
    ).

guard_non_map_collections_pass() ->
    lists:foreach(
        fun(Recv) ->
            lists:foreach(
                fun(Selector) ->
                    ?assertEqual(ok, beamtalk_collection:guard_writing_fold(Recv, Selector))
                end,
                ['collect:', 'select:', 'inject:into:']
            )
        end,
        [{1, 2, 3}, {beamtalk_string, <<"abc">>}, <<1, 2, 3>>, #{a => 1}]
    ).

%%% ============================================================================
%%% refuse_writing_keyed/2: a writing keyed iteration or lookup on a receiver
%%% that is not a Dictionary (BT-6741)
%%% ============================================================================

refuse_writing_keyed_test_() ->
    {setup,
        fun() ->
            stdlib_setup(),
            [beamtalk_test_boot:wait_for_class(C, 50) || C <- ['Ets', 'List', 'Integer']],
            ok
        end,
        fun stdlib_teardown/1, [
            {"a stdlib method of the receiver's own is refused", fun() ->
                %% An `Ets` handle is a map tagged with its class.
                Ets = #{'$beamtalk_class' => 'Ets', table => some_table},
                [
                    ?assertBtError(
                        stateful_block_dispatch,
                        'Ets',
                        Selector,
                        beamtalk_map:pairs_for_threading(Ets, Selector)
                    )
                 || Selector <- ['keysAndValuesDo:', 'doWithKey:']
                ],
                ?assertBtError(
                    stateful_block_dispatch,
                    'Ets',
                    'at:ifAbsent:',
                    beamtalk_map:lookup_for_threading(Ets, 'at:ifAbsent:', a)
                )
            end},
            {"a receiver without the method does not understand it", fun() ->
                ?assertBtError(
                    does_not_understand,
                    'Integer',
                    'doWithKey:',
                    beamtalk_map:pairs_for_threading(42, 'doWithKey:')
                ),
                ?assertBtError(
                    does_not_understand,
                    'List',
                    'at:ifAbsent:',
                    beamtalk_map:lookup_for_threading([], 'at:ifAbsent:', a)
                )
            end}
        ]}.

%%% ============================================================================
%%% keyed_foldl/5 and from_list_like/2 over a Dictionary (BT-5097)
%%% ============================================================================

%% The fold lambdas below have the shape codegen compiles: `{AccList, Count}`, the
%% result list at element 1, one element added per call at most. The reference is
%% the same lambda over `lists:foldl` on the values, which is what a list receiver
%% gets; the keyed fold must agree on the count, the order of the calls and the
%% survivors.

keyed_foldl_test_() ->
    Dict = #{a => 1, b => 2, c => 3, d => 4},
    Select = fun(Pred) ->
        fun(V, {Acc, N}) ->
            case Pred(N, V) of
                true -> {[V | Acc], N + 1};
                false -> {Acc, N + 1}
            end
        end
    end,
    Collect = fun(V, {Acc, N}) -> {[V * 10 | Acc], N + 1} end,
    Wrapped = fun(Lambda) -> fun(V, {Inner, Self}) -> {Lambda(V, Inner), Self + 1} end end,
    Rebuild = fun(Dict0, Out) -> beamtalk_collection:from_list_like(Dict0, lists:reverse(Out)) end,
    {setup, fun dictionary_setup/0, fun stdlib_teardown/1, [
        {"select keeps the keys of the entries the lambda kept", fun() ->
            Lambda = Select(fun(_N, V) -> V > 2 end),
            {Out, 4} = beamtalk_collection:keyed_foldl(Lambda, {[], 0}, Dict, 'select:', [1]),
            ?assertEqual(#{c => 3, d => 4}, Rebuild(Dict, Out))
        end},
        {"the predicate sees duplicate values one at a time, so the right keys survive", fun() ->
            Dup = #{a => 1, b => 1, c => 1},
            Lambda = Select(fun(N, _V) -> N =:= 1 end),
            {Out, 3} = beamtalk_collection:keyed_foldl(Lambda, {[], 0}, Dup, 'select:', [1]),
            Result = Rebuild(Dup, Out),
            ?assertEqual(1, map_size(Result)),
            %% maps:to_list order is the call order: the second entry survives.
            [{_, _} = Second | _] = tl(maps:to_list(Dup)),
            ?assertEqual(maps:from_list([Second]), Result)
        end},
        {"collect answers every key with the lambda's answer", fun() ->
            {Out, 4} = beamtalk_collection:keyed_foldl(Collect, {[], 0}, Dict, 'collect:', [1]),
            ?assertEqual(#{a => 10, b => 20, c => 30, d => 40}, Rebuild(Dict, Out))
        end},
        {"collect keeps answers that are empty lists or lists", fun() ->
            L = fun(V, {Acc, N}) -> {[lists:duplicate(V - 1, V) | Acc], N + 1} end,
            {Out, 2} = beamtalk_collection:keyed_foldl(L, {[], 0}, #{x => 1, y => 2}, 'collect:', [
                1
            ]),
            ?assertEqual(#{x => [], y => [2]}, Rebuild(#{x => 1, y => 2}, Out))
        end},
        {"an empty dictionary runs the lambda never and answers an empty one", fun() ->
            {Out, 0} = beamtalk_collection:keyed_foldl(Collect, {[], 0}, #{}, 'collect:', [1]),
            ?assertEqual(#{}, Rebuild(#{}, Out))
        end},
        {"a wrapped accumulator is walked through element 1", fun() ->
            {{Out, 4}, 4} = beamtalk_collection:keyed_foldl(
                Wrapped(Collect), {{[], 0}, 0}, Dict, 'collect:', [1, 1]
            ),
            ?assertEqual(#{a => 10, b => 20, c => 30, d => 40}, Rebuild(Dict, Out))
        end},
        {"agrees with the list fold over the values on every call and survivor", fun() ->
            Lambda = Select(fun(N, V) -> (N + V) rem 2 =:= 0 end),
            {ListOut, 4} = lists:foldl(Lambda, {[], 0}, maps:values(Dict)),
            {DictOut, 4} = beamtalk_collection:keyed_foldl(Lambda, {[], 0}, Dict, 'select:', [1]),
            ?assertEqual(lists:reverse(ListOut), [V || {_K, V} <- lists:reverse(DictOut)])
        end}
    ]}.

%% ADR 0133 receiver guard: a plain `Dictionary` (no class overriding a
%% collection message) takes the keyed fold.
keyed_foldl_receiver_guard_test_() ->
    Dict = #{a => 1, b => 2},
    Lambda = fun(V, {Acc, N}) -> {[V | Acc], N + 1} end,
    {setup, fun dictionary_setup/0, fun stdlib_teardown/1, [
        {"no override: the fold runs", fun() ->
            ?assertMatch(
                {[_, _], 2},
                beamtalk_collection:keyed_foldl(Lambda, {[], 0}, Dict, 'select:', [1])
            )
        end}
    ]}.

from_list_like_dictionary_receiver_test() ->
    ?assertEqual(#{a => 1}, beamtalk_collection:from_list_like(#{b => 2}, [{a, 1}])),
    ?assertEqual(#{}, beamtalk_collection:from_list_like(#{b => 2}, [])).

%%% ============================================================================
%%% List class>>withAll: / new: (BT-6211)
%%% ============================================================================

list_with_all_answers_a_list_as_is_test() ->
    ?assertEqual([1, 2], beamtalk_collection:listWithAll([1, 2])),
    ?assertEqual([1, 2], beamtalk_collection:listNew([1, 2])).

%% BT-6382: `new:` answers a List for every collection kind.
list_new_converts_any_collection_to_a_list_test_() ->
    {setup, fun stdlib_setup/0, fun stdlib_teardown/1, fun() ->
        beamtalk_test_boot:wait_for_class('Set', 50),
        beamtalk_test_boot:wait_for_class('Array', 50),
        Interval = beamtalk_primitive:send(1, 'to:', [3]),
        ?assertEqual([1, 2, 3], beamtalk_collection:listNew(Interval)),
        Array = beamtalk_array:from_list([4, 5]),
        ?assertEqual([4, 5], beamtalk_collection:listNew(Array)),
        Set = beamtalk_set:from_list([7]),
        ?assertEqual([7], beamtalk_collection:listNew(Set))
    end}.

list_factories_reject_a_non_collection_naming_the_selector_test_() ->
    [
        {atom_to_list(Selector), fun() ->
            Message = iolist_to_binary(
                io_lib:format(
                    "Argument 1 of '~ts' on List class expects Collection, got Integer",
                    [Selector]
                )
            ),
            ?assertError(
                #{
                    error := #beamtalk_error{
                        kind = type_error,
                        class = 'List class',
                        selector = Selector,
                        message = {beamtalk_string, Message},
                        details = #{
                            argument := 1,
                            parameter := Param,
                            expected := 'Collection',
                            actual := 'Integer'
                        }
                    }
                },
                Factory(42)
            )
        end}
     || {Selector, Param, Factory} <- [
            {'withAll:', list, fun beamtalk_collection:listWithAll/1},
            {'new:', elements, fun beamtalk_collection:listNew/1}
        ]
    ].

%%% ============================================================================
%%% block_of_arity/2 (BT-7068)
%%% ============================================================================

block_of_arity_keeps_a_block_of_that_arity_test() ->
    Block = fun(X) -> X end,
    ?assertEqual(Block, beamtalk_collection:block_of_arity(Block, 1)).

block_of_arity_keeps_what_is_no_block_test() ->
    ?assertEqual(42, beamtalk_collection:block_of_arity(42, 1)).

%% The fun has the arity asked for, and raises `badarity` with the block and its
%% arguments only when it is called.
block_of_arity_applies_a_block_of_another_arity_test_() ->
    Block = fun(_, _, _, _) -> ran end,
    [
        ?_test(begin
            Args = lists:seq(1, Arity),
            Fun = beamtalk_collection:block_of_arity(Block, Arity),
            ?assert(is_function(Fun, Arity)),
            ?assertError({badarity, {Block, Args}}, apply(Fun, Args))
        end)
     || Arity <- [0, 1, 2, 3]
    ].

%%% ============================================================================
%%% at_path_if_absent/3
%%% ============================================================================

at_path_goes_through_maps_and_lists_test() ->
    Data = #{<<"a">> => [#{b => 1}, nil]},
    None = fun() -> none end,
    ?assertEqual(1, beamtalk_collection:at_path_if_absent(Data, [<<"a">>, 1, b], None)),
    ?assertEqual(nil, beamtalk_collection:at_path_if_absent(Data, [<<"a">>, 2], None)),
    ?assertEqual(none, beamtalk_collection:at_path_if_absent(Data, [<<"a">>, 2, b], None)),
    ?assertEqual(none, beamtalk_collection:at_path_if_absent(Data, [<<"a">>, 3], None)),
    ?assertEqual(Data, beamtalk_collection:at_path_if_absent(Data, [], None)).

at_path_stops_at_the_tail_of_an_improper_list_test() ->
    None = fun() -> none end,
    ?assertEqual(1, beamtalk_collection:at_path_if_absent([1 | #{1 => x}], [1], None)),
    ?assertEqual(none, beamtalk_collection:at_path_if_absent([1 | #{1 => x}], [2], None)).
