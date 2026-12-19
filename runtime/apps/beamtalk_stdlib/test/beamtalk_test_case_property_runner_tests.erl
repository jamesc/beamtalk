%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_test_case_property_runner_tests).

-moduledoc """
The runner side of ADR 0163 decision 3 (BT-6453): the property progress
messages, the deadline extension and the timeout `fail` entry built from the
last message, in text, JSON and JUnit-bound form.

`tc_run_helper` plays the engine: it announces a property and sends the
progress messages the engine sends, then hangs or ends.
""".

-include_lib("eunit/include/eunit.hrl").

%% The run's limits in these tests: a short test timeout and property cap.
-define(TIMEOUT_MS, 150).
-define(CAP_MS, 600).

run(Selector) ->
    run(Selector, ?TIMEOUT_MS, ?CAP_MS).

run(Selector, TimeoutMs, CapMs) ->
    beamtalk_test_case:run_test_method_limited(
        'FakeTest',
        tc_run_helper,
        Selector,
        #{},
        nil,
        #{timeout_ms => TimeoutMs, property_cap_ms => CapMs}
    ).

failure_text({fail, _Name, Text, _Frames, _Extra}) -> Text;
failure_text({fail, _Name, Text, _Frames}) -> Text;
failure_text({fail, _Name, Text}) -> Text.

contains(Text, Part) -> binary:match(Text, Part) =/= nomatch.

%%% A test with no property keeps its own timeout.

no_property_test_keeps_its_timeout_test() ->
    T0 = erlang:monotonic_time(millisecond),
    Result = run(testHangPlain),
    Elapsed = erlang:monotonic_time(millisecond) - T0,
    ?assertMatch({fail, testHangPlain, _}, Result),
    ?assert(contains(failure_text(Result), <<"150 ms test timeout">>)),
    ?assert(Elapsed < ?TIMEOUT_MS + 400).

%%% A property killed at its deadline reports where it had got to.

killed_before_the_first_case_test() ->
    Result = run(testPropertyHangBeforeCase),
    Text = failure_text(Result),
    ?assert(contains(Text, <<"before its first case (of 100)">>)),
    ?assert(contains(Text, <<"FakeTest>>testProp#1">>)).

killed_at_a_case_reports_the_last_case_test() ->
    Result = run(testPropertyHangAtCase),
    Text = failure_text(Result),
    ?assert(contains(Text, <<"timed out at case 37 of 100">>)),
    ?assert(contains(Text, <<"FakeTest>>testProp#1">>)),
    ?assert(contains(Text, <<"test timeout">>)).

killed_while_shrinking_reports_the_failure_and_token_test() ->
    Result = run(testPropertyHangShrinking),
    Text = failure_text(Result),
    ?assert(contains(Text, <<"timed out while shrinking; failed at case 37 of 100">>)),
    ?assert(contains(Text, <<"#(5, 9)">>)),
    ?assert(contains(Text, <<"boom">>)),
    ?assert(contains(Text, <<"--property-replay \"tok1\"">>)).

killed_after_a_shrink_reports_the_best_so_far_test() ->
    Result = run(testPropertyHangAfterShrink),
    Text = failure_text(Result),
    ?assert(contains(Text, <<"best so far after 4 steps: #(1)">>)),
    ?assert(contains(Text, <<"--property-replay \"tok2\"">>)),
    ?assertNot(contains(Text, <<"tok1">>)).

%%% The deadline is extended, and only to the cap.

an_announcing_test_is_extended_past_its_timeout_test() ->
    %% 150 ms timeout, but the cap allows 600 ms and the property wants more.
    T0 = erlang:monotonic_time(millisecond),
    _ = run(testPropertyHangsWithBigBudget),
    Elapsed = erlang:monotonic_time(millisecond) - T0,
    ?assert(Elapsed >= ?CAP_MS - 50).

the_cap_is_never_exceeded_test() ->
    T0 = erlang:monotonic_time(millisecond),
    Result = run(testPropertyHangsWithBigBudget),
    Elapsed = erlang:monotonic_time(millisecond) - T0,
    ?assertMatch({fail, _, _, _, _}, Result),
    ?assert(Elapsed =< ?CAP_MS + 400).

a_cap_below_the_timeout_never_shortens_the_test_test() ->
    %% The cap bounds an extension; it does not cut the test's own timeout.
    T0 = erlang:monotonic_time(millisecond),
    _ = run(testPropertyHangsWithBigBudget, 400, 100),
    Elapsed = erlang:monotonic_time(millisecond) - T0,
    ?assert(Elapsed >= 350).

the_runner_answers_the_deadline_it_set_test() ->
    register(tc_property_probe, self()),
    try
        ?assertEqual(
            {pass, testPropertyReportsDeadline}, run(testPropertyReportsDeadline, 5000, 60000)
        ),
        receive
            {deadline, Deadline, SentAt} ->
                %% 3 cases x 100 ms plus the shrink budget, from the announce
                Budget = 3 * 100 + beamtalk_property:default_max_shrink_ms(),
                ?assert(Deadline >= SentAt + Budget - 50),
                ?assert(Deadline =< SentAt + Budget + 50)
        after 1000 -> ?assert(false)
        end
    after
        unregister(tc_property_probe)
    end.

a_second_announce_never_moves_the_deadline_back_test() ->
    register(tc_property_probe, self()),
    try
        ?assertEqual(
            {pass, testPropertyAnnouncesTwice}, run(testPropertyAnnouncesTwice, 5000, 60000)
        ),
        receive
            {deadlines, D1, D2} -> ?assert(D2 >= D1)
        after 1000 -> ?assert(false)
        end
    after
        unregister(tc_property_probe)
    end.

%%% With the real engine (beamtalk_property), not a stand-in.

real_engine_hang_at_the_first_case_is_reported_with_its_case_test() ->
    Result = run(testRealPropertyHangsAtCase, 400, 400),
    Text = failure_text(Result),
    ?assert(contains(Text, <<"FakeTest>>testRealPropertyHangsAtCase#1">>)),
    ?assert(contains(Text, <<"timed out at case 1 of 100">>)).

%% Shrinking knows the test's deadline (the runner answers a property `start` with
%% it): it stops 1 s before it and the engine reports the failure itself, rather
%% than the runner killing the test with the best shrink so far.
real_engine_shrinking_stops_before_the_deadline_test() ->
    T0 = erlang:monotonic_time(millisecond),
    Result = run(testRealPropertyHangsWhileShrinking, 400, 400),
    Elapsed = erlang:monotonic_time(millisecond) - T0,
    Text = failure_text(Result),
    %% BT-6454: a property that fails on its own carries its `property` object
    %% too, with the run's base seed and the token of the best shrink.
    ?assertMatch(
        {fail, _, _, _, #{
            property := #{
                name := <<"FakeTest>>testRealPropertyHangsWhileShrinking#1">>,
                baseSeed := 0,
                'case' := 1,
                token := <<"FakeTest>>testRealPropertyHangsWhileShrinking#1=p1.", _/binary>>
            }
        }},
        Result
    ),
    ?assert(contains(Text, <<"shrinking stopped at its limit">>)),
    ?assert(contains(Text, <<"property-replay">>)),
    ?assert(Elapsed < 400).

%%% BT-6498: a caught property failure leaves no `property` object on a later
%%% plain failure, and a replay that never reaches its property is not a pass.

a_caught_property_failure_is_not_a_later_failures_property_test() ->
    Result = run(testCaughtPropertyThenPlainFailure, 5000, 60000),
    ?assertMatch({fail, testCaughtPropertyThenPlainFailure, _, _}, Result),
    ?assert(contains(failure_text(Result), <<"a later assert failed">>)).

a_replay_whose_property_is_never_reached_fails_test() ->
    Token = <<"FakeTest>>testRealPropertyPasses#2=p1.AA">>,
    Result = beamtalk_test_case:with_property_options(#{replay => Token}, fun() ->
        run(testRealPropertyPasses, 5000, 60000)
    end),
    Text = failure_text(Result),
    ?assert(contains(Text, <<"property not replayed">>)),
    ?assert(contains(Text, <<"FakeTest>>testRealPropertyPasses#2">>)),
    ?assert(contains(Text, Token)).

a_replay_that_reaches_its_passing_property_passes_test() ->
    Token = <<"FakeTest>>testRealPropertyPasses#1=p1.AA">>,
    ?assertEqual(
        {pass, testRealPropertyPasses},
        beamtalk_test_case:with_property_options(#{replay => Token}, fun() ->
            run(testRealPropertyPasses, 5000, 60000)
        end)
    ).

%%% A test that ends drops the messages.

a_property_that_ends_leaves_no_messages_and_no_property_entry_test() ->
    Result = run(testPropertyEnds, 5000, 60000),
    ?assertEqual({pass, testPropertyEnds}, Result),
    receive
        {property, _, _} -> ?assert(false)
    after 0 -> ok
    end.

%%% The entry in JSON, and the text JUnit prints.

json_carries_the_property_for_a_timed_out_property_test() ->
    Result = run(testPropertyHangAfterShrink),
    Json = json_of(Result),
    #{<<"property">> := Property, <<"error">> := Error} = Json,
    ?assertEqual(<<"FakeTest>>testProp#1">>, maps:get(<<"name">>, Property)),
    ?assertEqual(37, maps:get(<<"case">>, Property)),
    ?assertEqual(true, maps:get(<<"shrunk">>, Property)),
    ?assertEqual(<<"tok2">>, maps:get(<<"token">>, Property)),
    ?assertEqual(4, maps:get(<<"shrinkSteps">>, Property)),
    ?assertEqual(0, maps:get(<<"baseSeed">>, Property)),
    %% The JUnit failure body is this same text.
    ?assert(contains(Error, <<"--property-replay \"tok2\"">>)).

json_property_case_is_null_until_a_case_runs_test() ->
    Json = json_of(run(testPropertyHangBeforeCase)),
    #{<<"property">> := Property} = Json,
    ?assertEqual(null, maps:get(<<"case">>, Property)),
    ?assertEqual(null, maps:get(<<"token">>, Property)),
    ?assertEqual(false, maps:get(<<"shrunk">>, Property)).

json_has_no_property_for_a_plain_timeout_test() ->
    Json = json_of(run(testHangPlain)),
    ?assertNot(maps:is_key(<<"property">>, Json)).

json_of(Outcome) ->
    Structured = beamtalk_test_case:structure_results('FakeTest', [Outcome], 0.0),
    Result = Structured#{'$beamtalk_class' => 'TestResult'},
    [Test] = maps:get(<<"tests">>, json:decode(beamtalk_test_runner:result_to_json(Result))),
    Test.
