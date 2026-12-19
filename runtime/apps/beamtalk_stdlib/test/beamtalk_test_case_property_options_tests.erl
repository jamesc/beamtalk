%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_test_case_property_options_tests).

-moduledoc """
The property options of a run (ADR 0163 decision 3, BT-6454): where
`beamtalk_test_case:property_options/0` takes them from, how a call overrides
them for the tests it starts, and how a replay token is checked before a test
runs.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

-define(APP, beamtalk_stdlib).
-define(KEYS, [property_seed, property_cases, property_replay]).

%% Run `Fun` with the three application env keys as `Env` (key => value; an
%% absent key is unset), and put them back afterwards.
with_env(Env, Fun) ->
    Saved = [{K, application:get_env(?APP, K)} || K <- ?KEYS],
    [application:unset_env(?APP, K) || K <- ?KEYS],
    [application:set_env(?APP, K, V) || {K, V} <- maps:to_list(Env)],
    try
        Fun()
    after
        [
            case Old of
                {ok, V} -> application:set_env(?APP, K, V);
                undefined -> application:unset_env(?APP, K)
            end
         || {K, Old} <- Saved
        ]
    end.

run(Selector) ->
    beamtalk_test_case:run_test_method_limited(
        'FakeTest',
        tc_run_helper,
        Selector,
        #{},
        nil,
        #{timeout_ms => 5000, property_cap_ms => 5000}
    ).

options_text({fail, _Name, Text, _Frames}) -> Text.

defaults_are_a_pull_requests_run_test() ->
    with_env(#{}, fun() ->
        ?assertEqual(
            #{seed => 0, cases => undefined, replay => undefined},
            beamtalk_test_case:property_options()
        )
    end).

the_application_env_is_the_run_when_nothing_overrides_it_test() ->
    with_env(
        #{property_seed => 42, property_cases => 10000, property_replay => <<"T>>t#1=p1.AA">>},
        fun() ->
            %% A replay is never taken from the environment: only a call gives one.
            ?assertEqual(
                #{seed => 42, cases => 10000, replay => undefined},
                beamtalk_test_case:property_options()
            )
        end
    ).

an_override_applies_to_one_call_and_is_undone_test() ->
    with_env(#{property_seed => 1}, fun() ->
        Inside = beamtalk_test_case:with_property_options(#{seed => 9, cases => 5}, fun() ->
            beamtalk_test_case:property_options()
        end),
        ?assertEqual(#{seed => 9, cases => 5, replay => undefined}, Inside),
        ?assertEqual(
            #{seed => 1, cases => undefined, replay => undefined},
            beamtalk_test_case:property_options()
        ),
        %% White-box: the override must leave no process-dictionary key behind.
        ?assertEqual(undefined, get(beamtalk_property_options))
    end).

an_override_is_undone_when_the_call_raises_test() ->
    with_env(#{}, fun() ->
        ?assertError(
            boom,
            beamtalk_test_case:with_property_options(#{seed => 9}, fun() -> error(boom) end)
        ),
        ?assertEqual(0, maps:get(seed, beamtalk_test_case:property_options()))
    end).

overrides_nest_test() ->
    with_env(#{}, fun() ->
        Seeds = beamtalk_test_case:with_property_options(#{seed => 3, cases => 8}, fun() ->
            Inner = beamtalk_test_case:with_property_options(#{seed => 4}, fun() ->
                beamtalk_test_case:property_options()
            end),
            {Inner, beamtalk_test_case:property_options()}
        end),
        ?assertEqual(
            {
                #{seed => 4, cases => 8, replay => undefined},
                #{seed => 3, cases => 8, replay => undefined}
            },
            Seeds
        )
    end).

the_test_process_gets_the_options_of_the_runner_test() ->
    with_env(#{}, fun() ->
        Text = beamtalk_test_case:with_property_options(
            #{seed => 77, cases => 12, replay => <<"A>>b#1=p1.AA">>},
            fun() -> options_text(run(testReportsPropertyOptions)) end
        ),
        ?assertEqual(0, element(1, binary:match(Text, <<"77 12 <<\"A>>b#1=p1.AA\">>">>)))
    end).

the_test_process_gets_the_application_env_when_nothing_overrides_test() ->
    with_env(#{property_seed => 5, property_cases => 6}, fun() ->
        Text = options_text(run(testReportsPropertyOptions)),
        ?assertEqual(0, element(1, binary:match(Text, <<"5 6 undefined">>)))
    end).

%%% `run:replay:` checks the token against the test before it runs anything.

replay_target_test_() ->
    [
        ?_assertEqual(
            ok,
            beamtalk_test_case:replay_token_target(
                <<"FakeTest>>testProp#1=p1.AA">>, 'FakeTest', testProp
            )
        ),
        ?_assertMatch(
            {error, <<"The replay token is for Other>>testProp, not FakeTest>>testProp">>},
            beamtalk_test_case:replay_token_target(
                <<"Other>>testProp#1=p1.AA">>, 'FakeTest', testProp
            )
        ),
        ?_assertMatch(
            {error, <<"The replay token is for FakeTest>>testOther, not FakeTest>>testProp">>},
            beamtalk_test_case:replay_token_target(
                <<"FakeTest>>testOther#2=p1.AA">>, 'FakeTest', testProp
            )
        ),
        ?_assertMatch(
            {error, <<"Invalid property replay token: malformed">>},
            beamtalk_test_case:replay_token_target(<<"nonsense">>, 'FakeTest', testProp)
        ),
        ?_assertMatch(
            {error, <<"Invalid property replay token: {unknown_version,<<\"p9\">>}">>},
            beamtalk_test_case:replay_token_target(
                <<"FakeTest>>testProp#1=p9.AA">>, 'FakeTest', testProp
            )
        )
    ].

run_replay_refuses_a_bad_token_test_() ->
    Refused = fun(Token, Part) ->
        fun() ->
            ?assertBtError(
                invalid_argument, 'TestRunner', run_replay, beamtalk_test_runner:run_replay(Token)
            ),
            Error =
                try beamtalk_test_runner:run_replay(Token) of
                    R -> erlang:error({not_refused, R})
                catch
                    error:Raised -> Raised
                end,
            #{error := #beamtalk_error{message = Msg}} = Error,
            ?assertNotEqual(nomatch, binary:match(beamtalk_text:to_binary(Msg), Part))
        end
    end,
    [
        {"malformed", Refused(<<"nonsense">>, <<"Invalid property replay token">>)},
        {"not a loaded test class",
            Refused(<<"NoSuchTestClassBt6454>>testX#1=p1.AA">>, <<"not a loaded test class">>)}
    ].
