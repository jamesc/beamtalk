%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_ops_dev_property_tests).

-moduledoc """
The property options of the `test` and `test-all` ops (ADR 0163 decision 3,
BT-6454): `propertySeed`, `propertyCases` and `propertyReplay` are checked
before anything runs, and a replay is the one test its token names.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

test_op(Params) ->
    beamtalk_repl_ops_dev:handle_term(<<"test">>, Params, undefined, self()).

error_text({error, #beamtalk_error{message = Message}}) ->
    beamtalk_text:to_binary(Message);
error_text(Other) ->
    erlang:error({not_an_error, Other}).

mentions(Text, Part) -> binary:match(Text, Part) =/= nomatch.

bad_options_are_refused_before_a_run_test_() ->
    Refused = fun(Params, Part) ->
        fun() ->
            Text = error_text(test_op(Params)),
            ?assert(mentions(Text, Part))
        end
    end,
    [
        {"a negative seed", Refused(#{<<"propertySeed">> => -1}, <<"'propertySeed' must be">>)},
        {"a seed that is not an integer",
            Refused(#{<<"propertySeed">> => <<"random">>}, <<"'propertySeed' must be">>)},
        {"zero cases", Refused(#{<<"propertyCases">> => 0}, <<"'propertyCases' must be">>)},
        {"cases as text",
            Refused(#{<<"propertyCases">> => <<"100">>}, <<"'propertyCases' must be">>)},
        {"an empty token",
            Refused(#{<<"propertyReplay">> => <<>>}, <<"'propertyReplay' must be">>)},
        {"a token that is not text",
            Refused(#{<<"propertyReplay">> => 7}, <<"'propertyReplay' must be">>)}
    ].

bad_options_are_refused_by_test_all_too_test() ->
    Result = beamtalk_repl_ops_dev:handle_term(
        <<"test-all">>, #{<<"propertyCases">> => -5}, undefined, self()
    ),
    ?assert(mentions(error_text(Result), <<"'propertyCases' must be">>)).

a_replay_runs_the_one_test_its_token_names_so_it_takes_no_scope_test_() ->
    Token = <<"CounterTest>>testX#1=p1.AA">>,
    [
        {"class", fun() ->
            Text = error_text(
                test_op(#{<<"propertyReplay">> => Token, <<"class">> => <<"CounterTest">>})
            ),
            ?assert(mentions(Text, <<"give no 'class' or 'file'">>))
        end},
        {"file", fun() ->
            Text = error_text(
                test_op(#{<<"propertyReplay">> => Token, <<"file">> => <<"test/a.bt">>})
            ),
            ?assert(mentions(Text, <<"give no 'class' or 'file'">>))
        end}
    ].

a_replay_token_is_checked_by_the_runner_test_() ->
    [
        {"malformed", fun() ->
            Text = error_text(test_op(#{<<"propertyReplay">> => <<"nonsense">>})),
            ?assert(mentions(Text, <<"Invalid property replay token">>))
        end},
        {"a class that is not loaded", fun() ->
            Text = error_text(
                test_op(#{<<"propertyReplay">> => <<"NoSuchTestClassBt6454>>testX#1=p1.AA">>})
            ),
            ?assert(mentions(Text, <<"not a loaded test class">>))
        end}
    ].

test_all_with_a_token_is_a_replay_not_a_full_run_test_() ->
    [
        {"a token for a class that is not loaded is the replay's error, not a full run", fun() ->
            Text = error_text(
                beamtalk_repl_ops_dev:handle_term(
                    <<"test-all">>,
                    #{<<"propertyReplay">> => <<"NoSuchTestClassBt6454>>testX#1=p1.AA">>},
                    undefined,
                    self()
                )
            ),
            ?assert(mentions(Text, <<"not a loaded test class">>))
        end}
    ].

the_options_apply_to_the_request_alone_test() ->
    Before = beamtalk_test_case:property_options(),
    _ = test_op(#{<<"propertySeed">> => 99, <<"propertyReplay">> => <<"nonsense">>}),
    ?assertEqual(Before, beamtalk_test_case:property_options()).
