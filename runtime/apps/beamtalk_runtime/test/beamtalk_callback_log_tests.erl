%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_callback_log_tests).

%%% **DDD Context:** Runtime Context

-moduledoc "EUnit tests for beamtalk_callback_log (BT-7290).".

-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").

-define(STACK, [{m, f, 1, [{file, "m.erl"}, {line, 3}]}]).

%% The numbers at which the errors are logged.
logged(Errors) ->
    {Logged, _} = lists:foldl(
        fun({Class, Reason, Stack}, {Acc, Tally0}) ->
            case beamtalk_callback_log:tally(Class, Reason, Stack, Tally0) of
                {log, N, Tally} -> {[N | Acc], Tally};
                {quiet, _, Tally} -> {Acc, Tally}
            end
        end,
        {[], #{}},
        Errors
    ),
    lists:reverse(Logged).

tally_logs_at_growing_intervals_test() ->
    ?assertEqual(
        [1, 2, 4, 8, 16, 32, 64], logged(lists:duplicate(100, {error, badarg, ?STACK}))
    ).

%% The value in an error may differ each time; its kind and place do not.
tally_ignores_the_values_in_an_error_test() ->
    Errors = [{error, {badmatch, N}, [{m, f, [N], [{line, 3}]}]} || N <- lists:seq(1, 8)],
    ?assertEqual([1, 2, 4, 8], logged(Errors)),
    Raised = [
        {error,
            #{
                error => beamtalk_error:with_message(
                    beamtalk_error:new(type_error, 'Counter', 'add:'), integer_to_binary(N)
                )
            },
            ?STACK}
     || N <- lists:seq(1, 8)
    ],
    ?assertEqual([1, 2, 4, 8], logged(Raised)).

tally_tells_kinds_and_places_apart_test() ->
    A = {error, badarg, ?STACK},
    B = {error, badarg, [{m, f, 1, [{line, 4}]}]},
    C = {throw, badarg, ?STACK},
    D = {error, badarith, ?STACK},
    ?assertEqual([1, 2, 1, 1, 1], logged([A, A, A, B, C, D])).

%% An error that is at a new place each time cannot flood the log either.
tally_is_bounded_test() ->
    Errors = [{error, badarg, [{m, f, 1, [{line, N}]}]} || N <- lists:seq(1, 1000)],
    ?assert(length(logged(Errors)) < 30).

%% The callers are in a `catch`: an error of the helper would do the harm that it reports.
nothing_that_is_raised_breaks_the_helper_test() ->
    Reasons = [
        value(#{}),
        value(#{error => not_an_error}),
        value(#{error => value(#{})}),
        value(#{raw_stacktrace => not_a_stack}),
        #{?BT_CLASS_TAG_KEY => "no class"},
        #{error => value(#{})},
        beamtalk_error:new(type_error, 'Counter', 'add:'),
        #beamtalk_error{kind = "bad", message = {not_a, text}, details = none},
        {beamtalk_error, too_short},
        {badfun, value(#{})},
        {value(#{}), []},
        {},
        [improper | list],
        <<255>>,
        self(),
        fun erlang:self/0,
        undef,
        killed
    ],
    Stacks = [[], ?STACK, [{fun erlang:self/0, [], []}], [{no_such_module, f, [value(#{})], []}]],
    [
        begin
            {log, 1, _} = beamtalk_callback_log:tally(Class, Reason, Stack, #{}),
            ?assertEqual(
                ok,
                beamtalk_callback_log:warn(<<"A callback">>, Class, Reason, Stack, #{
                    domain => [beamtalk, runtime]
                })
            )
        end
     || Class <- [error, exit, throw], Reason <- Reasons, Stack <- Stacks
    ].

a_thrown_value_is_in_the_text_test() ->
    beamtalk_test_log:with_capture(fun() ->
        ok = beamtalk_callback_log:warn(
            <<"A callback">>, throw, value(#{millis => 5}), ?STACK, #{
                domain => [beamtalk, runtime]
            }
        ),
        {ok, #{msg := {Format, Args}}} = beamtalk_test_log:await(
            fun(#{level := Level}) -> Level =:= warning end, 1000
        ),
        ?assertNotEqual(nomatch, string:find(io_lib:format(Format, Args), "Duration"))
    end).

value(Slots) ->
    Slots#{?BT_CLASS_TAG_KEY => 'Duration'}.

stale_block_ignores_other_errors_test() ->
    ?assertEqual(none, beamtalk_callback_log:stale_block({badfun, not_a_block}, [])),
    ?assertEqual(none, beamtalk_callback_log:stale_block(undef, [{m, f, [], []}])),
    ?assertEqual(none, beamtalk_callback_log:stale_block(badarg, [])).

is_replaced_test() ->
    Name = beamtalk_callback_log_tests_reloaded,
    Load = fun(N) ->
        ok = beamtalk_test_module:load(
            Name,
            io_lib:format(
                "-module(~ts).~n-export([block/0]).~nblock() -> fun() -> ~b end.~n", [Name, N]
            )
        )
    end,
    try
        Load(1),
        Block = Name:block(),
        ?assertNot(beamtalk_callback_log:is_replaced(Block)),
        Load(2),
        ?assert(beamtalk_callback_log:is_replaced(Block)),
        ok = beamtalk_test_module:unload(Name),
        ?assert(beamtalk_callback_log:is_replaced(Block)),
        ?assertNot(beamtalk_callback_log:is_replaced(fun erlang:self/0))
    after
        beamtalk_test_module:unload(Name)
    end.

a_block_of_an_old_evaluation_is_explained_test() ->
    Name = beamtalk_module_name:repl_eval_module(1 bsl 51),
    Load = fun(N) ->
        ok = beamtalk_test_module:load(
            Name,
            io_lib:format(
                "-module(~ts).~n-export([block/0]).~nblock() -> fun() -> ~b end.~n", [Name, N]
            )
        ),
        Name:block()
    end,
    try
        [Block | _] = lists:map(Load, [1, 2, 3]),
        beamtalk_test_log:with_capture(fun() ->
            try Block() of
                _ -> error(block_still_works)
            catch
                Class:Reason:Stack ->
                    ok = beamtalk_callback_log:warn(<<"A callback">>, Class, Reason, Stack, #{
                        domain => [beamtalk, runtime]
                    })
            end,
            {ok, #{msg := {Format, Args}}} = beamtalk_test_log:await(
                fun(#{level := Level}) -> Level =:= warning end, 1000
            ),
            Text = io_lib:format(Format, Args),
            ?assertNotEqual(nomatch, string:find(Text, "comes from an old evaluation")),
            ?assertNotEqual(nomatch, string:find(Text, "Evaluate the block again"))
        end)
    after
        beamtalk_test_module:unload(Name)
    end.
