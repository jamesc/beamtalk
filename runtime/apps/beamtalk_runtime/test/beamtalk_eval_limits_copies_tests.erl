%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_eval_limits_copies_tests).

-moduledoc """
Unit tests for `beamtalk_eval_limits:check_copies/1` (BT-7178): values that share so
much that a copy, which shares nothing, would use up the memory.
""".
-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%% Each step uses the two before it, as `h2 := [h1 value + h0 value]` does.
steps(Make, N) ->
    lists:foldl(fun(_, [B, A | _] = Steps) -> [Make(A, B) | Steps] end, [1, 2], lists:seq(1, N)).

kinds() ->
    [
        fun(A, B) -> fun() -> {A, B} end end,
        fun(A, B) -> #{a => A, b => B} end,
        fun(A, B) -> #{A => B} end,
        fun(A, B) -> {A, B} end,
        fun(A, B) -> [A, B] end,
        fun(A, B) -> [A | B] end
    ].

fifty_steps_are_refused_test() ->
    [
        ?assertBtError(resource_limit, beamtalk_eval_limits:check_copies(hd(steps(Make, 50))))
     || Make <- kinds()
    ].

a_few_steps_pass_test() ->
    [ok = beamtalk_eval_limits:check_copies(steps(Make, 15)) || Make <- kinds()].

%% 10 million words, more than the limit, but a copy takes no more than the list does.
a_large_value_without_sharing_passes_test() ->
    ?assertEqual(ok, beamtalk_eval_limits:check_copies(lists:seq(1, 5_000_000))).

one_block_after_another_passes_test() ->
    Chain = lists:foldl(fun(_, F) -> fun() -> F end end, 1, lists:seq(1, 10_000)),
    ?assertEqual(ok, beamtalk_eval_limits:check_copies(Chain)).

%% A session gets a copy after each input. It shares nothing, so it is as large as it looks.
steps_that_are_copied_in_between_are_refused_test() ->
    ?assertEqual(refused, copied_steps([1, 2], 40)).

copied_steps(_Steps, 0) ->
    passed;
copied_steps([B, A | _] = Steps, N) ->
    Next = [fun() -> {A, B} end | Steps],
    try beamtalk_eval_limits:check_copies(Next) of
        ok -> copied_steps(binary_to_term(term_to_binary(Next)), N - 1)
    catch
        error:#{error := #beamtalk_error{kind = resource_limit}} -> refused
    end.

%% A block that reads a long list holds it, and so does a list of such blocks.
a_block_with_a_large_value_passes_test() ->
    Long = lists:seq(1, 5_000_000),
    Block = fun() -> Long end,
    ?assertEqual(ok, beamtalk_eval_limits:check_copies(Block)),
    ?assertEqual(ok, beamtalk_eval_limits:check_copies([Long, {Block, #{a => Block}}])).
