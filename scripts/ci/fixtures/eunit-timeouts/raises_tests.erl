%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%% Fixture for scripts/ci/test-lint-eunit-timeouts.sh: two raises the lint must count,
%% and shapes it must not (a comment, a string, a timer message, a 2-tuple).
-module(raises_tests).
-define(T, 15).

%% {timeout, 99, not_a_raise} in a comment
a_test_() ->
    {timeout, 30, fun() -> ok end}.

b_test_() ->
    {timeout, ?T,
        fun() ->
            "{timeout, 99, in_a_string}",
            ok
        end}.

timer_message(TRef) ->
    receive
        {timeout, TRef, tick} -> ok
    after 0 -> {timeout, TRef}
    end.
