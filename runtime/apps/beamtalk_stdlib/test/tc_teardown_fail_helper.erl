%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%% Helper for the teardown-failure tests in beamtalk_test_case_stdlib_tests:
%% tearDown and tearDownOnce raise, the test passes.
-module(tc_teardown_fail_helper).

-export([new/0, dispatch/3]).

new() ->
    #{'$beamtalk_class' => 'FakeTest'}.

dispatch(testPass, [], _Instance) ->
    nil;
dispatch(Selector, [], _Instance) when Selector =:= tearDown; Selector =:= tearDownOnce ->
    error({failed_in, Selector}).
