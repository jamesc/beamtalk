%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_test_report_tests).

-moduledoc """
EUnit tests for beamtalk_test_report where a run is not reported (a workspace,
`test-docs`, an escript). What a reported run writes is tested with the command
that reads it: `crates/beamtalk-cli/tests/cli/cli_test_log.rs`.
""".
-include_lib("eunit/include/eunit.hrl").

an_unreported_class_runs_under_its_callers_group_leader_test() ->
    Leader = group_leader(),
    Result = beamtalk_test_report:in_class('SomeTest', fun() ->
        ?assertEqual(Leader, group_leader()),
        ?assertEqual(none, beamtalk_test_report:start_test('SomeTest', testIt)),
        ok = beamtalk_test_report:enter_test(none),
        ok = beamtalk_test_report:end_test(none, {pass, testIt}),
        #{'$beamtalk_class' => 'TestResult'}
    end),
    ?assertEqual(#{'$beamtalk_class' => 'TestResult'}, Result),
    ?assertEqual(Leader, group_leader()).

an_unreported_native_module_answers_its_result_test() ->
    ?assert(beamtalk_test_report:in_native_module(some_tests, fun() -> ok end)),
    ?assertNot(beamtalk_test_report:in_native_module(some_tests, fun() -> error end)).

an_event_of_no_test_is_not_kept_test() ->
    ?assertNot(beamtalk_test_report:keep(#{meta => #{gl => group_leader()}}, "text")),
    ?assertNot(beamtalk_test_report:keep(#{meta => #{}}, "text")).

%% The relay answers as the group leader it forwards to, and once more after it
%% has hibernated.
a_relay_forwards_to_its_own_group_leader_test() ->
    Self = self(),
    Relay = spawn(fun() ->
        true = group_leader(Self, self()),
        beamtalk_test_report:relay()
    end),
    lists:foreach(
        fun(Ref) ->
            Relay ! not_a_request,
            Relay ! {io_request, Self, Ref, {put_chars, unicode, <<"x">>}},
            receive
                {io_request, From, Ref, Request} ->
                    ?assertEqual({Self, {put_chars, unicode, <<"x">>}}, {From, Request})
            end
        end,
        [make_ref(), make_ref()]
    ),
    exit(Relay, kill).
