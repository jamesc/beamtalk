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

%% A test that has passed and the casts nobody understood: the relay keeps them,
%% also from a process that the test started, and the allowed ones don't count.
an_unknown_cast_fails_the_test_it_was_logged_in_test() ->
    Relay = relay_of_a_test(),
    Passed = {pass, testIt},
    ?assertEqual(Passed, beamtalk_test_report:judge(Relay, Passed)),
    in_relay(Relay, fun() ->
        ok = beamtalk_test_report:allow_unknown_cast(fine),
        ok = beamtalk_test_report:unknown_cast(#{class => 'Worker', selector => fine})
    end),
    ?assertEqual(Passed, beamtalk_test_report:judge(Relay, Passed)),
    in_relay(Relay, fun() ->
        ok = beamtalk_test_report:unknown_cast(#{class => 'Worker', selector => 'typo:'})
    end),
    {fail, testIt, Text} = beamtalk_test_report:judge(Relay, Passed),
    ?assertNotEqual(nomatch, binary:match(Text, <<"Worker does not understand 'typo:'">>)),
    ?assertNotEqual(nomatch, binary:match(Text, <<"allowUnknownCast: #typo:">>)),
    ?assertEqual(nomatch, binary:match(Text, <<"fine">>)),
    %% A test that ended another way keeps its outcome.
    ?assertEqual({skip, testIt, <<>>}, beamtalk_test_report:judge(Relay, {skip, testIt, <<>>})).

an_unknown_cast_outside_a_test_is_nobodys_test() ->
    ok = beamtalk_test_report:unknown_cast(#{class => 'Worker', selector => typo}),
    ok = beamtalk_test_report:allow_unknown_cast(typo),
    ?assertEqual({pass, testIt}, beamtalk_test_report:judge(none, {pass, testIt})).

relay_of_a_test() ->
    spawn(fun() ->
        %% White-box: the mark that new_scope/1 leaves in a relay.
        put('$beamtalk_test_scope', {test, 'SomeTest', testIt}),
        beamtalk_test_report:relay()
    end).

%% Run Fun in a process that the test of Relay started, and wait for it.
in_relay(Relay, Fun) ->
    {Pid, Ref} = spawn_monitor(fun() ->
        ok = beamtalk_test_report:enter_test(Relay),
        Fun()
    end),
    receive
        {'DOWN', Ref, process, Pid, Reason} -> ?assertEqual(normal, Reason)
    end.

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
