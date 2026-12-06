%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_eunit_progress_tests).

%%% **DDD Context:** Runtime Context (test support)

%% BT-5865: the EUnit progress listener names the open stack (module, fixture,
%% test) when a test runs past the stall threshold or nothing happens for that
%% long, at most once per threshold, and stays quiet while a long module or
%% application keeps producing events.

-include_lib("eunit/include/eunit.hrl").

-define(U, "unnamed group or fixture").

group(Label, Started) -> #{kind => group, label => Label, started => Started}.
test(Label, Started) -> #{kind => test, label => Label, started => Started}.
watch(LastEvent, LastReport) -> #{last_event => LastEvent, last_report => LastReport}.

nothing_reported_before_the_threshold_test() ->
    Open = #{[1] => group("module 'm'", 0), [1, 1] => test("m:t_test/0", 100)},
    ?assertMatch({[], _}, beamtalk_eunit_progress:stalled(Open, watch(100, 0), 60099, 60000)).

stuck_test_reports_its_module_and_fixture_outermost_first_test() ->
    Open = #{
        [1, 2, 1] => test("m:slow_test/0:42", 1000),
        [1] => group("module 'm'", 0),
        [1, 2] => group("setup fixture", 500)
    },
    {Stack, _} = beamtalk_eunit_progress:stalled(Open, watch(1000, 0), 62000, 60000),
    ?assertEqual(
        [
            {[1], "module 'm'", 62},
            {[1, 2], "setup fixture", 61},
            {[1, 2, 1], "m:slow_test/0:42", 61}
        ],
        Stack
    ).

%% The Windows log of the first version: an application group open for
%% minutes was reported every minute although its tests kept passing.
long_group_with_recent_events_is_not_a_stall_test() ->
    Open = #{[1] => group("application 'a'", 0), [1, 5] => test("m:quick_test/0", 299000)},
    ?assertMatch({[], _}, beamtalk_eunit_progress:stalled(Open, watch(299000, 0), 300000, 60000)).

%% No test open and no event for the threshold: a fixture's setup is stuck.
quiet_setup_is_a_stall_test() ->
    Open = #{[1] => group("module 'm'", 0), [1, 1] => group(?U, 1000)},
    ?assertMatch(
        {[{[1], "module 'm'", 61}, {[1, 1], ?U, 60}], _},
        beamtalk_eunit_progress:stalled(Open, watch(1000, 0), 61000, 60000)
    ).

report_repeats_once_per_threshold_test() ->
    Open = #{[1] => group("module 'm'", 0), [1, 1] => test("m:t_test/0", 0)},
    {[_, _], W1} = beamtalk_eunit_progress:stalled(Open, watch(0, 0), 60000, 60000),
    %% Next tick: reported 5 s ago, so quiet.
    ?assertMatch({[], _}, beamtalk_eunit_progress:stalled(Open, W1, 65000, 60000)),
    %% One threshold later it is reported again.
    ?assertMatch({[_, _], _}, beamtalk_eunit_progress:stalled(Open, W1, 120000, 60000)).

%% EUnit's unnamed nesting groups are left out, except one with nothing open
%% inside it.
unnamed_groups_shown_only_when_innermost_test() ->
    Open = #{
        [1] => group("module 'm'", 0),
        [1, 1] => group(?U, 0),
        [1, 1, 1] => test("m:slow_test/0", 0)
    },
    ?assertMatch(
        {[{[1], "module 'm'", 60}, {[1, 1, 1], "m:slow_test/0", 60}], _},
        beamtalk_eunit_progress:stalled(Open, watch(0, 0), 60000, 60000)
    ).

label_names_source_line_and_desc_test() ->
    ?assertEqual(
        "m:f_test/0:12 (it works)",
        beamtalk_eunit_progress:label(
            test, [{source, {m, f_test, 0}}, {line, 12}, {desc, <<"it works">>}]
        )
    ),
    ?assertEqual("m:f_test/0", beamtalk_eunit_progress:label(test, [{source, {m, f_test, 0}}])),
    ?assertEqual("module 'm'", beamtalk_eunit_progress:label(group, [{desc, <<"module 'm'">>}])),
    ?assertEqual(?U, beamtalk_eunit_progress:label(group, [{desc, undefined}])).
