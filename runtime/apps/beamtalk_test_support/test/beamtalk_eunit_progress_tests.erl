%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_eunit_progress_tests).

%%% **DDD Context:** Runtime Context (test support)

%% BT-5865: the EUnit progress listener names the open stack (module, fixture,
%% test) once a test has run past the stall threshold, and repeats it once per
%% threshold, not on every tick.

-include_lib("eunit/include/eunit.hrl").

entry(Label, Started) -> #{label => Label, started => Started, reported => Started}.

nothing_reported_before_the_threshold_test() ->
    Open = #{[1] => entry("module 'm'", 0), [1, 1] => entry("m:t_test/0", 100)},
    ?assertMatch({[], Open}, beamtalk_eunit_progress:stalled(Open, 59999, 60000)).

stuck_test_reports_its_module_and_fixture_outermost_first_test() ->
    Open = #{
        [1, 2, 1] => entry("m:slow_test/0:42", 1000),
        [1] => entry("module 'm'", 0),
        [1, 2] => entry("setup fixture", 500)
    },
    {Stack, _} = beamtalk_eunit_progress:stalled(Open, 62000, 60000),
    ?assertEqual(
        [
            {[1], "module 'm'", 62},
            {[1, 2], "setup fixture", 61},
            {[1, 2, 1], "m:slow_test/0:42", 61}
        ],
        Stack
    ).

report_repeats_once_per_threshold_test() ->
    Open = #{[1] => entry("module 'm'", 0)},
    {[_], Open1} = beamtalk_eunit_progress:stalled(Open, 60000, 60000),
    %% Next tick: already reported, so quiet.
    ?assertMatch({[], _}, beamtalk_eunit_progress:stalled(Open1, 65000, 60000)),
    %% One threshold later it is reported again.
    ?assertMatch({[{[1], _, 120}], _}, beamtalk_eunit_progress:stalled(Open1, 120000, 60000)).

label_names_source_line_and_desc_test() ->
    ?assertEqual(
        "m:f_test/0:12 (it works)",
        beamtalk_eunit_progress:label(
            test, [{source, {m, f_test, 0}}, {line, 12}, {desc, <<"it works">>}]
        )
    ),
    ?assertEqual("m:f_test/0", beamtalk_eunit_progress:label(test, [{source, {m, f_test, 0}}])),
    ?assertEqual("module 'm'", beamtalk_eunit_progress:label(group, [{desc, <<"module 'm'">>}])),
    ?assertEqual("group", beamtalk_eunit_progress:label(group, [{desc, undefined}])).
