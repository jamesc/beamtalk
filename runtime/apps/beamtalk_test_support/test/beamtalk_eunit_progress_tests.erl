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
    ?assertEqual(
        "unnamed group or fixture", beamtalk_eunit_progress:label(group, [{desc, undefined}])
    ).

%% EUnit's unnamed nesting groups are left out of the stack, except as its
%% deepest entry: then a fixture's setup is what is stuck.
unnamed_groups_shown_only_when_deepest_test() ->
    U = "unnamed group or fixture",
    InTest = #{
        [1] => entry("module 'm'", 0),
        [1, 1] => entry(U, 0),
        [1, 1, 1] => entry("m:slow_test/0", 0)
    },
    ?assertMatch(
        {[{[1], "module 'm'", 60}, {[1, 1, 1], "m:slow_test/0", 60}], _},
        beamtalk_eunit_progress:stalled(InTest, 60000, 60000)
    ),
    InSetup = #{[1] => entry("module 'm'", 0), [1, 1] => entry(U, 0)},
    ?assertMatch(
        {[{[1], "module 'm'", 60}, {[1, 1], U, 60}], _},
        beamtalk_eunit_progress:stalled(InSetup, 60000, 60000)
    ).

%% Entries opened at different times are reported together, once per
%% threshold, not each on its own schedule (which doubled the output).
staggered_entries_reported_together_test() ->
    Open = #{
        [1] => #{label => "module 'm'", started => 0, reported => 70000},
        [1, 1] => entry("m:t_test/0", 10000)
    },
    %% The test comes due; the module, reported 5 s ago, is shown beside it.
    {[_, _], Open1} = beamtalk_eunit_progress:stalled(Open, 75000, 60000),
    %% 60 s after the module's own last report, but only 55 s after both were
    %% shown together: quiet.
    ?assertMatch({[], _}, beamtalk_eunit_progress:stalled(Open1, 130000, 60000)),
    ?assertMatch({[_, _], _}, beamtalk_eunit_progress:stalled(Open1, 135000, 60000)).
