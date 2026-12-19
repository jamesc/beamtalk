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

label_desc_accepts_lists_and_other_terms_test() ->
    ?assertEqual("plain list", beamtalk_eunit_progress:label(group, [{desc, "plain list"}])),
    ?assertEqual("{a,1}", beamtalk_eunit_progress:label(group, [{desc, {a, 1}}])),
    ?assertEqual("module 'm'", beamtalk_eunit_progress:label(group, [{desc, <<"module 'm'">>}])).

label_omits_a_missing_or_zero_line_test() ->
    Src = {source, {m, f_test, 0}},
    ?assertEqual("m:f_test/0", beamtalk_eunit_progress:label(test, [Src, {line, 0}])),
    ?assertEqual("m:f_test/0", beamtalk_eunit_progress:label(test, [Src, {line, undefined}])),
    ?assertEqual("test", beamtalk_eunit_progress:label(test, [])).

%% The callbacks run in the test process, which stands in for the watchdog.
init_starts_a_linked_watchdog_and_terminate_stops_it_test() ->
    %% In its own process: the watchdog is linked to the caller, and
    %% `terminate/2` kills it with `shutdown`.
    Self = self(),
    {Pid, MRef} = spawn_monitor(fun() ->
        process_flag(trap_exit, true),
        #{watchdog := W} = St = beamtalk_eunit_progress:init([]),
        Alive = is_process_alive(W),
        WRef = monitor(process, W),
        ok = beamtalk_eunit_progress:terminate(ok, St),
        receive
            {'DOWN', WRef, process, W, Reason} -> Self ! {done, Alive, Reason}
        after 1000 -> Self ! {done, Alive, timeout}
        end
    end),
    receive
        {done, Alive, Reason} -> ?assertEqual({true, shutdown}, {Alive, Reason})
    after 2000 -> ?assert(false)
    end,
    receive
        {'DOWN', MRef, process, Pid, _} -> ok
    after 2000 -> ?assert(false)
    end.

begin_opens_the_entry_and_returns_the_state_test() ->
    St = #{watchdog => self()},
    Data = [{id, [1, 2]}, {desc, <<"module 'm'">>}],
    ?assertEqual(St, beamtalk_eunit_progress:handle_begin(group, Data, St)),
    ?assertMatch({open, [1, 2], group, "module 'm'", T} when is_integer(T), next_msg()),
    %% A test has no module line, and a missing id is the empty id.
    ?assertEqual(St, beamtalk_eunit_progress:handle_begin(test, [{source, {m, t_test, 0}}], St)),
    ?assertMatch({open, [], test, "m:t_test/0", _}, next_msg()).

end_closes_the_entry_and_returns_the_state_test() ->
    St = #{watchdog => self()},
    ?assertEqual(
        St,
        beamtalk_eunit_progress:handle_end(
            group, [{id, [3]}, {desc, <<"module 'm'">>}, {time, 1500}], St
        )
    ),
    ?assertMatch({close, [3], T} when is_integer(T), next_msg()),
    ?assertEqual(St, beamtalk_eunit_progress:handle_end(test, [{id, [3, 1]}], St)),
    ?assertMatch({close, [3, 1], _}, next_msg()).

cancel_closes_the_entry_and_returns_the_state_test() ->
    St = #{watchdog => self()},
    Data = [{id, [4]}, {desc, <<"fixture">>}, {reason, timeout}],
    ?assertEqual(St, beamtalk_eunit_progress:handle_cancel(group, Data, St)),
    ?assertMatch({close, [4], T} when is_integer(T), next_msg()).

%% Only the watchdog protocol messages: the shared EUnit process may hold
%% unrelated mailbox entries (e.g. `{'EXIT', _, normal}` from earlier tests).
next_msg() ->
    receive
        {open, _, _, _, _} = M -> M;
        {close, _, _} = M -> M
    after 0 -> no_message
    end.
