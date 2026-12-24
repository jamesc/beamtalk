%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_os_process_tests).

-include_lib("eunit/include/eunit.hrl").

proc_stat_conformance_test() ->
    #{<<"cases">> := Cases, <<"malformed">> := Malformed} =
        beamtalk_test_corpus:load_json_fixture([
            "tests", "conformance", "proc_stat_conformance.json"
        ]),
    ?assert(length(Cases) > 0 andalso length(Malformed) > 0),
    [
        begin
            ?assertEqual({State, Threads, Start}, beamtalk_os_process:proc_stat(Line)),
            ?assertEqual(Ended, beamtalk_os_process:proc_look({ok, Line}) =:= not_found)
        end
     || #{
            <<"line">> := Line,
            <<"state">> := State,
            <<"threads">> := Threads,
            <<"start_time">> := Start,
            <<"ended">> := Ended
        } <- Cases
    ],
    [?assertEqual(malformed, beamtalk_os_process:proc_stat(Line)) || Line <- Malformed].

identify_is_stable_for_this_process_test() ->
    Pid = list_to_integer(os:getpid()),
    {running, Identity} = beamtalk_os_process:identify(Pid),
    ?assertEqual({running, Identity}, beamtalk_os_process:identify(Pid)).

%% A process whose first thread has ended is shown as `Z` while the others still
%% hold its ports.
a_zombie_with_threads_left_is_still_running_test() ->
    Stat = fun(State, Threads) ->
        {ok,
            iolist_to_binary([
                "7 (erl) ", State, " 1 7 7 0 -1 0 0 0 0 0 0 0 0 0 20 0 ", Threads, " 0 55 0"
            ])}
    end,
    Look = fun beamtalk_os_process:proc_look/1,
    ?assertEqual({running, <<"55">>}, Look(Stat("S", "30"))),
    ?assertEqual({running, <<"55">>}, Look(Stat("Z", "2"))),
    [?assertEqual(not_found, Look(Stat(S, N))) || {S, N} <- [{"Z", "1"}, {"Z", "0"}, {"X", "0"}]].

%% Only a positive "no such process" is one: a look that failed is `unknown`.
a_failed_look_is_not_an_exit_test() ->
    Proc = fun beamtalk_os_process:proc_look/1,
    [?assertEqual(not_found, Proc({error, E})) || E <- [enoent, esrch]],
    [?assertEqual(unknown, Proc(R)) || R <- [{error, emfile}, {error, enomem}, {ok, <<>>}]],
    Ps = fun beamtalk_os_process:ps_look/1,
    ?assertEqual(
        {running, "Wed Dec 23 10:00:00 2026"}, Ps("Ss   Wed Dec 23 10:00:00 2026\nexit 0\n")
    ),
    [
        ?assertEqual(not_found, Ps(Out))
     || Out <- ["exit 1\n", "Z Wed Dec 23 10:00:00 2026\nexit 0\n"]
    ],
    [?assertEqual(unknown, Ps(Out)) || Out <- ["", "sh: ps: not found\nexit 127\n", "exit 0\n"]],
    Tasks = fun(Out) -> beamtalk_os_process:tasklist_look("12", Out) end,
    ?assertEqual({running, "\"erl.exe"}, Tasks("\"erl.exe\",\"12\",\"Console\"\r\nlisted\r\n")),
    ?assertEqual(not_found, Tasks("INFO: No tasks are running.\r\nlisted\r\n")),
    [?assertEqual(unknown, Tasks(Out)) || Out <- ["", "ERROR: Not found.\r\n"]].

await_exit_goes_on_after_a_failed_look_test() ->
    Looks = [unknown, {running, "a"}, unknown, not_found],
    [self() ! {look, Look} || Look <- Looks],
    Next = fun() ->
        receive
            {look, Look} -> Look
        after 0 -> error(looked_again)
        end
    end,
    ?assertEqual(ok, beamtalk_os_process:await_exit_look(Next, "a", 4000)),
    ?assertError(looked_again, Next()),
    ?assertEqual(timeout, beamtalk_os_process:await_exit_look(fun() -> unknown end, "a", 0)).

await_exit_times_out_while_the_process_runs_test() ->
    Pid = list_to_integer(os:getpid()),
    {running, Identity} = beamtalk_os_process:identify(Pid),
    ?assertEqual(timeout, beamtalk_os_process:await_exit(Pid, Identity, 0)).

%% The pid now belongs to another process: the one waited for is gone.
await_exit_ignores_a_reused_pid_test() ->
    Pid = list_to_integer(os:getpid()),
    ?assertEqual(ok, beamtalk_os_process:await_exit(Pid, "another start time", 60000)).

%% The child exits on its own terms, when its stdin closes. Its pid is then known to
%% be free; a made-up one need not be a valid pid, and macOS's `ps` refuses those.
await_exit_returns_once_the_process_has_exited_test() ->
    case os:type() of
        {unix, _} ->
            Port = open_port({spawn_executable, "/bin/cat"}, [binary]),
            {os_pid, Pid} = erlang:port_info(Port, os_pid),
            {running, Identity} = beamtalk_os_process:identify(Pid),
            ?assertEqual(timeout, beamtalk_os_process:await_exit(Pid, Identity, 0)),
            port_close(Port),
            ?assertEqual(ok, beamtalk_os_process:await_exit(Pid, Identity, 4000)),
            ?assertEqual(not_found, beamtalk_os_process:identify(Pid));
        {win32, _} ->
            %% Windows pids are multiples of 4.
            ?assertEqual(not_found, beamtalk_os_process:identify(99999999))
    end.
