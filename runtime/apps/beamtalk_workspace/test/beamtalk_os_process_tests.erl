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
        ?assertEqual({State, Start}, beamtalk_os_process:proc_stat(Line))
     || #{<<"line">> := Line, <<"state">> := State, <<"start_time">> := Start} <- Cases
    ],
    [?assertEqual(malformed, beamtalk_os_process:proc_stat(Line)) || Line <- Malformed].

identify_is_stable_for_this_process_test() ->
    Pid = list_to_integer(os:getpid()),
    {running, Identity} = beamtalk_os_process:identify(Pid),
    ?assertEqual({running, Identity}, beamtalk_os_process:identify(Pid)).

identify_unused_pid_test() ->
    ?assertEqual(not_found, beamtalk_os_process:identify(99999999)).

await_exit_times_out_while_the_process_runs_test() ->
    Pid = list_to_integer(os:getpid()),
    {running, Identity} = beamtalk_os_process:identify(Pid),
    ?assertEqual(timeout, beamtalk_os_process:await_exit(Pid, Identity, 0)).

%% The pid now belongs to another process: the one waited for is gone.
await_exit_ignores_a_reused_pid_test() ->
    Pid = list_to_integer(os:getpid()),
    ?assertEqual(ok, beamtalk_os_process:await_exit(Pid, "another start time", 60000)).

%% The child exits on its own terms, when its stdin closes.
await_exit_returns_once_the_process_has_exited_test() ->
    case os:type() of
        {unix, _} ->
            Port = open_port({spawn_executable, "/bin/cat"}, [binary]),
            {os_pid, Pid} = erlang:port_info(Port, os_pid),
            {running, Identity} = beamtalk_os_process:identify(Pid),
            ?assertEqual(timeout, beamtalk_os_process:await_exit(Pid, Identity, 0)),
            port_close(Port),
            ?assertEqual(ok, beamtalk_os_process:await_exit(Pid, Identity, 4000));
        _ ->
            ok
    end.
