%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_subprocess_node_stop_tests).

-moduledoc """
BT-6952: the OS processes of a node's subprocesses end when the node stops.

A `Subprocess` is under no supervisor, so nothing shuts it down by name. What
ends the program is its port: a stopping node closes it, and `beamtalk-exec`
then kills the process group it started.
""".

-include_lib("eunit/include/eunit.hrl").

-import(beamtalk_subprocess_test_helpers, [
    program_recording_pids/1, recorded_pids/1
]).

subprocess_programs_end_when_the_node_stops_test_() ->
    case os:type() of
        {unix, _} ->
            {timeout, 60, fun programs_end_when_the_node_stops/0};
        {win32, _} ->
            []
    end.

programs_end_when_the_node_stops() ->
    Dir = beamtalk_test_fs:tmp_dir("bt6952"),
    try
        PidFile = filename:join(Dir, "pids"),
        {ok, Peer, _Node} = peer:start(#{
            name => peer:random_name("bt6952"),
            connection => standard_io,
            args => lists:append([["-pa", P] || P <- code:get_path()]),
            wait_boot => 60000
        }),
        try
            Mon = erlang:monitor(process, Peer),
            {ok, _} = peer:call(Peer, application, ensure_all_started, [beamtalk_stdlib], 30000),
            %% The start `Subprocess open:args:` makes. The call's process ends
            %% normally, so the actor linked to it stays.
            Result = peer:call(Peer, beamtalk_subprocess, open, [
                <<"/bin/sh">>, [<<"-c">>, program_recording_pids(PidFile)]
            ]),
            ?assertMatch(#{isOk := true}, Result),
            Pids = beamtalk_test_wait:value(fun() -> recorded_pids(PidFile) end, 10000),
            ?assert(lists:all(fun beamtalk_subprocess_test_helpers:os_alive/1, Pids)),
            ok = peer:cast(Peer, init, stop, []),
            receive
                {'DOWN', Mon, process, Peer, _} -> ok
            end,
            ok = beamtalk_test_wait:until(fun() ->
                not lists:any(fun beamtalk_subprocess_test_helpers:os_alive/1, Pids)
            end)
        after
            %% Already gone when the test passed.
            try
                peer:stop(Peer)
            catch
                exit:_ -> ok
            end
        end
    after
        beamtalk_test_fs:rm_rf(Dir)
    end.
