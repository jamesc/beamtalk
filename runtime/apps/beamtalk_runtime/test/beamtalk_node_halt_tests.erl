%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_node_halt_tests).
-include_lib("eunit/include/eunit.hrl").

%%% What a node waits for before its final halt (BT-6929). The halt itself, with its
%%% exit status, is tested in crates/beamtalk-cli/tests/cli/cli_run.rs.

%% More than a pipe holds.
-define(OUTPUT, binary:copy(<<"x">>, 1000000)).

a_child_that_does_not_read_is_stuck_test() ->
    with_child("read line; exec sleep 60", fun(_Port) ->
        ?assertEqual(stuck, beamtalk_node_halt:await_children(100))
    end).

%% Its owner is gone, and the port waits to write what it still holds.
a_child_whose_owner_ended_is_stuck_test() ->
    with_child("read line; exec sleep 60", fun(Port) ->
        {connected, Owner} = erlang:port_info(Port, connected),
        MRef = erlang:monitor(process, Owner),
        exit(Owner, kill),
        receive
            {'DOWN', MRef, process, Owner, _} -> ok
        end,
        ?assertEqual(stuck, beamtalk_node_halt:await_children(100))
    end).

a_child_that_reads_gets_all_of_it_test() ->
    %% The shell stays, and with it the output that keeps the port open.
    with_child("cat >/dev/null; :", fun(Port) ->
        ?assertEqual(drained, beamtalk_node_halt:await_children(4000)),
        ?assertEqual({queue_size, 0}, erlang:port_info(Port, queue_size))
    end).

%% The node's own halt would wait for that output for ever.
%% The first child must not read before `pending/0` has seen its output: with nothing
%% pending, `drained` is the right answer. So it waits on a FIFO until the new output,
%% to a second child that never reads, is queued.
a_child_with_new_output_after_the_wait_is_stuck_test() ->
    case os:type() of
        {win32, _} -> ok;
        _ -> new_output_after_the_wait()
    end.

new_output_after_the_wait() ->
    Dir = beamtalk_test_fs:tmp_dir("node_halt"),
    Gate = filename:join(Dir, "read"),
    Gated = "read line <'" ++ Gate ++ "'; head -c 1000001 >/dev/null; exec sleep 60",
    try
        "" = os:cmd("mkfifo '" ++ Gate ++ "'"),
        with_child(Gated, fun(Port) ->
            Pending = beamtalk_node_halt:pending(),
            ?assert(maps:is_key(Port, Pending)),
            with_child("read line; exec sleep 60", fun(_) ->
                %% Blocks until the first child has the FIFO open.
                "" = os:cmd("echo go >'" ++ Gate ++ "'"),
                ?assertEqual(stuck, beamtalk_node_halt:await_children(Pending, 4000)),
                %% `stuck` for the new output, not because the first never drained.
                ?assertEqual({queue_size, 0}, erlang:port_info(Port, queue_size))
            end)
        end)
    after
        beamtalk_test_fs:rm_rf(Dir)
    end.

%% Whichever port comes first, a child that reads gets all of it.
a_slow_child_beside_a_stuck_one_gets_all_of_it_test_() ->
    Stuck = "read line; exec sleep 60",
    Slow = "while [ \"$(head -c 60000 | wc -c)\" -gt 0 ]; do sleep 0.1; done",
    Check = fun(SlowPort) ->
        ?assertEqual(stuck, beamtalk_node_halt:await_children(500)),
        ?assertEqual({queue_size, 0}, erlang:port_info(SlowPort, queue_size))
    end,
    [
        {"stuck first", fun() ->
            with_child(Stuck, fun(_) -> with_child(Slow, Check) end)
        end},
        {"slow first", fun() ->
            with_child(Slow, fun(Port) -> with_child(Stuck, fun(_) -> Check(Port) end) end)
        end}
    ].

with_child(Script, Fun) ->
    case os:type() of
        {win32, _} -> ok;
        _ -> with_unix_child(Script, Fun)
    end.

with_unix_child(Script, Fun) ->
    Self = self(),
    Owner = spawn(fun() ->
        Port = open_port({spawn_executable, "/bin/sh"}, [{args, ["-c", Script]}, binary]),
        true = port_command(Port, [$\n, ?OUTPUT]),
        Self ! {child, Port, erlang:port_info(Port, os_pid)},
        receive
            stop -> ok
        end
    end),
    receive
        {child, Port, {os_pid, OsPid}} ->
            try
                Fun(Port)
            after
                exit(Owner, kill),
                os:cmd("kill -9 " ++ integer_to_list(OsPid))
            end
    after 4000 -> error(no_child)
    end.
