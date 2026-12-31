%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_module_removal_tests).

-moduledoc """
`beamtalk_workspace_module_removal:users/1` among many processes (BT-7472). What counts as a
use is in `beamtalk_workspace_sync_removal_tests`.
""".

-include_lib("eunit/include/eunit.hrl").

%% More than ask at once.
-define(PROCESSES, 450).
-define(MODULE_IN_USE, bt7472_in_use).

many_processes_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(Idle) ->
        [
            {"nobody", ?_assertEqual(#{}, users())},
            {"an idle actor, wherever it is in the list", fun() ->
                [
                    begin
                        Pid = lists:nth(N, Idle),
                        Pid ! {self(), {?MODULE_IN_USE, init, 1}},
                        receive
                            {Pid, done} -> ok
                        end,
                        ?assertEqual(#{?MODULE_IN_USE => text(Pid)}, users()),
                        Pid ! {self(), {other, init, 1}},
                        receive
                            {Pid, done} -> ok
                        end
                    end
                 || N <- [1, ?PROCESSES div 2, ?PROCESSES]
                ]
            end},
            {"a process that runs one of its functions", fun() ->
                Pid = spawn(?MODULE_IN_USE, wait, []),
                ?assertEqual(#{?MODULE_IN_USE => text(Pid)}, users()),
                ok = beamtalk_test_proc:stop(Pid)
            end},
            {"the one that asks, which gets no message", fun() ->
                Test = self(),
                Pid = spawn_link(fun() ->
                    %% White-box: what `proc_lib` puts there for an actor of this module.
                    put('$initial_call', {?MODULE_IN_USE, init, 1}),
                    Test ! {self(), users(), process_info(self(), message_queue_len)}
                end),
                receive
                    {Pid, Found, Left} ->
                        ?assertEqual(#{?MODULE_IN_USE => text(Pid)}, Found),
                        ?assertEqual({message_queue_len, 0}, Left)
                end
            end}
        ]
    end}.

setup() ->
    ok = beamtalk_test_module:load(?MODULE_IN_USE, [
        "-module(",
        atom_to_list(?MODULE_IN_USE),
        ").\n",
        "-export([init/1, wait/0]).\n"
        "init(_) -> ok.\n"
        "wait() -> receive stop -> ok end.\n"
    ]),
    [spawn(fun idle/0) || _ <- lists:seq(1, ?PROCESSES)].

cleanup(Idle) ->
    [exit(Pid, kill) || Pid <- Idle],
    beamtalk_test_module:unload(?MODULE_IN_USE).

%% Says that it is started from another function when it is told to.
idle() ->
    receive
        {From, InitialCall} ->
            %% White-box: what `proc_lib` puts there for an actor of this module.
            put('$initial_call', InitialCall),
            From ! {self(), done},
            idle()
    end.

users() ->
    beamtalk_workspace_module_removal:users([?MODULE_IN_USE]).

text(Pid) ->
    iolist_to_binary(["process ", pid_to_list(Pid)]).
