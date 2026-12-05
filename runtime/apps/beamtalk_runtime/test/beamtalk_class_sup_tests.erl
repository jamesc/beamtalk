%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%% **DDD Context:** Object System Context

-module(beamtalk_class_sup_tests).

-moduledoc """
EUnit tests for class gen_servers under `beamtalk_class_sup` with
eager crash recovery via `beamtalk_class_monitor`.
""".
-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%%====================================================================
%% Setup/Teardown
%%====================================================================

setup() ->
    setup(#{}).

%% In a shared EUnit node an earlier suite may have run
%% `application:ensure_all_started(beamtalk_runtime)` and left the app
%% running — then beamtalk_class_sup and beamtalk_class_monitor are already
%% registered as beamtalk_runtime_sup children. Adopt the running sup
%% (start_child works the same either way), and swap the app's monitor out
%% via supervisor:terminate_child so each fixture gets a fresh monitor with
%% its own budget opts; teardown restores it via supervisor:restart_child.
setup(MonitorOpts) ->
    beamtalk_test_boot:registry(),
    {SupPid, SupOwned} =
        case whereis(beamtalk_class_sup) of
            undefined ->
                {ok, P} = beamtalk_class_sup:start_link(),
                {P, true};
            P ->
                {P, false}
        end,
    RestoreMonitor = displace_registered_monitor(),
    {ok, MonPid} = beamtalk_class_monitor:start_link(MonitorOpts),
    #{sup => SupPid, sup_owned => SupOwned, monitor => MonPid, restore_monitor => RestoreMonitor}.

%% Clear the beamtalk_class_monitor registered name so the fixture can start
%% its own. Returns true when the displaced monitor was the runtime app's
%% supervised child (teardown must restart_child it).
displace_registered_monitor() ->
    case whereis(beamtalk_class_monitor) of
        undefined ->
            false;
        Pid ->
            case whereis(beamtalk_runtime_sup) of
                undefined ->
                    stop_if_alive(Pid),
                    false;
                _ ->
                    case supervisor:terminate_child(beamtalk_runtime_sup, beamtalk_class_monitor) of
                        ok ->
                            true;
                        {error, _} ->
                            %% Registered but not the app's child (leaked from
                            %% another suite) — stop it directly.
                            stop_if_alive(Pid),
                            false
                    end
            end
    end.

teardown(#{
    sup := SupPid,
    sup_owned := SupOwned,
    monitor := MonPid,
    restore_monitor := RestoreMonitor
}) ->
    %% Stop the monitor FIRST so class cleanup below cannot trigger eager
    %% restarts, then stop this module's classes gracefully, then the sup.
    %% Leaving either registered would change the routing behaviour of every
    %% test module that runs after this one in the same VM. Only classes this
    %% module created (SupTest3236* prefix) are stopped — the pg group is
    %% shared with other suites in the same EUnit node.
    stop_if_alive(MonPid),
    %% A test may have replaced the monitor (monitor_restart_readopts_test_);
    %% stop whatever currently holds the registered name too.
    stop_if_alive(whereis(beamtalk_class_monitor)),
    lists:foreach(
        fun(Pid) ->
            case beamtalk_class_registry:class_name_for_pid(Pid) of
                {ok, Name} ->
                    case string:prefix(atom_to_list(Name), "SupTest3236") of
                        nomatch -> ok;
                        _ -> stop_if_alive(Pid)
                    end;
                not_found ->
                    ok
            end
        end,
        try
            beamtalk_local_pg:local_members(beamtalk_classes)
        catch
            _:_ -> []
        end
    ),
    case SupOwned of
        true -> stop_if_alive(SupPid);
        false -> ok
    end,
    case RestoreMonitor of
        true ->
            try
                supervisor:restart_child(beamtalk_runtime_sup, beamtalk_class_monitor)
            catch
                _:_ -> ok
            end;
        false ->
            ok
    end,
    ok.

stop_if_alive(Pid) when is_pid(Pid) ->
    case is_process_alive(Pid) of
        true ->
            MRef = erlang:monitor(process, Pid),
            (try
                gen_server:stop(Pid)
            catch
                _:_ -> exit(Pid, kill)
            end),
            receive
                {'DOWN', MRef, process, Pid, _} -> ok
            after 2000 -> ok
            end;
        false ->
            ok
    end;
stop_if_alive(_) ->
    ok.

minimal_class_info() ->
    #{module => beamtalk_class_bt, superclass => none, methods => #{}, class_methods => #{}}.

%%====================================================================
%% Logger capture (beamtalk_test_log)
%%====================================================================

%% The rebar3 eunit node's primary logger level filters warnings out;
%% beamtalk_test_log:start_capture/1 lowers it for the capture.
restart_warning_received() ->
    Matches = fun
        (#{level := warning, msg := {Fmt, _Args}}) when is_list(Fmt) ->
            string:find(Fmt, "auto-restarted") =/= nomatch;
        (_) ->
            false
    end,
    beamtalk_test_log:await(Matches, 0) =/= timeout.

%%====================================================================
%% Tests
%%====================================================================

supervised_start_test_() ->
    {setup, fun setup/0, fun teardown/1, fun(_) ->
        [
            {"class process starts as a child of beamtalk_class_sup", fun() ->
                {ok, Pid} = beamtalk_object_class:start('SupTest3236A', minimal_class_info()),
                Children = [P || {_, P, _, _} <- supervisor:which_children(beamtalk_class_sup)],
                ?assert(lists:member(Pid, Children)),
                ?assertEqual(Pid, beamtalk_class_registry:whereis_class('SupTest3236A'))
            end},
            {"already_started contract is preserved through the supervisor", fun() ->
                {ok, Pid} = beamtalk_object_class:start('SupTest3236B', minimal_class_info()),
                ?assertEqual(
                    {error, {already_started, Pid}},
                    beamtalk_object_class:start('SupTest3236B', minimal_class_info())
                )
            end}
        ]
    end}.

%% Wait until `init/1` of a (re)started class has written the pid -> name row.
wait_class_pid_row(Pid) ->
    beamtalk_test_wait:until(fun() ->
        beamtalk_class_registry:class_name_for_pid(Pid) =/= not_found
    end).

%% Block until the class monitor itself holds the monitor on `Pid`. The monitor
%% is asked to watch a class from `beamtalk_object_class:start/2`, but that only
%% *requests* the monitor; the kill the test sends next can overtake the request
%% (signals are ordered per sender pair only) and the monitor would then see
%% `noproc`, not `killed`, and rightly not restart (BT-5102, BT-5106).
arm_monitor(Pid) ->
    ok = beamtalk_test_wait:monitored_by(Pid, beamtalk_class_monitor).

eager_restart_test_() ->
    {setup, fun setup/0, fun teardown/1, fun(_) ->
        [
            {"killed class process is eagerly restarted without a message send",
                {timeout, 30, fun() ->
                    Capture = beamtalk_test_log:start_capture(warning),
                    try
                        {ok, OldPid} = beamtalk_object_class:start(
                            'SupTest3236C', minimal_class_info()
                        ),
                        arm_monitor(OldPid),
                        beamtalk_test_proc:kill_and_wait(OldPid),
                        %% No send to the class here — the monitor's 'DOWN' handler
                        %% must bring it back on its own.
                        ?assertEqual(
                            ok,
                            beamtalk_test_wait:until(fun() ->
                                case beamtalk_class_registry:whereis_class('SupTest3236C') of
                                    undefined -> false;
                                    NewPid -> NewPid =/= OldPid
                                end
                            end)
                        ),
                        NewPid = beamtalk_class_registry:whereis_class('SupTest3236C'),
                        %% BT-4295: compiled class references look the pid up
                        %% by the compile-time registered name with a bare
                        %% `erlang:whereis/1` (never a baked pid), so they find
                        %% the restarted process too.
                        ?assertEqual(NewPid, erlang:whereis('beamtalk_class_SupTest3236C')),
                        %% Re-registered in the pid reverse index and pg group.
                        %% gen_server registers the name before init/1 runs, so
                        %% the new pid is visible by name before init/1 has
                        %% written its reverse-index row: wait for the row.
                        ?assertEqual(ok, wait_class_pid_row(NewPid)),
                        ?assertEqual(
                            {ok, 'SupTest3236C'},
                            beamtalk_class_registry:class_name_for_pid(NewPid)
                        ),
                        ?assert(
                            lists:member(NewPid, beamtalk_local_pg:local_members(beamtalk_classes))
                        ),
                        %% The restarted child is supervised again.
                        Children = [
                            P
                         || {_, P, _, _} <- supervisor:which_children(beamtalk_class_sup)
                        ],
                        ?assert(lists:member(NewPid, Children)),
                        %% restart_class's warning about dropped hot patches
                        %% was logged.
                        ?assertEqual(
                            ok, beamtalk_test_wait:until(fun restart_warning_received/0)
                        )
                    after
                        beamtalk_test_log:stop_capture(Capture)
                    end
                end}}
        ]
    end}.

%% BT-4622: a callback exception runs terminate/2 (unlike a kill), but it is
%% still a crash: the monitor restarts the class under its name and module,
%% and the dead pid keeps naming it for a class object taken before the crash.
callback_crash_restart_test_() ->
    {setup, fun setup/0, fun teardown/1, fun(_) ->
        [
            {"class process crashing in handle_call is eagerly restarted",
                {timeout, 30, fun() ->
                    Name = 'SupTest3236Crash',
                    {ok, OldPid} = beamtalk_object_class:start(Name, minimal_class_info()),
                    {ok, Module} = beamtalk_class_metadata:lookup_module(Name),
                    MRef = erlang:monitor(process, OldPid),
                    ?assertExit(_, gen_server:call(OldPid, bt4622_no_such_call)),
                    ?awaitMessage({'DOWN', MRef, process, OldPid, _}),
                    ?assertEqual(
                        ok,
                        beamtalk_test_wait:until(fun() ->
                            case beamtalk_class_registry:whereis_class(Name) of
                                undefined -> false;
                                NewPid -> NewPid =/= OldPid
                            end
                        end)
                    ),
                    NewPid = beamtalk_class_registry:whereis_class(Name),
                    %% The name is registered before init/1 runs (gen_server), so
                    %% the new pid is visible before init/1 has written its
                    %% reverse-index row: wait for the row (BT-4745).
                    ?assertEqual(ok, wait_class_pid_row(NewPid)),
                    ?assertEqual({ok, Module}, beamtalk_class_metadata:lookup_module(Name)),
                    ?assertEqual({ok, Name}, beamtalk_class_registry:class_name_for_pid(NewPid)),
                    %% `liveClassName/1` of a class object taken before the crash.
                    ?assertEqual({ok, Name}, beamtalk_class_registry:class_name_for_pid(OldPid)),
                    %% Lazy recovery from the old pid finds the restarted class.
                    ?assertEqual({ok, NewPid}, beamtalk_class_registry:restart_class(Name))
                end}}
        ]
    end}.

deliberate_stop_test_() ->
    {setup, fun setup/0, fun teardown/1, fun(_) ->
        [
            {"gen_server:stop does not trigger a restart", fun() ->
                {ok, Pid} = beamtalk_object_class:start('SupTest3236D', minimal_class_info()),
                gen_server:stop(Pid),
                %% Give the monitor time to (wrongly) act, then assert it didn't.
                %% sleep: asserts nothing happens within a window (class 4)
                timer:sleep(300),
                ?assertEqual(undefined, beamtalk_class_registry:whereis_class('SupTest3236D'))
            end}
        ]
    end}.

restart_budget_test_() ->
    {setup, fun() -> setup(#{max_restarts => 1, window_ms => 60000}) end, fun teardown/1, fun(
        _
    ) ->
        [
            {"crash-looping class is dropped after the budget, others unaffected",
                {timeout, 30, fun() ->
                    {ok, PidA} = beamtalk_object_class:start('SupTest3236E', minimal_class_info()),
                    {ok, PidB} = beamtalk_object_class:start('SupTest3236F', minimal_class_info()),
                    %% First crash: within budget → eagerly restarted.
                    arm_monitor(PidA),
                    beamtalk_test_proc:kill_and_wait(PidA),
                    ?assertEqual(
                        ok,
                        beamtalk_test_wait:until(fun() ->
                            case beamtalk_class_registry:whereis_class('SupTest3236E') of
                                undefined -> false;
                                P -> P =/= PidA
                            end
                        end)
                    ),
                    Pid2 = beamtalk_class_registry:whereis_class('SupTest3236E'),
                    %% Second crash inside the window: budget exhausted → stays down.
                    arm_monitor(Pid2),
                    beamtalk_test_proc:kill_and_wait(Pid2),
                    ?assertEqual(undefined, beamtalk_class_registry:whereis_class('SupTest3236E')),
                    %% The budget is per class: an unrelated class still restarts.
                    arm_monitor(PidB),
                    beamtalk_test_proc:kill_and_wait(PidB),
                    ?assertEqual(
                        ok,
                        beamtalk_test_wait:until(fun() ->
                            case beamtalk_class_registry:whereis_class('SupTest3236F') of
                                undefined -> false;
                                P -> P =/= PidB
                            end
                        end)
                    )
                end}}
        ]
    end}.

fallback_without_sup_test_() ->
    {setup,
        fun() ->
            %% The fixture needs beamtalk_class_sup to be ABSENT. If a prior
            %% suite left the runtime app running, carve its class_sup out via
            %% supervisor:terminate_child (restored in teardown); a leaked
            %% standalone sup is stopped directly.
            beamtalk_test_boot:registry(),
            case whereis(beamtalk_class_sup) of
                undefined ->
                    false;
                SupPid ->
                    case whereis(beamtalk_runtime_sup) of
                        undefined ->
                            stop_if_alive(SupPid),
                            false;
                        _ ->
                            case
                                supervisor:terminate_child(
                                    beamtalk_runtime_sup, beamtalk_class_sup
                                )
                            of
                                ok ->
                                    true;
                                {error, _} ->
                                    stop_if_alive(SupPid),
                                    false
                            end
                    end
            end
        end,
        fun(RestoreSup) ->
            case beamtalk_class_registry:whereis_class('SupTest3236G') of
                undefined -> ok;
                P -> stop_if_alive(P)
            end,
            case RestoreSup of
                true ->
                    try
                        supervisor:restart_child(beamtalk_runtime_sup, beamtalk_class_sup)
                    catch
                        _:_ -> ok
                    end;
                false ->
                    ok
            end
        end,
        fun(_) ->
            [
                {"start/2 still works when beamtalk_class_sup is not running", fun() ->
                    ?assertEqual(undefined, whereis(beamtalk_class_sup)),
                    {ok, Pid} = beamtalk_object_class:start(
                        'SupTest3236G', minimal_class_info()
                    ),
                    ?assert(is_process_alive(Pid)),
                    ?assertEqual(Pid, beamtalk_class_registry:whereis_class('SupTest3236G'))
                end}
            ]
        end}.

unwatch_test_() ->
    {setup, fun setup/0, fun teardown/1, fun(_) ->
        [
            {"unwatched class is not restarted even on an abnormal exit", fun() ->
                {ok, Pid} = beamtalk_object_class:start('SupTest3236H', minimal_class_info()),
                %% Let the watch cast land, then unwatch (synchronous).
                ok = beamtalk_class_monitor:unwatch('SupTest3236H'),
                beamtalk_test_proc:kill_and_wait(Pid),
                ?assertEqual(undefined, beamtalk_class_registry:whereis_class('SupTest3236H'))
            end}
        ]
    end}.

monitor_restart_readopts_test_() ->
    {setup, fun setup/0, fun teardown/1, fun(Ctx) ->
        [
            {"a restarted monitor re-adopts surviving classes from pg",
                {timeout, 30, fun() ->
                    #{monitor := MonPid} = Ctx,
                    {ok, OldPid} = beamtalk_object_class:start(
                        'SupTest3236I', minimal_class_info()
                    ),
                    %% Simulate a monitor crash/restart cycle: the replacement
                    %% must pick the surviving class back up from pg on init,
                    %% not silently lose eager recovery (adversarial finding).
                    stop_if_alive(MonPid),
                    {ok, NewMon} = beamtalk_class_monitor:start_link(),
                    ?assert(is_process_alive(NewMon)),
                    arm_monitor(OldPid),
                    beamtalk_test_proc:kill_and_wait(OldPid),
                    ?assertEqual(
                        ok,
                        beamtalk_test_wait:until(fun() ->
                            case beamtalk_class_registry:whereis_class('SupTest3236I') of
                                undefined -> false;
                                P -> P =/= OldPid
                            end
                        end)
                    )
                end}}
        ]
    end}.
