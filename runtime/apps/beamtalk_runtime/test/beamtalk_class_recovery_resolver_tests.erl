%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_recovery_resolver_tests).

%%% **DDD Context:** Runtime Context

-moduledoc """
BT-6250: a class whose process has crashed and is not yet restarted still
exists, so a lookup by name, a send through a held reference, reflection and a
class-side call all recover it. One restart limit, in
`beamtalk_class_registry:restart_class/1`, bounds a class whose `init/1`
always crashes, on the eager and on the lazy path.

Every test drops the class from the eager monitor first (`unwatch/1`) and then
kills it, so the class is down when the lookup runs: the monitor cannot restart
it first.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include("beamtalk.hrl").

-define(MOD, beamtalk_class_recovery_resolver_test_mod).
-define(NAME(N), list_to_atom("BT6250" ++ atom_to_list(N))).

%%====================================================================
%% Fixture
%%====================================================================

setup() ->
    beamtalk_test_boot:registry(),
    beamtalk_test_class_teardown:stop_class_processes(),
    {Kind, Mon} = beamtalk_test_boot:ensure_server(beamtalk_class_monitor),
    ok = beamtalk_test_module:load(?MOD, module_source()),
    #{monitor => {Kind, Mon}}.

teardown(#{monitor := Monitor}) ->
    %% Not every test mocks it: unloading a module that is not mocked raises.
    lists:foreach(
        fun(M) ->
            try
                meck:unload(M)
            catch
                error:{not_mocked, _} -> ok
            end
        end,
        [
            beamtalk_object_class,
            beamtalk_class_lifecycle,
            beamtalk_class_metadata,
            beamtalk_class_removal,
            beamtalk_class_restart_limit
        ]
    ),
    application:unset_env(beamtalk_runtime, class_restart_limit),
    beamtalk_test_class_teardown:stop_class_processes(),
    ok = beamtalk_test_module:unload(?MOD),
    case Monitor of
        {started, _} -> beamtalk_test_boot:stop_server(Monitor);
        {running, _} -> ok
    end.

module_source() ->
    "-module(" ++ atom_to_list(?MOD) ++
        ").\n"
        "-export(['__beamtalk_meta'/0, class_testSuccess/1]).\n"
        "'__beamtalk_meta'() ->\n"
        "    #{module_abi => " ++ integer_to_list(beamtalk_module_abi:abi()) ++
        ",\n"
        "      class_method_info => #{testSuccess => #{arity => 0, return_type => none}}}.\n"
        "class_testSuccess(_ClassSelf) -> recovered.\n".

class_info() ->
    #{module => ?MOD, superclass => 'Object', instance_methods => #{}, class_methods => #{}}.

%% Start `Name`, take it off the monitor and kill it: the class is down, its
%% metadata row survives, and nobody will restart it but the code under test.
crashed_class(Name) ->
    {ok, Pid} = beamtalk_object_class:start(Name, class_info()),
    ok = beamtalk_class_monitor:unwatch(Name),
    beamtalk_test_proc:kill_and_wait(Pid),
    ?assertEqual(undefined, beamtalk_class_registry:whereis_class(Name)),
    ?assertMatch({ok, _}, beamtalk_class_metadata:lookup_module(Name)),
    Pid.

register_below(Super, Name) ->
    beamtalk_class_builder:register(#{
        className => Name,
        superclassRef => beamtalk_class_object:new(Super),
        moduleName => ?MOD
    }).

%%====================================================================
%% (a) by name, (b) held reference, (c) reflection, (d) class-side call
%%====================================================================

recovery_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        {"(a) a lookup by name restarts the crashed class", fun() ->
            Name = ?NAME('ByName'),
            Old = crashed_class(Name),
            Pid = beamtalk_class_registry:ensure_class(Name),
            ?assert(is_pid(Pid)),
            ?assertNotEqual(Old, Pid),
            ?assertEqual(Pid, beamtalk_class_registry:whereis_class(Name))
        end},
        {"BT-6713: a crashed superclass given as a class object is recovered", fun() ->
            Super = ?NAME('Super'),
            _ = crashed_class(Super),
            ?assertMatch({ok, _}, register_below(Super, ?NAME('Sub'))),
            ?assert(is_pid(beamtalk_class_registry:whereis_class(Super)))
        end},
        {"BT-6713: a superclass past its restart limit is refused for that reason", fun() ->
            Super = spent_limit_class('SpentSuper'),
            Result = register_below(Super, ?NAME('SpentSub')),
            ?assertMatch({error, #beamtalk_error{details = #{restart_limit := true}}}, Result)
        end},
        {"(a) Beamtalk classNamed: answers the class, not nil", fun() ->
            Name = ?NAME('ClassNamed'),
            _ = crashed_class(Name),
            ?assertEqual(
                beamtalk_class_object:new(Name),
                beamtalk_stdlib:dispatch('classNamed:', [Name], undefined)
            ),
            ?assert(is_pid(beamtalk_class_registry:whereis_class(Name)))
        end},
        {"(a) resolve_class_object answers a live class object", fun() ->
            Name = ?NAME('Resolve'),
            _ = crashed_class(Name),
            ?assertEqual(
                beamtalk_class_object:new(Name),
                beamtalk_class_registry:resolve_class_object(Name)
            ),
            ?assert(is_process_alive(beamtalk_class_registry:whereis_class(Name)))
        end},
        {"(b) a send through a held pid recovers and succeeds", fun() ->
            Name = ?NAME('Held'),
            Old = crashed_class(Name),
            ?assertEqual(recovered, beamtalk_class_dispatch:class_send(Old, testSuccess, [])),
            ?assert(is_pid(beamtalk_class_registry:whereis_class(Name)))
        end},
        {"(c) reflection reaches the class and answers its facts", fun() ->
            Name = ?NAME('Reflect'),
            _ = crashed_class(Name),
            Pid = beamtalk_runtime_api:ensure_class(Name),
            ?assert(is_pid(Pid)),
            ?assertEqual(Name, beamtalk_object_class:class_name(Pid)),
            ?assertEqual('Object', beamtalk_object_class:superclass(Pid)),
            ?assertEqual(?MOD, beamtalk_object_class:module_name(Pid))
        end},
        {"(c) the superclass walk of a crashed class does not stop at it", fun() ->
            Name = ?NAME('Walk'),
            _ = crashed_class(Name),
            ?assertEqual(true, beamtalk_class_registry:inherits_from(Name, 'Object'))
        end},
        {"(d) a class-side method of a crashed class runs", fun() ->
            Name = ?NAME('Static'),
            _ = crashed_class(Name),
            Pid = beamtalk_class_registry:ensure_class(Name),
            ?assertEqual(recovered, beamtalk_class_dispatch:class_send(Pid, testSuccess, []))
        end},
        {"an unknown class is still unknown", fun() ->
            ?assertEqual(undefined, beamtalk_class_registry:ensure_class('BT6250NoSuchClass')),
            ?assertEqual(
                {error, not_registered}, beamtalk_class_registry:recover_class('BT6250NoSuchClass')
            )
        end},
        {"a removed class is not resurrected", fun() ->
            Name = ?NAME('Removed'),
            {ok, Pid} = beamtalk_object_class:start(Name, class_info()),
            ok = beamtalk_class_monitor:unwatch(Name),
            ok = gen_server:stop(Pid),
            ?assertEqual(undefined, beamtalk_class_registry:ensure_class(Name))
        end},
        {"a live class that is briefly unregistered is not restarted", fun() ->
            Name = ?NAME('Unregistered'),
            {ok, Pid} = beamtalk_object_class:start(Name, class_info()),
            ok = beamtalk_class_monitor:unwatch(Name),
            RegName = beamtalk_class_registry:registry_name(Name),
            true = unregister(RegName),
            try
                ?assertEqual(
                    {error, unregistered_alive}, beamtalk_class_registry:recover_class(Name)
                ),
                ?assertEqual(undefined, beamtalk_class_registry:ensure_class(Name))
            after
                true = register(RegName, Pid)
            end,
            ?assertEqual(Pid, beamtalk_class_registry:ensure_class(Name))
        end},
        {"a supervisor running a class-method factory recovers like any caller", fun() ->
            Name = ?NAME('Factory'),
            _ = crashed_class(Name),
            Parent = self(),
            _ = spawn_link(fun() ->
                %% White-box: what `beamtalk_supervisor:start_child_via_class_method/4` sets:
                %% the spawn-context key, but no class identity (it is no class process).
                put(?BT_SUPERVISOR_SPAWN_CONTEXT_KEY, true),
                Parent ! {factory, beamtalk_class_registry:ensure_class(Name)}
            end),
            receive
                {factory, Pid} -> ?assert(is_pid(Pid))
            after 5000 -> error(timeout)
            end
        end},
        {"removing a class clears its restart history", fun() ->
            ok = application:set_env(
                beamtalk_runtime, class_restart_limit, #{max => 1, window_ms => 600000}
            ),
            Name = ?NAME('Forget'),
            {ok, Pid} = beamtalk_object_class:start(Name, class_info()),
            ok = beamtalk_class_monitor:unwatch(Name),
            ok = beamtalk_class_restart_limit:record(Name),
            ?assertMatch(
                {error, {restart_limit, _, _, _}}, beamtalk_class_restart_limit:check(Name)
            ),
            %% A real deliberate stop: terminate/2 runs the removal teardown.
            ok = gen_server:stop(Pid),
            ?assertEqual(ok, beamtalk_class_restart_limit:check(Name))
        end},
        {"a class process never restarts a class from inside itself", fun() ->
            Name = ?NAME('Inside'),
            _ = crashed_class(Name),
            Parent = self(),
            Inside = spawn_link(fun() ->
                %% A class process is in the pid reverse index, as `init/1` leaves it.
                beamtalk_test_class_row:as_class_process(Name),
                Parent ! {inside, beamtalk_class_registry:recover_class(Name)}
            end),
            receive
                {inside, Result} -> ?assertEqual({error, in_class_process}, Result)
            after 5000 -> error({timeout, Inside})
            end,
            ok = beamtalk_class_registry:forget_class_pids(Inside, Name),
            ?assertEqual(undefined, beamtalk_class_registry:whereis_class(Name))
        end},
        {"inside a class process a down class raises the restart-limit error (BT-6495)", fun() ->
            Name = spent_limit_class('InsideDown'),
            Parent = self(),
            Inside = spawn_link(fun() ->
                beamtalk_test_class_row:as_class_process(Name),
                Parent !
                    {inside,
                        beamtalk_class_restart_limit:catch_down(fun() ->
                            beamtalk_class_registry:ensure_available(Name)
                        end)}
            end),
            receive
                {inside, Result} -> ?assertMatch({down, #beamtalk_error{}}, Result)
            after 5000 -> error({timeout, Inside})
            end,
            ok = beamtalk_class_registry:forget_class_pids(Inside, Name)
        end},
        {"inside a class process a class with restarts left reads as undefined (BT-6495)", fun() ->
            Name = ?NAME('InsideUp'),
            _ = crashed_class(Name),
            Parent = self(),
            Inside = spawn_link(fun() ->
                beamtalk_test_class_row:as_class_process(Name),
                Parent ! {inside, beamtalk_class_registry:ensure_available(Name)}
            end),
            receive
                {inside, Result} -> ?assertEqual(undefined, Result)
            after 5000 -> error({timeout, Inside})
            end,
            ok = beamtalk_class_registry:forget_class_pids(Inside, Name)
        end},
        {"a send retried from inside a class process to a down class raises the limit (BT-6495)",
            fun() ->
                ok = application:set_env(
                    beamtalk_runtime, class_restart_limit, #{max => 1, window_ms => 600000}
                ),
                Name = ?NAME('SendInsideDown'),
                {ok, Pid} = beamtalk_object_class:start(Name, class_info()),
                ok = beamtalk_class_monitor:unwatch(Name),
                ok = sys:suspend(Pid),
                Parent = self(),
                Caller = spawn_link(fun() ->
                    beamtalk_test_class_row:as_class_process(?NAME('SendInsideCaller')),
                    Parent !
                        {sent,
                            beamtalk_class_restart_limit:catch_down(fun() ->
                                beamtalk_class_dispatch:class_method_call(Pid, noSuchSel, [], 5000)
                            end)}
                end),
                ok = beamtalk_test_wait:until(fun() ->
                    {monitors, Ms} = process_info(Caller, monitors),
                    lists:member({process, Pid}, Ms)
                end),
                ok = beamtalk_class_restart_limit:record(Name),
                beamtalk_test_proc:kill_and_wait(Pid),
                receive
                    {sent, Result} -> ?assertMatch({down, #beamtalk_error{}}, Result)
                after 5000 -> error(timeout)
                end,
                ok = beamtalk_class_registry:forget_class_pids(Caller, ?NAME('SendInsideCaller'))
            end},
        {"the restart-limit tag keeps the details the error carries (BT-6495)", fun() ->
            Limit = {restart_limit, 'Any', 1, 1000},
            E = beamtalk_class_restart_limit:limit_error(Limit),
            ?assertEqual(#{restart_limit => true}, E#beamtalk_error.details),
            Kept = beamtalk_error:with_details(E, #{other => 1}),
            Merged = beamtalk_class_restart_limit:tag(Kept),
            ?assertEqual(#{other => 1, restart_limit => true}, Merged#beamtalk_error.details)
        end}
    ]}.

%%====================================================================
%% The restart limit
%%====================================================================

%% `init/1` always crashing, as `restart_class/1` sees it: every start fails.
mock_init_always_crashes() ->
    ok = meck:new(beamtalk_object_class, [passthrough, no_link]),
    ok = meck:expect(beamtalk_object_class, init, fun(_Args) ->
        {stop, {init_crashed, always}}
    end).

%% A crashed class whose restart limit (1 per 10 min) is spent by one failed restart.
spent_limit_class(Suffix) ->
    ok = application:set_env(
        beamtalk_runtime, class_restart_limit, #{max => 1, window_ms => 600000}
    ),
    Name = ?NAME(Suffix),
    _ = crashed_class(Name),
    mock_init_always_crashes(),
    ?assertMatch({error, {init_crashed, _}}, beamtalk_class_registry:restart_class(Name)),
    ?assertMatch({error, {restart_limit, _, _, _}}, beamtalk_class_registry:recover_class(Name)),
    Name.

start_calls() ->
    meck:num_calls(beamtalk_object_class, restart, '_').

%%====================================================================
%% BT-6467: a kill is not a removal; a lookup during a kill answers the class
%%====================================================================

kill_during_lookup_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        {"BT-6467: a lookup whose own restart is killed in init/1 answers the next restart",
            fun() ->
                Name = ?NAME('KilledInInit'),
                Old = crashed_class(Name),
                hold_every_init(),
                Lookup = async_lookup(Name),
                %% The lookup's restart registers the name, then is killed in `init/1`.
                Killed = kill_held_init(),
                %% The class still exists: the lookup restarts it again.
                Restarted = release_held_init(),
                ?assertEqual({ok, Restarted}, await_lookup(Lookup)),
                ?assertNotEqual(Old, Restarted),
                ?assertNotEqual(Killed, Restarted),
                ?assertEqual(Restarted, beamtalk_class_registry:whereis_class(Name))
            end},
        {"BT-6467: a lookup whose every restart is killed stops at the restart limit (down)",
            fun() ->
                ok = application:set_env(
                    beamtalk_runtime, class_restart_limit, #{max => 2, window_ms => 600000}
                ),
                Name = ?NAME('KilledEveryInit'),
                _ = crashed_class(Name),
                %% The restart history is a shared table that its first writer creates.
                %% This fixture runs no `beamtalk_ets_heir`, so create it from the test
                %% process, which outlives the lookup that records the attempts.
                ok = beamtalk_class_restart_limit:check(Name),
                hold_every_init(),
                Lookup = async_lookup(Name),
                _ = kill_held_init(),
                _ = kill_held_init(),
                ?assertEqual({error, {restart_limit, Name, 2, 600000}}, await_lookup(Lookup)),
                ?assertEqual(2, start_calls()),
                ?assertEqual(undefined, beamtalk_class_registry:ensure_class(Name)),
                ?assertMatch({ok, _}, beamtalk_class_metadata:lookup_module(Name))
            end},
        {"BT-6467: kills the limit does not count end in the kill, not a made-up down", fun() ->
            ok = application:set_env(
                beamtalk_runtime, class_restart_limit, #{max => 2, window_ms => 600000}
            ),
            Name = ?NAME('KilledUncounted'),
            _ = crashed_class(Name),
            ok = beamtalk_class_restart_limit:check(Name),
            hold_every_init(),
            Lookup = async_lookup(Name),
            %% Each start is killed in `init/1`, and the history is forgotten just
            %% before, as a short window would: three kills, never two slots. The
            %% lookup retries `max` kills, then makes its last real restart.
            Kill = fun() ->
                Pid = await_init(),
                ok = beamtalk_class_restart_limit:forget(Name),
                ok = beamtalk_test_proc:kill_and_wait(Pid)
            end,
            ok = Kill(),
            ok = Kill(),
            ok = Kill(),
            ?assertEqual({error, killed}, await_lookup(Lookup)),
            ?assertEqual(3, start_calls()),
            ?assertEqual(ok, beamtalk_class_restart_limit:check(Name))
        end},
        {"BT-6467: a lookup that meets a restart registering while it reads the row answers it",
            fun() ->
                Name = ?NAME('RegisteredMidLookup'),
                Old = crashed_class(Name),
                Test = self(),
                %% Hold the lookup after it has found no registered name and before it
                %% reads the row's owner.
                ok = meck:new(beamtalk_class_metadata, [passthrough, no_link]),
                ok = meck:expect(beamtalk_class_metadata, lookup_module, fun(N) ->
                    case erlang:erase(hold_row) of
                        true ->
                            Test ! {row_held, self()},
                            receive
                                release_row -> ok
                            end;
                        undefined ->
                            ok
                    end,
                    meck:passthrough([N])
                end),
                {Lookup, Ref} = spawn_monitor(fun() ->
                    erlang:put(hold_row, true),
                    exit({looked_up, beamtalk_class_registry:recover_class(Name)})
                end),
                receive
                    {row_held, Lookup} -> ok
                after 5000 -> error(lookup_never_reached_row)
                end,
                %% A restart (the monitor's, or another caller's) registers meanwhile.
                {ok, Restarted} = beamtalk_class_registry:restart_class(Name),
                Lookup ! release_row,
                ?assertEqual({ok, Restarted}, await_lookup({Lookup, Ref})),
                ?assertNotEqual(Old, Restarted)
            end},
        {"BT-6467: a lookup whose live row owner is killed while it is checked recovers the class",
            fun() -> owner_killed_mid_lookup(?NAME('OwnerKilledMidLookup')) end},
        {"BT-6467: an owner killed mid-lookup is recovered under a restart limit of one", fun() ->
            %% The lookup itself spent no slot, so the class is not down.
            ok = application:set_env(
                beamtalk_runtime, class_restart_limit, #{max => 1, window_ms => 600000}
            ),
            owner_killed_mid_lookup(?NAME('OwnerKilledLimitOne'))
        end}
    ]}.

owner_killed_mid_lookup(Name) ->
    {ok, Owner} = beamtalk_object_class:start(Name, class_info()),
    ok = beamtalk_class_monitor:unwatch(Name),
    %% A live owner with no registered name, as between a restart's
    %% registration and the lookup's second read of the name.
    true = unregister(beamtalk_class_registry:registry_name(Name)),
    Test = self(),
    %% Hold the lookup at its second read of the row's owner: it has found
    %% the owner alive and the name still unregistered.
    ok = meck:new(beamtalk_class_metadata, [passthrough, no_link]),
    ok = meck:expect(beamtalk_class_metadata, lookup_owner, fun(N) ->
        Reads = erlang:get(owner_reads),
        is_integer(Reads) andalso erlang:put(owner_reads, Reads + 1),
        case Reads of
            1 ->
                Test ! {owner_held, self()},
                receive
                    release_owner -> ok
                end;
            _ ->
                ok
        end,
        meck:passthrough([N])
    end),
    {Lookup, Ref} = spawn_monitor(fun() ->
        erlang:put(owner_reads, 0),
        exit({looked_up, beamtalk_class_registry:recover_class(Name)})
    end),
    receive
        {owner_held, Lookup} -> ok;
        {'DOWN', Ref, process, Lookup, Early} -> error({lookup_answered, Early})
    after 2000 -> error(lookup_never_reread_owner)
    end,
    ok = beamtalk_test_proc:kill_and_wait(Owner),
    Lookup ! release_owner,
    {ok, Restarted} = await_lookup({Lookup, Ref}),
    ?assertNotEqual(Owner, Restarted),
    ?assertEqual(Restarted, beamtalk_class_registry:whereis_class(Name)).

%% Every class `init/1` reports itself and waits: the test kills it or lets it run.
hold_every_init() ->
    Test = self(),
    ok = meck:new(beamtalk_object_class, [passthrough, no_link]),
    ok = meck:expect(beamtalk_object_class, init, fun(Args) ->
        Test ! {in_init, self()},
        receive
            release_init -> meck:passthrough([Args])
        end
    end).

kill_held_init() ->
    Pid = await_init(),
    ok = beamtalk_test_proc:kill_and_wait(Pid),
    Pid.

release_held_init() ->
    Pid = await_init(),
    Pid ! release_init,
    Pid.

await_init() ->
    receive
        {in_init, Pid} -> Pid
    after 2000 -> error(no_class_init)
    end.

async_lookup(Name) ->
    spawn_monitor(fun() -> exit({looked_up, beamtalk_class_registry:recover_class(Name)}) end).

await_lookup({Pid, Ref}) ->
    receive
        {'DOWN', Ref, process, Pid, {looked_up, Result}} -> Result
    after 2000 -> error(lookup_never_finished)
    end.

%%====================================================================
%% BT-6427: a lazy restart part-way through must not revive a removed class
%%====================================================================

removal_race_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        {
            "BT-6427: removeFromSystem while a lazy restart is between its metadata check "
            "and the name registration leaves the class removed",
            fun() ->
                Name = ?NAME('RemovedMidRestart'),
                _ = crashed_class(Name),
                Test = self(),
                %% Held after the generation read and the metadata check, before the
                %% restart lock (BT-6485), which a removal waits for.
                ok = meck:new(beamtalk_class_restart_limit, [passthrough, no_link]),
                ok = meck:expect(beamtalk_class_restart_limit, check, fun(N) ->
                    case erlang:get(hold_start) of
                        true ->
                            Test ! {start_held, self()},
                            receive
                                release_start -> ok
                            end;
                        _ ->
                            ok
                    end,
                    meck:passthrough([N])
                end),
                %% The lazy recoverer passes its metadata check, then is held before
                %% `start/2` registers the name.
                {Recoverer, Ref} = spawn_monitor(fun() ->
                    erlang:put(hold_start, true),
                    exit({recovered, beamtalk_class_registry:recover_class(Name)})
                end),
                Held =
                    receive
                        {start_held, P} -> P
                    after 5000 -> error(recoverer_never_reached_start)
                    end,
                ?assertEqual(Recoverer, Held),
                %% The removal runs to completion while the restart is held.
                ?assertEqual(nil, beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(Name)),
                ?assertEqual(not_found, beamtalk_class_metadata:lookup_module(Name)),
                Recoverer ! release_start,
                receive
                    {'DOWN', Ref, process, Recoverer, {recovered, Result}} ->
                        ?assertMatch({error, _}, Result)
                after 5000 -> error(recoverer_never_finished)
                end,
                ?assertEqual(undefined, beamtalk_class_registry:whereis_class(Name)),
                ?assertEqual(not_found, beamtalk_class_metadata:lookup_module(Name))
            end
        },
        {
            "BT-6485: a removal does not return while a lazy restart that checked the "
            "mark before it was set is still starting; a lookup after it answers undefined",
            fun removal_waits_for_restart_in_flight/0
        },
        {
            "BT-6485: a removal's wait for a restart in flight is bounded; past it, the "
            "removal goes on with a warning",
            fun restart_wait_times_out/0
        }
    ]}.

%% The timeout branch of `await_restarts/1`: a restart holds the class's restart lock
%% for longer than the (shrunk) bound, so the wait gives up and logs a warning.
restart_wait_times_out() ->
    Name = ?NAME('RestartWaitTimesOut'),
    _ = crashed_class(Name),
    Test = self(),
    ok = meck:new(beamtalk_object_class, [passthrough, no_link]),
    ok = meck:expect(beamtalk_object_class, restart, fun(N, Info) ->
        case erlang:get(hold_start) of
            true ->
                Test ! {in_start, self()},
                receive
                    {release, in_start} -> ok
                end;
            _ ->
                ok
        end,
        meck:passthrough([N, Info])
    end),
    {Recoverer, RRef} = spawn_monitor(fun() ->
        erlang:put(hold_start, true),
        exit({recovered, beamtalk_class_registry:recover_class(Name)})
    end),
    ?assertEqual(Recoverer, await_held(in_start)),
    beamtalk_test_log:with_capture(warning, fun() ->
        ?assertEqual(
            ok,
            beamtalk_test_boot:with_app_env(
                beamtalk_runtime,
                fifo_lock_timeout_ms,
                #{class_restart_await => 50},
                fun() -> beamtalk_class_removal:await_restarts(Name) end
            )
        ),
        ?assertMatch(
            {ok, _},
            beamtalk_test_log:await(
                fun(#{level := Level, meta := Meta}) ->
                    Level =:= warning andalso maps:get(class, Meta, undefined) =:= Name
                end,
                2000
            )
        )
    end),
    Recoverer ! {release, in_start},
    receive
        {'DOWN', RRef, process, Recoverer, {recovered, Result}} -> ?assertMatch({ok, _}, Result)
    after 5000 -> error(recoverer_never_finished)
    end.

%% The shrunk parallel counterexample of BT-6485 (seed `1797,687693,32464210`): `kill(B)`,
%% `remove(B)`, `lookup(B)` answered a live pid, because `redefine(B)`'s lazy restart had
%% checked the removal mark before it was set and registered the name after the removal's
%% scan. Here the recoverer is parked after that check, inside `start/2`, while the removal
%% runs; then it is released and parked again before its post-start re-check
%% (`stop_if_removed/4`). Once the removal has returned, a lookup answers `undefined`.
removal_waits_for_restart_in_flight() ->
    Name = ?NAME('RemovedWhileStarting'),
    _ = crashed_class(Name),
    Test = self(),
    Hold = fun(Tag) ->
        case erlang:get(hold_start) of
            true ->
                Test ! {Tag, self()},
                receive
                    {release, Tag} -> ok
                end;
            _ ->
                ok
        end
    end,
    ok = meck:new(beamtalk_object_class, [passthrough, no_link]),
    ok = meck:expect(beamtalk_object_class, restart, fun(N, Info) ->
        Hold(in_start),
        meck:passthrough([N, Info])
    end),
    %% The recoverer's second `changed_since/2` is the one after `start/2` returned.
    ok = meck:new(beamtalk_class_removal, [passthrough, no_link]),
    ok = meck:expect(beamtalk_class_removal, changed_since, fun(N, Gen) ->
        case erlang:get(hold_start) =:= true andalso erlang:get(checked) =:= true of
            true -> Hold(before_recheck);
            false -> erlang:put(checked, true)
        end,
        meck:passthrough([N, Gen])
    end),
    {Recoverer, RRef} = spawn_monitor(fun() ->
        erlang:put(hold_start, true),
        exit({recovered, beamtalk_class_registry:recover_class(Name)})
    end),
    ?assertEqual(Recoverer, await_held(in_start)),
    {Remover, MRef} = spawn_monitor(fun() ->
        exit({removed, beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(Name)})
    end),
    %% The removal either finished (it did, before BT-6485) or waits for the restart lock.
    ok = beamtalk_test_wait:until(fun() ->
        not is_process_alive(Remover) orelse
            lists:member(
                Remover, beamtalk_fifo_lock:queue({beamtalk_class_removal, restart, Name})
            )
    end),
    Recoverer ! {release, in_start},
    ?assertEqual(Recoverer, await_held(before_recheck)),
    receive
        {'DOWN', MRef, process, Remover, {removed, Removed}} -> ?assertEqual(nil, Removed)
    after 5000 -> error(removal_never_finished)
    end,
    %% The recoverer has not re-checked yet: what it started must already be gone.
    ?assertEqual(undefined, beamtalk_class_registry:whereis_class(Name)),
    ?assertEqual(not_found, beamtalk_class_metadata:lookup_module(Name)),
    Recoverer ! {release, before_recheck},
    receive
        {'DOWN', RRef, process, Recoverer, {recovered, _}} -> ok
    after 5000 -> error(recoverer_never_finished)
    end,
    ?assertEqual(undefined, beamtalk_class_registry:whereis_class(Name)).

await_held(Tag) ->
    receive
        {Tag, Pid} -> Pid
    after 5000 -> error({never_held, Tag})
    end.

restart_limit_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        {"lazy path: a class whose init always crashes stops at the limit with a clear error",
            fun() ->
                ok = application:set_env(
                    beamtalk_runtime, class_restart_limit, #{max => 2, window_ms => 600000}
                ),
                Name = ?NAME('LazyLoop'),
                Old = crashed_class(Name),
                mock_init_always_crashes(),
                Send = fun() -> beamtalk_class_dispatch:class_send(Old, testSuccess, []) end,
                ?assertBtError(class_not_found, Send()),
                ?assertBtError(class_not_found, Send()),
                ?assertEqual(2, start_calls()),
                %% Past the limit: no start is attempted and the error names the limit.
                ?assertBtErrorMessageContains(
                    class_not_found, Name, testSuccess, <<"restart limit">>, Send()
                ),
                ?assertBtError(class_not_found, Send()),
                ?assertEqual(2, start_calls())
            end},
        {"restart_class/1 answers restart_limit once the limit is spent", fun() ->
            ok = application:set_env(
                beamtalk_runtime, class_restart_limit, #{max => 2, window_ms => 600000}
            ),
            Name = ?NAME('Direct'),
            _ = crashed_class(Name),
            mock_init_always_crashes(),
            ?assertMatch({error, {init_crashed, _}}, beamtalk_class_registry:restart_class(Name)),
            ?assertMatch({error, {init_crashed, _}}, beamtalk_class_registry:restart_class(Name)),
            ?assertEqual(
                {error, {restart_limit, Name, 2, 600000}},
                beamtalk_class_registry:restart_class(Name)
            ),
            ?assertEqual(
                undefined, beamtalk_class_registry:ensure_class(Name)
            ),
            ?assertEqual(2, start_calls())
        end},
        {"BT-6254: ClassBuilder's sealed-superclass check reports the restart limit", fun() ->
            Name = spent_limit_class('SealedSuper'),
            Sub = ?NAME('SealedSub'),
            {error, #beamtalk_error{kind = Kind, class = Class, message = Message}} =
                beamtalk_class_builder:register(#{
                    className => Sub,
                    superclassRef => Name,
                    fieldSpecs => #{},
                    methodSpecs => #{}
                }),
            ?assertEqual({class_not_found, Name}, {Kind, Class}),
            ?assert(beamtalk_test_assert:contains(Message, <<"restart limit">>)),
            ?assertEqual(undefined, beamtalk_class_registry:whereis_class(Sub))
        end},
        {"BT-6254: the rename collision check reports the restart limit", fun() ->
            Old = ?NAME('RenameOld'),
            {ok, OldPid} = beamtalk_object_class:start(Old, class_info()),
            New = spent_limit_class('RenameNew'),
            ?assertBtErrorMessageContains(
                class_not_found,
                New,
                undefined,
                <<"restart limit">>,
                beamtalk_class_refactor:classRenameTo(
                    {?BT_CLASS_OBJECT_TAG, Old}, New, {<<"test">>, human}
                )
            ),
            ?assert(is_process_alive(OldPid))
        end},
        {"BT-6480: removeFromSystem of a down class removes it and clears its history", fun() ->
            Name = spent_limit_class('Remove'),
            ?assertEqual(nil, beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(Name)),
            ?assertEqual(not_found, beamtalk_class_metadata:lookup_module(Name)),
            ?assertEqual(ok, beamtalk_class_restart_limit:check(Name))
        end},
        {"the window slides: an attempt is allowed again once it has passed", fun() ->
            ok = application:set_env(
                beamtalk_runtime, class_restart_limit, #{max => 1, window_ms => 50}
            ),
            Name = ?NAME('Window'),
            _ = crashed_class(Name),
            mock_init_always_crashes(),
            ?assertMatch({error, {init_crashed, _}}, beamtalk_class_registry:restart_class(Name)),
            ?assertMatch(
                {error, {restart_limit, _, _, _}}, beamtalk_class_registry:restart_class(Name)
            ),
            %% sleep: the 50 ms limit window has to pass; there is no event to wait on
            timer:sleep(80),
            ?assertMatch({error, {init_crashed, _}}, beamtalk_class_registry:restart_class(Name)),
            ?assertEqual(2, start_calls())
        end},
        {"eager path: a class that crashes again each time stops at the limit", fun() ->
            ok = application:set_env(
                beamtalk_runtime, class_restart_limit, #{max => 2, window_ms => 600000}
            ),
            Name = ?NAME('EagerLoop'),
            Capture = beamtalk_test_log:start_capture(error),
            try
                {ok, P0} = beamtalk_object_class:start(Name, class_info()),
                ok = beamtalk_test_wait:monitored_by(P0, beamtalk_class_monitor),
                %% Two crashes are restarted eagerly.
                P1 = kill_and_await_restart(Name, P0),
                P2 = kill_and_await_restart(Name, P1),
                %% The third is refused by the shared limit, the monitor's only one (BT-6481).
                beamtalk_test_proc:kill_and_wait(P2),
                Refused = fun
                    (#{level := error, msg := {Fmt, Args}}) when is_list(Fmt) ->
                        string:find(lists:flatten(io_lib:format(Fmt, Args)), "restart limit") =/=
                            nomatch;
                    (_) ->
                        false
                end,
                ?assertMatch({ok, _}, beamtalk_test_log:await(Refused, 3000)),
                ?assertEqual(undefined, beamtalk_class_registry:whereis_class(Name)),
                %% The lazy path shares the limit: it refuses too, with a clear error.
                ?assertBtErrorMessageContains(
                    class_not_found,
                    Name,
                    testSuccess,
                    <<"restart limit">>,
                    beamtalk_class_dispatch:class_send(P2, testSuccess, [])
                )
            after
                beamtalk_test_log:stop_capture(Capture)
            end
        end},
        {"concurrent recoveries of one crash restart the class once", fun() ->
            Name = ?NAME('Race'),
            _ = crashed_class(Name),
            Parent = self(),
            Callers = [
                spawn_link(fun() ->
                    Parent ! {self(), beamtalk_class_registry:ensure_class(Name)}
                end)
             || _ <- lists:seq(1, 8)
            ],
            Pids = [
                receive
                    {C, P} -> P
                after 10000 -> error(timeout)
                end
             || C <- Callers
            ],
            ?assertEqual(1, length(lists:usort(Pids))),
            ?assert(is_pid(hd(Pids)))
        end}
    ]}.

%% Kill `Pid` (watched by the monitor) and wait for the monitor's restart.
kill_and_await_restart(Name, Pid) ->
    beamtalk_test_proc:kill_and_wait(Pid),
    ok = beamtalk_test_wait:until(fun() ->
        case beamtalk_class_registry:whereis_class(Name) of
            New when is_pid(New), New =/= Pid -> true;
            _ -> false
        end
    end),
    New = beamtalk_class_registry:whereis_class(Name),
    ok = beamtalk_test_wait:monitored_by(New, beamtalk_class_monitor),
    New.
