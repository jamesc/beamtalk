%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_update_class_crash_tests).

%%% **DDD Context:** Runtime Context

-moduledoc """
BT-6419: `beamtalk_object_class:update_class/2` never exits and answers "no such
class" only when the class has no row. A class whose process crashed (and is not
yet restarted) is recovered and updated; a class that dies between the lookup and
the call, or is removed under the call, is re-resolved.
""".

-include_lib("eunit/include/eunit.hrl").

-define(MOD, beamtalk_update_class_crash_test_mod).
-define(NAME(N), list_to_atom("BT6419" ++ atom_to_list(N))).

setup() ->
    beamtalk_test_boot:registry(),
    beamtalk_test_class_teardown:stop_class_processes(),
    {Kind, Mon} = beamtalk_test_boot:ensure_server(beamtalk_class_monitor),
    ok = beamtalk_test_module:load(?MOD, module_source()),
    #{monitor => {Kind, Mon}}.

teardown(#{monitor := Monitor}) ->
    try
        meck:unload(beamtalk_class_registry)
    catch
        error:{not_mocked, _} -> ok
    end,
    beamtalk_test_class_teardown:stop_class_processes(),
    ok = beamtalk_test_module:unload(?MOD),
    case Monitor of
        {started, _} -> beamtalk_test_boot:stop_server(Monitor);
        {running, _} -> ok
    end.

module_source() ->
    "-module(" ++ atom_to_list(?MOD) ++
        ").\n"
        "-export(['__beamtalk_meta'/0]).\n"
        "'__beamtalk_meta'() -> #{module_abi => " ++ integer_to_list(beamtalk_module_abi:abi()) ++
        "}.\n".

class_info() ->
    #{module => ?MOD, superclass => 'Object', instance_methods => #{}, class_methods => #{}}.

%% A started class, off the monitor, killed: down, row survives.
crashed_class(Name) ->
    {ok, Pid} = beamtalk_object_class:start(Name, class_info()),
    ok = beamtalk_class_monitor:unwatch(Name),
    beamtalk_test_proc:kill_and_wait(Pid),
    ?assertEqual(undefined, beamtalk_class_registry:whereis_class(Name)),
    Pid.

%% Make the first `recover_class/1` answer `First`, then pass through.
first_resolution(First) ->
    Counter = counters:new(1, []),
    ok = meck:new(beamtalk_class_registry, [passthrough, no_link]),
    ok = meck:expect(beamtalk_class_registry, recover_class, fun(Name) ->
        counters:add(Counter, 1, 1),
        case counters:get(Counter, 1) of
            1 -> First;
            _ -> meck:passthrough([Name])
        end
    end),
    Counter.

%% A process that exits `Reason` on receiving a call, as a class removed under it.
dying_on_call(Reason) ->
    spawn(fun() ->
        receive
            {'$gen_call', _, _} -> exit(Reason)
        end
    end).

update_class_crash_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        {"a crashed class is recovered and updated", fun() ->
            Name = ?NAME('Down'),
            _ = crashed_class(Name),
            ?assertMatch({ok, _}, beamtalk_object_class:update_class(Name, class_info())),
            ?assert(is_pid(beamtalk_class_registry:whereis_class(Name)))
        end},
        {"noproc between lookup and call is retried", fun() ->
            Name = ?NAME('Noproc'),
            Old = crashed_class(Name),
            Counter = first_resolution({ok, Old}),
            ?assertMatch({ok, _}, beamtalk_object_class:update_class(Name, class_info())),
            ?assertEqual(2, counters:get(Counter, 1))
        end},
        {"a normal exit during the call is retried", fun() ->
            Name = ?NAME('Normal'),
            _ = crashed_class(Name),
            _ = first_resolution({ok, dying_on_call(normal)}),
            ?assertMatch({ok, _}, beamtalk_object_class:update_class(Name, class_info()))
        end},
        {"a kill during the call is retried", fun() ->
            Name = ?NAME('Killed'),
            _ = crashed_class(Name),
            Victim = spawn(fun() ->
                receive
                    {'$gen_call', _, _} -> exit(self(), kill)
                end
            end),
            _ = first_resolution({ok, Victim}),
            ?assertMatch({ok, _}, beamtalk_object_class:update_class(Name, class_info()))
        end},
        %% BT-6481: a class killed again each time it is restarted dies at most `Max + 1`
        %% times (its restart limit, then it is down), so the re-resolve bound covers that
        %% many deaths during the call and still answers the update.
        {"a class killed during the call as often as its restart limit allows is updated", fun() ->
            Name = ?NAME('KilledEachTime'),
            _ = crashed_class(Name),
            {Max, _} = beamtalk_class_restart_limit:limit(),
            Counter = counters:new(1, []),
            ok = meck:new(beamtalk_class_registry, [passthrough, no_link]),
            ok = meck:expect(beamtalk_class_registry, recover_class, fun(N) ->
                counters:add(Counter, 1, 1),
                case counters:get(Counter, 1) =< Max + 1 of
                    true -> {ok, dying_on_call(killed)};
                    false -> meck:passthrough([N])
                end
            end),
            ?assertMatch({ok, _}, beamtalk_object_class:update_class(Name, class_info())),
            ?assertEqual(Max + 2, counters:get(Counter, 1))
        end},
        {"a race with a removal answers class_not_found", fun() ->
            Name = ?NAME('Removed'),
            _ = first_resolution({ok, dying_on_call(normal)}),
            ?assertEqual(
                {error, {class_not_found, Name}},
                beamtalk_object_class:update_class(Name, class_info())
            )
        end},
        {"an unknown class answers class_not_found", fun() ->
            Name = ?NAME('Unknown'),
            ?assertEqual(
                {error, {class_not_found, Name}},
                beamtalk_object_class:update_class(Name, class_info())
            )
        end},
        {"start_or_update succeeds on reload of a just-killed class", fun() ->
            Name = ?NAME('Reload'),
            {ok, Pid} = beamtalk_object_class:start(Name, class_info()),
            beamtalk_test_proc:kill_and_wait(Pid),
            ?assertMatch({ok, _}, beamtalk_class_registrar:register(Name, class_info()))
        end}
    ]}.
