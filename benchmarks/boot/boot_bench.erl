%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%
%% One cold boot of the Beamtalk runtime, measured (ADR 0167 stage 2 gate).
%% run.sh starts a fresh node per run and calls run/0; this prints one
%% tab-separated line:
%%
%%   start_ms  classes  processes  registrar_ms  load_ms  loaded_modules
%%
%%   start_ms      wall time of application:ensure_all_started(beamtalk_runtime),
%%                 which registers every stdlib class
%%   classes       classes registered after start (loaded_class_entries/0)
%%   processes     processes on the node after start
%%   registrar_ms  time beamtalk_class_registrar spent on requests during start,
%%                 or -1 for a build from before it
%%   load_ms       wall time of beamtalk_module_activation:activate_modules/2, the
%%                 way a release and an escript load their classes, over the
%%                 bt@*.beam modules in the directories named by BOOT_BENCH_LOAD
%%                 (colon-separated); 0 when unset
%%   loaded_modules  how many of those modules were activated

-module(boot_bench).

-export([run/0]).

run() ->
    logger:set_primary_config(level, emergency),
    Traced = trace_registrar(),
    T0 = erlang:monotonic_time(nanosecond),
    {ok, _} = application:ensure_all_started(beamtalk_runtime),
    T1 = erlang:monotonic_time(nanosecond),
    RegistrarNs =
        case Traced of
            true ->
                erlang:trace(all, false, [call]),
                busy_sum(collect([]));
            false ->
                -1
        end,
    Classes = length(beamtalk_class_registry:loaded_class_entries()),
    Processes = erlang:system_info(process_count),
    {LoadNs, Loaded} = load_dirs(os:getenv("BOOT_BENCH_LOAD", "")),
    io:format("~.2f\t~p\t~p\t~.2f\t~.2f\t~p~n", [
        (T1 - T0) / 1.0e6, Classes, Processes, ms(RegistrarNs), LoadNs / 1.0e6, Loaded
    ]),
    halt().

trace_registrar() ->
    case code:ensure_loaded(beamtalk_class_registrar) of
        {module, _} ->
            erlang:trace(new_processes, true, [call, monotonic_timestamp, {tracer, self()}]),
            erlang:trace_pattern(
                {beamtalk_class_registrar, handle_call, 3}, [{'_', [], [{return_trace}]}], [local]
            ),
            true;
        _ ->
            false
    end.

%% One process answers one request at a time, so each return ends the call before it.
busy_sum([{trace_ts, P, call, _, T0}, {trace_ts, P, return_from, _, _, T1} | Events]) ->
    T1 - T0 + busy_sum(Events);
busy_sum([]) ->
    0.

%% sleep: drains trace messages already sent; none arrive after the trace is off.
collect(Acc) ->
    receive
        E -> collect([E | Acc])
    after 200 -> lists:reverse(Acc)
    end.

ms(-1) -> -1.0;
ms(Ns) -> Ns / 1.0e6.

load_dirs("") ->
    {0, 0};
load_dirs(Spec) ->
    Dirs = string:split(Spec, ":", all),
    [code:add_patha(D) || D <- Dirs],
    Mods = [
        list_to_atom(filename:basename(B, ".beam"))
     || D <- Dirs, B <- filelib:wildcard(filename:join(D, "bt@*.beam"))
    ],
    T0 = erlang:monotonic_time(nanosecond),
    {ok, Errors} = beamtalk_module_activation:activate_modules(Mods, #{}),
    T1 = erlang:monotonic_time(nanosecond),
    {T1 - T0, length(Mods) - length(Errors)}.
