%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%
%% One cold boot of the Beamtalk runtime, measured (ADR 0167 stage 2 gate).
%% run.sh starts a fresh node per run and calls run/0; this prints one
%% tab-separated line:
%%
%%   start_ms  classes  processes  init_sum_ms  load_ms  loaded_modules
%%
%%   start_ms      wall time of application:ensure_all_started(beamtalk_runtime),
%%                 which registers every stdlib class
%%   classes       classes registered after start (loaded_class_entries/0)
%%   processes     processes on the node after start
%%   init_sum_ms   sum of beamtalk_object_class:init/1 durations during start,
%%                 or -1 once the per-class process is gone
%%   load_ms       wall time of beamtalk_module_activation:activate_modules/2, the
%%                 way a release and an escript load their classes, over the
%%                 bt@*.beam modules in the directories named by BOOT_BENCH_LOAD
%%                 (colon-separated); 0 when unset
%%   loaded_modules  how many of those modules were activated

-module(boot_bench).

-export([run/0]).

run() ->
    logger:set_primary_config(level, emergency),
    Traced = trace_class_inits(),
    T0 = erlang:monotonic_time(nanosecond),
    {ok, _} = application:ensure_all_started(beamtalk_runtime),
    T1 = erlang:monotonic_time(nanosecond),
    InitSum =
        case Traced of
            true ->
                erlang:trace(all, false, [call]),
                init_sum(collect([]));
            false ->
                -1
        end,
    Classes = length(beamtalk_class_registry:loaded_class_entries()),
    Processes = erlang:system_info(process_count),
    {LoadNs, Loaded} = load_dirs(os:getenv("BOOT_BENCH_LOAD", "")),
    io:format("~.2f\t~p\t~p\t~.2f\t~.2f\t~p~n", [
        (T1 - T0) / 1.0e6, Classes, Processes, ms(InitSum), LoadNs / 1.0e6, Loaded
    ]),
    halt().

trace_class_inits() ->
    case code:ensure_loaded(beamtalk_object_class) of
        {module, _} ->
            erlang:trace(new_processes, true, [call, monotonic_timestamp, {tracer, self()}]),
            erlang:trace_pattern(
                {beamtalk_object_class, init, 1}, [{'_', [], [{return_trace}]}], [local]
            ),
            true;
        _ ->
            false
    end.

init_sum(Events) ->
    Starts = maps:from_list([{P, T} || {trace_ts, P, call, _, T} <- Events]),
    lists:sum([
        T - maps:get(P, Starts)
     || {trace_ts, P, return_from, _, _, T} <- Events, maps:is_key(P, Starts)
    ]).

%% sleep: drains trace messages already sent; none arrive after the trace is off.
collect(Acc) ->
    receive
        E -> collect([E | Acc])
    after 200 -> Acc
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
