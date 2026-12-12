#!/usr/bin/env escript
%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%% BT-3695: run one real Beamtalk program's driver under a chosen profiler.
%%
%%   escript profile.escript <mode> <lib roots, ':'-separated> <ebin dir> <class> <iters> [out-file]
%%
%% mode:
%%   wall   - time <iters> iterations of `<class> run: <iters>` with nothing attached; prints
%%            `RESULT wall_ms=.. reductions=.. gcs=.. words_reclaimed=..` (one line, machine-readable)
%%   cprof  - call counts per {M,F,A}, all processes (cheap; call counts only)
%%   callers - who calls $PROFILE_CALLERS_OF ("mod:fun,..."): exact caller tallies via call tracing
%%   fprof  - per-function callers and callees (use a small <iters>; very slow)
%%   eprof  - own time per {M,F,A}, all processes incl. those the run spawns (inflates wall time,
%%            so read it as a ranking, not as absolute cost)
%%
%% <class> is `PerfDriver` (class-side `run:`), or `@bunit` to run every TestCase class the
%% package defines <iters> times at -j1. The run is warmed once
%% (`run: max(1, iters div 10)`; one round for @bunit) before it is measured or profiled, so code loading and the
%% first-call caches are not in the profile.
main([Mode, Lib, Ebin, Class, ItersS | Rest]) ->
    %% <runtime lib dir> is a ':'-separated list of roots; each contributes <root>/*/ebin
    [code:add_pathz(D) || Root <- string:split(Lib, ":", all), D <- filelib:wildcard(Root ++ "/*/ebin")],
    %% <ebin dir> may be a ':'-separated list (the package's own ebin first, then dependency ebins)
    Ebins = string:split(Ebin, ":", all),
    [code:add_pathz(E) || E <- lists:reverse(Ebins)],
    %% BT-5984: PERF_TRACING_STATS=1 measures with the per-class aggregates on.
    case os:getenv("PERF_TRACING_STATS") of
        "1" -> application:set_env(beamtalk_runtime, tracing_stats, true);
        _ -> ok
    end,
    {ok, _} = application:ensure_all_started(beamtalk_runtime),
    {ok, _} = application:ensure_all_started(beamtalk_stdlib),
    [code:load_file(list_to_atom(filename:basename(F, ".beam"))) || F <- filelib:wildcard(hd(Ebins) ++ "/*.beam")],
    Iters = list_to_integer(ItersS),
    Out = case Rest of [O] -> O; _ -> undefined end,
    Run = case Class of
        "@bunit" ->
            %% every TestCase class the package defines, run sequentially (-j1) <iters> times
            Classes = beamtalk_test_case:find_test_classes(),
            fun(N) ->
                lists:foldl(
                    fun(_, Acc) ->
                        R = beamtalk_test_runner:run_classes(Classes, 1),
                        Acc + beamtalk_test_runner:result_passed(R)
                    end, 0, lists:seq(1, N))
            end;
        _ ->
            Obj = beamtalk_class_registry:resolve_class_object(list_to_atom(Class)),
            Obj =/= undefined orelse halt_with("class not registered: " ++ Class),
            fun(N) -> beamtalk_message_dispatch:send(Obj, 'run:', [N]) end
    end,
    _ = Run(max(1, Iters div 10)),
    erlang:garbage_collect(),
    go(list_to_atom(Mode), Run, Iters, Out).

go(wall, Run, Iters, _Out) ->
    {R0, _} = erlang:statistics(reductions),
    {GC0, W0, _} = erlang:statistics(garbage_collection),
    T0 = erlang:monotonic_time(microsecond),
    Result = Run(Iters),
    T1 = erlang:monotonic_time(microsecond),
    {R1, _} = erlang:statistics(reductions),
    {GC1, W1, _} = erlang:statistics(garbage_collection),
    io:format("RESULT wall_ms=~.3f reductions=~p gcs=~p words_reclaimed=~p value=~p~n",
              [(T1 - T0) / 1000, R1 - R0, GC1 - GC0, W1 - W0, Result]),
    halt(0);
go(cprof, Run, Iters, Out) ->
    cprof:start(),
    _ = Run(Iters),
    cprof:pause(),
    {_, Mods} = cprof:analyse(),
    %% flat {Count, {M,F,A}} list across every module
    Flat = [{C, MFA} || {_M, _T, Fs} <- Mods, {MFA, C} <- Fs],
    write(Out, [io_lib:format("~p ~p~n", [C, MFA]) || {C, MFA} <- lists:reverse(lists:sort(Flat))]),
    halt(0);
go(callers, Run, Iters, Out) ->
    %% Tally who calls the function(s) named in $PROFILE_CALLERS_OF ("mod:fun[,mod:fun...]").
    %% Uses call tracing with the {caller} match-spec message, so it is cheap and exact.
    Targets = [begin [M, F] = string:split(T, ":"), {list_to_atom(M), list_to_atom(F)} end
               || T <- string:split(os:getenv("PROFILE_CALLERS_OF"), ",", all)],
    Tab = ets:new(callers, [public, set]),
    Tracer = spawn(fun L() ->
        receive
            {trace, _, call, {M, F, A}, C} ->
                Key = {{M, F, length(A)}, C},
                bump(Tab, Key),
                L();
            stop -> ok;
            _ -> L()
        end
    end),
    [erlang:trace_pattern({M, F, '_'}, [{'_', [], [{message, {caller}}]}], [local]) || {M, F} <- Targets],
    erlang:trace(all, true, [call, set_on_spawn, {tracer, Tracer}]),
    _ = Run(Iters),
    erlang:trace(all, false, [call]),
    timer:sleep(500), %% sleep: let the tracer drain its mailbox before the table is read
    Rows = lists:reverse(lists:sort([{N, K} || {K, N} <- ets:tab2list(Tab)])),
    write(Out, [io_lib:format("~p ~p <- ~p~n", [N, MFA, C]) || {N, {MFA, C}} <- Rows]),
    halt(0);
go(fprof, Run, Iters, Out) ->
    %% fprof keeps callers/callees per function ("details"): use it on a small <iters> to find
    %% who calls a function eprof/cprof ranked high. Very slow and heavy: ranking only.
    Self = self(),
    Procs = [P || P <- erlang:processes(), P =/= Self],
    fprof:trace([start, {procs, Procs}]),
    _ = Run(Iters),
    fprof:trace(stop),
    fprof:profile(),
    fprof:analyse([{dest, Out}, {cols, 140}, {sort, own}, details, {totals, true}]),
    halt(0);
go(eprof, Run, Iters, Out) ->
    {ok, _} = eprof:start(),
    Self = self(),
    Procs = [P || P <- erlang:processes(), P =/= Self, P =/= whereis(eprof)],
    eprof:start_profiling(Procs),
    _ = Run(Iters),
    eprof:stop_profiling(),
    eprof:log(Out),
    eprof:analyze(total, [{sort, time}]),
    halt(0).

bump(Tab, Key) ->
    try
        ets:update_counter(Tab, Key, 1, {Key, 0})
    catch
        error:_ -> ok
    end.

write(undefined, Data) -> io:put_chars(Data);
write(Out, Data) -> file:write_file(Out, Data).

halt_with(Msg) ->
    io:format(standard_error, "~s~n", [Msg]),
    halt(2).
