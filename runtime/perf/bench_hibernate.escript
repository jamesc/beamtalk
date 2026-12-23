#!/usr/bin/env escript
%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%! +P 1000000

%% BT-6858: what `class hibernateAfter` saves and costs.
%%
%% Starts N actors of the same workflow (runtime/perf/hibernate_bench), with and
%% without hibernation, sends each 10 `step` messages and leaves them idle. Reports
%%   - bytes per actor: process_info(memory), averaged over all actors, and the change
%%     of erlang:memory(processes) divided by N
%%   - the first call to an idle actor and the calls after it: median and p99 ns, for
%%     a cheap message (`total`) and a working one (`step`), each actor used once
%%
%% Usage (from the repository root, after `just build`):
%%   (cd runtime/perf/hibernate_bench && ../../../target/debug/beamtalk build)
%%   escript runtime/perf/bench_hibernate.escript [N]
main([]) -> main(["10000"]);
main([NS]) ->
    Root = filename:absname(filename:join(filename:dirname(escript:script_name()), "../..")),
    code:add_pathsz(filelib:wildcard(Root ++ "/runtime/_build/default/lib/*/ebin")),
    code:add_pathsz([
        filename:dirname(F)
     || F <- filelib:wildcard(Root ++ "/runtime/perf/hibernate_bench/_build/**/bt@hb@waiting_workflow.beam")
    ]),
    code:add_pathz(Root ++ "/runtime/apps/beamtalk_stdlib/ebin"),
    logger:set_primary_config(level, error),
    {ok, _} = application:ensure_all_started(beamtalk_stdlib),
    N = list_to_integer(NS),
    io:format("OTP ~s, ~p schedulers, ~p actors~n", [
        erlang:system_info(otp_release), erlang:system_info(schedulers_online), N
    ]),
    [run(M, N) || _ <- [1, 2], M <- ['bt@hb@waiting_workflow', 'bt@hb@hibernating_workflow']].

run(Module, N) ->
    Option = beamtalk_actor:hibernate_after(Module),
    erlang:garbage_collect(),
    Before = erlang:memory(processes),
    Actors = [element(4, Module:spawn()) || _ <- lists:seq(1, N)],
    [send(A, step) || _ <- lists:seq(1, 10), A <- Actors],
    settle(Actors, Option),
    PerProcess = lists:sum([M || A <- Actors, {memory, M} <- [process_info(A, memory)]]) / N,
    erlang:garbage_collect(),
    Total = (erlang:memory(processes) - Before) / N,
    io:format("~nhibernateAfter ~p: ~.1f KiB per actor (process_info), ~.1f KiB (erlang:memory)~n", [
        Option, PerProcess / 1024, Total / 1024
    ]),
    {Cheap, Working} = lists:split(N div 2, Actors),
    [
        begin
            Timed = [[timed(A, Sel) || _ <- [1, 2]] || A <- As],
            report(Sel, "first call", [F || [F, _] <- Timed]),
            report(Sel, "second call", [S || [_, S] <- Timed])
        end
     || {Sel, As} <- [{total, Cheap}, {step, Working}]
    ],
    [gen_server:stop(A) || A <- Actors],
    ok.

send(Pid, Selector) -> beamtalk_actor:sync_send(Pid, Selector, []).

timed(Pid, Selector) ->
    T0 = erlang:monotonic_time(nanosecond),
    _ = send(Pid, Selector),
    erlang:monotonic_time(nanosecond) - T0.

%% Idle: every actor waits, in hibernation if its class asks for that.
settle(_Actors, infinity) ->
    timer:sleep(500);
settle(Actors, _) ->
    lists:foreach(fun await_hibernation/1, Actors).

await_hibernation(Pid) ->
    case process_info(Pid, current_function) of
        {current_function, {gen_server, loop_hibernate, _}} -> ok;
        _ ->
            timer:sleep(10),
            await_hibernation(Pid)
    end.

report(Selector, What, Ns) ->
    Sorted = lists:sort(Ns),
    At = fun(P) -> lists:nth(max(1, round(length(Sorted) * P)), Sorted) / 1000 end,
    io:format("  ~-6s ~-12s median ~6.1f us   p99 ~6.1f us~n", [Selector, What, At(0.5), At(0.99)]).
