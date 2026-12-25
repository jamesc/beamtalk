%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(lox_h).
-export([main/0,calls/1,send/2,src/1]).
send(Sel, A) -> beamtalk_object_class:class_send('LoxBench', Sel, A).
src(N) -> {beamtalk_string, iolist_to_binary(["fun fib(n) { if (n < 2) return n; return fib(n - 2) + fib(n - 1); } fib(", integer_to_list(N), ");"])}.
timed(F) ->
    Me = self(),
    {P, R} = spawn_monitor(fun() -> F(), erlang:garbage_collect(), T0 = erlang:monotonic_time(), F(),
        Me ! {t, self(), erlang:monotonic_time() - T0} end),
    receive {t, P, T} -> erlang:demonitor(R, [flush]), erlang:convert_time_unit(T, native, nanosecond);
        {'DOWN', R, _, _, Why} -> io:format("CRASH ~p~n", [Why]), halt(1) end.
med(L) -> lists:nth((length(L) + 1) div 2, lists:sort(L)).
main() ->
    logger:set_primary_config(level, error),
    {ok, _} = application:ensure_all_started(beamtalk_stdlib),
    [code:ensure_loaded(list_to_atom(filename:basename(F, ".beam")))
        || F <- lists:sort(filelib:wildcard(os:getenv("LOX_EBIN") ++ "/*.beam"))],
    [code:ensure_loaded(list_to_atom(filename:basename(F, ".beam")))
        || D <- [os:getenv("LOX_VAR", "")], D =/= "", F <- filelib:wildcard(D ++ "/*.beam")],
    N = list_to_integer(os:getenv("LOX_N", "25")),
    Reps = list_to_integer(os:getenv("LOX_REPS", "5")),
    Calls = calls(N),
    P = send('program:', [src(N)]),
    Which = string:tokens(os:getenv("LOX_WHICH", "vm walker"), " "),
    Fs = [{"vm", fun() -> [] = send('vm:', [P]) end},
          {"walker", fun() -> [] = send('walker:', [P]) end},
          {"evm", fun() -> lox_fib:vm(float(N)) end},
          {"evmr", fun() -> lox_fib_r:vm(float(N)) end}, {"ewalkerr", fun() -> lox_fib_r:walker(float(N)) end}, {"ewalker", fun() -> lox_fib:walker(float(N)) end}],
    Max = list_to_float(os:getenv("LOX_CALMAX", "2250.0")),
    [begin
        {_, F} = lists:keyfind(W, 1, Fs), F(),
        {T, Bad} = clean(F, Max, Reps, 60, [], 0),
        io:format("~s ~.1f ~p~n", [W, T / Calls, Bad])
     end || W <- Which],
    halt().
cal() -> T0 = erlang:monotonic_time(), lox_fib:fib(25.0), erlang:convert_time_unit(erlang:monotonic_time() - T0, native, nanosecond) / 1000.
%% median of Reps runs with an undisturbed calibration loop before and after each
clean(_, _, 0, _, Ts, Bad) -> {med(Ts), Bad};
clean(_, _, _, 0, _, _) -> {0.0, 60};
clean(F, Max, N, Try, Ts, Bad) ->
    Me = self(),
    spawn_link(fun() -> F(), F(), erlang:garbage_collect(), A = cal(), T0 = erlang:monotonic_time(), F(),
        T = erlang:convert_time_unit(erlang:monotonic_time() - T0, native, nanosecond), B = cal(), Me ! {r, A, T, B} end),
    receive {r, A, T, B} when A < Max, B < Max -> clean(F, Max, N - 1, Try - 1, [T | Ts], Bad);
        {r, _, _, _} -> timer:sleep(200), clean(F, Max, N, Try - 1, Ts, Bad + 1) end.
calls(N) when N < 2 -> 1;
calls(N) -> 1 + calls(N - 1) + calls(N - 2).
