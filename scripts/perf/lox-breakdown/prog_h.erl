%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(prog_h).
-export([main/0]).
str(B) -> {beamtalk_string, B}.
bench(W, C, Sel, A) -> {W, fun() -> beamtalk_object_class:class_send(C, Sel, [A]) end}.
med(L) -> lists:nth((length(L) + 1) div 2, lists:sort(L)).
main() ->
    logger:set_primary_config(level, error),
    {ok, _} = application:ensure_all_started(beamtalk_stdlib),
    [code:ensure_loaded(list_to_atom(filename:basename(F, ".beam")))
        || F <- lists:sort(filelib:wildcard(os:getenv("LOX_EBIN") ++ "/*.beam"))],
    [code:ensure_loaded(list_to_atom(filename:basename(F, ".beam")))
        || D <- [os:getenv("LOX_VAR", "")], D =/= "", F <- filelib:wildcard(D ++ "/*.beam")],
    Reps = list_to_integer(os:getenv("LOX_REPS", "5")), Calls = 1.0e3,
    Which = string:tokens(os:getenv("LOX_WHICH"), " "),
    Mal = case lists:member("mal", Which) of false -> none; true ->
        S = beamtalk_object_class:class_send('MalSession', 'of:', [{'$beamtalk_class', 'StepAMal'}]),
        beamtalk_message_dispatch:send(S, 'rep:', [str(<<"(def! fib (fn* (n) (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2))))))">>)]), S end,
    Fs = [bench("trees", 'BinaryTrees', 'report:', 10), bench("nbody", 'Nbody', 'report:', 5000),
          bench("fannkuch", 'FannkuchRedux', 'report:', 7), bench("spectral", 'SpectralNorm', 'report:', 40),
          bench("mandel", 'Mandelbrot', 'render:', 48), bench("fasta", 'Fasta', 'report:', 5000),
          bench("pidigits", 'PiDigits', 'report:', 300),
          {"mal", fun() -> beamtalk_message_dispatch:send(Mal, 'rep:', [str(<<"(fib 13)">>)]) end}],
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
