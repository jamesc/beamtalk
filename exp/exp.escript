#!/usr/bin/env escript
%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%% BT-7325 measurement, not for merging.
main(["prepare", Dir]) ->
    ok = filelib:ensure_path(Dir),
    [begin
        Forms = [{attribute,1,module,m},{attribute,1,export,[{v,0}]},{function,1,v,0,[{clause,1,[],[],[{string,1,lists:duplicate(L,C)}]}]}],
        {ok, m, B} = compile:forms(Forms, []),
        ok = file:write_file(filename:join(Dir, N), B)
     end || {N,C,L} <- [{"a.bin",$a,2000},{"b.bin",$b,9000}]],
    [begin
        F = filename:join([Dir, D, "m.erl"]),
        ok = filelib:ensure_dir(F),
        ok = file:write_file(F, ["-module(m).\n-export([v/0]).\nv() -> \"", lists:duplicate(L, C), "\".\n"])
     end || {D,C,L} <- [{"a",$a,2000},{"b",$b,9000}]],
    {ok, _} = file:copy(filename:join(Dir,"a.bin"), filename:join(Dir,"m.beam"));
main(["write", Dir, S]) ->
    Secs = list_to_integer(S),
    [{ok,A},{ok,B}] = [file:read_file(filename:join(Dir,N)) || N <- ["a.bin","b.bin"]],
    T = filename:join(Dir,"m.tmp"), To = filename:join(Dir,"m.beam"),
    R = loop(fun(N) -> ok = file:write_file(T, case N rem 2 of 0 -> A; _ -> B end), file:rename(T, To) end, Secs),
    io:format("  writer otp: ~p~n", [R]);
main(["read", Dir, S]) ->
    Secs = list_to_integer(S),
    logger:set_primary_config(level, none),
    true = code:add_patha(filename:absname(Dir)),
    F = filename:join(Dir,"m.beam"),
    R = loop(fun(_) -> case file:read_file(F) of {ok,_} -> ok; E -> E end end, Secs div 2),
    io:format("  file:read_file: ~p~n", [R]),
    R2 = loop(fun(_) -> case code:get_object_code(m) of {m,_,_} -> ok; E -> E end end, Secs div 2),
    io:format("  code server: ~p~n", [R2]),
    R3 = loop(fun(_) -> code:purge(m), code:delete(m), code:purge(m), try length(m:v()) of _ -> ok catch C:E -> {C,E} end end, Secs div 2),
    io:format("  call of an unloaded module: ~p~n", [R3]).
loop(F, Secs) -> loop(F, erlang:monotonic_time(millisecond) + Secs*1000, 0, #{}).
loop(F, End, N, M) ->
    case erlang:monotonic_time(millisecond) < End of
        true -> K = F(N), loop(F, End, N+1, maps:update_with(K, fun(X) -> X+1 end, 1, M));
        false -> M
    end.
