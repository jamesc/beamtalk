#!/usr/bin/env escript
%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%% TEMPORARY (BT-6821): does an {fd,_,_} port see a FIFO's end of file?
main([Src]) ->
    {ok, beamtalk_file_stream_reader, Bin} = compile:file(Src, [binary]),
    {module, _} = code:load_binary(beamtalk_file_stream_reader, Src, Bin),
    io:format("os=~p poll=~p~n", [os:type(), [proplists:get_value(K, L) || L <- erlang:system_info(check_io), K <- [primary, kernel_poll]]]),
    [io:format("close ~s: ~p~n", [D, [run(D) || _ <- lists:seq(1, 5)]]) || D <- [before_read, during_read, keep_data]],
    halt(0).
run(Mode) ->
    F = "fifo_" ++ integer_to_list(erlang:unique_integer([positive])),
    "" = os:cmd("mkfifo " ++ F),
    Me = self(),
    W = spawn_link(fun() ->
        {ok, H} = file:open(F, [write, raw, binary]),
        ok = file:write(H, <<"ab">>),
        receive go -> ok end,
        ok = file:write(H, <<"cdef">>),
        case Mode of during_read -> Me ! wrote, timer:sleep(300); _ -> ok end,
        ok = file:close(H),
        Me ! wrote
    end),
    T = self(),
    spawn(fun() ->
        {ok, Fd} = beamtalk_file_stream_reader:open(F),
        {ok, <<"ab">>} = file:read(Fd, 2),
        W ! go,
        receive go -> ok end,
        T ! {r, file:read(Fd, 3)},
        T ! {r, file:read(Fd, 3)},
        T ! {r, file:read(Fd, 3)}
    end) ! dummy,
    receive wrote -> ok end,
    Reader = [P || P <- processes(), {current_function, _} <- [process_info(P, current_function)], {messages, [dummy]} <- [process_info(P, messages)]],
    [P ! go || P <- Reader],
    Out = [receive {r, X} -> X after 1200 -> stuck end || _ <- [1, 2, 3]],
    receive wrote -> ok after 0 -> ok end,
    file:delete(F),
    Out.
