#!/usr/bin/env escript
%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%% TEMPORARY (BT-6821): what OTP and Windows say about symbolic links.
main(_) ->
    io:setopts([{encoding, unicode}]),
    ok = filelib:ensure_path("t/dir"),
    ok = file:write_file("t/file.txt", "x"),
    io:format("cwd ~p native ~p~n", [file:get_cwd(), file:native_name_encoding()]),
    {ok, Cwd} = file:get_cwd(),
    [io:format("make ~ts -> ~ts: ~p~n", [N, T, file:make_symlink(T, "t/" ++ N)])
     || {N, T} <- [{"otp_rel", "file.txt"}, {"otp_abs", Cwd ++ "/t/file.txt"}, {"otp_dir", Cwd ++ "/t/dir"}, {"otp_none", "no_such"}]],
    [io:format("mklink ~ts: ~ts", [A, os:cmd("cd t && mklink " ++ A)])
     || A <- ["mk_file file.txt", "/D mk_dir dir", "mk_none no_such", "/D mk_up ..\\elsewhere\\x", "/J mk_junc dir"]],
    U = "t/" ++ [16#65E5, 16#672C],
    io:format("unicode link ~p~n", [file:make_symlink(Cwd ++ "/t/" ++ [16#65E5], U)]),
    [begin
         P = "t/" ++ N,
         io:format("~n== ~ts~n read_link_all ~p~n type ~p~n", [N, file:read_link_all(P), case file:read_link_info(P) of {ok, I} -> element(3, I); E -> E end]),
         {C, Out} = run("fsutil.exe", ["reparsepoint", "query", filename:nativename(P)]),
         io:format(" fsutil exit ~p~n~ts~n", [C, unicode:characters_to_list(Out, latin1)])
     end || N <- ["otp_rel", "otp_abs", "otp_dir", "otp_none", "mk_file", "mk_dir", "mk_none", "mk_up", "mk_junc", "file.txt", "missing", [16#65E5, 16#672C]]],
    {Us, _} = timer:tc(fun() -> [run("fsutil.exe", ["reparsepoint", "query", "t\\mk_file"]) || _ <- lists:seq(1, 10)] end),
    io:format("fsutil ~p ms each~n", [Us div 10000]),
    Bad = <<"t/dir/bad", 255>>,
    io:format("write bad ~p list ~p~n", [file:write_file(Bad, "x"), file:list_dir_all("t/dir")]),
    io:format("link to bad ~p~n", [file:make_symlink(<<"bad", 255>>, "t/lbad")]),
    halt(0).
run(Exe, Args) ->
    Port = open_port({spawn_executable, os:find_executable(Exe)}, [{args, Args}, exit_status, hide, binary, stderr_to_stdout]),
    loop(Port, <<>>).
loop(P, A) -> receive {P, {data, D}} -> loop(P, <<A/binary, D/binary>>); {P, {exit_status, S}} -> {S, A} end.
