#!/usr/bin/env escript
%% -*- erlang -*-
%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%% Lint (BT-6848): runtime code never reads the whole dictionary of a process.
%% `process_info(Pid, dictionary)` copies all of it to the caller, and while an
%% actor runs a method that includes the actor's full state. Read one key:
%% `beamtalk_process_dictionary:read/2`, or `{dictionary, Key}` items in one
%% `process_info/2` call.
%%
%% Flags, in runtime/apps/*/src and include:
%%   - the atom `dictionary` as an argument of `process_info`, or as an element
%%     of any list (`process_info(Pid, [memory, dictionary])`, an item list in a
%%     macro, `erpc:call(N, erlang, process_info, [Pid, dictionary])`);
%%     `{dictionary, Key}` is not flagged;
%%   - `process_info/1`, which returns the dictionary with everything else.
%% Parses with epp_dodger/erl_syntax, so comments and strings are never flagged.
%%
%% Usage: lint-dictionary-reads.escript              check the repo
%%        lint-dictionary-reads.escript --self-test  check the fixture's marked lines

main([]) ->
    Files = filelib:wildcard("runtime/apps/*/{src,include}/**/*.{erl,hrl}"),
    case lists:append([scan(F) || F <- lists:sort(Files)]) of
        _ when Files =:= [] ->
            io:format("lint-dictionary-reads: no files found (run from the repo root)~n"),
            halt(2);
        [] ->
            io:format("lint-dictionary-reads: ok (~b files)~n", [length(Files)]);
        Hits ->
            [
                io:format(
                    "~s:~b: reads a whole process dictionary, which copies a busy actor's state; "
                    "use beamtalk_process_dictionary:read/2 or {dictionary, Key}~n",
                    [F, L]
                )
             || {F, L} <- Hits
            ],
            halt(1)
    end;
main(["--self-test"]) ->
    Fixture = "scripts/ci/fixtures/dictionary-reads/reads.erl",
    {ok, Bin} = file:read_file(Fixture),
    Lines = lists:enumerate(binary:split(Bin, <<"\n">>, [global])),
    Want = [N || {N, L} <- Lines, binary:match(L, <<"%% HIT">>) =/= nomatch],
    case lists:usort([L || {_, L} <- scan(Fixture)]) of
        Want when Want =/= [] ->
            io:format("lint-dictionary-reads: self-test ok (~b hits)~n", [length(Want)]);
        Got ->
            io:format("lint-dictionary-reads: self-test FAILED: want lines ~w, got ~w~n", [Want, Got]),
            halt(1)
    end.

scan(File) ->
    case epp_dodger:parse_file(File) of
        {ok, Forms} ->
            lists:append([find(F, File) || F <- Forms]);
        {error, Reason} ->
            io:format("~s: cannot parse: ~p~n", [File, Reason]),
            halt(2)
    end.

find(Tree, File) ->
    Suspects =
        case erl_syntax:type(Tree) of
            application ->
                Args = erl_syntax:application_arguments(Tree),
                case is_process_info(erl_syntax:application_operator(Tree)) of
                    true when length(Args) =:= 1 -> [Tree];
                    true -> [A || A <- Args, is_dictionary(A)];
                    false -> []
                end;
            list ->
                [E || E <- erl_syntax:list_prefix(Tree), is_dictionary(E)];
            _ ->
                []
        end,
    [{File, line(S)} || S <- Suspects] ++
        lists:append([find(C, File) || G <- erl_syntax:subtrees(Tree), C <- G]).

is_dictionary(Tree) ->
    erl_syntax:type(Tree) =:= atom andalso erl_syntax:atom_value(Tree) =:= dictionary.

is_process_info(Op) ->
    case erl_syntax:type(Op) of
        atom -> erl_syntax:atom_value(Op) =:= process_info;
        module_qualifier ->
            erl_syntax:is_atom(erl_syntax:module_qualifier_argument(Op), erlang) andalso
                is_process_info(erl_syntax:module_qualifier_body(Op));
        _ -> false
    end.

line(Tree) ->
    erl_anno:line(erl_syntax:get_pos(Tree)).
