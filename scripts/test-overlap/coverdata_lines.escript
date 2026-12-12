#!/usr/bin/env escript
%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%
%% Suite-level footprint from a `.coverdata` file (BT-6068, method 2).
%%
%% Usage: coverdata_lines.escript <layer> <mod1,mod2,...> <out.jsonl> <file.coverdata>...
%%
%% Imports the given coverdata files (as written by the existing
%% STDLIB_COVER / E2E_COVER / BUNIT_COVER hooks or `rebar3 eunit --cover`) and
%% writes one JSON line to <out.jsonl> (`cover` prints its own notes on stdout),
%% in the format of overlap_driver, with the lines of the
%% named modules the suite executed, and which of them the suite's hook never
%% instrumented. A file `cover:import/1` rejects is
%% skipped with a warning, as `just coverage-all` does.

main([Layer, ModsCsv, Out | Files]) when Files =/= [] ->
    Mods = [list_to_atom(M) || M <- string:tokens(ModsCsv, ",")],
    {ok, _} = cover:start(),
    lists:foreach(
        fun(F) ->
            case catch cover:import(F) of
                ok -> ok;
                Other -> io:format(standard_error, "skipping ~s: ~p~n", [F, Other])
            end
        end,
        Files
    ),
    %% A hook that never cover-compiled a module has no data for it; say so
    %% rather than report zero lines.
    Imported = cover:imported_modules(),
    Lines = maps:from_list([{atom_to_binary(M), lines(M)} || M <- Mods]),
    Row = #{
        not_instrumented => [atom_to_binary(M) || M <- Mods, not lists:member(M, Imported)],
        layer => list_to_binary(Layer),
        kind => <<"suite">>,
        test => list_to_binary(Layer),
        result => <<"ok">>,
        lines => maps:filter(fun(_, L) -> L =/= [] end, Lines),
        funs => []
    },
    ok = file:write_file(Out, [json:encode(Row), $\n]);
main(_) ->
    io:format(standard_error, "usage: coverdata_lines.escript <layer> <mods> <out.jsonl> <coverdata>...~n", []),
    halt(2).

lines(M) ->
    case cover:analyse(M, calls, line) of
        {ok, Rows} -> lists:usort([L || {{_, L}, N} <- Rows, N > 0, L > 0]);
        _ -> []
    end.
