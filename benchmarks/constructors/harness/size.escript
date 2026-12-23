#!/usr/bin/env escript
%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%! +S 1

%% usage: size.escript TODAY_DIR THIN_DIR NONE_DIR
%% Compiles the first two sets in one scheduler, interleaved, three times; the third once.
main([Today, After, None]) ->
    Runs = [{compile_all(Today), compile_all(After)} || _ <- lists:seq(1, 3)],
    {{Sizes, _}, {AfterSizes, _}} = hd(Runs),
    {NoneSizes, _} = compile_all(None),
    report("thin, all modules", Sizes, AfterSizes),
    report("none, all modules", Sizes, NoneSizes),
    Actors = [M || {M, true, _, _} <- Sizes],
    report("thin, modules with spawn", pick(Actors, Sizes), pick(Actors, AfterSizes)),
    report("none, modules with spawn", pick(Actors, Sizes), pick(Actors, NoneSizes)),
    T = lists:min([X || {{_, X}, _} <- Runs]),
    A = lists:min([X || {_, {_, X}} <- Runs]),
    io:format("Core Erlang -> BEAM, one core, best of 3: ~.2f s -> ~.2f s (~.1f%)~n", [T, A, 100 * (A - T) / T]).

pick(Names, Sizes) -> [S || S <- Sizes, lists:member(element(1, S), Names)].

report(Label, Today, After) ->
    [
        begin
            Sum = fun(L) -> lists:sum([element(I, S) || S <- L]) end,
            {A, B} = {Sum(Today), Sum(After)},
            io:format("~s (~b), ~s: ~b -> ~b bytes (~b, ~.2f%)~n", [
                Label, length(Today), What, A, B, B - A, 100 * (B - A) / A
            ])
        end
     || {I, What} <- [{3, ".beam files"}, {4, "code chunk"}]
    ].

compile_all(Dir) ->
    Files = lists:sort(filelib:wildcard(filename:join(Dir, "*.core"))),
    {Micros, Sizes} = timer:tc(fun() -> [one(F) || F <- Files] end),
    {Sizes, Micros / 1.0e6}.

one(File) ->
    {ok, Module, Beam} = compile:file(filename:rootname(File), [from_core, binary, debug_info]),
    {ok, _, Chunks} = beam_lib:all_chunks(Beam),
    {ok, {_, [{exports, Exports}]}} = beam_lib:chunks(Beam, [exports]),
    {Module, lists:member({spawn, 0}, Exports), byte_size(Beam), byte_size(proplists:get_value("Code", Chunks))}.
