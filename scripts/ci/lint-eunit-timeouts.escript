#!/usr/bin/env escript
%% -*- erlang -*-
%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%% Lint (BT-6079, ADR 0159 decision 4): every raised EUnit timeout is reviewed.
%%
%% EUnit gives a test 5 seconds. A test that needs longer wraps itself in
%% `{timeout, N, Fun}`, and nothing reviewed those raises, so a hung or slow test
%% could sit behind a long one. This lint finds every `{timeout, N, Fun}` in
%% `runtime/apps/*/test/*.erl` and fails when a module has more of them than
%% `eunit-timeout-allowlist.txt` lists, or when the list claims more than the module
%% has (a stale entry), so the list cannot rot.
%%
%% Parses with epp_dodger/erl_syntax like lint-old-style-catch.escript, so comments,
%% strings and multi-line forms are handled exactly. A raise is a three-element tuple
%% whose first element is the atom `timeout` and whose second is an integer literal,
%% or a macro (`{timeout, 30, Fun}`, `{timeout, ?TEST_TIMEOUT_S, Fun}`).
%% A timer message `{timeout, TRef, Msg}` has a variable there, so it is not a raise.
%%
%% Allowlist (format of banned-patterns-allowlist.txt): one line per module,
%% `eunit-timeout<TAB><path><TAB><N> raise(s): <reason>`. N is exact: more raises than
%% listed is a new, unreviewed one; fewer is a stale entry. To raise a timeout, add the
%% `{timeout, N, ...}` and bump N (or add a line) with the reason it needs more than 5 s.
%% Lowering or removing a raise means lowering or deleting the entry.
%%
%% Usage: lint-eunit-timeouts.escript [Root [AllowlistFile]]
%%   Root defaults to ".", AllowlistFile to scripts/ci/eunit-timeout-allowlist.txt
%%   (both only differ in the lint's self-test, `just test-lint-eunit-timeouts`).

-mode(compile).

main(Args) ->
    {Root, AllowFile} =
        case Args of
            [] -> {".", "scripts/ci/eunit-timeout-allowlist.txt"};
            [R] -> {R, "scripts/ci/eunit-timeout-allowlist.txt"};
            [R, A | _] -> {R, A}
        end,
    Files = lists:sort(filelib:wildcard(filename:join(Root, "runtime/apps/*/test/*.erl"))),
    Counts = maps:from_list([{rel(Root, F), length(scan(F))} || F <- Files]),
    Allow = read_allowlist(AllowFile),
    Errors = errors(Counts, Allow, AllowFile),
    case Errors of
        [] ->
            io:format(
                "lint-eunit-timeouts: ok (~b test files, ~b raised timeouts, ~b allowlist entries)~n",
                [length(Files), lists:sum(maps:values(Counts)), maps:size(Allow)]
            );
        _ ->
            [io:format("~s~n", [E]) || E <- Errors],
            halt(1)
    end.

rel(Root, F) ->
    Prefix = filename:join(Root, ""),
    case string:prefix(F, Prefix) of
        nomatch -> F;
        Rest -> string:trim(Rest, leading, "/")
    end.

errors(Counts, Allow, AllowFile) ->
    Paths = lists:usort(maps:keys(Counts) ++ maps:keys(Allow)),
    lists:append([
        begin
            Actual = maps:get(P, Counts, 0),
            case maps:get(P, Allow, 0) of
                Actual ->
                    [];
                Listed when Actual > Listed ->
                    [
                        io_lib:format(
                            "~s: ~b raised {timeout, N, ...} but ~s lists ~b. A raised EUnit "
                            "timeout needs a reviewed reason: add or bump the entry "
                            "(eunit-timeout<TAB>path<TAB>N raise(s): reason), or use "
                            "beamtalk_test_wait / a shorter timeout in the code under test",
                            [P, Actual, AllowFile, Listed]
                        )
                    ];
                Listed ->
                    [
                        io_lib:format(
                            "~s: ~b raised {timeout, N, ...} left but ~s lists ~b (stale "
                            "entry): lower the count or delete the line",
                            [P, Actual, AllowFile, Listed]
                        )
                    ]
            end
        end
     || P <- Paths
    ]).

read_allowlist(File) ->
    {ok, Bin} = file:read_file(File),
    lists:foldl(
        fun(Line, Acc) ->
            case string:trim(Line, trailing, "\r") of
                "" -> Acc;
                "#" ++ _ -> Acc;
                L ->
                    case string:split(L, "\t", all) of
                        ["eunit-timeout", Path, Reason | _] ->
                            case re:run(Reason, "^([0-9]+) raises?: \\S", [{capture, [1], list}]) of
                                {match, [N]} ->
                                    case maps:is_key(Path, Acc) of
                                        true ->
                                            fail("~s: duplicate entry for ~s", [File, Path]);
                                        false ->
                                            maps:put(Path, list_to_integer(N), Acc)
                                    end;
                                nomatch ->
                                    fail(
                                        "~s: reason for ~s must start with \"<N> raise(s): \" "
                                        "and give a reason",
                                        [File, Path]
                                    )
                            end;
                        _ ->
                            fail("~s: malformed line (want eunit-timeout<TAB>path<TAB>reason): ~s", [File, L])
                    end
            end
        end,
        #{},
        string:split(binary_to_list(Bin), "\n", all)
    ).

fail(Fmt, Args) ->
    io:format(Fmt ++ "~n", Args),
    halt(1).

scan(File) ->
    case epp_dodger:parse_file(File) of
        {ok, Forms} ->
            lists:append([find(F) || F <- Forms]);
        {error, Reason} ->
            io:format("~s: cannot parse: ~p~n", [File, Reason]),
            halt(2)
    end.

find(Tree) ->
    Here =
        case is_raise(Tree) of
            true -> [erl_syntax:get_pos(Tree)];
            false -> []
        end,
    Here ++ lists:append([find(C) || G <- erl_syntax:subtrees(Tree), C <- G]).

is_raise(Tree) ->
    case erl_syntax:type(Tree) of
        tuple ->
            case erl_syntax:tuple_elements(Tree) of
                [First, Second, _Fun] ->
                    erl_syntax:type(First) =:= atom andalso
                        erl_syntax:atom_value(First) =:= timeout andalso
                        lists:member(erl_syntax:type(Second), [integer, macro]);
                _ ->
                    false
            end;
        _ ->
            false
    end.
