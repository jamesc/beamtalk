#!/usr/bin/env escript
%% -*- erlang -*-
%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%% Lint (BT-6052): Erlang test hygiene, over the parsed forms (epp_dodger/erl_syntax),
%% so multi-line shapes, comments and strings are handled exactly.
%%
%% 1. No hand-written "start the named server if it is not running" block:
%%
%%        case whereis(beamtalk_xref) of
%%            undefined -> {ok, _} = beamtalk_xref:start_link();
%%            _ -> ok
%%        end
%%
%%    It leaves the question of who stops the server unanswered (a leaked bare server
%%    fails the next module's `ensure_all_started`). Use
%%    `beamtalk_test_boot:ensure_server/1,2,3` (returns `{started, Pid}` or
%%    `{running, Pid}`) and `beamtalk_test_boot:stop_server/1` (stops only what the
%%    test started). Flagged: a `case whereis(Name) of` (Name a literal atom) with an
%%    `undefined` clause that calls `Name:start_link(...)`. A `whereis` case that does
%%    something else is not flagged. No allowlist: the count is zero.
%%
%% 2. No new test reaches into runtime internals: `sys:replace_state/2,3`, and
%%    `ets:insert/2` / `ets:delete/1,2` on a table the runtime owns. "Runtime-owned" is
%%    decided from `runtime-owned-ets-tables.txt` (next to this file): the first
%%    argument must be a literal atom, or a macro defined as a literal atom in the same
%%    file, that is in the list. A table the test creates itself (a `bt_*_test_*` name,
%%    a variable bound from `ets:new/2`) is not flagged; a variable first argument cannot
%%    be decided statically and is not flagged either. `sys:get_state` is not banned (it
%%    is also a sync barrier); sorting those sites is BT-6066.
%%    Existing sites are counted per file in `test-hygiene-allowlist.txt`. The allowlist
%%    only shrinks: more sites than the count fails (a new one), fewer fails too (lower
%%    or delete the entry).
%%
%% 3. Drift check: every atom (or macro-resolved atom) table named in a runtime `src/`
%%    `ets:` call must appear in `runtime-owned-ets-tables.txt`, so the list cannot
%%    silently go stale. (Tables whose name only reaches `ets:new/2` through a variable
%%    are not seen; add them by hand.)
%%
%% 4. A test sleeps only to prove that something does NOT happen (BT-6081, ADR 0159
%%    decision 4). A `timer:sleep/1` call, or a `receive after N -> ok end` that is only a
%%    wait (no message clause), needs a `%% sleep: <why>` note on the same line
%%    or in the comment block directly above it. Anything else that waits for a
%%    condition uses `beamtalk_test_wait` (`until`, `value`, `sync`, `dead`, `class`);
%%    a test of a timeout path passes a short timeout into the code under test.
%%    A `receive` with a message clause is flagged only when its `after N` clause
%%    answers just `ok` (a wait to show no such message arrives); one whose `after`
%%    raises or returns something else is a bounded wait for a message, not a sleep.
%%    Existing un-noted sites are counted per file as kind `sleep` in
%%    `test-hygiene-allowlist.txt`; that list only shrinks, like the others.

-mode(compile).

-define(TABLES_FILE, "scripts/ci/runtime-owned-ets-tables.txt").
-define(ALLOWLIST_FILE, "scripts/ci/test-hygiene-allowlist.txt").

main(_) ->
    TestFiles = lists:append([
        filelib:wildcard("runtime/apps/*/test/**/*.{erl,hrl}"),
        filelib:wildcard("runtime/apps/beamtalk_test_support/src/*.erl")
    ]),
    SrcFiles = [
        F
     || F <- filelib:wildcard("runtime/apps/*/src/**/*.{erl,hrl}"),
        not lists:prefix("runtime/apps/beamtalk_test_support/", F)
    ],
    {Owned, Known} = read_tables(),
    Allow = read_allowlist(),
    Hits = lists:append([scan(F, Owned) ++ sleeps(F) || F <- lists:sort(TestFiles)]),
    Errors =
        server_errors(Hits) ++
            allowlist_errors(Hits, Allow) ++
            drift_errors(SrcFiles, Known),
    case Errors of
        [] ->
            io:format(
                "lint-test-hygiene: ok (~b test files, ~b allowlisted sites)~n",
                [length(TestFiles), lists:sum([N || {_, N} <- maps:to_list(Allow)])]
            );
        _ ->
            [io:format("~s~n", [E]) || E <- Errors],
            halt(1)
    end.

server_errors(Hits) ->
    [
        io_lib:format(
            "~s:~b: hand-written start-if-not-running block for ~s "
            "(use beamtalk_test_boot:ensure_server/1,2,3)",
            [F, L, D]
        )
     || {server, F, L, D} <- Hits
    ].

allowlist_errors(Hits, Allow) ->
    Counts = lists:foldl(
        fun({Kind, F, _L, _D}, Acc) when Kind =/= server ->
                maps:update_with({Kind, F}, fun(N) -> N + 1 end, 1, Acc);
           (_, Acc) ->
                Acc
        end,
        #{},
        Hits
    ),
    Keys = lists:usort(maps:keys(Counts) ++ maps:keys(Allow)),
    lists:append([
        begin
            Actual = maps:get(K, Counts, 0),
            Allowed = maps:get(K, Allow, 0),
            {Kind, F} = K,
            if
                Actual > Allowed ->
                    [
                        io_lib:format(
                            "~s: ~b ~s site(s), allowlist has ~b: ~s. ~s",
                            [F, Actual, Kind, Allowed, describe(Kind), advice(Kind)]
                        )
                        | [
                            io_lib:format("  ~s:~b: ~s", [F2, L, D])
                         || {K2, F2, L, D} <- Hits, K2 =:= Kind, F2 =:= F
                        ]
                    ];
                Actual < Allowed ->
                    [
                        io_lib:format(
                            "~s: ~b ~s site(s) left but ~s lists ~b: the allowlist only "
                            "shrinks, lower or delete the entry",
                            [F, Actual, Kind, ?ALLOWLIST_FILE, Allowed]
                        )
                    ];
                true ->
                    []
            end
        end
     || K <- Keys
    ]).

advice(sleep) ->
    "Wait with beamtalk_test_wait (until/value/sync/dead/class), pass a short timeout "
    "into the code under test, or, if the sleep proves something does not happen, "
    "say why in a `%% sleep: <why>` note on the line or the comment block above it";
advice(_) ->
    "Reach the runtime through its public API (or a test_support helper) instead, "
    "or sort it under BT-6066".

describe(sleep) -> "timer:sleep or bare `receive after` without a `%% sleep:` note";
describe(replace_state) -> "sys:replace_state";
describe(ets_write) -> "ets:insert/delete on a runtime-owned table".

drift_errors(SrcFiles, Known) ->
    Found = lists:usort(lists:append([tables_in(F) || F <- SrcFiles])),
    [
        io_lib:format(
            "~s: runtime table ~s is not listed (add it, or `-~s` if it is not "
            "runtime-owned)",
            [?TABLES_FILE, T, T]
        )
     || T <- Found, not lists:member(T, Known)
    ].

read_tables() ->
    Lines = [string:trim(L) || L <- read_lines(?TABLES_FILE)],
    Names = [L || L <- Lines, L =/= "", hd(L) =/= $#],
    Owned = [list_to_atom(N) || N <- Names, hd(N) =/= $-],
    Known = [
        case N of
            [$- | R] -> R;
            _ -> N
        end
     || N <- Names
    ],
    {Owned, Known}.

%% Lines: `<kind>\t<path>\t<count>\t<reason>`; kind is replace-state, ets-write or sleep.
read_allowlist() ->
    lists:foldl(
        fun(L, Acc) ->
            case string:trim(L) of
                "" ->
                    Acc;
                [$# | _] ->
                    Acc;
                T ->
                    case string:split(T, "\t", all) of
                        [Kind, Path, Count, _Reason] ->
                            maps:put({kind(Kind), Path}, list_to_integer(Count), Acc);
                        _ ->
                            io:format("~s: malformed line: ~s~n", [?ALLOWLIST_FILE, T]),
                            halt(2)
                    end
            end
        end,
        #{},
        read_lines(?ALLOWLIST_FILE)
    ).

kind("replace-state") -> replace_state;
kind("ets-write") -> ets_write;
kind("sleep") -> sleep.

read_lines(File) ->
    {ok, Bin} = file:read_file(File),
    string:split(unicode:characters_to_list(Bin), "\n", all).

scan(File, Owned) ->
    Forms = parse(File),
    Defs = defs(Forms),
    lists:append([find(F, File, Defs, Owned) || F <- Forms]).

parse(File) ->
    case epp_dodger:parse_file(File) of
        {ok, Forms} ->
            Forms;
        {error, Reason} ->
            io:format("~s: cannot parse: ~p~n", [File, Reason]),
            halt(2)
    end.

find(Tree, File, Defs, Owned) ->
    Line = erl_syntax:get_pos(Tree),
    Here =
        case erl_syntax:type(Tree) of
            case_expr ->
                case whereis_atom(erl_syntax:case_expr_argument(Tree)) of
                    {ok, Name} ->
                        Clauses = erl_syntax:case_expr_clauses(Tree),
                        case lists:any(fun(C) -> starts(Name, C) end, Clauses) of
                            true -> [{server, File, Line, atom_to_list(Name)}];
                            false -> []
                        end;
                    error ->
                        []
                end;
            application ->
                case remote_call(Tree) of
                    {sys, replace_state, _} ->
                        [{replace_state, File, Line, "sys:replace_state"}];
                    {ets, Fun, [T | _]} when Fun =:= insert; Fun =:= delete ->
                        case table_atom(T, Defs) of
                            {ok, Tab} ->
                                case lists:member(Tab, Owned) of
                                    true ->
                                        [{ets_write, File, Line,
                                          io_lib:format("ets:~s on ~s", [Fun, Tab])}];
                                    false ->
                                        []
                                end;
                            error ->
                                []
                        end;
                    _ ->
                        []
                end;
            _ ->
                []
        end,
    Here ++ lists:append([find(C, File, Defs, Owned) || G <- erl_syntax:subtrees(Tree), C <- G]).

%% `Mod:Fun(Args)` with literal atom Mod and Fun.
remote_call(App) ->
    Op = erl_syntax:application_operator(App),
    case erl_syntax:type(Op) of
        module_qualifier ->
            M = erl_syntax:module_qualifier_argument(Op),
            F = erl_syntax:module_qualifier_body(Op),
            case erl_syntax:type(M) =:= atom andalso erl_syntax:type(F) =:= atom of
                true ->
                    {erl_syntax:atom_value(M), erl_syntax:atom_value(F),
                     erl_syntax:application_arguments(App)};
                false ->
                    other
            end;
        _ ->
            other
    end.

%% `-define(NAME, atom)` in this file: [{"NAME", atom}].
defs(Forms) ->
    [
        {atom_to_list(M), erl_syntax:atom_value(Body)}
     || T <- Forms,
        erl_syntax:type(T) =:= attribute,
        is_atom_named(erl_syntax:attribute_name(T), define),
        [Mac, Body | _] <- [erl_syntax:attribute_arguments(T)],
        M <- [macro_name(Mac)],
        M =/= undefined,
        erl_syntax:type(Body) =:= atom
    ].

macro_name(T) ->
    case erl_syntax:type(T) of
        atom -> erl_syntax:atom_value(T);
        variable -> list_to_atom(erl_syntax:variable_literal(T));
        _ -> undefined
    end.

%% A table argument that is a literal atom or a macro defined as one in this file.
table_atom(A, Defs) ->
    case erl_syntax:type(A) of
        atom ->
            {ok, erl_syntax:atom_value(A)};
        macro ->
            case macro_name(erl_syntax:macro_name(A)) of
                undefined ->
                    error;
                M ->
                    case lists:keyfind(atom_to_list(M), 1, Defs) of
                        {_, V} -> {ok, V};
                        false -> error
                    end
            end;
        _ ->
            error
    end.

%% Table names (atoms, or macros resolved in the same file) named by `ets:` calls.
tables_in(File) ->
    Forms = parse(File),
    Defs = defs(Forms),
    lists:append([tables(F, Defs) || F <- Forms]).

tables(Tree, Defs) ->
    Here =
        case erl_syntax:type(Tree) of
            application ->
                case remote_call(Tree) of
                    {ets, _, [T | _]} ->
                        case table_atom(T, Defs) of
                            {ok, Tab} -> [atom_to_list(Tab)];
                            error -> []
                        end;
                    _ ->
                        []
                end;
            _ ->
                []
        end,
    Here ++ lists:append([tables(C, Defs) || G <- erl_syntax:subtrees(Tree), C <- G]).

%% `whereis(Name)` with a literal atom (also `erlang:whereis/1`).
whereis_atom(Arg) ->
    case erl_syntax:type(Arg) of
        application ->
            Op = erl_syntax:application_operator(Arg),
            case {is_call_of(Op, whereis), erl_syntax:application_arguments(Arg)} of
                {true, [A]} ->
                    case erl_syntax:type(A) of
                        atom -> {ok, erl_syntax:atom_value(A)};
                        _ -> error
                    end;
                _ ->
                    error
            end;
        _ ->
            error
    end.

is_call_of(Op, Fun) ->
    case erl_syntax:type(Op) of
        atom ->
            erl_syntax:atom_value(Op) =:= Fun;
        module_qualifier ->
            is_atom_named(erl_syntax:module_qualifier_argument(Op), erlang) andalso
                is_atom_named(erl_syntax:module_qualifier_body(Op), Fun);
        _ ->
            false
    end.

is_atom_named(T, Name) ->
    erl_syntax:type(T) =:= atom andalso erl_syntax:atom_value(T) =:= Name.

%% A clause that is the `undefined` branch and calls `Name:start_link(...)`.
starts(Name, Clause) ->
    case erl_syntax:clause_patterns(Clause) of
        [P] ->
            is_atom_named(P, undefined) andalso
                lists:any(fun(B) -> calls_start_link(Name, B) end, erl_syntax:clause_body(Clause));
        _ ->
            false
    end.

calls_start_link(Name, Tree) ->
    Here =
        erl_syntax:type(Tree) =:= application andalso
            begin
                Op = erl_syntax:application_operator(Tree),
                erl_syntax:type(Op) =:= module_qualifier andalso
                    is_atom_named(erl_syntax:module_qualifier_argument(Op), Name) andalso
                    is_atom_named(erl_syntax:module_qualifier_body(Op), start_link)
            end,
    Here orelse
        lists:any(
            fun(C) -> calls_start_link(Name, C) end,
            [C || G <- erl_syntax:subtrees(Tree), C <- G]
        ).

%% Sites that sleep without a `%% sleep: <why>` note: {sleep, File, Line, Text}.
sleeps(File) ->
    Notes = sleep_comment_lines(File),
    Forms = parse(File),
    [
        {sleep, File, L, What}
     || {L, What} <- lists:append([sleep_sites(F) || F <- Forms]),
        not noted(L, Notes)
    ].

sleep_sites(Tree) ->
    Here =
        case erl_syntax:type(Tree) of
            application ->
                case remote_call(Tree) of
                    {timer, sleep, [_]} -> [{erl_syntax:get_pos(Tree), "timer:sleep"}];
                    _ -> []
                end;
            receive_expr ->
                case receive_sleep(Tree) of
                    true -> [{erl_syntax:get_pos(Tree), "receive after"}];
                    false -> []
                end;
            _ ->
                []
        end,
    Here ++ lists:append([sleep_sites(C) || G <- erl_syntax:subtrees(Tree), C <- G]).

%% Comment lines of the file: #{Line => IsSleepNote}.
sleep_comment_lines(File) ->
    maps:from_list([
        {L, is_sleep_note(Text)}
     || {L0, _Col, _Ind, Lines} <- erl_comment_scan:file(File),
        {L, Text} <- lists:zip(lists:seq(L0, L0 + length(Lines) - 1), Lines)
    ]).

is_sleep_note(Text) ->
    case string:trim(string:trim(Text, leading, "%")) of
        "sleep:" ++ _ -> true;
        _ -> false
    end.

%% The note is on the site's own line, or in the unbroken comment block above it.
noted(Line, Notes) ->
    maps:get(Line, Notes, false) orelse above(Line - 1, Notes).

above(Line, Notes) ->
    case maps:find(Line, Notes) of
        {ok, true} -> true;
        {ok, false} -> above(Line - 1, Notes);
        error -> false
    end.

%% A `receive` whose `after N -> ok` clause (N not 0) is the whole point of the wait:
%% either it has no message clause (a plain sleep), or it has one and the timeout
%% answers `ok` (a wait to show that no such message arrives). A timeout that raises
%% or returns something else is a bounded wait for a message, not a sleep.
receive_sleep(Tree) ->
    case erl_syntax:receive_expr_timeout(Tree) of
        none ->
            false;
        T ->
            not is_zero(T) andalso
                lists:all(fun is_ok_atom/1, erl_syntax:receive_expr_action(Tree)) andalso
                erl_syntax:receive_expr_action(Tree) =/= []
    end.

is_zero(T) -> erl_syntax:type(T) =:= integer andalso erl_syntax:integer_value(T) =:= 0.

is_ok_atom(T) -> is_atom_named(T, ok).
