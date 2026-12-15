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
%%    This is the only sleep rule (BT-6340): `lint-banned-patterns.sh` had a second,
%%    narrower one (`timer:sleep` only, a `%% sleep:` note up to three lines above,
%%    `runtime/apps/*/test/*.erl` only) that disagreed with it; its file set is a subset of
%%    this one's (`test/**/*.{erl,hrl}` plus `beamtalk_test_support/src`), so it was removed.

%% 5. Every site in a test that reaches into runtime internals is the named sync helper
%%    or says why (BT-6140; the classification itself is BT-6066). Sites, in
%%    `runtime/apps/*/test` and `beamtalk_test_support/src`: `sys:get_state/1,2`,
%%    `sys:replace_state/2,3`, `ets:insert/2`, `ets:lookup/2` and `ets:delete/1,2` on a
%%    runtime-owned table (decided as in rule 2), a process-dictionary call
%%    (`put/get/erase`, `erlang:` qualified or not) whose key is a literal atom, or a
%%    macro defined as one, that runtime `src/` also uses as a process-dictionary key (a
%%    tuple key counts by its first atom), `get_keys`, and `process_info(Pid, dictionary)`.
%%    A key held in a variable cannot be decided statically and is not seen. A site passes
%%    when
%%      * it is inside `beamtalk_test_wait:sync/1`, the sync helper itself, or
%%      * a comment carries `White-box: <reason>` (`White-box on purpose: <reason>` too;
%%        any case, anywhere in the comment line, the reason non-empty) on the site's
%%        line, in the unbroken comment block directly above it, or anywhere in the
%%        enclosing function (its leading block included). A bare "white-box" in prose,
%%        or `White-box:` with nothing after it, does not count.
%%    Otherwise it fails with file and line and the accepted forms: use
%%    `beamtalk_test_wait:sync/1` for a barrier (never a bare `_ = sys:get_state(Pid)`),
%%    the public API or a test_support helper, or mark it. No allowlist: the count is zero.
%%    A site that rule 2 also counts must satisfy both. `escript lint-test-hygiene.escript
%%    --self-test` runs only the self-test of this rule, which also runs ahead of every
%%    lint.


-mode(compile).

-define(TABLES_FILE, "scripts/ci/runtime-owned-ets-tables.txt").
-define(ALLOWLIST_FILE, "scripts/ci/test-hygiene-allowlist.txt").
-define(SYNC_MODULE_FILE, "runtime/apps/beamtalk_test_support/src/beamtalk_test_wait.erl").
-define(SYNC_FUN, sync).
-define(MARKER_MIN_REASON, 3).

%% Every file is parsed once into a "unit": its forms, each with the one flat list of
%% sites found by the one tree walk (`nodes_of/1`), and its `-define(NAME, atom)` macros.
%% A test file's unit also carries its comment lines. Every rule below is a filter over a
%% unit's sites; none of them walks a tree itself.

main(["--self-test"]) ->
    self_test();
main(_) ->
    self_test(),
    TestFiles = lists:sort(
        lists:append([
            filelib:wildcard("runtime/apps/*/test/**/*.{erl,hrl}"),
            filelib:wildcard("runtime/apps/beamtalk_test_support/src/*.erl")
        ])
    ),
    SrcFiles = [
        F
     || F <- filelib:wildcard("runtime/apps/*/src/**/*.{erl,hrl}"),
        not lists:prefix("runtime/apps/beamtalk_test_support/", F)
    ],
    IncludeFiles = filelib:wildcard("runtime/apps/*/include/*.hrl"),
    {Owned, Known} = read_tables(),
    Allow = read_allowlist(),
    TestUnits = [test_unit(F) || F <- TestFiles],
    SrcUnits = [unit(F) || F <- SrcFiles],
    IncludeUnits = [unit(F) || F <- IncludeFiles],
    Macros = global_macros(SrcUnits ++ TestUnits ++ IncludeUnits),
    PdKeys = runtime_pd_keys(SrcUnits ++ IncludeUnits, Macros),
    Hits = lists:append([
        server_hits(U) ++ counted_hits(U, Owned) ++ sleep_hits(U)
     || U <- TestUnits
    ]),
    Internals = lists:append([internal_sites(U, Owned, PdKeys, Macros) || U <- TestUnits]),
    Errors =
        server_errors(Hits) ++
            internal_errors(Internals) ++
            allowlist_errors(Hits, Allow) ++
            drift_errors(SrcUnits, Known),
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

%% ---- Parsing and the one tree walk ----

parse(File) ->
    case epp_dodger:parse_file(File) of
        {ok, Forms} ->
            Forms;
        {error, Reason} ->
            io:format("~s: cannot parse: ~p~n", [File, Reason]),
            halt(2)
    end.

unit(File) ->
    Forms = parse(File),
    #{file => File, defs => defs(Forms), forms => [form_unit(F) || F <- Forms]}.

test_unit(File) ->
    (unit(File))#{comments => comments(File)}.

form_unit(Form) ->
    Nodes = nodes_of(Form),
    #{
        form => Form,
        first => erl_syntax:get_pos(Form),
        last => lists:max([erl_syntax:get_pos(N) || N <- Nodes]),
        sites => lists:append([site(N) || N <- Nodes])
    }.

%% Every node of the tree, parents before children.
nodes_of(Tree) ->
    [Tree | lists:append([nodes_of(C) || G <- erl_syntax:subtrees(Tree), C <- G])].

%% What a node is, as far as any rule cares: [{Line, Site}] with Site one of
%%   {call, {Mod, Fun}, Args}    `Mod:Fun(Args)` with literal atoms, or `{erlang, Fun}` for a
%%                               local call of a process-dictionary / process_info BIF
%%   {whereis_case, Name, Clauses}  `case whereis(Name) of Clauses end`, Name a literal atom
%%   receive_wait                a `receive` that is only a wait (see `receive_sleep/1`)
site(N) ->
    Line = erl_syntax:get_pos(N),
    case erl_syntax:type(N) of
        application ->
            case call_name(N) of
                none -> [];
                Name -> [{Line, {call, Name, erl_syntax:application_arguments(N)}}]
            end;
        case_expr ->
            case whereis_atom(erl_syntax:case_expr_argument(N)) of
                {ok, Name} -> [{Line, {whereis_case, Name, erl_syntax:case_expr_clauses(N)}}];
                error -> []
            end;
        receive_expr ->
            case receive_sleep(N) of
                true -> [{Line, receive_wait}];
                false -> []
            end;
        _ ->
            []
    end.

unit_sites(#{forms := Forms}) ->
    lists:append([S || #{sites := S} <- Forms]).

%% {Mod, Fun} for `Mod:Fun(...)`; `{erlang, Fun}` for a local call of an auto-imported
%% process-dictionary / process_info BIF; `none` otherwise.
call_name(App) ->
    Op = erl_syntax:application_operator(App),
    case erl_syntax:type(Op) of
        atom ->
            F = erl_syntax:atom_value(Op),
            case lists:member(F, [put, get, erase, get_keys, process_info]) of
                true -> {erlang, F};
                false -> none
            end;
        module_qualifier ->
            M = erl_syntax:module_qualifier_argument(Op),
            F = erl_syntax:module_qualifier_body(Op),
            case erl_syntax:type(M) =:= atom andalso erl_syntax:type(F) =:= atom of
                true -> {erl_syntax:atom_value(M), erl_syntax:atom_value(F)};
                false -> none
            end;
        _ ->
            none
    end.

%% `-define(NAME, atom)` in the file: [{Name, atom}].
defs(Forms) ->
    [
        {M, erl_syntax:atom_value(Body)}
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

%% The macros of one file (the first definition wins) or of all scanned files (the last wins).
local_macros(#{defs := Defs}) -> maps:from_list(lists:reverse(Defs)).

global_macros(Units) ->
    lists:foldl(
        fun(#{defs := Defs}, Acc) -> lists:foldl(fun({N, V}, A) -> maps:put(N, V, A) end, Acc, Defs) end,
        #{},
        Units
    ).

%% A key that is a literal atom, a macro defined as one, or a tuple led by one.
key_atom(A, Macros) ->
    case erl_syntax:type(A) of
        atom ->
            {ok, erl_syntax:atom_value(A)};
        macro ->
            case macro_name(erl_syntax:macro_name(A)) of
                undefined -> error;
                M -> case maps:find(M, Macros) of {ok, V} -> {ok, V}; error -> error end
            end;
        tuple ->
            case erl_syntax:tuple_elements(A) of
                [H | _] -> key_atom(H, Macros);
                [] -> error
            end;
        _ ->
            error
    end.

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

%% ---- Comments: one map per file, read by the sleep-note and White-box rules ----

%% #{Line => CommentText} for every comment line of the file.
comments(File) ->
    maps:from_list([
        {L, Text}
     || {L0, _Col, _Ind, Lines} <- erl_comment_scan:file(File),
        {L, Text} <- lists:zip(lists:seq(L0, L0 + length(Lines) - 1), Lines)
    ]).

%% The note is on the site's own line, or in the unbroken comment block directly above it.
%% A comment line that is not the note keeps the walk up going; any other line stops it.
covered(Pred, Line, Comments) ->
    comment_is(Pred, Line, Comments) orelse above(Pred, Line - 1, Comments).

above(Pred, Line, Comments) ->
    case maps:find(Line, Comments) of
        {ok, Text} -> Pred(Text) orelse above(Pred, Line - 1, Comments);
        error -> false
    end.

comment_is(Pred, Line, Comments) ->
    case maps:find(Line, Comments) of
        {ok, Text} -> Pred(Text);
        error -> false
    end.

%% A note anywhere between the function's first and last line (its leading comment block
%% is checked separately, through `covered(Pred, first, ...)`).
note_within(Pred, First, Last, Comments) ->
    lists:any(fun({L, T}) -> L >= First andalso L =< Last andalso Pred(T) end, maps:to_list(Comments)).

%% ---- Rule 1: hand-written start-if-not-running block ----

server_hits(#{file := File} = U) ->
    [
        {server, File, L, atom_to_list(Name)}
     || {L, {whereis_case, Name, Clauses}} <- unit_sites(U),
        lists:any(fun(C) -> starts(Name, C) end, Clauses)
    ].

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
    lists:any(fun(N) -> is_start_link(Name, N) end, nodes_of(Tree)).

is_start_link(Name, Node) ->
    erl_syntax:type(Node) =:= application andalso
        begin
            Op = erl_syntax:application_operator(Node),
            erl_syntax:type(Op) =:= module_qualifier andalso
                is_atom_named(erl_syntax:module_qualifier_argument(Op), Name) andalso
                is_atom_named(erl_syntax:module_qualifier_body(Op), start_link)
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

%% ---- Rule 2: counted sites (sys:replace_state, ets:insert/delete on a runtime-owned table) ----

counted_hits(#{file := File} = U, Owned) ->
    Macros = local_macros(U),
    lists:append([
        case Site of
            {call, {sys, replace_state}, _} ->
                [{replace_state, File, L, "sys:replace_state"}];
            {call, {ets, Fun}, [T | _]} when Fun =:= insert; Fun =:= delete ->
                case key_atom(T, Macros) of
                    {ok, Tab} ->
                        case lists:member(Tab, Owned) of
                            true -> [{ets_write, File, L, io_lib:format("ets:~s on ~s", [Fun, Tab])}];
                            false -> []
                        end;
                    error ->
                        []
                end;
            _ ->
                []
        end
     || {L, Site} <- unit_sites(U)
    ]).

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

%% ---- Rule 3: drift check ----

%% Table names (atoms, or macros resolved in the same file) named by `ets:` calls.
drift_errors(SrcUnits, Known) ->
    Found = lists:usort(lists:append([tables_in(U) || U <- SrcUnits])),
    [
        io_lib:format(
            "~s: runtime table ~s is not listed (add it, or `-~s` if it is not "
            "runtime-owned)",
            [?TABLES_FILE, T, T]
        )
     || T <- Found, not lists:member(T, Known)
    ].

tables_in(U) ->
    Macros = local_macros(U),
    [
        atom_to_list(Tab)
     || {_, {call, {ets, _}, [T | _]}} <- unit_sites(U),
        {ok, Tab} <- [key_atom(T, Macros)]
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

%% ---- Rule 4: sleeps need a `%% sleep: <why>` note ----

%% Sites that sleep without a note: [{sleep, File, Line, What}].
sleep_hits(#{file := File, comments := Comments} = U) ->
    [
        {sleep, File, L, What}
     || {L, Site} <- unit_sites(U),
        What <- sleep_what(Site),
        not covered(fun is_sleep_note/1, L, Comments)
    ].

sleep_what({call, {timer, sleep}, [_]}) -> ["timer:sleep"];
sleep_what(receive_wait) -> ["receive after"];
sleep_what(_) -> [].

is_sleep_note(Text) ->
    case string:trim(string:trim(Text, leading, "%")) of
        "sleep:" ++ _ -> true;
        _ -> false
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

%% ---- Rule 5: reaching into runtime internals needs the sync helper or a reason ----

internal_errors(Sites) ->
    [
        io_lib:format(
            "~s:~b: ~s reaches into runtime internals with no recorded reason. Accepted "
            "forms: (1) a sync barrier is beamtalk_test_wait:sync/1, not sys:get_state; "
            "(2) use the public API or a beamtalk_test_support helper; (3) if the test is "
            "about the internal representation, add `%% White-box: <reason>` saying what it pins, on the "
            "line, in the comment block directly above it, or anywhere in the enclosing function",
            [F, L, D]
        )
     || {F, L, D} <- Sites
    ].

%% Atoms the runtime itself uses as process-dictionary keys.
runtime_pd_keys(Units, Macros) ->
    lists:usort([
        Key
     || U <- Units,
        {_, {call, {erlang, Fun}, [K | _]}} <- unit_sites(U),
        Fun =:= put orelse Fun =:= get orelse Fun =:= erase,
        {ok, Key} <- [key_atom(K, Macros)]
    ]).

%% [{File, Line, Description}] for every unmarked site.
internal_sites(#{file := File, comments := Comments, forms := Forms}, Owned, PdKeys, Macros) ->
    IsMarker = fun is_marker/1,
    lists:append([
        [
            {File, L, D}
         || {L, Site} <- Sites,
            D <- internal_desc(Site, Owned, PdKeys, Macros),
            not exempt(File, Form),
            not covered(IsMarker, L, Comments),
            not covered(IsMarker, First, Comments),
            not note_within(IsMarker, First, Last, Comments)
        ]
     || #{form := Form, first := First, last := Last, sites := Sites} <- Forms
    ]).

%% The sync helper's own implementation.
exempt(File, Form) ->
    File =:= ?SYNC_MODULE_FILE andalso
        erl_syntax:type(Form) =:= function andalso
        is_atom_named(erl_syntax:function_name(Form), ?SYNC_FUN).

internal_desc({call, Name, Args}, Owned, PdKeys, Macros) ->
    case Name of
        {sys, Fun} when Fun =:= get_state; Fun =:= replace_state ->
            [io_lib:format("sys:~s", [Fun])];
        {ets, Fun} when Fun =:= insert; Fun =:= lookup; Fun =:= delete ->
            case Args of
                [T | _] ->
                    case key_atom(T, Macros) of
                        {ok, Tab} ->
                            case lists:member(Tab, Owned) of
                                true -> [io_lib:format("ets:~s on ~s", [Fun, Tab])];
                                false -> []
                            end;
                        error ->
                            []
                    end;
                _ ->
                    []
            end;
        {erlang, process_info} ->
            case Args of
                [_, D] ->
                    case is_atom_named(D, dictionary) of
                        true -> ["process_info(Pid, dictionary)"];
                        false -> []
                    end;
                _ ->
                    []
            end;
        {erlang, get_keys} ->
            ["process-dictionary get_keys"];
        {erlang, Fun} when Fun =:= put; Fun =:= get; Fun =:= erase ->
            case Args of
                [K | _] ->
                    case key_atom(K, Macros) of
                        {ok, Key} ->
                            case lists:member(Key, PdKeys) of
                                true -> [io_lib:format("process-dictionary ~s of ~p", [Fun, Key])];
                                false -> []
                            end;
                        error ->
                            []
                    end;
                _ ->
                    []
            end;
        _ ->
            []
    end;
internal_desc(_, _, _, _) ->
    [].

is_marker(Text) ->
    case string:find(string:lowercase(Text), "white-box") of
        nomatch ->
            false;
        Found ->
            Rest = strip_on_purpose(string:slice(Found, length("white-box"))),
            case Rest of
                ":" ++ Reason -> length(string:trim(Reason)) >= ?MARKER_MIN_REASON;
                _ -> false
            end
    end.

strip_on_purpose(" on purpose" ++ R) -> R;
strip_on_purpose(R) -> R.

%% ---- Self-test (rule 5, BT-6140; rule 4, BT-6340) ----
%% Each fixture is a module; a line tagged `%% <-- site` must be reported, every other
%% line must not. Owned table `fx_table`, runtime process-dictionary key `'$fx_key'`.

self_test() ->
    Dir = string:trim(os:cmd("mktemp -d")),
    try
        Internal = fun(U) -> [L || {_, L, _} <- internal_sites(U, [fx_table], ['$fx_key'], #{})] end,
        Sleep = fun(U) -> [L || {sleep, _, L, _} <- sleep_hits(U)] end,
        Results =
            [self_test_case(Dir, Name, Src, Internal) || {Name, Src} <- self_test_cases()] ++
                [self_test_case(Dir, Name, Src, Sleep) || {Name, Src} <- sleep_test_cases()],
        self_test_message(Dir),
        case [R || R <- Results, R =/= ok] of
            [] ->
                io:format("lint-test-hygiene: self-test ok (~b cases)~n", [length(Results)]);
            Bad ->
                [io:format("lint-test-hygiene: self-test FAILED: ~s~n", [B]) || B <- Bad],
                halt(1)
        end
    after
        _ = os:cmd("rm -rf " ++ Dir)
    end.

self_test_case(Dir, Name, Src, SitesOf) ->
    File = filename:join(Dir, "fx.erl"),
    ok = file:write_file(File, "-module(fx).\n-compile(export_all).\n" ++ Src),
    Lines = string:split(unicode:characters_to_list(Src), "\n", all),
    Expected = [
        N + 2
     || {N, L} <- lists:zip(lists:seq(1, length(Lines)), Lines),
        string:find(L, "<-- site") =/= nomatch
    ],
    Got = lists:sort(SitesOf(test_unit(File))),
    case Got =:= Expected of
        true -> ok;
        false -> io_lib:format("~s: reported lines ~w, expected ~w", [Name, Got, Expected])
    end.

%% The error names the file, the line and every accepted form.
self_test_message(Dir) ->
    Text = lists:flatten(internal_errors([{filename:join(Dir, "fx.erl"), 42, "sys:get_state"}])),
    [
        case string:find(Text, Needle) of
            nomatch ->
                io:format("lint-test-hygiene: self-test FAILED: message lacks ~s~n", [Needle]),
                halt(1);
            _ ->
                ok
        end
     || Needle <- ["fx.erl:42", "beamtalk_test_wait:sync/1", "public API", "White-box: <reason>"]
    ],
    ok.

self_test_cases() ->
    [
        {"an unmarked sys:get_state fails", "f(P) ->\n    sys:get_state(P). %% <-- site\n"},
        {"an unmarked sys:replace_state fails",
         "f(P) ->\n    sys:replace_state(P, fun(S) -> S end). %% <-- site\n"},
        {"a marker on the line passes",
         "f(P) ->\n    sys:get_state(P). %% White-box: pins the state map\n"},
        {"a marker in the comment block directly above passes",
         "f(P) ->\n    %% White-box: pins the state map,\n    %% which has no public reader.\n    sys:get_state(P).\n"},
        {"a marker anywhere in the enclosing function passes",
         "f(P) ->\n    %% White-box: pins the state map\n    ok,\n    ok,\n    sys:get_state(P).\n"},
        {"a marker in the function's leading comment passes",
         "%% White-box: pins the state map\nf(P) ->\n    sys:get_state(P).\n"},
        {"a marker in the middle of a comment line passes",
         "f(P) ->\n    %% Pins the state map. White-box: no public reader\n    sys:get_state(P).\n"},
        {"`White-box on purpose:` passes",
         "f(P) ->\n    %% White-box on purpose: pins the state map\n    sys:get_state(P).\n"},
        {"the marker is case-insensitive",
         "f(P) ->\n    %% WHITE-BOX: pins the state map\n    sys:get_state(P).\n"},
        {"a marker in another function does not cover the site",
         "g(P) ->\n    %% White-box: pins the state map\n    sys:get_state(P).\n\nf(P) ->\n    sys:get_state(P). %% <-- site\n"},
        {"a bare `white-box` in prose fails",
         "f(P) ->\n    %% A white-box look at the state\n    sys:get_state(P). %% <-- site\n"},
        {"`White-box:` with no reason fails",
         "f(P) ->\n    %% White-box:\n    sys:get_state(P). %% <-- site\n"},
        {"`White-box` without the colon fails",
         "f(P) ->\n    %% White-box plants the state\n    sys:get_state(P). %% <-- site\n"},
        {"ets:insert, lookup and delete on a runtime-owned table fail",
         "f() ->\n    ets:insert(fx_table, {k, v}), %% <-- site\n    ets:lookup(fx_table, k), %% <-- site\n    ets:delete(fx_table, k). %% <-- site\n"},
        {"a marked ets site passes",
         "f() ->\n    %% White-box: plants a stale row\n    ets:insert(fx_table, {k, v}).\n"},
        {"ets on a table the test owns is not a site",
         "f() ->\n    ets:insert(fx_own_table, {k, v}),\n    ets:lookup(fx_own_table, k).\n"},
        {"put, get and erase of a runtime process-dictionary key fail",
         "f() ->\n    put('$fx_key', 1), %% <-- site\n    get('$fx_key'), %% <-- site\n    erlang:erase('$fx_key'). %% <-- site\n"},
        {"a process-dictionary key the runtime does not use is not a site",
         "f() ->\n    put(fx_test_counter, 1),\n    get(fx_test_counter).\n"},
        {"process_info(Pid, dictionary) fails unmarked and passes marked",
         "f(P) ->\n    process_info(P, dictionary). %% <-- site\n\ng(P) ->\n    %% White-box: reads the ancestors marker\n    process_info(P, dictionary).\n"},
        {"a process-dictionary key held in a variable is not seen",
         "f(K) ->\n    put(K, 1),\n    get(K).\n"}
    ].

%% Rule 4 (the one sleep rule): a note on the line or in the comment block above passes.
sleep_test_cases() ->
    [
        {"a bare timer:sleep fails", "f() ->\n    timer:sleep(50). %% <-- site\n"},
        {"a note on the line passes", "f() ->\n    timer:sleep(50). %% sleep: waits for the OS\n"},
        {"a note in the comment block directly above passes",
         "f() ->\n    %% sleep: waits for the OS,\n    %% which has no event to wait on.\n    timer:sleep(50).\n"},
        {"a note separated from the sleep by code does not cover it",
         "f() ->\n    %% sleep: waits for the OS\n    ok,\n    timer:sleep(50). %% <-- site\n"},
        {"a comment that is not a note does not cover the sleep",
         "f() ->\n    %% wait a little\n    timer:sleep(50). %% <-- site\n"},
        {"a receive that is only a wait fails and passes with a note",
         "f() ->\n    receive after 50 -> ok end, %% <-- site\n    %% sleep: proves no message arrives\n    receive after 50 -> ok end.\n"},
        {"a receive whose timeout answers something else is a bounded wait",
         "f() ->\n    receive after 50 -> error(timeout) end,\n    receive after 0 -> ok end.\n"},
        {"timer:sleep named in a comment or string is not a site",
         "f() ->\n    %% timer:sleep(50)\n    \"timer:sleep(50)\".\n"}
    ].
