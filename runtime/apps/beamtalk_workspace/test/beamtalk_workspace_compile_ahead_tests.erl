%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_compile_ahead_tests).

-moduledoc """
The Erlang compiler runs ahead of a sync (BT-7297), and nobody can tell but by the clock.

The first half is the server alone, with a small module per file. The second half syncs a project,
with the server and without it, and looks for a difference.
""".

-include_lib("eunit/include/eunit.hrl").

%% `logger` handler.
-export([log/2]).

%%% The server alone

server_test_() ->
    {foreach, fun() -> ok = meck:new(beamtalk_compiler, [passthrough]) end,
        fun(_) -> meck:unload(beamtalk_compiler) end, [
            {"the next file is compiled when its load begins", fun the_same_text/0},
            {"another text is not answered for", fun another_text/0},
            {"a warning is logged when the module is used", fun a_text_with_a_warning/0},
            {"a text with an error is left to the load", fun a_text_with_an_error/0},
            {"a file that nothing can be made of", fun a_file_that_fails/0},
            {"only a few files ahead", fun not_far_ahead/0},
            {"only so many at once", fun not_many_at_once/0},
            {"a load that is faster skips files", fun the_load_overtakes/0},
            {"nothing is left of it", fun nothing_is_left/0}
        ]}.

workers_test() ->
    ?assertEqual(
        [0, 1, 1, 2, 4, 4],
        [beamtalk_workspace_compile_ahead:workers(N) || N <- [1, 2, 3, 4, 8, 64]]
    ).

two_files_need_no_server_test() ->
    ?assertEqual(none, beamtalk_workspace_compile_ahead:start(["a", "b"], fun make/2)),
    ?assertEqual(ok, beamtalk_workspace_compile_ahead:reached(none, 1, #{})),
    ?assertEqual(none, beamtalk_workspace_compile_ahead:take(none, text("a"))),
    ?assertEqual(ok, beamtalk_workspace_compile_ahead:stop(none)).

the_same_text() ->
    Ahead = start(2, ["a", "b", "c"]),
    ok = beamtalk_workspace_compile_ahead:reached(Ahead, 1, #{}),
    %% The first file is the load's own.
    ?assertEqual(none, beamtalk_workspace_compile_ahead:take(Ahead, text("a"))),
    ok = until_compiled(["b", "c"]),
    lists:foreach(
        fun({Index, File}) ->
            ok = beamtalk_workspace_compile_ahead:reached(Ahead, Index, #{}),
            {ok, Module, Binary, []} = beamtalk_workspace_compile_ahead:take(Ahead, text(File)),
            {ok, Module, Usual} = beamtalk_compiler:compile_core_erlang(text(File)),
            ?assertEqual(beam_lib:md5(Usual), beam_lib:md5(Binary))
        end,
        [{2, "b"}, {3, "c"}]
    ),
    ok = beamtalk_workspace_compile_ahead:stop(Ahead).

another_text() ->
    Ahead = start(2, ["a", "b", "c"]),
    ok = beamtalk_workspace_compile_ahead:reached(Ahead, 1, #{}),
    ok = until_compiled(["b"]),
    ok = beamtalk_workspace_compile_ahead:reached(Ahead, 2, #{}),
    ?assertEqual(none, beamtalk_workspace_compile_ahead:take(Ahead, text("c"))),
    ok = beamtalk_workspace_compile_ahead:stop(Ahead).

%% The same log entry as without the server, and no sooner.
a_text_with_a_warning() ->
    Text =
        <<"module 'warns' ['f'/1] attributes []\n'f'/1 = fun (X) -> case X of\n",
            "<_A> when 'true' -> 1\n<_B> when 'true' -> 2 end\nend\n">>,
    Log = beamtalk_test_unique:atom("compile_ahead_log"),
    Test = self(),
    ok = logger:add_handler(Log, ?MODULE, #{config => Test, level => warning}),
    try
        Ahead = start(2, ["a", "b", "c"], fun(_File, _Options) -> {ok, Text} end),
        ok = beamtalk_workspace_compile_ahead:reached(Ahead, 1, #{}),
        ok = until_compiled([Text]),
        ok = beamtalk_workspace_compile_ahead:reached(Ahead, 2, #{}),
        {ok, warns, _, [_]} = Compiled = beamtalk_workspace_compile_ahead:take(Ahead, Text),
        ok = beamtalk_workspace_compile_ahead:stop(Ahead),
        ?assertEqual([], logged()),
        {ok, warns, _} = beamtalk_compiler:use_compiled_ahead(Compiled),
        [Ours] = logged(),
        {ok, warns, _} = beamtalk_compiler:compile_core_erlang(Text),
        ?assertEqual([Ours], logged())
    after
        ok = logger:remove_handler(Log)
    end.

%% A `logger` handler, called by the process that logs.
log(#{msg := Message, meta := #{domain := Domain, pid := Pid}}, #{config := Test}) ->
    Test ! {logged, Message, Domain, Pid}.

logged() ->
    receive
        {logged, Message, Domain, Pid} -> [{Message, Domain, Pid} | logged()]
    after 0 -> []
    end.

a_text_with_an_error() ->
    Broken = <<"module 'broken' ['f'/0] attributes [] 'f'/0 = fun () -> X end">>,
    Ahead = start(2, ["a", "b", "c"], fun(_File, _Options) -> {ok, Broken} end),
    ok = beamtalk_workspace_compile_ahead:reached(Ahead, 1, #{}),
    ok = until_compiled([Broken]),
    ok = beamtalk_workspace_compile_ahead:reached(Ahead, 2, #{}),
    ?assertEqual(none, beamtalk_workspace_compile_ahead:take(Ahead, Broken)),
    ?assertMatch({error, _}, beamtalk_compiler:compile_core_erlang(Broken)),
    ok = beamtalk_workspace_compile_ahead:stop(Ahead).

a_file_that_fails() ->
    Make = fun
        ("b", _Options) -> error(no_such_file);
        ("c", _Options) -> none;
        (File, Options) -> make(File, Options)
    end,
    Ahead = start(2, ["a", "b", "c", "d"], Make),
    ok = beamtalk_workspace_compile_ahead:reached(Ahead, 1, #{}),
    ok = until_compiled(["d"]),
    ok = beamtalk_workspace_compile_ahead:reached(Ahead, 2, #{}),
    ?assertEqual(none, beamtalk_workspace_compile_ahead:take(Ahead, text("b"))),
    ok = beamtalk_workspace_compile_ahead:reached(Ahead, 4, #{}),
    ?assertMatch({ok, d, _, []}, beamtalk_workspace_compile_ahead:take(Ahead, text("d"))),
    ok = beamtalk_workspace_compile_ahead:stop(Ahead).

not_far_ahead() ->
    Files = [[C] || C <- lists:seq($a, $z)],
    Ahead = start(1, Files),
    ok = beamtalk_workspace_compile_ahead:reached(Ahead, 1, #{}),
    ok = until_compiled(["b", "c", "d"]),
    _ = beamtalk_test_wait:sync(Ahead),
    ?assertEqual(["b", "c", "d"], made()),
    ok = beamtalk_workspace_compile_ahead:reached(Ahead, 2, #{}),
    ok = until_compiled(["e"]),
    _ = beamtalk_test_wait:sync(Ahead),
    ?assertEqual(["e"], made()),
    ok = beamtalk_workspace_compile_ahead:stop(Ahead).

not_many_at_once() ->
    ok = hold_compiles(),
    Ahead = start(2, ["a", "b", "c", "d", "e"]),
    ok = beamtalk_workspace_compile_ahead:reached(Ahead, 1, #{}),
    [First, _Second] = [held(), held()],
    %% The other two are made, and wait.
    receive
        {made, "e"} -> ok
    end,
    _ = beamtalk_test_wait:sync(Ahead),
    receive
        {held, _} -> error(three_at_once)
    after 0 -> ok
    end,
    First ! go_on,
    _Third = held(),
    ok = beamtalk_workspace_compile_ahead:stop(Ahead).

the_load_overtakes() ->
    ok = hold_compiles(),
    Ahead = start(1, ["a", "b", "c", "d"]),
    ok = beamtalk_workspace_compile_ahead:reached(Ahead, 1, #{}),
    Compile = held(),
    Gone = monitor(process, Compile),
    %% `b` has another text by now, so what is made of it is of no use, and is stopped.
    ok = beamtalk_workspace_compile_ahead:reached(Ahead, 2, #{}),
    ?assertEqual(none, beamtalk_workspace_compile_ahead:take(Ahead, text("z"))),
    receive
        {'DOWN', Gone, process, Compile, killed} -> ok
    end,
    _Next = held(),
    ok = beamtalk_workspace_compile_ahead:stop(Ahead).

nothing_is_left() ->
    ok = hold_compiles(),
    Test = self(),
    lists:foreach(
        fun(End) ->
            {Owner, OwnerGone} = spawn_monitor(fun() ->
                Ahead = start(2, ["a", "b", "c", "d"]),
                ok = beamtalk_workspace_compile_ahead:reached(Ahead, 1, #{}),
                Test ! {ahead, Ahead},
                receive
                    stop -> beamtalk_workspace_compile_ahead:stop(Ahead)
                end
            end),
            Ahead =
                receive
                    {ahead, Pid} -> Pid
                end,
            Processes = [Ahead, held(), held()],
            Gone = [monitor(process, P) || P <- Processes],
            End(Owner, Ahead),
            [
                receive
                    {'DOWN', Ref, process, _, _} -> ok
                end
             || Ref <- [OwnerGone | Gone]
            ]
        end,
        [
            fun(Owner, _Ahead) -> Owner ! stop end,
            fun(Owner, _Ahead) -> exit(Owner, kill) end,
            fun(Owner, Ahead) ->
                exit(Ahead, kill),
                exit(Owner, kill)
            end
        ]
    ).

%% The Erlang compiler works in the process that is killed, and in no other.
the_compile_is_in_its_own_process_test() ->
    Text = text("own"),
    {Pid, Gone} = spawn_monitor(fun() ->
        receive
            go_on -> exit(beamtalk_compiler:compile_core_erlang_ahead(Text))
        end
    end),
    1 = erlang:trace(Pid, true, [procs]),
    Pid ! go_on,
    receive
        {'DOWN', Gone, process, Pid, Result} -> ?assertMatch({ok, own, _, []}, Result)
    end,
    Delivered = erlang:trace_delivered(Pid),
    receive
        {trace_delivered, Pid, Delivered} -> ok
    end,
    receive
        {trace, Pid, spawn, Other, Call} -> error({spawned, Other, Call})
    after 0 -> ok
    end.

start(Workers, Files) ->
    Test = self(),
    start(Workers, Files, fun(File, Options) ->
        Test ! {made, File},
        make(File, Options)
    end).

start(Workers, Files, Make) ->
    {ok, Ahead} = gen_server:start(
        beamtalk_workspace_compile_ahead, {self(), Files, Make, Workers}, []
    ),
    Ahead.

make(File, _Options) -> {ok, text(File)}.

text(Text) when is_binary(Text) -> Text;
text(File) ->
    iolist_to_binary([
        "module '", File, "' ['f'/0] attributes []\n'f'/0 = fun () -> '", File, "'\nend\n"
    ]).

%% A compile that begins says so, and waits.
hold_compiles() ->
    Test = self(),
    meck:expect(beamtalk_compiler, compile_core_erlang_ahead, fun(Text) ->
        Test ! {held, self()},
        receive
            go_on -> meck:passthrough([Text])
        end
    end).

held() ->
    receive
        {held, Pid} -> Pid
    end.

%% The files that were made since the last call.
made() ->
    receive
        {made, File} -> [File | made()]
    after 0 -> []
    end.

until_compiled(Files) ->
    beamtalk_test_wait:until(fun() ->
        lists:all(
            fun(File) ->
                meck:called(beamtalk_compiler, compile_core_erlang_ahead, [text(File)])
            end,
            Files
        )
    end).

%%% A sync with it

sync_test_() ->
    {setup, fun suite_setup/0, fun suite_teardown/1,
        {foreach, fun case_setup/0, fun case_teardown/1, [
            fun(Ctx) -> {"the same as without it", fun() -> the_same_sync(Ctx) end} end,
            fun(Ctx) -> {"an edit while a file waits", fun() -> an_edit_in_between(Ctx) end} end,
            fun(Ctx) -> {"a sync that is killed", fun() -> a_killed_sync(Ctx) end} end
        ]}}.

suite_setup() ->
    beamtalk_test_boot:compiler(),
    ok = beamtalk_test_boot:boot_real_stdlib('Actor'),
    ok = beamtalk_capability:set(#{mode => workspace, include_compiler => true}),
    ok = beamtalk_workspace_callback:register(beamtalk_workspace_callback_impl).

suite_teardown(_) ->
    ok = beamtalk_workspace_callback:unregister(),
    ok = beamtalk_capability:clear().

case_setup() ->
    ok = meck:new([beamtalk_compiler, beamtalk_workspace_compile_ahead], [passthrough]),
    %% As on a machine with four cores.
    meck:expect(beamtalk_workspace_compile_ahead, start, fun(Files, Make) ->
        start(2, Files, Make)
    end),
    beamtalk_test_fs:start_project_workspace("compile_ahead", "bt7297").

case_teardown(Ctx) ->
    ok = beamtalk_test_fs:stop_project_workspace(Ctx),
    meck:unload([beamtalk_compiler, beamtalk_workspace_compile_ahead]).

%% Two projects with the same files: a superclass and a protocol that change, warnings in two
%% files, a file with an error and one whose superclass that is. One is synced without the server.
the_same_sync(Ctx) ->
    With = both_syncs(Ctx, "With"),
    ?assertMatch([_ | _], taken()),
    meck:expect(beamtalk_workspace_compile_ahead, start, fun(_Files, _Make) -> none end),
    Without = both_syncs(Ctx, "Wout"),
    ?assertEqual(Without, With),
    [{[], [], _, _}, {Errors, Warnings, _, Answers}] = With,
    ?assertMatch({[_], [_, _ | _]}, {Errors, Warnings}),
    ?assertEqual([21, 3, 11, 12, 5, 1], Answers).

both_syncs(#{project := Project} = Ctx, Tag) ->
    Src = filename:join(Project, "src"),
    ok = file:del_dir_r(Src),
    ok = filelib:ensure_path(Src),
    [
        begin
            maps:foreach(fun(Name, Text) -> write(Ctx, Tag, Name, Text) end, Files),
            {ok, Result} = beamtalk_workspace_project_sync:sync_project(Project, #{}),
            #{errors := Errors, warnings := Warnings, classes := Classes} = Result,
            %% In the order of the files, which depends on the names, so on the tag.
            Failed = [Path || #{<<"path">> := Path} <- Errors],
            ?assertEqual(
                [
                    unicode:characters_to_binary(filename:basename(File, ".bt"))
                 || File <- lists:last(load_orders()),
                    not lists:member(unicode:characters_to_binary(File), Failed)
                ],
                Classes
            ),
            Answers =
                [
                    eval(Tag, Code)
                 || Code <- [
                        "AheadTop new top",
                        "AheadMid new mid",
                        "AheadLeaf new leaf",
                        "AheadUser new twice",
                        "AheadBad new bad",
                        "AheadLow new low"
                    ]
                ],
            untagged(Tag, {Errors, Warnings, lists:sort(Classes), Answers})
        end
     || Files <- [files(1), files(2)]
    ].

files(1) ->
    #{
        "AheadTop" => "Value subclass: AheadTop\n  field: n = 1\n  top => self.n\n",
        "AheadMid" => "AheadTop subclass: AheadMid\n  mid => self.n + 1\n",
        "AheadLeaf" => "AheadMid subclass: AheadLeaf\n  leaf => self mid\n",
        "AheadTwice" => twice("self one + self one"),
        "AheadUser" => "Value subclass: AheadUser\n  uses: AheadTwice\n  one => 5\n",
        "AheadBad" => "Value subclass: AheadBad\n  field: b = 5\n  bad => self.b\n",
        "AheadLow" => "AheadBad subclass: AheadLow\n  low => 0\n"
    };
files(2) ->
    #{
        "AheadTop" => "Value subclass: AheadTop\n  field: m = 21\n  top => self.m\n",
        "AheadMid" => "AheadTop subclass: AheadMid\n  mid => 3\n  lost => AheadTop nope\n",
        "AheadLeaf" => "AheadMid subclass: AheadLeaf\n  leaf => 11\n  lost => AheadMid nope\n",
        "AheadTwice" => twice("self one + self one + 2"),
        "AheadUser" => "Value subclass: AheadUser\n  uses: AheadTwice\n  one => 5\n",
        "AheadBad" => "Value subclass: AheadBad\n  field: c = 6\n  bad => missing\n",
        "AheadLow" => "AheadBad subclass: AheadLow\n  low => 1\n"
    }.

twice(Body) ->
    ["Protocol define: AheadTwice\n  one -> Integer\n\n  twice -> Integer => ", Body, "\n"].

%% What the loads got from the server.
taken() ->
    [
        Module
     || {_, {_, take, _}, {ok, Module, _, _}} <- meck:history(beamtalk_workspace_compile_ahead)
    ].

%% The second file is written again after the server has compiled it, and before its load.
an_edit_in_between(#{project := Project} = Ctx) ->
    Names = ["AheadTop", "AheadMid", "AheadLeaf"],
    [
        write(Ctx, "Edit", Name, ["Value subclass: ", Name, "\n  answer => 1\n"])
     || Name <- Names
    ],
    meck:expect(beamtalk_compiler, compile, fun(Source, Options) ->
        Compiled = meck:passthrough([Source, Options]),
        [First, Second | _] = load_order(),
        case maps:get(source_path, Options) =:= unicode:characters_to_binary(First) of
            true ->
                ok = beamtalk_test_wait:until(fun() -> compiled_ahead(Second) end),
                {ok, Text} = file:read_file(Second),
                ok = file:write_file(Second, string:replace(Text, "=> 1", "=> 2"));
            false ->
                ok
        end,
        Compiled
    end),
    ?assertMatch(
        {ok, #{errors := []}}, beamtalk_workspace_project_sync:sync_project(Project, #{})
    ),
    [_, Edited | _] = load_order(),
    ?assertEqual(
        [
            {Name, answer_of(Name, Edited)}
         || Name <- Names
        ],
        [{Name, eval("Edit", [Name, " new answer"])} || Name <- Names]
    ),
    %% The third was not edited, so the load took it.
    ?assertMatch([_], taken()).

answer_of(Name, Edited) ->
    case filename:basename(Edited, ".bt") =:= tagged("Edit", Name) of
        true -> 2;
        false -> 1
    end.

load_order() ->
    [Files] = load_orders(),
    Files.

%% The files of each sync, in the order in which they are loaded.
load_orders() ->
    [
        Files
     || {_, {_, start, [Files, _Make]}, _} <- meck:history(beamtalk_workspace_compile_ahead)
    ].

compiled_ahead(Path) ->
    Calls = meck:history(beamtalk_compiler),
    Made = [
        Text
     || {_, {_, compile, [_, #{source_path := Source}]}, {ok, #{core_erlang := Text}}} <- Calls,
        Source =:= unicode:characters_to_binary(Path)
    ],
    [] =/=
        [
            Text
         || {_, {_, compile_core_erlang_ahead, [Text]}, {ok, _, _, _}} <- Calls,
            lists:member(Text, Made)
        ].

%% The next sync does the rest.
a_killed_sync(#{project := Project} = Ctx) ->
    ok = hold_compiles(),
    Names = ["AheadTop", "AheadMid", "AheadLeaf", "AheadBad", "AheadLow"],
    [
        write(Ctx, "Kill", Name, ["Value subclass: ", Name, "\n  answer => 1\n"])
     || Name <- Names
    ],
    {Sync, SyncGone} = spawn_monitor(fun() ->
        beamtalk_workspace_project_sync:sync_project(Project, #{})
    end),
    Compiles = [monitor(process, held()) || _ <- [1, 2]],
    exit(Sync, kill),
    [
        receive
            {'DOWN', Ref, process, _, killed} -> ok
        end
     || Ref <- [SyncGone | Compiles]
    ],
    ok = meck:expect(
        beamtalk_compiler, compile_core_erlang_ahead, fun(Text) -> meck:passthrough([Text]) end
    ),
    ?assertMatch(
        {ok, #{errors := []}}, beamtalk_workspace_project_sync:sync_project(Project, #{})
    ),
    ?assertEqual([1, 1, 1, 1, 1], [eval("Kill", [Name, " new answer"]) || Name <- Names]).

%% The classes of a project have names of their own.
tagged(Tag, Text) ->
    re:replace(Text, "\\bAhead([A-Z][a-z]+)", "Ahead" ++ Tag ++ "\\1", [
        global, {return, list}
    ]).

untagged(Tag, Term) ->
    Text = unicode:characters_to_binary(io_lib:format("~0tp", [Term])),
    Lower = string:lowercase(Tag),
    {ok, Tokens, _} = erl_scan:string(
        unicode:characters_to_list(
            re:replace(Text, ["(Ahead|ahead)(", Tag, "|", Lower, ")"], "\\1", [global, unicode])
        ) ++ "."
    ),
    {ok, Untagged} = erl_parse:parse_term(Tokens),
    Untagged.

write(#{project := Project}, Tag, Name, Text) ->
    Path = filename:join([Project, "src", tagged(Tag, Name) ++ ".bt"]),
    file:write_file(Path, tagged(Tag, Text)).

eval(Tag, Code) ->
    {ok, Value, _Output, _Warnings, _State} =
        beamtalk_repl_eval:do_eval(tagged(Tag, Code), beamtalk_repl_state:new()),
    Value.
