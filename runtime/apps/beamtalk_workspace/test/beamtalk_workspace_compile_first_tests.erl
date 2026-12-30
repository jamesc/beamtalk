%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_compile_first_tests).

-moduledoc """
A sync compiles all its files before it loads the first one (BT-7297). Each result has to be what the
compile of that file right before its load gives, or it must not be used.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-define(FIRST, beamtalk_workspace_compile_first).

workers_test() ->
    ?assertEqual(0, ?FIRST:workers(2, 16)),
    ?assertEqual([1, 2, 3, 4, 4, 4], [?FIRST:workers(3, N) || N <- [1, 2, 3, 4, 8, 64]]).

sync_test_() ->
    Cases = [
        fun as_at_its_turn/1,
        fun classes_that_need_each_other/1,
        fun a_class_with_a_new_name_in_its_file/1,
        fun two_classes_that_change_places/1,
        fun a_protocol_that_goes/1,
        fun a_file_that_does_not_compile/1,
        fun a_file_whose_name_is_refused/1,
        fun a_load_that_fails/1,
        fun an_edit_before_the_first_load/1,
        fun an_edit_between_two_loads/1,
        fun an_edit_of_a_class_whose_file_changed/1,
        fun an_edit_of_a_class_whose_file_changed_between_loads/1,
        fun an_edit_of_a_class_whose_file_changed_in_a_session/1,
        fun an_edit_of_a_class_whose_file_did_not_change/1,
        fun a_removal_of_a_class_whose_file_did_not_change/1,
        fun an_edit_of_a_class_whose_file_does_not_compile/1,
        fun a_class_in_two_files_is_no_edit/1,
        fun an_edit_of_a_protocol/1,
        fun a_file_written_before_its_load/1,
        fun an_alias_before_the_first_load/1,
        fun two_files_need_no_process/1,
        fun the_next_file_waits_for_a_worker/1,
        fun a_worker_for_each_scheduler/1,
        fun a_sync_that_goes_no_further/1,
        fun a_killed_compile/1,
        fun a_killed_sync/1,
        fun a_compiler_that_does_not_answer/1,
        fun a_compiler_that_forgets_the_load/1,
        fun a_subclass_that_comes_later_in_the_sync/1,
        fun one_check_for_all_new_subclasses/1,
        fun a_check_of_all_when_the_load_was_forgotten/1
    ],
    {setup, fun suite_setup/0, fun suite_teardown/1,
        {foreach, fun case_setup/0, fun case_teardown/1, [
            fun(Ctx) ->
                {name, Name} = erlang:fun_info(Case, name),
                {atom_to_list(Name), fun() -> Case(Ctx) end}
            end
         || Case <- Cases
        ]}}.

suite_setup() ->
    beamtalk_test_boot:compiler(),
    ok = beamtalk_test_boot:boot_real_stdlib('Value'),
    ok = beamtalk_capability:set(#{mode => workspace, include_compiler => true}),
    %% As the command that starts a workspace does: a module has the name of its file.
    ok = application:set_env(beamtalk_runtime, root_package, <<"bt7297">>),
    ok = beamtalk_workspace_callback:register(beamtalk_workspace_callback_impl).

suite_teardown(_) ->
    ok = beamtalk_workspace_callback:unregister(),
    ok = application:unset_env(beamtalk_runtime, root_package),
    ok = beamtalk_capability:clear().

case_setup() ->
    Workspace = beamtalk_test_fs:start_project_workspace("compile_first", "bt7297"),
    Workspace#{id => beamtalk_test_unique:id()}.

case_teardown(Workspace) ->
    %% A case that EUnit ends at its time limit never gets to the `after` of `mocked/3` (BT-7470).
    meck:unload(),
    beamtalk_test_fs:stop_project_workspace(Workspace).

%% What the code of a file depends on: the fields, the superclass and the methods of others, which
%% are changed, new, or gone, in files that are loaded before it or after it.
as_at_its_turn(Ctx) ->
    ?assertEqual([], sync(Ctx, project(1))),
    {Errors, Uses} = compared(fun() -> sync(Ctx, project(2)) end),
    ?assertEqual([], Errors),
    ?assertEqual(all_used(project(2)), Uses),
    ?assertEqual(116, eval(Ctx, "User all")),
    ?assertEqual([], beamtalk_class_heritage:stale()),
    {[], Again} = compared(fun() -> sync(Ctx, project(1)) end),
    ?assertEqual(all_used(project(1)), Again),
    ?assertEqual(7, eval(Ctx, "User all")),
    ?assertEqual([], beamtalk_class_heritage:stale()).

project(1) ->
    #{
        "Base" =>
            "typed Value subclass: Base\n  field: a :: Integer = 1\n  size -> Integer => self.a\n",
        "Child" =>
            "typed Base subclass: Child\n  field: b :: Integer = 2\n  sum -> Integer => self.b\n",
        "Gone" => "typed Value subclass: Gone\n  size -> Integer => 4\n",
        "Tool" => "typed Object subclass: Tool\n  class of: c :: Child -> Integer => c sum\n",
        "User" => [
            "typed Object subclass: User\n",
            "  class all -> Integer => Base new size + (Tool of: Child new) + Gone new size\n"
        ]
    };
project(2) ->
    #{
        "Base" => [
            "typed Value subclass: Base\n  field: z :: Integer = 10\n  field: a :: Integer = 1\n",
            "  size -> Integer => self.a + self.z\n"
        ],
        "Child" => [
            "typed Base subclass: Child\n  field: b :: Integer = 3\n",
            "  sum -> Integer => self.b + self.z + self size\n"
        ],
        "Fresh" => "typed Value subclass: Fresh\n  uses: Sized\n  one -> Integer => 40\n",
        "Sized" =>
            "Protocol define: Sized\n  one -> Integer\n\n  size -> Integer => self one + 1\n",
        "Tool" =>
            "typed Object subclass: Tool\n  class of: c :: Child -> Integer => c sum + Extra one\n",
        "Extra" => "typed Object subclass: Extra\n  class one -> Integer => 40\n",
        "User" => [
            "typed Object subclass: User\n",
            "  class all -> Integer => Base new size + (Tool of: Child new) + Fresh new size\n"
        ]
    }.

%% The load of its file takes a protocol out of the workspace: it has another name there, or is a
%% class now. What was compiled against it before is not used.
a_protocol_that_goes(Ctx) ->
    Old = with_protocol("1"),
    ?assertEqual([], sync(Ctx, Old)),
    [
        begin
            {[_ | _] = Errors, Uses} = compared(fun() -> sync(Ctx, Old#{"Sized" => Text}) end),
            ?assertEqual([], [Use || {differs, _, _} = Use <- maps:values(Uses)]),
            ?assert(lists:any(fun(E) -> contains(E, "unknown protocol") end, Errors)),
            ?assertEqual([], sync(Ctx, Old))
        end
     || Text <- [
            "Protocol define: Other\n  one -> Integer\n",
            "typed Value subclass: Sized\n  size -> Integer => 1\n"
        ]
    ],
    %% A class goes, for a protocol.
    {_, Uses} = compared(fun() ->
        sync(Ctx, Old#{"Tool" => "Protocol define: Tool\n  tool -> Integer\n"})
    end),
    ?assertEqual([], [Use || {differs, _, _} = Use <- maps:values(Uses)]).

%% The old class stays loaded, in the module of the file, so the new one gets another module. What
%% was compiled ahead calls the one of the file.
a_class_with_a_new_name_in_its_file(Ctx) ->
    Old = maps:with(["Tool", "Base", "Child"], project(1)),
    ?assertEqual([], sync(Ctx, Old)),
    New = fun(N) ->
        #{
            "Base" => ["typed Value subclass: Fresh\n  field: a :: Integer = ", N, "\n"],
            "Child" => [
                "typed Fresh subclass: Child\n  field: b :: Integer = ",
                N,
                "\n  sum -> Integer => self.a + self.b\n"
            ],
            "User" => [
                "typed Object subclass: User\n",
                "  class all -> Integer => Fresh new a + Child new sum + ",
                N,
                "\n"
            ]
        }
    end,
    %% The old class keeps the module of the file. The new one gets another, and has that the second
    %% time. No file is compiled again for it, neither then nor now (BT-7340).
    [
        begin
            Files = New(integer_to_list(N)),
            {Errors, Uses} = compared(fun() -> sync(Ctx, Files) end),
            ?assertEqual([], Errors),
            ?assertEqual(all_used(Files), Uses),
            ?assertEqual(4 * N, eval(Ctx, "User all"))
        end
     || N <- [10, 20, 30]
    ].

%% Each of two files has the class of the other now. The first load frees the module of the second
%% file, which was not so when the files were compiled: those after it are compiled again.
two_classes_that_change_places(Ctx) ->
    Files = fun(InBase, InChild, N) ->
        Class = fun(Name) ->
            Field = [string:lowercase(Name), "N"],
            ["typed Value subclass: ", Name, "\n  field: ", Field, " :: Integer = ", N, "\n"]
        end,
        #{
            "Base" => Class(InBase),
            "Child" => Class(InChild),
            "User" => [
                "typed Object subclass: User\n",
                "  class all -> Integer => Base new baseN + Child new childN + ",
                N,
                "\n"
            ]
        }
    end,
    ?assertEqual([], sync(Ctx, Files("Base", "Child", "1"))),
    [
        begin
            {Errors, Uses} = compared(fun() ->
                sync(Ctx, Files("Child", "Base", integer_to_list(N)))
            end),
            ?assertEqual([], Errors),
            ?assertEqual([], [Use || {differs, _, _} = Use <- maps:values(Uses)]),
            ?assertEqual(3 * N, eval(Ctx, "User all"))
        end
     || N <- [10, 20]
    ].

%% Neither can be loaded after the other. The first one looks the second one up.
classes_that_need_each_other(Ctx) ->
    Circle = fun(N) ->
        #{
            "Base" => [
                "typed Value subclass: Base\n  field: ",
                N,
                " :: Integer = 1\n  next -> Child => Child new\n  size -> Integer => self.",
                N,
                "\n"
            ],
            "Child" => [
                "typed Value subclass: Child\n  field: ",
                N,
                "s :: Integer = 2\n  next -> Base => Base new\n  size -> Integer => self.",
                N,
                "s\n"
            ],
            "User" => [
                "typed Object subclass: User\n  class now => \"",
                N,
                "\"\n  class all -> Integer => ",
                "Base new next size * 10 + Child new next size\n"
            ]
        }
    end,
    ?assertEqual([], sync(Ctx, Circle("a"))),
    ?assertEqual({[], all_used(Circle("b"))}, compared(fun() -> sync(Ctx, Circle("b")) end)),
    ?assertEqual(21, eval(Ctx, "User all")).

%% The files after it are compiled for the version that stays, already before the first load.
a_file_that_does_not_compile(Ctx) ->
    ?assertEqual([], sync(Ctx, project(1))),
    Broken = (with_user("+ 100"))#{
        "Base" => "typed Value subclass: Base\n  size -> Integer => missing\n"
    },
    {[Error | _], Uses} = compared(fun() -> sync(Ctx, Broken) end),
    ?assertMatch({_, _}, binary:match(Error, <<"missing">>)),
    %% The error is that of the compile at its turn.
    ?assertEqual(#{"User" => same, "Tool" => same, "Gone" => same}, Uses),
    ?assertEqual(107, eval(Ctx, "User all")).

%% No module can be named after it, so it is no part of what the files after it are compiled with.
a_file_whose_name_is_refused(Ctx) ->
    ?assertEqual([], sync(Ctx, project(1))),
    New = with_user("+ 100"),
    Refused = New#{"Bad-Fresh" => "typed Value subclass: Fresh\n  size -> Integer => 1\n"},
    {[Error], Uses} = compared(fun() -> sync(Ctx, Refused) end),
    ?assert(contains(Error, "Bad-Fresh")),
    ?assertEqual(all_used(maps:with(["User", "Tool", "Gone"], New)), Uses),
    ?assertEqual(107, eval(Ctx, "User all")).

%% It compiled, so the files after it were compiled for its new version, which never arrives.
a_load_that_fails(Ctx) ->
    ?assertEqual([], sync(Ctx, project(1))),
    New = (with_user("+ 100"))#{
        "Base" => "typed Value subclass: Base\n  size -> Integer => 50\n",
        "Child" => [maps:get("Child", project(1)), "  more -> Integer => 1\n"]
    },
    {[_ | _], Uses} = compared(#{does_not_load => "Base"}, fun() -> sync(Ctx, New) end),
    %% The others can come before `Base`.
    ?assertEqual(not_used, maps:get("Child", Uses)),
    ?assertEqual([], [D || {differs, _, _} = D <- maps:values(Uses)]),
    ?assertEqual(107, eval(Ctx, "User all")).

%% Somebody changes a class that is not in the sync, when all is compiled for the old one.
an_edit_before_the_first_load(Ctx) ->
    ?assertEqual([], sync(Ctx, project(1))),
    {Errors, Uses} = compared(#{compiled => fun() -> edit_base(Ctx) end}, fun() ->
        sync(Ctx, with_user("+ 100"))
    end),
    ?assertEqual([], Errors),
    ?assertEqual(#{"Gone" => not_used, "Tool" => not_used, "User" => not_used}, Uses),
    ?assertEqual(196, eval(Ctx, "User all")).

an_edit_between_two_loads(Ctx) ->
    ?assertEqual([], sync(Ctx, project(1))),
    {Errors, Uses} = compared(#{one_loaded => fun() -> edit_base(Ctx) end}, fun() ->
        sync(Ctx, with_user("+ 100"))
    end),
    ?assertEqual([], Errors),
    ?assertEqual([not_used, not_used, same], lists:sort(maps:values(Uses))),
    ?assertEqual(196, eval(Ctx, "User all")).

%% BT-7305. The file wins, as it does over an edit from before the sync, and the edit stays listed.
an_edit_of_a_class_whose_file_changed(Ctx) -> edited_and_changed(Ctx, compiled).

an_edit_of_a_class_whose_file_changed_between_loads(Ctx) -> edited_and_changed(Ctx, one_loaded).

an_edit_of_a_class_whose_file_changed_in_a_session(Ctx) ->
    {ok, Session} = beamtalk_repl_shell:start_link(<<"compile-first">>),
    try
        edited_and_changed(Ctx#{options => #{session_pid => Session}}, compiled)
    after
        beamtalk_repl_shell:stop(Session)
    end.

%% `Child` is loaded after `Base`, so it is never the first.
edited_and_changed(Ctx, When) ->
    ?assertEqual([], sync(Ctx, project(1))),
    More = fun(Name) -> [maps:get(Name, project(1)), "  more -> Integer => 5\n"] end,
    New = (project(1))#{"Base" => More("Base"), "Child" => More("Child"), "Gone" => More("Gone")},
    Edit = fun() -> method(Ctx, "Child >> mine -> Integer => 77") end,
    {{[], Warnings}, Uses} = compared(#{When => Edit}, fun() -> sync_with_warnings(Ctx, New) end),
    ?assertEqual(not_used, maps:get("Child", Uses)),
    [Warning] = [W || W <- Warnings, contains(W, "while this sync ran")],
    ?assert(contains(Warning, named(Ctx, "Child"))),
    ?assert(contains(Warning, "the version in the file was loaded")),
    ?assertEqual(5, eval(Ctx, "Child new more")),
    ?assertEqual(false, eval(Ctx, "Child new respondsTo: #mine")),
    ?assertMatch([_], beamtalk_workspace_changelog:active_entries()).

%% It is loaded again only for the protocol that it uses, so the edit counts.
an_edit_of_a_class_whose_file_did_not_change(Ctx) ->
    ?assertEqual([], sync(Ctx, with_protocol("1"))),
    Edit = fun() -> method(Ctx, "Gone >> mine -> Integer => 77") end,
    {{[], Warnings}, _} = compared(#{compiled => Edit}, fun() ->
        sync_with_warnings(Ctx, with_protocol("2"))
    end),
    [Warning] = [W || W <- Warnings, contains(W, "while this sync ran")],
    ?assert(contains(Warning, "That version was kept")),
    ?assertEqual(77, eval(Ctx, "Gone new mine")),
    ?assertEqual(2, eval(Ctx, "Gone new size")),
    ?assertMatch([_], beamtalk_workspace_changelog:active_entries()).

a_removal_of_a_class_whose_file_did_not_change(Ctx) ->
    ?assertEqual([], sync(Ctx, with_protocol("1"))),
    Remove = fun() -> eval(Ctx, "Gone removeFromSystem") end,
    {{[], Warnings}, _} = compared(#{compiled => Remove}, fun() ->
        sync_with_warnings(Ctx, with_protocol("2"))
    end),
    [Warning] = [W || W <- Warnings, contains(W, "while this sync ran")],
    ?assert(contains(Warning, "was removed from the workspace")),
    ?assertEqual(2, eval(Ctx, "Gone new size")).

%% Nothing replaced the edit, so there is nothing to say about it.
an_edit_of_a_class_whose_file_does_not_compile(Ctx) ->
    ?assertEqual([], sync(Ctx, project(1))),
    New = (project(1))#{
        "Base" => [maps:get("Base", project(1)), "  more -> Integer => 5\n"],
        "Child" => [maps:get("Child", project(1)), "  broken => (\n"]
    },
    Edit = fun() -> method(Ctx, "Child >> mine -> Integer => 77") end,
    {{[_ | _], Warnings}, _} = compared(#{compiled => Edit}, fun() ->
        sync_with_warnings(Ctx, New)
    end),
    ?assertEqual([], [W || W <- Warnings, contains(W, "while this sync ran")]),
    ?assertEqual(77, eval(Ctx, "Child new mine")).

a_class_in_two_files_is_no_edit(Ctx) ->
    Files = #{
        "Base" => "typed Value subclass: Base\n  size -> Integer => 1\n",
        "Again" => "typed Value subclass: Base\n  size -> Integer => 2\n",
        "Tool" => "typed Object subclass: Tool\n  class of -> Integer => 1\n"
    },
    {_, Warnings} = sync_with_warnings(Ctx, Files),
    ?assertEqual([], [W || W <- Warnings, contains(W, "while this sync ran")]).

an_edit_of_a_protocol(Ctx) ->
    ?assertEqual([], sync(Ctx, with_protocol("1"))),
    Edit = fun() -> method(Ctx, "Sized >> size -> Integer => 77") end,
    {{[], Warnings}, _} = compared(#{compiled => Edit}, fun() ->
        sync_with_warnings(Ctx, with_protocol("2"))
    end),
    ?assertMatch([_], [W || W <- Warnings, contains(W, ["Sized", "X"])]),
    ?assertEqual(2, eval(Ctx, "Gone new size")).

with_protocol(Size) ->
    #{
        "Sized" => [
            "Protocol define: Sized\n  one -> Integer\n\n  size -> Integer => ", Size, "\n"
        ],
        "Gone" => "typed Value subclass: Gone\n  uses: Sized\n  one -> Integer => 40\n",
        "Tool" => ["typed Object subclass: Tool\n  class of -> Integer => ", Size, "\n"]
    }.

a_file_written_before_its_load(Ctx) ->
    ?assertEqual([], sync(Ctx, project(1))),
    #{"User" := Later} = with_user("+ 500"),
    {Errors, Uses} = compared(#{compiled => fun() -> write(Ctx, "User", Later) end}, fun() ->
        sync(Ctx, with_user("+ 100"))
    end),
    ?assertEqual([], Errors),
    ?assertEqual(#{"Gone" => same, "Tool" => same, "User" => not_used}, Uses),
    ?assertEqual(507, eval(Ctx, "User all")).

%% An alias of the REPL is known to the compiler, and is no edit.
an_alias_before_the_first_load(Ctx) ->
    ?assertEqual([], sync(Ctx, project(1))),
    Alias = iolist_to_binary(["type Bt7297Alias", beamtalk_test_unique:id(), " = Integer"]),
    Register = fun() -> beamtalk_compiler_server:register_aliases([Alias]) end,
    {Errors, Uses} = compared(#{compiled => Register}, fun() ->
        sync(Ctx, with_user("+ 100"))
    end),
    ?assertEqual([], Errors),
    ?assertEqual([not_used], lists:usort(maps:values(Uses))).

two_files_need_no_process(Ctx) ->
    Files = maps:with(["Base", "Child"], project(1)),
    {{[], Uses}, Workers} = with_workers(
        fun(Core) -> meck:passthrough([Core]) end,
        fun() -> compared(fun() -> sync(Ctx, Files) end) end
    ),
    ?assertEqual(all_used(Files), Uses),
    ?assertEqual([self()], lists:usort(Workers)).

%% BT-7469. The one worker goes on with the second file while our compiler has the third.
the_next_file_waits_for_a_worker(_Ctx) ->
    Test = self(),
    Pool0 = ?FIRST:start(3, 1),
    {Done, _} = with_workers(
        fun(Core) ->
            Test ! {begins, Core, self()},
            receive
                go -> {ok, m, Core, []}
            end
        end,
        fun() ->
            Begun = fun(Core) ->
                receive
                    {begins, Core, Worker} -> Worker
                end
            end,
            {ok, Pool1} = ?FIRST:compile("a", answers(<<"a">>), Pool0),
            {ok, Pool2} = ?FIRST:compile("b", answers(<<"b">>), Pool1),
            Third = fun() ->
                Begun(<<"a">>) ! go,
                Begun(<<"b">>) ! go,
                (answers(<<"c">>))()
            end,
            {ok, Pool3} = ?FIRST:compile("c", Third, Pool2),
            Begun(<<"c">>) ! go,
            ?FIRST:finish(Pool3)
        end
    ),
    ok = ?FIRST:stop(Pool0),
    ?assertMatch(
        #{
            "a" := #{beam := {ok, m, <<"a">>, []}},
            "b" := #{beam := {ok, m, <<"b">>, []}},
            "c" := #{beam := {ok, m, <<"c">>, []}}
        },
        Done
    ),
    ?assertEqual([], messages()).

%% The files that wait have no process yet.
a_worker_for_each_scheduler(_Ctx) ->
    Running = counters:new(1, []),
    Files = [integer_to_list(N) || N <- lists:seq(1, 30)],
    Pool0 = ?FIRST:start(length(Files), 2),
    Test = self(),
    {Done, Workers} = with_workers(
        fun(Core) ->
            ok = counters:add(Running, 1, 1),
            Test ! {at_work, counters:get(Running, 1)},
            erlang:yield(),
            ok = counters:sub(Running, 1, 1),
            {ok, m, Core, []}
        end,
        fun() ->
            Pool = lists:foldl(
                fun(File, Acc) ->
                    {ok, Acc1} = ?FIRST:compile(File, answers(list_to_binary(File)), Acc),
                    Acc1
                end,
                Pool0,
                Files
            ),
            ?FIRST:finish(Pool)
        end
    ),
    ok = ?FIRST:stop(Pool0),
    ?assertEqual(lists:sort(Files), lists:sort(maps:keys(Done))),
    ?assertEqual(length(Files), length(lists:usort(Workers))),
    ?assertEqual([], [N || {at_work, N} <- messages(), N > 2]).

%% Whoever hears of the progress can raise. The processes don't outlive the sync, and nothing of
%% them comes to the process that asked for it, which goes on.
a_sync_that_goes_no_further(Ctx) ->
    Test = self(),
    Trapped = process_flag(trap_exit, true),
    try
        Worker = with_workers(
            fun(_Core) ->
                Test ! {compiles, self()},
                receive
                    never -> none
                end
            end,
            fun() ->
                Progress = fun
                    (compiling, 1, _) ->
                        receive
                            {compiles, Pid} -> error({stop_here, Pid, monitor(process, Pid)})
                        end;
                    (_, _, _) ->
                        continue
                end,
                try sync(Ctx#{options => #{progress => Progress}}, project(1)) of
                    _ -> goes_on
                catch
                    error:{stop_here, Pid, Monitor} ->
                        receive
                            {'DOWN', Monitor, process, Pid, _} -> ended
                        end
                end
            end
        ),
        ?assertMatch({ended, _}, Worker),
        ?assertEqual([], [M || M <- messages(), element(1, M) =:= 'EXIT'])
    after
        process_flag(trap_exit, Trapped)
    end.

%% What our compiler answers for a file whose Core Erlang is `Core`.
answers(Core) ->
    fun() -> {ok, <<"source">>, #{}, {ok, #{core_erlang => Core}}} end.

%% The load compiles the files itself then.
a_killed_compile(Ctx) ->
    Test = self(),
    Trapped = process_flag(trap_exit, true),
    try
        {{Errors, Uses}, _} = with_workers(
            fun(_Core) ->
                Test ! {killed, self()},
                exit(self(), kill)
            end,
            fun() -> compared(fun() -> sync(Ctx, project(1)) end) end
        ),
        ?assertEqual([], Errors),
        ?assertEqual(all_used(project(1)), Uses),
        ?assertEqual(7, eval(Ctx, "User all")),
        Messages = messages(),
        Workers = [Pid || {killed, Pid} <- Messages],
        ?assertEqual(5, length(Workers)),
        %% None of their exits is left for whoever synced.
        ?assertEqual([], [Pid || {'EXIT', Pid, _} <- Messages, lists:member(Pid, Workers)])
    after
        process_flag(trap_exit, Trapped)
    end.

a_killed_sync(Ctx) ->
    Test = self(),
    {_, _} = with_workers(
        fun(_Core) ->
            Test ! {compiles, self()},
            receive
                never -> none
            end
        end,
        fun() ->
            {Sync, _} = spawn_monitor(fun() -> sync(Ctx, project(1)) end),
            Worker =
                receive
                    {compiles, Pid} -> Pid
                end,
            ?assertEqual({priority, low}, process_info(Worker, priority)),
            Monitor = monitor(process, Worker),
            exit(Sync, kill),
            %% The reason is `noproc` when it ends before the monitor gets there.
            receive
                {'DOWN', Monitor, process, Worker, _} -> ok
            end
        end
    ),
    ?assertEqual([], sync(Ctx, project(1))),
    ?assertEqual(7, eval(Ctx, "User all")).

%% It takes too long for the first file, and is asked again when that is loaded.
a_compiler_that_does_not_answer(Ctx) ->
    Compile = fun(Source, Options) ->
        case maps:is_key(batch_ahead, Options) andalso put(asked, true) =/= true of
            true -> exit({timeout, {gen_server, call, []}});
            false -> meck:passthrough([Source, Options])
        end
    end,
    {Errors, Uses} = mocked(beamtalk_compiler, [{compile, Compile}], fun() ->
        compared(fun() -> sync(Ctx, project(1)) end)
    end),
    ?assertEqual([], Errors),
    %% The files after it were compiled for a load without it.
    ?assertEqual([not_used], lists:usort(maps:values(Uses))),
    ?assertEqual(7, eval(Ctx, "User all")).

%% The compiler port ended after the first file, and the new one knows nothing of the files. Without
%% them it would make an actor of a value whose superclass is new.
a_compiler_that_forgets_the_load(Ctx) ->
    Compile = fun(Source, Options) ->
        case maps:is_key(batch_ahead, Options) andalso put(asked, true) =:= true of
            true -> ok = beamtalk_compiler:batch_interfaces(<<"another load">>, []);
            false -> ok
        end,
        meck:passthrough([Source, Options])
    end,
    Files = #{
        "Base" => "typed Value subclass: Base\n  field: a :: Integer = 1\n",
        "Child" => "typed Base subclass: Child\n  field: b :: Integer = 2\n",
        "Tool" => "typed Child subclass: Tool\n  sum -> Integer => self.a + self.b\n"
    },
    {_, Uses} = mocked(beamtalk_compiler, [{compile, Compile}], fun() ->
        compared(fun() -> sync(Ctx, Files) end)
    end),
    ?assertEqual([], [Use || {differs, _, _} = Use <- maps:values(Uses)]),
    ?assertEqual(3, eval(Ctx, "Tool new sum")).

%% BT-7374. The check for first subclasses leaves out the classes of the sync that brought them, so
%% the compile of each file has to know the subclasses in the files after it.
a_subclass_that_comes_later_in_the_sync(Ctx) ->
    Files = #{
        "Base" => "typed Value subclass: Base\n  size -> Integer => 1\n",
        "Tool" => "typed Value subclass: Tool\n  size -> Integer => 2\n",
        "Gone" => [
            "typed Object subclass: Gone\n  class of: x :: Base | Tool -> Integer =>\n",
            "    x matchExhaustive: [b :: Base -> 1; t :: Tool -> 2]\n"
        ]
    },
    ?assertEqual([], sync(Ctx, Files)),
    [
        begin
            [_ | _] = sync(Ctx, Files#{
                "Gone" => ["// again\n", maps:get("Gone", Files)], Sub => Text
            }),
            ?assertEqual([], sync(Ctx, Files))
        end
     || {Sub, Text} <- [
            %% Loaded before `Gone`, and after it.
            {"Child", "typed Base subclass: Child\n"},
            {"User", "typed Base subclass: User\n  class other -> Object => Gone\n"}
        ]
    ].

one_check_for_all_new_subclasses(Ctx) ->
    {Superclasses, Except} = checked(Ctx, []),
    ?assertEqual(["Base", "Child"], Superclasses),
    ?assertEqual(["Base", "Child", "Gone", "Tool"], Except).

%% A compiler that was started again, or could not read the files, compiled some without the
%% subclasses in the others: no class is left out then.
a_check_of_all_when_the_load_was_forgotten(Ctx) ->
    Again = fun(Source, Options) ->
        ok = beamtalk_compiler:batch_interfaces(<<"another load">>, []),
        meck:passthrough([Source, Options])
    end,
    Unread = fun(_Batch, _Files) -> {error, port_error, <<"no">>} end,
    [
        begin
            {Superclasses, Except} = mocked(beamtalk_compiler, [Mock], fun() ->
                checked(Ctx, Again1)
            end),
            ?assertEqual(["Base", "Child"], Superclasses),
            ?assertEqual([], Except)
        end
     || {Mock, Again1} <- [{{compile, Again}, []}, {{batch_interfaces, Unread}, ["// again\n"]}]
    ].

%% The one check that a sync of these files asks for.
checked(Ctx, Before) ->
    {ok, _} = beamtalk_test_proc:restart(beamtalk_workspace_shape_recheck_worker),
    Test = self(),
    Check = fun(Superclasses, Except) ->
        Test ! {checks, lists:sort(Superclasses), lists:sort(Except)},
        ok
    end,
    Files = #{
        "Base" => "typed Value subclass: Base\n  size -> Integer => 1\n",
        "Child" => "typed Base subclass: Child\n",
        "Gone" => "typed Child subclass: Gone\n",
        "Tool" => "typed Object subclass: Tool\n"
    },
    Short = #{iolist_to_binary(named(Ctx, Class)) => Class || Class <- maps:keys(Files)},
    try
        mocked(beamtalk_repl_loader_recheck, [{maybe_trigger_leaf_change_recheck, Check}], fun() ->
            ?assertEqual([], sync(Ctx, #{Class => [Before, Text] || Class := Text <- Files})),
            ok = beamtalk_workspace_shape_recheck_worker:sync(5000)
        end),
        [{checks, Superclasses, Except}] = [M || {checks, _, _} = M <- messages()],
        {[maps:get(S, Short) || S <- Superclasses], [maps:get(E, Short) || E <- Except]}
    after
        beamtalk_test_proc:stop_registered(beamtalk_workspace_shape_recheck_worker)
    end.

%%% Support

%% Only `User`, and two others so that more than a few files are loaded.
with_user(More) ->
    Files = #{"User" := User, "Gone" := Gone, "Tool" := Tool} = project(1),
    Files#{
        "User" => string:replace(lists:flatten(User), "+ Gone", [More, " + Gone"]),
        "Gone" => [Gone, "  more -> Integer => 1\n"],
        "Tool" => [Tool, "  class more -> Integer => 1\n"]
    }.

edit_base(Ctx) ->
    {ok, _} = beamtalk_repl_loader_reload:reload_class_source(
        named(Ctx, "typed Value subclass: Base\n  size -> Integer => 90\n"),
        path(Ctx, "Base"),
        #{}
    ),
    ok.

%% What became of the prepared result of each file while `Fun` ran: `same` when it was used and is
%% what the compiler answers at that moment. The functions of `Hooks` run when all files are
%% `compiled`, and when `one_loaded`. The class `does_not_load` is refused when it is its turn.
compared(Fun) -> compared(#{}, Fun).

compared(Hooks, Fun) ->
    Test = self(),
    Ref = make_ref(),
    Once = fun(Hook) ->
        case Hooks of
            #{Hook := Run} when Hook =/= one_loaded -> Run();
            #{Hook := Run} -> put({?MODULE, Ref}, true) =:= true orelse Run();
            #{} -> ok
        end
    end,
    Fits = fun(#{answer := Answer} = First, Source, #{source_path := Path} = Options, E, A) ->
        Fits = meck:passthrough([First, Source, Options, E, A]),
        Use =
            case Fits andalso beamtalk_compiler:compile(Source, Options) of
                false -> not_used;
                Answer -> same;
                AtItsTurn -> {differs, Answer, AtItsTurn}
            end,
        Test ! {Ref, class_of(Path), Use},
        Fits
    end,
    Finish = fun(Pool) ->
        Compiled = meck:passthrough([Pool]),
        _ = Once(compiled),
        Compiled
    end,
    Load = fun(Path, Session, Options) ->
        Loaded =
            case Hooks of
                #{does_not_load := Class} ->
                    case class_of(Path) of
                        Class -> {error, {load_error, bad_beam}};
                        _ -> meck:passthrough([Path, Session, Options])
                    end;
                #{} ->
                    meck:passthrough([Path, Session, Options])
            end,
        _ = Once(one_loaded),
        Loaded
    end,
    Result = mocked(?FIRST, [{fits, Fits}, {finish, Finish}], fun() ->
        mocked(beamtalk_repl_loader_reload, [{reload_class_file, Load}], Fun)
    end),
    {Result, maps:from_list(received(Ref))}.

received(Ref) ->
    receive
        {Ref, Class, Use} -> [{Class, Use} | received(Ref)]
    after 0 -> []
    end.

all_used(Files) -> maps:map(fun(_, _) -> same end, Files).

%% `Fun`, with `Compile` for the compile of Core Erlang before the loads, and the processes that did it.
with_workers(Compile, Fun) ->
    mocked(beamtalk_compiler, [{compile_core_erlang_ahead, Compile}], fun() ->
        Result = Fun(),
        {Result, [
            Pid
         || {Pid, {_, compile_core_erlang_ahead, _}, _} <- meck:history(beamtalk_compiler)
        ]}
    end).

mocked(Module, Functions, Fun) ->
    ok = meck:new(Module, [passthrough, no_link]),
    try
        [ok = meck:expect(Module, Name, New) || {Name, New} <- Functions],
        Fun()
    after
        meck:unload(Module)
    end.

messages() ->
    {messages, Messages} = process_info(self(), messages),
    Messages.

%% Make `Files` the files of the project, and answer the errors of the sync.
sync(Ctx, Files) ->
    {Errors, _Warnings} = sync_with_warnings(Ctx, Files),
    Errors.

sync_with_warnings(#{project := Project} = Ctx, Files) ->
    Paths = [write(Ctx, Name, Text) || {Name, Text} <- maps:to_list(Files)],
    There = filelib:wildcard(filename:join([Project, "src", "*.bt"])),
    [ok = file:delete(Path) || Path <- There -- Paths],
    {ok, #{errors := Errors, warnings := Warnings}} =
        beamtalk_workspace_project_sync:sync_project(Project, maps:get(options, Ctx, #{})),
    {[Message || #{<<"message">> := Message} <- Errors], Warnings}.

%% Save a method in the workspace.
method(Ctx, Text) ->
    {ok, _, _, _, _} = beamtalk_repl_eval:do_eval(named(Ctx, Text), beamtalk_repl_state:new()),
    ok.

contains(Text, Part) -> string:find(Text, unicode:characters_to_list(Part)) =/= nomatch.

write(Ctx, Name, Text) ->
    Path = path(Ctx, Name),
    New = iolist_to_binary(named(Ctx, Text)),
    %% Writing a file again changes its time, and then a sync loads it.
    file:read_file(Path) =:= {ok, New} orelse (ok = file:write_file(Path, New)),
    Path.

path(#{project := Project} = Ctx, Name) ->
    filename:join([Project, "src", named(Ctx, Name) ++ ".bt"]).

%% The names of the cases' classes are as they are in no other case.
named(#{id := Id}, Text) ->
    re:replace(
        Text,
        "\\b(Base|Child|Gone|Tool|User|Fresh|Sized|Extra)\\b",
        ["\\1", "X", Id],
        [global, {return, list}]
    ).

class_of(Path) ->
    [Name, _] = string:split(filename:basename(Path), "X"),
    unicode:characters_to_list(Name).

eval(Ctx, Code) ->
    {ok, Value, _Output, _Warnings, _State} =
        beamtalk_repl_eval:do_eval(named(Ctx, Code), beamtalk_repl_state:new()),
    Value.
