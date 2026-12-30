%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_sync_removal_tests).

-moduledoc """
What the ChangeLog and the files look like after a sync takes away a class whose file
is gone (BT-6970): the user removed nothing in the workspace, so nothing is recorded,
no flush deletes anything, and an edit that is not written yet stays pending.
The same for the classes of a dependency below the project's `_build`.

And when it takes it away: last, so that running actors never miss it (BT-7464).
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%% Called from Beamtalk code of a case.
-export([gate/1]).

sync_removal_test_() ->
    {setup, fun suite_setup/0, fun suite_teardown/1,
        {foreach, fun case_setup/0, fun case_teardown/1, [
            fun deleted_file_is_not_recorded/1,
            fun file_loaded_by_another_name/1,
            fun pending_edit_outlives_its_file/1,
            fun missing_file_holds_up_no_other/1,
            fun missing_file_of_a_rename_stops_it/1,
            fun missing_file_stops_a_removal/1,
            fun external_edit_still_stops_all/1,
            fun removal_by_the_user_is_recorded/1,
            fun removed_protocol/1,
            fun removed_protocol_with_a_stalled_changelog/1,
            fun removed_protocol_loaded_by_hand/1,
            fun removed_protocol_without_a_file/1,
            fun dependency_files_are_never_flushed/1,
            fun a_renamed_class_is_never_missing/1,
            fun a_renamed_protocol_is_never_missing/1,
            fun a_file_that_still_names_the_class_is_told/1,
            fun a_failed_load_removes_nothing/1,
            fun a_method_that_runs_ends_with_the_old_class/1,
            fun an_actor_of_an_old_method_stays/1,
            fun a_superclass_that_two_files_need_no_more_goes/1,
            fun an_actor_left_in_an_old_module_keeps_what_it_needs/1,
            fun a_block_left_in_a_table_is_no_actor/1,
            fun a_block_of_a_dependency_left_in_a_table_is_no_actor/1,
            fun senders_and_references_follow_a_sync/1,
            fun a_protocol_that_moved_reaches_its_users/1,
            fun a_running_actor_keeps_its_class/1,
            fun a_value_in_an_actor_keeps_its_class/1,
            fun a_file_that_moved_keeps_its_actors/1,
            fun a_superclass_goes_after_its_subclass/1,
            fun a_native_module_is_never_missing/1,
            fun a_name_that_a_dependency_takes_is_never_missing/1,
            fun a_name_that_differs_in_a_dependency_is_refused/1,
            fun a_class_of_a_dependency_goes_after_the_project/1,
            fun a_name_that_the_project_takes_is_never_missing/1
        ]}}.

suite_setup() ->
    beamtalk_test_boot:compiler(),
    ok = beamtalk_test_boot:boot_real_stdlib('Value'),
    ok = beamtalk_capability:set(#{mode => workspace, include_compiler => true}),
    ok = beamtalk_workspace_callback:register(beamtalk_workspace_callback_impl).

suite_teardown(_) ->
    ok = beamtalk_workspace_callback:unregister(),
    ok = beamtalk_capability:clear().

%% A project with one class, synced.
case_setup() ->
    #{project := Project} =
        Workspace = beamtalk_test_fs:start_project_workspace("sync_removal", "bt6970"),
    Class = "Synced" ++ beamtalk_test_unique:id(),
    Path = filename:join([Project, "src", Class ++ ".bt"]),
    ok = file:write_file(Path, text(Class, "1")),
    sync(Project),
    ?assertEqual(1, answer(Class)),
    Workspace#{class => Class, path => Path}.

case_teardown(Workspace) ->
    beamtalk_test_fs:stop_project_workspace(Workspace).

%% The file was loaded by another name than the sync's since: a relative one, one through a
%% link, or one in another case (BT-7025).
file_loaded_by_another_name(#{project := Project, class := Class, path := Path}) ->
    [
        {"loaded by a name that is " ++ Label, fun() ->
            Link = Project ++ "-link",
            Linked = file:make_symlink(Project, Link) =:= ok,
            {ok, Cwd} = file:get_cwd(),
            ok = file:set_cwd(Project),
            try
                ok = file:write_file(Path, text(Class, "1")),
                sync(Project),
                {ok, _} = beamtalk_repl_loader_reload:reload_class_file(Name(Link, Linked)),
                ?assertEqual(1, answer(Class)),
                ok = file:delete(Path),
                sync(Project),
                ?assertNot(beamtalk_class_registry:class_exists(list_to_atom(Class)))
            after
                ok = file:set_cwd(Cwd),
                beamtalk_test_fs:rm_rf(Link)
            end
        end}
     || File <- [filename:join("src", Class ++ ".bt")],
        {Label, Name} <- [
            {"relative", fun(_, _) -> File end},
            {"through a link", fun
                (Link, true) -> filename:join(Link, File);
                %% Windows without the privilege to make links.
                (_, false) -> Path
            end},
            {"in another case", fun(_, _) ->
                Upper = filename:join([Project, "SRC", string:uppercase(Class) ++ ".bt"]),
                case filelib:is_regular(Upper) of
                    true -> Upper;
                    %% A disk that tells case apart.
                    false -> Path
                end
            end}
        ]
    ].

%% The file comes back (`git checkout`) and is synced: an entry of the removal would have
%% the next flush delete it.
deleted_file_is_not_recorded(#{project := Project, class := Class, path := Path}) ->
    {"deleted file", fun() ->
        ok = file:delete(Path),
        sync(Project),
        ?assertNot(beamtalk_class_registry:class_exists(list_to_atom(Class))),
        ?assertEqual([], beamtalk_workspace_changelog:entries()),
        ok = file:write_file(Path, text(Class, "1")),
        sync(Project),
        ?assertEqual(1, answer(Class)),
        {ok, #{flushed := 0, conflicts := []}} =
            beamtalk_workspace_flush:flush_including_destructive(),
        ?assertEqual({ok, text(Class, "1")}, file:read_file(Path)),
        ?assertEqual(1, answer(Class))
    end}.

pending_edit_outlives_its_file(#{project := Project, class := Class, path := Path}) ->
    {"edit of a deleted file", fun() ->
        eval([Class, " >> one => 2"]),
        ok = file:delete(Path),
        sync(Project),
        [Edit] = beamtalk_workspace_changelog:active_entries(),
        {ok, #{flushed := 0, conflicts := [#{file := Named}]}} =
            beamtalk_workspace_flush:flush_including_destructive(),
        ?assertEqual(list_to_binary(Path), Named),
        ?assertNot(filelib:is_file(Path)),
        ok = file:write_file(Path, text(Class, "1")),
        sync(Project),
        ?assertEqual([Edit], beamtalk_workspace_changelog:active_entries()),
        {ok, #{flushed := 1, conflicts := []}} = beamtalk_workspace_flush:flush(),
        ?assertEqual({ok, text(Class, "2")}, file:read_file(Path))
    end}.

%% The file may never come back (BT-6996).
missing_file_holds_up_no_other(#{project := Project, class := Class, path := Path}) ->
    {"another file", fun() ->
        Other = "Other" ++ Class,
        OtherPath = filename:join(filename:dirname(Path), Other ++ ".bt"),
        ok = file:write_file(OtherPath, text(Other, "1")),
        sync(Project),
        eval([Class, " >> one => 2"]),
        eval([Other, " >> one => 3"]),
        ok = file:delete(Path),
        sync(Project),
        Gone = list_to_binary(Path),
        {ok, #{flushed := 1, conflicts := [#{file := Gone, seqs := [Seq]}]}} =
            beamtalk_workspace_flush:flush(),
        ?assertEqual({ok, text(Other, "3")}, file:read_file(OtherPath)),
        ?assertNot(filelib:is_file(Path)),
        [Edit] = beamtalk_workspace_changelog:active_entries(),
        ?assertEqual(Seq, beamtalk_workspace_changelog:entry_seq(Edit)),
        {ok, #{flushed := 0, files := [], conflicts := [#{file := Gone}]}} =
            beamtalk_workspace_flush:flush()
    end}.

%% A rename and the files it rewrites are written together or not at all, and nothing
%% else of that flush is written either.
missing_file_of_a_rename_stops_it(Ctx = #{class := Class, path := Path}) ->
    {"a file of a rename", fun() ->
        {Other, OtherPath, OtherText} = add_class(Ctx, "Other", "1"),
        {_User, UserPath, _} = add_class(Ctx, "User", Class ++ " new one"),
        Text = file:read_file(Path),
        eval([Class, " renameTo: #New", Class]),
        eval([Other, " >> one => 3"]),
        ok = file:delete(UserPath),
        Pending = beamtalk_workspace_changelog:active_entries(),
        nothing_written(list_to_binary(UserPath), Pending),
        ?assertEqual(Text, file:read_file(Path)),
        ?assertEqual({ok, OtherText}, file:read_file(OtherPath)),
        ?assertNot(filelib:is_file(UserPath))
    end}.

%% The edits in the missing file may be what makes the removal safe.
missing_file_stops_a_removal(Ctx = #{class := Class, path := Path}) ->
    {"a removal", fun() ->
        {Other, OtherPath, OtherText} = add_class(Ctx, "Other", "1"),
        {Removed, RemovedPath, RemovedText} = add_class(Ctx, "Removed", "1"),
        eval([Class, " >> one => 2"]),
        eval([Other, " >> one => 3"]),
        eval([Removed, " removeFromSystem"]),
        ok = file:delete(Path),
        Pending = beamtalk_workspace_changelog:active_entries(),
        nothing_written(list_to_binary(Path), Pending),
        ?assertEqual({ok, OtherText}, file:read_file(OtherPath)),
        ?assertEqual({ok, RemovedText}, file:read_file(RemovedPath)),
        %% Without the removal the other file is written, and the removal says why not.
        {ok, #{
            flushed := 1,
            conflicts := [#{reason := <<"source_file_unreadable">>}],
            skipped := [#{reason := <<"destructive">>}]
        }} = beamtalk_workspace_flush:flush(),
        ?assertEqual({ok, RemovedText}, file:read_file(RemovedPath)),
        ?assertNotEqual({ok, OtherText}, file:read_file(OtherPath))
    end}.

%% Any other conflict stops the whole flush, as before.
external_edit_still_stops_all(Ctx = #{class := Class, path := Path}) ->
    {"an external edit", fun() ->
        {Other, OtherPath, OtherText} = add_class(Ctx, "Other", "1"),
        {Third, ThirdPath, _} = add_class(Ctx, "Third", "1"),
        [eval([C, " >> one => 2"]) || C <- [Class, Other, Third]],
        ok = file:delete(Path),
        ok = file:write_file(ThirdPath, text(Third, "77")),
        {ok, #{flushed := 0, files := [], conflicts := Conflicts}} =
            beamtalk_workspace_flush:flush(),
        ?assertEqual(
            [<<"external_edit">>, <<"source_file_unreadable">>],
            lists:sort([R || #{reason := R} <- Conflicts])
        ),
        ?assertEqual({ok, OtherText}, file:read_file(OtherPath)),
        ?assertEqual(3, length(beamtalk_workspace_changelog:active_entries()))
    end}.

nothing_written(Missing, Pending) ->
    {ok, #{flushed := 0, files := [], conflicts := Conflicts}} =
        beamtalk_workspace_flush:flush_including_destructive(),
    ?assertMatch(
        [#{file := Missing, reason := <<"source_file_unreadable">>} | _], Conflicts
    ),
    ?assertEqual(Pending, beamtalk_workspace_changelog:active_entries()).

%% One more class in the project, whose `one` answers `Body`.
add_class(#{project := Project, class := Class, path := Path}, Prefix, Body) ->
    Name = Prefix ++ Class,
    NamePath = filename:join(filename:dirname(Path), Name ++ ".bt"),
    Text = text(Name, Body),
    ok = file:write_file(NamePath, Text),
    sync(Project),
    {Name, NamePath, Text}.

removal_by_the_user_is_recorded(#{class := Class, path := Path}) ->
    {"removal by the user", fun() ->
        eval([Class, " removeFromSystem"]),
        ?assertMatch([_], beamtalk_workspace_changelog:active_entries()),
        {ok, #{flushed := 1}} = beamtalk_workspace_flush:flush_including_destructive(),
        ?assertNot(filelib:is_file(Path))
    end}.

%% A protocol is edited in its file (BT-7011): removing it here leaves nothing to flush, and
%% the next sync has it back for as long as the file declares it.
removed_protocol(#{project := Project, class := Class}) ->
    [
        {"removed protocol, " ++ Label, fun() ->
            Name = "Proto" ++ beamtalk_test_unique:id() ++ Class,
            Path = filename:join([Project, "src", Name ++ ".bt"]),
            Text = iolist_to_binary(protocol_text(Name)),
            ok = file:write_file(Path, Text),
            [] = sync_warnings(Project),
            [eval([Name, Edit]) || Edit <- Edits],
            [Said] = Remove(Name),
            ?assertMatch({_, _}, binary:match(Said, <<"still declares it">>)),
            ?assertMatch({_, _}, binary:match(Said, filename:basename(list_to_binary(Path)))),
            ?assertEqual(
                Edits =/= [], binary:match(Said, <<"unsaved edits are dropped">>) =/= nomatch
            ),
            ?assertNot(is_protocol(Name)),
            ?assertEqual([], beamtalk_workspace_changelog:active_entries()),
            {ok, #{flushed := 0, conflicts := [], skipped := []}} =
                beamtalk_workspace_flush:flush_including_destructive(),
            ?assertEqual({ok, Text}, file:read_file(Path)),
            Then(Project, Path, Name),
            ?assertEqual([], sync_warnings(Project))
        end}
     || {Label, Edits, Remove, Then} <- [
            {"typed", [], fun remove_typed/1, fun back_after_sync/3},
            {"with an edit", [" >> shout => 2"], fun remove_typed/1, fun back_after_sync/3},
            {"by the op", [], fun remove_by_op/1, fun back_after_sync/3},
            {"by the op, with an edit", [" >> more => 2"], fun remove_by_op/1,
                fun back_after_sync/3},
            {"then its file deleted", [], fun remove_typed/1, fun(P, Path, Name) ->
                ok = file:delete(Path),
                gone_after_sync(P, Name)
            end},
            {"then renamed in its file", [], fun remove_typed/1, fun(P, Path, Name) ->
                ok = file:write_file(Path, protocol_text("Other" ++ Name)),
                gone_after_sync(P, Name)
            end}
        ]
    ].

%% The protocol is gone already, so a ChangeLog that doesn't answer is no error.
removed_protocol_with_a_stalled_changelog(#{project := Project, class := Class}) ->
    {"removed protocol, stalled ChangeLog", fun() ->
        Name = "Stalled" ++ Class,
        Path = filename:join([Project, "src", Name ++ ".bt"]),
        ok = file:write_file(Path, protocol_text(Name)),
        [] = sync_warnings(Project),
        eval([Name, " >> shout => 2"]),
        Server = whereis(beamtalk_workspace_changelog),
        [Said] = beamtalk_test_boot:with_app_env(
            beamtalk_workspace, changelog_append_timeout_ms, 100, fun() ->
                ok = sys:suspend(Server),
                try
                    remove_typed(Name)
                after
                    ok = sys:resume(Server)
                end
            end
        ),
        ?assertMatch({_, _}, binary:match(Said, <<"still declares it">>)),
        ?assertMatch({_, _}, binary:match(Said, <<"could not be dropped">>)),
        ?assertNot(is_protocol(Name)),
        back_after_sync(Project, Path, Name)
    end}.

%% Loading the file by hand settles the removal, and a later sync doesn't mention it.
removed_protocol_loaded_by_hand(#{project := Project, class := Class}) ->
    {"removed protocol, loaded by hand", fun() ->
        Name = "ByHand" ++ Class,
        Path = filename:join([Project, "src", Name ++ ".bt"]),
        ok = file:write_file(Path, protocol_text(Name)),
        [] = sync_warnings(Project),
        [_] = remove_typed(Name),
        {ok, _} = beamtalk_repl_loader_reload:reload_class_file(Path),
        ?assertEqual([], sync_warnings(Project)),
        ok = file:delete(Path),
        gone_after_sync(Project, Name),
        ok = file:write_file(Path, protocol_text(Name)),
        ?assertEqual([], sync_warnings(Project)),
        ?assert(is_protocol(Name))
    end}.

removed_protocol_without_a_file(#{project := Project}) ->
    {"removed protocol without a file", fun() ->
        Name = "Typed" ++ beamtalk_test_unique:id(),
        eval(protocol_text(Name)),
        ?assertEqual([], remove_typed(Name)),
        ?assertEqual([], beamtalk_workspace_changelog:active_entries()),
        ?assertEqual([], sync_warnings(Project)),
        ?assertNot(is_protocol(Name))
    end}.

back_after_sync(Project, Path, Name) ->
    [Back] = sync_warnings(Project),
    ?assertMatch({_, _}, binary:match(Back, <<"is loaded again">>)),
    ?assertMatch({_, _}, binary:match(Back, filename:basename(list_to_binary(Path)))),
    ?assert(is_protocol(Name)).

gone_after_sync(Project, Name) ->
    ?assertEqual([], sync_warnings(Project)),
    ?assertNot(is_protocol(Name)).

protocol_text(Name) ->
    ["Protocol define: ", Name, "\n  name -> String\n\n  shout => 1\n"].

is_protocol(Name) ->
    beamtalk_repl_loader_protocol:is_protocol_name(list_to_binary(Name)).

remove_typed(Name) ->
    {ok, nil, _, Warnings, _} = beamtalk_repl_eval:do_eval(
        Name ++ " removeFromSystem", beamtalk_repl_state:new()
    ),
    [beamtalk_repl_protocol:warning_text(W) || W <- Warnings].

remove_by_op(Name) ->
    {value, Reply} = beamtalk_repl_ops_edit:handle_term(
        <<"remove-class">>, #{<<"class">> => list_to_binary(Name)}, undefined, self()
    ),
    ?assertNot(is_map_key(<<"flushable">>, Reply)),
    [beamtalk_repl_protocol:warning_text(W) || W <- maps:get(<<"warnings">>, Reply)].

%% The checkout of a git dependency lies in the project's directory and is not the
%% project's.
dependency_files_are_never_flushed(#{project := Project, class := Class}) ->
    [
        {"dependency," ++ Edit, fun() ->
            Dep = "Dep" ++ beamtalk_test_unique:id() ++ Class,
            Path = filename:join([Project, "_build", "deps", "dep", "src", Dep ++ ".bt"]),
            ok = filelib:ensure_dir(Path),
            ok = file:write_file(Path, text(Dep, "1")),
            {ok, _} = beamtalk_repl_loader_reload:reload_class_file(Path),
            eval([Dep, Edit]),
            {ok, #{flushed := 0}} = beamtalk_workspace_flush:flush_including_destructive(),
            ?assertEqual({ok, text(Dep, "1")}, file:read_file(Path))
        end}
     || Edit <- [" >> one => 2", " removeFromSystem"]
    ].

sync(Project) ->
    {ok, #{errors := []}} = beamtalk_workspace_project_sync:sync_project(Project, #{}),
    ok.

sync_warnings(Project) ->
    {ok, #{errors := [], warnings := Warnings}} =
        beamtalk_workspace_project_sync:sync_project(Project, #{}),
    Warnings.

text(Class, Answer) ->
    iolist_to_binary(["Value subclass: ", Class, "\n\n  one => ", Answer, "\n"]).

answer(Class) ->
    eval([Class, " new one"]).

eval(Expression) ->
    {ok, Value, _, _, _} = beamtalk_repl_eval:do_eval(
        lists:flatten(Expression), beamtalk_repl_state:new()
    ),
    Value.

%%% The order of a sync (BT-7464)

%% Actors that keep sending to a class while its file and its name change. Not one send raises, and
%% the old name goes in the same sync.
a_renamed_class_is_never_missing(#{project := Project, class := Class} = Ctx) ->
    {"renamed class", fun() ->
        New = "New" ++ Class,
        User = "User" ++ Class,
        write(Ctx, User, asking(User, [Class, " new one"])),
        %% They give the sync some length.
        Others = ["Other" ++ integer_to_list(N) ++ Class || N <- lists:seq(1, 6)],
        [write(Ctx, Other, text(Other, "1")) || Other <- Others],
        sync(Project),
        Actors = [spawn_actor(User) || _ <- [1, 2, 3]],
        Senders = [start_sender(Actor) || Actor <- Actors],
        try
            rename(Ctx, Class, New, "2"),
            write(Ctx, User, asking(User, [New, " new one"])),
            [write(Ctx, Other, text(Other, "2")) || Other <- Others],
            ?assertEqual([], sync_warnings(Project)),
            ?assertNot(exists(Class)),
            [
                begin
                    Answers = stop_sender(Sender),
                    ?assertEqual([1, 2], lists:usort(Answers)),
                    ?assertEqual(Answers, lists:reverse(lists:sort(Answers)))
                end
             || Sender <- Senders
            ]
        after
            [ok = beamtalk_test_proc:stop(Actor) || Actor <- Actors]
        end
    end}.

%% Code names a protocol as it does a class.
a_renamed_protocol_is_never_missing(#{project := Project, class := Class} = Ctx) ->
    {"renamed protocol", fun() ->
        [Old, New, User] = [Prefix ++ Class || Prefix <- ["Old", "New", "User"]],
        Ask = fun(Name) ->
            asking(User, ["(", Class, " conformsTo: #", Name, ") ifTrue: [1] ifFalse: [2]"])
        end,
        write(Ctx, Old, ["Protocol define: ", Old, "\n  one -> Integer\n"]),
        write(Ctx, User, Ask(Old)),
        sync(Project),
        Actor = spawn_actor(User),
        Sender = start_sender(Actor),
        try
            ok = file:delete(path(Ctx, Old)),
            write(Ctx, New, ["Protocol define: ", New, "\n  one -> Integer\n"]),
            write(Ctx, User, Ask(New)),
            ?assertEqual([], sync_warnings(Project)),
            ?assertNot(is_protocol(Old)),
            ?assertEqual([1], lists:usort(stop_sender(Sender)))
        after
            ok = beamtalk_test_proc:stop(Actor)
        end
    end}.

%% The class is still loaded when the file is compiled.
a_file_that_still_names_the_class_is_told(#{project := Project, class := Class} = Ctx) ->
    {"a file that still names the class", fun() ->
        [User, Proto] = [Prefix ++ Class || Prefix <- ["User", "Proto"]],
        write(Ctx, Proto, protocol_text(Proto)),
        write(Ctx, User, text(User, [Class, " new one"])),
        sync(Project),
        ok = file:delete(path(Ctx, Class)),
        write(Ctx, User, text(User, [Class, " new one + 1"])),
        [Warning] = sync_warnings(Project),
        ?assertNotEqual(nomatch, string:find(Warning, Class)),
        ?assertNot(exists(Class)),
        ok = file:delete(path(Ctx, Proto)),
        write(Ctx, User, ["Value subclass: ", User, "\n  uses: ", Proto, "\n\n  one => 1\n"]),
        {ok, #{errors := [_ | _]}} = beamtalk_workspace_project_sync:sync_project(Project, #{})
    end}.

a_failed_load_removes_nothing(#{project := Project, class := Class} = Ctx) ->
    {"a load that fails", fun() ->
        New = "New" ++ Class,
        User = "User" ++ Class,
        write(Ctx, User, asking(User, [Class, " new one"])),
        sync(Project),
        Actor = spawn_actor(User),
        Sender = start_sender(Actor),
        try
            rename(Ctx, Class, New, "2"),
            write(Ctx, User, asking(User, [New, " new one +"])),
            [Stays] = [
                begin
                    {ok, #{errors := [_ | _], warnings := Warnings, deleted_count := 0}} =
                        beamtalk_workspace_project_sync:sync_project(Project, #{}),
                    [W || W <- Warnings, string:find(W, "stays loaded") =/= nomatch]
                end
             || _ <- [first]
            ],
            ?assertMatch([_], Stays),
            ?assert(exists(Class)),
            write(Ctx, User, asking(User, [New, " new one"])),
            {ok, #{errors := [], warnings := [], deleted_count := 1}} =
                beamtalk_workspace_project_sync:sync_project(Project, #{}),
            ?assertNot(exists(Class)),
            ?assertEqual([1, 2], lists:usort(stop_sender(Sender)))
        after
            ok = beamtalk_test_proc:stop(Actor)
        end
    end}.

%% The method began before the sync and names the class at its end.
a_method_that_runs_ends_with_the_old_class(#{project := Project, class := Class} = Ctx) ->
    {"a method that runs", fun() ->
        New = "New" ++ Class,
        User = "User" ++ Class,
        Gate = list_to_atom("gate" ++ Class),
        Text = fun(Name) ->
            text(User, [
                "\n    (Erlang beamtalk_workspace_sync_removal_tests) gate: #",
                atom_to_list(Gate),
                "\n    ",
                Name,
                " new one"
            ])
        end,
        write(Ctx, User, Text(Class)),
        sync(Project),
        true = register(Gate, self()),
        Test = self(),
        Asker = spawn_link(fun() -> Test ! {self(), answer(User)} end),
        InMethod =
            receive
                {at_gate, Pid} -> Pid
            end,
        try
            rename(Ctx, Class, New, "2"),
            write(Ctx, User, Text(New)),
            [Stays] = sync_warnings(Project),
            ?assertNotEqual(nomatch, string:find(Stays, Class ++ " is no longer part")),
            InMethod ! open,
            receive
                {Asker, Answer} -> ?assertEqual(1, Answer)
            end,
            ?assertEqual([], sync_warnings(Project)),
            ?assertNot(exists(Class))
        after
            InMethod ! open,
            unregister(Gate)
        end
    end}.

%% The method ends while the sync waits for it, and has made an actor of the class by then.
an_actor_of_an_old_method_stays(#{project := Project, class := Class} = Ctx) ->
    {"an actor that a method makes during the sync", fun() ->
        Old = "Old" ++ Class,
        User = "User" ++ Class,
        Gate = list_to_atom("gate" ++ Class),
        write(Ctx, Old, asking(Old, "1")),
        write(
            Ctx,
            User,
            text(User, [
                "\n    (Erlang beamtalk_workspace_sync_removal_tests) gate: #",
                atom_to_list(Gate),
                "\n    ",
                Old,
                " spawn"
            ])
        ),
        sync(Project),
        {ok, UserModule} = beamtalk_class_metadata:lookup_module(list_to_atom(User)),
        true = register(Gate, self()),
        Test = self(),
        {Asker, Monitor} = spawn_monitor(fun() -> Test ! {self(), answer(User)} end),
        InMethod =
            receive
                {at_gate, Pid} -> Pid
            end,
        meck:new(beamtalk_repl_loader_support, [passthrough]),
        meck:expect(beamtalk_repl_loader_support, await_old_code_unused, fun(Modules) ->
            erlang:check_old_code(UserModule) andalso (InMethod ! open),
            meck:passthrough([Modules])
        end),
        try
            ok = file:delete(path(Ctx, Old)),
            write(Ctx, User, text(User, "2")),
            [Stays] = sync_warnings(Project),
            ?assertNotEqual(nomatch, string:find(Stays, Old ++ " is no longer part")),
            #beamtalk_object{pid = Actor} =
                receive
                    {Asker, Made} -> Made;
                    {'DOWN', Monitor, process, Asker, Reason} -> error(Reason)
                end,
            ?assertEqual(1, ask(Actor)),
            ok = beamtalk_test_proc:stop(Actor),
            ?assertEqual([], sync_warnings(Project)),
            ?assertNot(exists(Old))
        after
            InMethod ! open,
            meck:unload(beamtalk_repl_loader_support),
            unregister(Gate)
        end
    end}.

%% So a file that still names it is told.
a_superclass_that_two_files_need_no_more_goes(#{project := Project, class := Class} = Ctx) ->
    {"a superclass of a class that two files need", fun() ->
        [Base, Middle, One, Two] = [P ++ Class || P <- ["Base", "Middle", "One", "Two"]],
        Below = fun(Name, Super, Body) ->
            write(Ctx, Name, [Super, " subclass: ", Name, "\n\n  one => ", Body, "\n"])
        end,
        Below(Base, "Object", "1"),
        Below(Middle, Base, "1"),
        Below(One, Middle, "1"),
        Below(Two, Middle, "1"),
        sync(Project),
        ok = file:delete(path(Ctx, Base)),
        Below(Middle, "Object", "2"),
        Below(One, Middle, [Base, " name"]),
        Below(Two, Middle, "2"),
        [Warning] = sync_warnings(Project),
        ?assertNotEqual(nomatch, string:find(Warning, Base)),
        ?assertNot(exists(Base))
    end}.

%% The class of the actor is a dependency's now, and the actor can't change to that one's module.
an_actor_left_in_an_old_module_keeps_what_it_needs(#{project := Project, class := Class} = Ctx) ->
    in_dependency(Ctx, "takes the class of an actor", fun() ->
        User = "User" ++ Class,
        write(Ctx, User, asking(User, [Class, " new one"])),
        sync(Project),
        Actor = spawn_actor(User),
        Sender = start_sender(Actor),
        Stay = fun(Name) ->
            Warnings = sync_warnings(Project),
            ?assertMatch(
                [_], [W || W <- Warnings, string:find(W, Name ++ " is no longer part") =/= nomatch]
            ),
            ?assert(exists(Name))
        end,
        try
            [ok = file:delete(path(Ctx, Name)) || Name <- [User, Class]],
            write_dependency(Ctx, User, asking(User, "2")),
            Stay(Class),
            %% Also in a later sync, when the actor's own file is done with.
            Stay(Class),
            ?assertEqual([1], lists:usort(stop_sender(Sender)))
        after
            ok = beamtalk_test_proc:stop(Actor)
        end,
        ?assertEqual([], sync_warnings(Project)),
        ?assertNot(exists(Class))
    end).

%% It can't be started again, so the warnings don't say so.
a_block_left_in_a_table_is_no_actor(#{project := Project, class := Class} = Ctx) ->
    in_dependency(Ctx, "takes the class of a block", fun() ->
        Maker = "Maker" ++ Class,
        write(Ctx, Maker, ["Object subclass: ", Maker, "\n\n  class one => [:x | x]\n"]),
        sync(Project),
        Table = ets:new(bt7464_blocks, [public]),
        true = ets:insert(Table, {block, eval([Maker, " one"])}),
        [ok = file:delete(path(Ctx, Name)) || Name <- [Maker, Class]],
        write_dependency(Ctx, Maker, ["Object subclass: ", Maker, "\n\n  class one => 2\n"]),
        Warnings = sync_warnings(Project),
        Told = [W || W <- Warnings, string:find(W, "bt7464_blocks") =/= nomatch],
        ?assertMatch([_, _], Told),
        ?assertEqual([], [W || W <- Told, string:find(W, "tart it again") =/= nomatch]),
        ?assert(exists(Class)),
        true = ets:delete(Table),
        ?assertEqual([], sync_warnings(Project)),
        ?assertNot(exists(Class))
    end).

%% The same when the project takes the class from the dependency. An actor beside it is told to.
a_block_of_a_dependency_left_in_a_table_is_no_actor(#{project := Project, class := Class} = Ctx) ->
    in_dependency(Ctx, "loses the class of a block", fun() ->
        [Maker, Runs] = [P ++ Class || P <- ["Maker", "Runs"]],
        MakerText = fun(One) -> ["Object subclass: ", Maker, "\n\n  class one => ", One, "\n"] end,
        write_dependency(Ctx, Maker, MakerText("[:x | x]")),
        write_dependency(Ctx, Runs, asking(Runs, "1")),
        sync(Project),
        Table = ets:new(bt7464_blocks, [public]),
        true = ets:insert(Table, {block, eval([Maker, " one"])}),
        delete_dependency(Ctx, Maker),
        write(Ctx, Maker, MakerText("2")),
        [Block] = [W || W <- sync_warnings(Project), string:find(W, "stays loaded") =/= nomatch],
        ?assertNotEqual(nomatch, string:find(Block, "bt7464_blocks")),
        ?assertEqual(nomatch, string:find(Block, "start it again")),
        Actor = spawn_actor(Runs),
        try
            delete_dependency(Ctx, Runs),
            write(Ctx, Runs, asking(Runs, "2")),
            Warnings = sync_warnings(Project),
            ?assertMatch([_], [W || W <- Warnings, string:find(W, "start it again") =/= nomatch])
        after
            ok = beamtalk_test_proc:stop(Actor),
            true = ets:delete(Table)
        end,
        ?assertEqual([], sync_warnings(Project))
    end).

%% What finds the senders of a method and the references to a class (`beamtalk_xref`) after each way
%% that a sync changes a class.
senders_and_references_follow_a_sync(#{project := Project, class := Class} = Ctx) ->
    in_dependency(Ctx, "changes hands, and its senders are looked for", fun() ->
        [User, Other, New] = [P ++ Class || P <- ["User", "Other", "New"]],
        Sent = list_to_atom("sent" ++ Class),
        Ask = fun(Name, Of) ->
            asking(Name, [Of, " ", atom_to_list(Sent)])
        end,
        Target = fun(Name) ->
            ["Object subclass: ", Name, "\n\n  class ", atom_to_list(Sent), " => 1\n"]
        end,
        Found = fun(Sites) -> lists:sort([atom_to_list(O) || #{owner := O} <- Sites]) end,
        Senders = fun() -> Found(beamtalk_xref:senders_of(Sent)) end,
        References = fun(Name) -> Found(beamtalk_xref:references_to(list_to_atom(Name))) end,
        write(Ctx, Class, Target(Class)),
        write(Ctx, User, Ask(User, Class)),
        write(Ctx, Other, Ask(Other, Class)),
        sync(Project),
        Both = [Other, User],
        ?assertEqual({Both, Both}, {Senders(), References(Class)}),
        %% The one that is sent to is reloaded, then renamed for one of the two.
        write(Ctx, Class, [Target(Class), "\n  class more => 1\n"]),
        sync(Project),
        ?assertEqual({Both, Both}, {Senders(), References(Class)}),
        write(Ctx, New, Target(New)),
        write(Ctx, User, Ask(User, New)),
        sync(Project),
        ?assertEqual({Both, [Other], [User]}, {Senders(), References(Class), References(New)}),
        %% A sender loses the method that sends.
        write(Ctx, User, asking(User, "1")),
        sync(Project),
        ?assertEqual({[Other], [Other], []}, {Senders(), References(Class), References(New)}),
        %% A class moves to another package, first as the one sent to, then as the sender.
        ok = file:delete(path(Ctx, Class)),
        write_dependency(Ctx, Class, [Target(Class), "\n  class more => 1\n"]),
        _ = sync_warnings(Project),
        ?assertEqual(<<"dep">>, package(Class)),
        ?assertEqual({[Other], [Other]}, {Senders(), References(Class)}),
        ok = file:delete(path(Ctx, Other)),
        write_dependency(Ctx, Other, Ask(Other, Class)),
        _ = sync_warnings(Project),
        ?assertEqual(<<"dep">>, package(Other)),
        ?assertEqual({[Other], [Other]}, {Senders(), References(Class)}),
        %% The sender goes.
        delete_dependency(Ctx, Other),
        _ = sync_warnings(Project),
        ?assertNot(exists(Other)),
        ?assertEqual({[], []}, {Senders(), References(Class)})
    end).

%% Called by the methods of the cases above.
gate(Gate) ->
    Gate ! {at_gate, self()},
    receive
        open -> nil
    end.

%% Also a class that is in no file, and while something else stays.
a_protocol_that_moved_reaches_its_users(#{project := Project, class := Class} = Ctx) ->
    {"a protocol that moved, while a class stays", fun() ->
        [Proto, Old, User] = [P ++ Class || P <- ["Proto", "Old", "Prompt"]],
        Text = fun(Answer) ->
            ["Protocol define: ", Proto, "\n  one -> Integer => ", Answer, "\n"]
        end,
        write(Ctx, Proto, Text("1")),
        write(Ctx, Old, asking(Old, "1")),
        sync(Project),
        eval(["Value subclass: ", User, "\n  uses: ", Proto, "\n\n  two => 2"]),
        ?assertEqual(1, answer(User)),
        Actor = spawn_actor(Old),
        try
            [ok = file:delete(path(Ctx, Name)) || Name <- [Old, Proto]],
            write(Ctx, "Moved" ++ Proto, Text("2")),
            [_ | _] = sync_warnings(Project),
            ?assert(exists(Old)),
            ?assertEqual(2, answer(User))
        after
            ok = beamtalk_test_proc:stop(Actor)
        end
    end}.

%% Its senders go on too. As for a class of a dependency.
a_running_actor_keeps_its_class(#{project := Project, class := Class} = Ctx) ->
    {"a running actor", fun() ->
        Old = "Old" ++ Class,
        New = "New" ++ Class,
        write(Ctx, Old, asking(Old, "1")),
        sync(Project),
        Actor = spawn_actor(Old),
        Sender = start_sender(Actor),
        try
            ok = file:delete(path(Ctx, Old)),
            write(Ctx, New, asking(New, "2")),
            [Stays] = sync_warnings(Project),
            ?assertNotEqual(nomatch, string:find(Stays, Old ++ " is no longer part")),
            [Again] = sync_warnings(Project),
            ?assertEqual(Stays, Again),
            ?assertEqual([1], lists:usort(stop_sender(Sender)))
        after
            ok = beamtalk_test_proc:stop(Actor)
        end,
        ?assertEqual([], sync_warnings(Project)),
        ?assertNot(exists(Old))
    end}.

a_value_in_an_actor_keeps_its_class(#{project := Project, class := Class} = Ctx) ->
    {"a value in an actor", fun() ->
        New = "New" ++ Class,
        User = "User" ++ Class,
        Text = [
            "Actor subclass: ",
            User,
            "\n  state: held = nil\n\n  hold: v => self.held := v\n\n  ask => self.held one\n"
        ],
        write(Ctx, User, Text),
        sync(Project),
        Actor = eval([User, " spawn"]),
        _ = beamtalk_actor:sync_send(Actor#beamtalk_object.pid, 'hold:', [eval([Class, " new"])]),
        try
            rename(Ctx, Class, New, "2"),
            [Stays] = sync_warnings(Project),
            ?assertNotEqual(nomatch, string:find(Stays, Class ++ " is no longer part")),
            ?assertEqual(1, ask(Actor))
        after
            ok = beamtalk_test_proc:stop(Actor#beamtalk_object.pid)
        end,
        ?assertEqual([], sync_warnings(Project)),
        ?assertNot(exists(Class))
    end}.

%% The class is in both, before and after.
a_file_that_moved_keeps_its_actors(#{project := Project, class := Class} = Ctx) ->
    {"a file that moved", fun() ->
        User = "User" ++ Class,
        write(Ctx, User, asking(User, [Class, " new one"])),
        sync(Project),
        Actor = spawn_actor(User),
        Sender = start_sender(Actor),
        try
            [
                begin
                    Moved = filename:join([Project, "src", "sub", Name ++ ".bt"]),
                    ok = filelib:ensure_dir(Moved),
                    ok = file:rename(path(Ctx, Name), Moved)
                end
             || Name <- [User, Class]
            ],
            ?assertEqual([], sync_warnings(Project)),
            ?assert(exists(Class)),
            ?assert(exists(User)),
            ?assertEqual([1], lists:usort(stop_sender(Sender)))
        after
            ok = beamtalk_test_proc:stop(Actor)
        end
    end}.

a_superclass_goes_after_its_subclass(#{project := Project, class := Class} = Ctx) ->
    {"a superclass and its subclasses", fun() ->
        Names = ["Aa" ++ Class, "Zz" ++ Class, "Mm" ++ Class],
        [
            write(Ctx, Name, ["Object subclass: ", Name, "\n\n  one => 1\n"])
         || Name <- tl(Names)
        ],
        [Low, High, Middle] = Names,
        write(Ctx, Middle, [High, " subclass: ", Middle, "\n\n  one => 1\n"]),
        write(Ctx, Low, [Middle, " subclass: ", Low, "\n\n  one => 1\n"]),
        sync(Project),
        [ok = file:delete(path(Ctx, Name)) || Name <- Names],
        ?assertEqual([], sync_warnings(Project)),
        ?assertEqual([], [Name || Name <- Names, exists(Name)])
    end}.

a_native_module_is_never_missing(#{project := Project, class := Class} = Ctx) ->
    {"a native module", fun() ->
        User = "User" ++ Class,
        Native = "bt7464_" ++ string:lowercase(Class),
        File = filename:join([Project, "native", Native ++ ".erl"]),
        ok = filelib:ensure_dir(File),
        ok = file:write_file(File, [
            "-module(", Native, ").\n-export([one/0]).\n-spec one() -> integer().\none() -> 1.\n"
        ]),
        write(Ctx, User, asking(User, ["(Erlang ", Native, ") one"])),
        sync(Project),
        with_senders([User], fun() ->
            ok = file:delete(File),
            write(Ctx, User, asking(User, "2 +")),
            {ok, #{errors := [_ | _], warnings := [Stays]}} =
                beamtalk_workspace_project_sync:sync_project(Project, #{}),
            ?assertNotEqual(nomatch, string:find(Stays, Native ++ " is no longer part")),
            write(Ctx, User, asking(User, "2")),
            ?assertEqual([], sync_warnings(Project)),
            ?assertNot(erlang:module_loaded(list_to_atom(Native)))
        end)
    end}.

%% The class moved to a package. It understands what the old one did, so the old code of the project
%% can go on with it.
a_name_that_a_dependency_takes_is_never_missing(#{project := Project, class := Class} = Ctx) ->
    in_dependency(Ctx, "takes a name", fun() ->
        User = "User" ++ Class,
        write(Ctx, User, asking(User, [Class, " new one"])),
        sync(Project),
        with_senders([User], fun() ->
            ok = file:delete(path(Ctx, Class)),
            write_dependency(Ctx, Class, [text(Class, "2"), "\n  two => 2\n"]),
            [Replaced] = sync_warnings(Project),
            ?assertNotEqual(nomatch, string:find(Replaced, "replaced the " ++ Class)),
            ?assertEqual(<<"dep">>, package(Class)),
            ?assertEqual([], sync_warnings(Project))
        end)
    end).

a_name_that_differs_in_a_dependency_is_refused(#{project := Project, class := Class} = Ctx) ->
    in_dependency(Ctx, "takes a name for something else", fun() ->
        New = "New" ++ Class,
        User = "User" ++ Class,
        write(Ctx, User, asking(User, [Class, " new one"])),
        sync(Project),
        Other = ["Value subclass: ", Class, "\n\n  two => 2\n"],
        Answers = with_senders([User], fun() ->
            rename(Ctx, Class, New, "2"),
            write(Ctx, User, asking(User, [New, " new one"])),
            write_dependency(Ctx, Class, Other),
            {error, #beamtalk_error{message = Message, hint = Hint}} =
                beamtalk_workspace_project_sync:sync_project(Project, #{}),
            Says = fun(Text, Part) ->
                ?assertNotEqual(nomatch, string:find(beamtalk_error:render_text(Text), Part))
            end,
            Says(Message, "it has no one"),
            Says(Hint, "sync again"),
            ?assertEqual(undefined, package(Class)),
            ?assertNot(exists(New)),
            %% The two steps of the hint.
            delete_dependency(Ctx, Class),
            ?assertEqual([], sync_warnings(Project)),
            ?assertNot(exists(Class)),
            write_dependency(Ctx, Class, Other),
            ?assertEqual([], sync_warnings(Project)),
            ?assertEqual(<<"dep">>, package(Class))
        end),
        ?assertEqual([1, 2], Answers)
    end).

a_class_of_a_dependency_goes_after_the_project(#{project := Project, class := Class} = Ctx) ->
    in_dependency(Ctx, "loses a class", fun() ->
        User = "User" ++ Class,
        Dep = "Dep" ++ Class,
        write_dependency(Ctx, Dep, text(Dep, "0")),
        write(Ctx, User, asking(User, [Dep, " new one"])),
        sync(Project),
        Answers = with_senders([User], fun() ->
            delete_dependency(Ctx, Dep),
            write(Ctx, User, asking(User, [Class, " new one +"])),
            {ok, #{errors := [_ | _], warnings := [Stays]}} =
                beamtalk_workspace_project_sync:sync_project(Project, #{}),
            ?assertNotEqual(
                nomatch, string:find(Stays, Dep ++ " is no longer part of dependency 'dep'")
            ),
            ?assert(exists(Dep)),
            write(Ctx, User, asking(User, [Class, " new one"])),
            ?assertEqual([], sync_warnings(Project)),
            ?assertNot(exists(Dep))
        end),
        ?assertEqual([0, 1], Answers)
    end).

a_name_that_the_project_takes_is_never_missing(#{project := Project, class := Class} = Ctx) ->
    in_dependency(Ctx, "gives a name away", fun() ->
        User = "User" ++ Class,
        Dep = "Dep" ++ Class,
        write_dependency(Ctx, Dep, text(Dep, "1")),
        write(Ctx, User, asking(User, [Dep, " new one"])),
        sync(Project),
        Answers = with_senders([User], fun() ->
            delete_dependency(Ctx, Dep),
            write(Ctx, Dep, text(Dep, "2")),
            ?assertEqual([], sync_warnings(Project)),
            ?assertEqual(undefined, package(Dep))
        end),
        ?assertEqual([1, 2], Answers)
    end).

%% Runs `Test` while senders ask an actor of each of `Classes`. Answers what came back, each answer
%% once.
with_senders(Classes, Test) ->
    Actors = [spawn_actor(Class) || Class <- Classes],
    Senders = [start_sender(Actor) || Actor <- Actors],
    try
        Test(),
        lists:usort(lists:append([stop_sender(Sender) || Sender <- Senders]))
    after
        [ok = beamtalk_test_proc:stop(Actor) || Actor <- Actors]
    end.

%% A case with the dependency `dep`, which has one class at the start. `write_dependency/3` is what
%% `beamtalk deps build` does.
in_dependency(#{project := Project} = Ctx, Title, Test) ->
    {setup,
        fun() ->
            Owner = beamtalk_test_proc:table_owner(
                fun beamtalk_workspace_dependency_sync:ensure_table/0
            ),
            meck:new(beamtalk_compiler, [passthrough]),
            meck:expect(beamtalk_compiler, dependency_state, fun(_) ->
                Dependency = #{name => <<"dep">>, native_modules => []},
                {ok, #{current => true, dependencies => [Dependency], packages => []}}
            end),
            write_dependency(Ctx, "Kept", text("Bt7464Kept", "1")),
            [] = beamtalk_workspace_bootstrap:activate_dependency_modules(Project),
            Owner
        end,
        fun(Owner) ->
            meck:unload(),
            ModToClass = beamtalk_workspace_module_removal:module_to_class_name_map(),
            [
                begin
                    beamtalk_workspace_module_removal:remove_class(M, ModToClass),
                    beamtalk_test_module:unload(M)
                end
             || {M, _} <- code:all_loaded(), lists:prefix("bt@dep@", atom_to_list(M))
            ],
            ok = beamtalk_test_proc:kill_and_wait(Owner)
        end,
        {"a dependency that " ++ Title, Test}}.

write_dependency(#{project := Project}, Name, Text) ->
    Source = filename:join([Project, "_build", "deps", "dep", "src", Name ++ ".bt"]),
    ok = filelib:ensure_dir(Source),
    ok = file:write_file(Source, Text),
    File = dependency_beam(Project, Name),
    ok = filelib:ensure_dir(File),
    {ok, Binary, _, _} = beamtalk_repl_compiler:compile_file(
        binary_to_list(iolist_to_binary(Text)),
        Source,
        false,
        list_to_binary(filename:basename(File, ".beam"))
    ),
    ok = file:write_file(File, Binary).

delete_dependency(#{project := Project}, Name) ->
    ok = file:delete(dependency_beam(Project, Name)).

dependency_beam(Project, Name) ->
    Module = "bt@dep@" ++ string:lowercase(Name),
    filename:join([Project, "_build", "deps", "dep", "ebin", Module ++ ".beam"]).

%% `undefined` is the project here.
package(Class) ->
    {ok, Module} = beamtalk_class_metadata:lookup_module(list_to_atom(Class)),
    beamtalk_module_name:package_of(Module).

path(#{project := Project}, Name) ->
    filename:join([Project, "src", Name ++ ".bt"]).

write(Ctx, Name, Text) ->
    ok = file:write_file(path(Ctx, Name), Text).

rename(Ctx, Old, New, Answer) ->
    ok = file:delete(path(Ctx, Old)),
    write(Ctx, New, text(New, Answer)).

exists(Class) ->
    beamtalk_class_registry:class_exists(list_to_atom(Class)).

%% An actor class whose `ask` answers `Body`.
asking(Class, Body) ->
    iolist_to_binary(["Actor subclass: ", Class, "\n\n  ask => ", Body, "\n"]).

spawn_actor(Class) ->
    #beamtalk_object{} = Actor = eval([Class, " spawn"]),
    Actor#beamtalk_object.pid.

ask(#beamtalk_object{pid = Pid}) ->
    ask(Pid);
ask(Pid) ->
    beamtalk_actor:sync_send(Pid, ask, []).

%% A process that sends `ask` to the actor again and again. `stop_sender/1` answers what came back,
%% the last one first, and fails when a send raised.
start_sender(Actor) ->
    Test = self(),
    Sender = spawn(fun() -> send_on(Actor, Test, [ask(Actor)]) end),
    {Sender, monitor(process, Sender)}.

send_on(Actor, Test, Answers) ->
    receive
        {stop, Test} -> Test ! {self(), [ask(Actor) | Answers]}
    after 0 ->
        send_on(Actor, Test, [ask(Actor) | Answers])
    end.

stop_sender({Sender, Monitor}) ->
    Sender ! {stop, self()},
    receive
        {Sender, Answers} ->
            true = demonitor(Monitor, [flush]),
            Answers;
        {'DOWN', Monitor, process, Sender, Reason} ->
            error({a_send_raised, Reason})
    end.
