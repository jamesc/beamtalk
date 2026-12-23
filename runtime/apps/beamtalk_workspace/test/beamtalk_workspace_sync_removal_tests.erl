%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_sync_removal_tests).

-moduledoc """
What the ChangeLog and the files look like after a sync takes away a class whose file
is gone (BT-6970): the user removed nothing in the workspace, so nothing is recorded,
no flush deletes anything, and an edit that is not written yet stays pending.
The same for the classes of a dependency below the project's `_build`.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

sync_removal_test_() ->
    {setup, fun suite_setup/0, fun suite_teardown/1,
        {foreach, fun case_setup/0, fun case_teardown/1, [
            fun deleted_file_is_not_recorded/1,
            fun pending_edit_outlives_its_file/1,
            fun missing_file_holds_up_no_other/1,
            fun removal_by_the_user_is_recorded/1,
            fun dependency_files_are_never_flushed/1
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
    {WorkspaceId, _Home, _OldHome} = Handle = beamtalk_test_fs:start_changelog_workspace(),
    Project = beamtalk_test_fs:tmp_dir("sync_removal"),
    ok = beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    {ok, _} = beamtalk_workspace_meta:start_link(#{
        workspace_id => WorkspaceId,
        project_path => list_to_binary(Project),
        created_at => erlang:system_time(second)
    }),
    Class = "Synced" ++ beamtalk_test_unique:id(),
    Path = filename:join([Project, "src", Class ++ ".bt"]),
    ok = filelib:ensure_dir(Path),
    ok = file:write_file(
        filename:join(Project, "beamtalk.toml"), <<"[package]\nname = \"bt6970\"\n">>
    ),
    ok = file:write_file(Path, text(Class, "1")),
    sync(Project),
    ?assertEqual(1, answer(Class)),
    #{handle => Handle, project => Project, class => Class, path => Path}.

case_teardown(#{handle := Handle, project := Project}) ->
    ok = beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    ok = beamtalk_test_fs:stop_changelog_workspace(Handle),
    beamtalk_test_fs:rm_rf(Project).

%% The file comes back (`git checkout`) and is synced: an entry of the removal would have
%% the next flush delete it.
deleted_file_is_not_recorded(#{project := Project, class := Class, path := Path}) ->
    {"deleted file", fun() ->
        ok = file:delete(Path),
        sync(Project),
        ?assertEqual(undefined, beamtalk_class_registry:whereis_class(list_to_atom(Class))),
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

removal_by_the_user_is_recorded(#{class := Class, path := Path}) ->
    {"removal by the user", fun() ->
        eval([Class, " removeFromSystem"]),
        ?assertMatch([_], beamtalk_workspace_changelog:active_entries()),
        {ok, #{flushed := 1}} = beamtalk_workspace_flush:flush_including_destructive(),
        ?assertNot(filelib:is_file(Path))
    end}.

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

text(Class, Answer) ->
    iolist_to_binary(["Value subclass: ", Class, "\n\n  one => ", Answer, "\n"]).

answer(Class) ->
    eval([Class, " new one"]).

eval(Expression) ->
    {ok, Value, _, _, _} = beamtalk_repl_eval:do_eval(
        lists:flatten(Expression), beamtalk_repl_state:new()
    ),
    Value.
