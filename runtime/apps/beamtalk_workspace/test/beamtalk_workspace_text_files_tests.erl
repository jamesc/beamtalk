%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_text_files_tests).

%%% **DDD Context:** Workspace Context

-moduledoc """
EUnit tests for the files of the project that aren't code (BT-7490): `read-file` and
`save-file`, their entry in the ChangeLog, what a flush writes, the undo, and which files
are closed.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("kernel/include/file.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-define(PERSON, [read, change, save]).
-define(AGENT, [read, change]).
-define(LOG, beamtalk_workspace_changelog).

files_test_() ->
    {setup, fun beamtalk_edited_project:setup/0, fun beamtalk_edited_project:cleanup/1, fun(Ctx) ->
        [
            {Name, fun() -> in_folder(Ctx, Test) end}
         || {Name, Test} <- [
                {"a change waits for the save", fun waits_for_the_save/1},
                {"a new file", fun new_file/1},
                {"one passage", fun one_passage/1},
                {"an edit needs the version that it started from", fun needs_the_version/1},
                {"a change from outside is a conflict", fun changed_outside/1},
                {"also after a second edit", fun changed_outside_between/1},
                {"deleted or made outside", fun deleted_or_made_outside/1},
                {"closed since the change", fun closed_since/1},
                {"the same text outside", fun same_text_outside/1},
                {"undo of one question", fun undo_of_a_set/1},
                {"undo leaves what somebody changed after it", fun undo_leaves_a_later_one/1},
                {"a file can't be put back", fun not_put_back/1},
                {"revert: takes the whole file back", fun revert_the_entry/1},
                {"code and files are saved together", fun saved_with_code/1},
                {"the files of a save are answered without it", fun not_an_unsaved_code_file/1},
                {"one file alone", fun one_file_alone/1},
                {"autoflush waits for the agent's", fun autoflush_waits/1},
                {"also when the person changed the same file", fun autoflush_waits_for_a_part/1},
                {"a file in conflict holds up no other", fun others_are_saved/1},
                {"nor one that another file of the save closes", fun closed_by_the_save/1},
                {"nor the removal of a class", fun class_goes_beside_a_conflict/1},
                {"dirty methods have no files", fun not_a_dirty_method/1},
                {"what is not text", fun not_text/1},
                {"names that are closed", fun closed_names/1},
                {"what belongs to Beamtalk, in the home folder", fun own_folder/1},
                {"paths that aren't one of the project", fun bad_paths/1},
                {"links", fun links/1},
                {"what Git ignores", fun ignored_by_git/1},
                {"a broken repository", fun broken_repository/1},
                {"a path that is too long", fun long_paths/1},
                {"two new files that can't both be", fun new_files_that_clash/1},
                {"the list never shows what is on disk", fun shown_from_the_change/1},
                {"a link in the file's place says nothing", fun link_since_the_change/1},
                {"changed while others are saved", fun changed_during_the_save/1},
                {"an Observer reads none", fun not_for_observers/1}
            ]
        ]
    end}.

waits_for_the_save(Ctx) ->
    write(Ctx, "README.md", <<"one\ntwo\n">>),
    #{<<"text">> := <<"one\ntwo\n">>, <<"unsaved">> := false} = read(<<"README.md">>),
    save(?AGENT, <<"README.md">>, <<"one\n2\n">>),
    ?assertEqual(<<"one\ntwo\n">>, disk(Ctx, "README.md")),
    ?assertMatch(#{<<"text">> := <<"one\n2\n">>, <<"unsaved">> := true}, read(<<"README.md">>)),
    ?assertEqual([<<"README.md">>], beamtalk_workspace_text_files:waiting()),
    [Row] = rows(),
    ?assertMatch(
        #{
            <<"kind">> := <<"file">>,
            <<"file">> := <<"README.md">>,
            <<"className">> := null,
            <<"selector">> := null,
            <<"clean">> := false,
            <<"diff">> := <<"  one\n- two\n+ 2\n">>
        },
        Row
    ),
    ?assertMatch(#{conflicts := [], flushed := 1}, flush()),
    ?assertEqual(<<"one\n2\n">>, disk(Ctx, "README.md")),
    ?assertEqual([], beamtalk_workspace_text_files:waiting()),
    ?assertMatch(#{<<"unsaved">> := false}, read(<<"README.md">>)).

new_file(Ctx) ->
    {error, #beamtalk_error{kind = file_not_found}} = request(<<"read-file">>, #{
        path => <<"docs/new.md">>
    }),
    save(?AGENT, <<"docs/new.md">>, <<"new\n">>),
    ?assertMatch(#{<<"text">> := <<"new\n">>}, read(<<"docs/new.md">>)),
    ?assertMatch([#{<<"diff">> := <<"+ new\n">>}], rows()),
    ?assertMatch(#{conflicts := []}, flush()),
    ?assertEqual(<<"new\n">>, disk(Ctx, "docs/new.md")).

one_passage(Ctx) ->
    write(Ctx, "guide.md", <<"a b\nc b\n">>),
    #{<<"version">> := Version} = read(<<"guide.md">>),
    Replace = fun(Old) ->
        request(<<"save-file">>, #{
            path => <<"guide.md">>, old_text => Old, new_text => <<"x">>, base_version => Version
        })
    end,
    refused(invalid_argument, <<"isn't in guide.md">>, Replace(<<"z">>)),
    refused(invalid_argument, <<"2 times">>, Replace(<<"b">>)),
    refused(invalid_argument, <<"needs the file's new text">>, Replace(<<>>)),
    ?assertMatch({value, #{<<"unsaved">> := true}}, Replace(<<"c b">>)),
    ?assertMatch(#{<<"text">> := <<"a b\nx\n">>}, read(<<"guide.md">>)).

needs_the_version(Ctx) ->
    write(Ctx, "guide.md", <<"one\n">>),
    Save = fun(Path, More) ->
        request(<<"save-file">>, More#{path => Path, text => <<"mine\n">>})
    end,
    refused(stale_edit, <<"exists">>, Save(<<"guide.md">>, #{})),
    refused(stale_edit, <<"has changed">>, Save(<<"guide.md">>, #{base_version => <<"0">>})),
    refused(stale_edit, <<"isn't there">>, Save(<<"gone.md">>, #{base_version => <<"0">>})),
    %% An unsaved edit counts too.
    #{<<"version">> := Old} = read(<<"guide.md">>),
    save(?PERSON, <<"guide.md">>, <<"yours\n">>),
    refused(stale_edit, <<"has changed">>, Save(<<"guide.md">>, #{base_version => Old})),
    ?assertMatch([_], rows()).

changed_outside(Ctx) ->
    write(Ctx, "guide.md", <<"one\n">>),
    save(?AGENT, <<"guide.md">>, <<"mine\n">>),
    %% A space at the end counts as well.
    write(Ctx, "guide.md", <<"one \n">>),
    ?assertMatch(#{conflicts := [#{reason := <<"external_edit">>}], flushed := 0}, flush()),
    ?assertEqual(<<"one \n">>, disk(Ctx, "guide.md")).

changed_outside_between(Ctx) ->
    write(Ctx, "guide.md", <<"one\n">>),
    save(?AGENT, <<"guide.md">>, <<"mine\n">>),
    write(Ctx, "guide.md", <<"theirs\n">>),
    save(?AGENT, <<"guide.md">>, <<"mine, longer\n">>),
    ?assertMatch(#{conflicts := [#{reason := <<"external_edit">>}]}, flush()),
    ?assertEqual(<<"theirs\n">>, disk(Ctx, "guide.md")).

deleted_or_made_outside(Ctx) ->
    write(Ctx, "guide.md", <<"one\n">>),
    save(?AGENT, <<"guide.md">>, <<"mine\n">>),
    save(?AGENT, <<"new.md">>, <<"mine\n">>),
    ok = file:delete(path(Ctx, "guide.md")),
    write(Ctx, "new.md", <<"theirs\n">>),
    #{conflicts := Conflicts} = flush(),
    ?assertEqual(
        [<<"external_edit">>, <<"external_edit">>], [R || #{reason := R} <- Conflicts]
    ),
    ?assertNot(filelib:is_file(path(Ctx, "guide.md"))),
    ?assertEqual(<<"theirs\n">>, disk(Ctx, "new.md")).

closed_since(Ctx) ->
    write(Ctx, "guide.md", <<"one\n">>),
    write(Ctx, "other.md", <<"one\n">>),
    save(?AGENT, <<"guide.md">>, <<"mine\n">>),
    ok = file:delete(path(Ctx, "guide.md")),
    case file:make_symlink(path(Ctx, "other.md"), path(Ctx, "guide.md")) of
        ok ->
            ?assertMatch(#{conflicts := [#{reason := <<"file_closed">>}]}, flush()),
            ?assertEqual(<<"one\n">>, disk(Ctx, "other.md"));
        %% Windows without the right to make links.
        {error, _} ->
            ok
    end.

same_text_outside(Ctx) ->
    write(Ctx, "guide.md", <<"one\n">>),
    save(?AGENT, <<"guide.md">>, <<"mine\n">>),
    write(Ctx, "guide.md", <<"mine\n">>),
    ?assertMatch([#{<<"clean">> := true}], rows()),
    ?assertEqual([], beamtalk_workspace_text_files:waiting()),
    %% From here on that text is the one to go by.
    save(?AGENT, <<"guide.md">>, <<"mine, longer\n">>),
    ?assertMatch(#{conflicts := []}, flush()),
    ?assertEqual(<<"mine, longer\n">>, disk(Ctx, "guide.md")).

undo_of_a_set(Ctx) ->
    write(Ctx, "guide.md", <<"one\n">>),
    save(?PERSON, <<"guide.md">>, <<"yours\n">>),
    save(?AGENT, <<"guide.md">>, <<"mine\n">>),
    save(?AGENT, <<"guide.md">>, <<"mine, longer\n">>),
    [_, Second, Third] = seqs(),
    ?assertMatch({value, #{<<"reverted">> := 2, <<"left">> := []}}, undo([Second, Third])),
    ?assertMatch(#{<<"text">> := <<"yours\n">>}, read(<<"guide.md">>)),
    ?assertMatch(#{conflicts := []}, flush()),
    ?assertEqual(<<"yours\n">>, disk(Ctx, "guide.md")).

undo_leaves_a_later_one(Ctx) ->
    write(Ctx, "guide.md", <<"one\n">>),
    save(?AGENT, <<"guide.md">>, <<"mine\n">>),
    save(?AGENT, <<"other.md">>, <<"mine\n">>),
    save(?PERSON, <<"guide.md">>, <<"yours\n">>),
    [First, Other, _] = seqs(),
    {value, Answer} = undo([First, Other]),
    ?assertMatch(
        #{
            <<"reverted">> := 1,
            <<"left">> := [
                #{
                    <<"class">> := null,
                    <<"selector">> := null,
                    <<"file">> := <<"guide.md">>,
                    <<"reason">> := <<"the file was changed after it">>
                }
            ]
        },
        Answer
    ),
    ?assertMatch(#{<<"text">> := <<"yours\n">>}, read(<<"guide.md">>)).

revert_the_entry(Ctx) ->
    write(Ctx, "guide.md", <<"one\n">>),
    save(?AGENT, <<"guide.md">>, <<"mine\n">>),
    save(?PERSON, <<"guide.md">>, <<"yours\n">>),
    [_, Newest] = beamtalk_workspace_changelog_views:change_entries(),
    ?assertEqual(nil, beamtalk_workspace_revert:changeLogRevert(Newest)),
    ?assertMatch(
        #{<<"text">> := <<"one\n">>, <<"unsaved">> := false}, read(<<"guide.md">>)
    ),
    ?assertError(
        #{error := #beamtalk_error{}}, beamtalk_workspace_revert:changeLogRevert(Newest)
    ).

not_put_back(Ctx) ->
    write(Ctx, "guide.md", <<"one\n">>),
    save(?AGENT, <<"guide.md">>, <<"mine\n">>),
    Seqs = seqs(),
    {value, #{<<"left">> := []}} = undo(Seqs),
    ?assertMatch(
        {value, #{<<"put_back">> := 0, <<"left">> := [#{<<"file">> := <<"guide.md">>}]}},
        request(<<"put-back-entries">>, #{seqs => Seqs})
    ),
    ?assertMatch(#{<<"text">> := <<"one\n">>}, read(<<"guide.md">>)).

saved_with_code(Ctx) ->
    write(Ctx, "guide.md", <<"one\n">>),
    load(Ctx, <<"FileKindDemo">>),
    {value, _} = request(<<"save-method">>, #{
        class => <<"FileKindDemo">>, selector => <<"v">>, source => <<"v => 2">>
    }),
    save(?PERSON, <<"guide.md">>, <<"mine\n">>),
    ?assertMatch(#{conflicts := [], flushed := 2}, flush()),
    ?assertEqual(<<"mine\n">>, disk(Ctx, "guide.md")),
    ?assertNotEqual(nomatch, binary:match(disk(Ctx, "FileKindDemo.bt"), <<"v => 2">>)).

load(Ctx, Class) ->
    File = <<Class/binary, ".bt">>,
    write(Ctx, binary_to_list(File), <<"Value subclass: ", Class/binary, "\n  v => 1\n">>),
    {ok, _, _, _} = beamtalk_edited_project:request(?PERSON, self(), <<"load-path">>, #{
        path => unicode:characters_to_binary(path(Ctx, binary_to_list(File)))
    }),
    ok.

%% `unsaved-files` answers whole texts to a client that may only read.
not_an_unsaved_code_file(Ctx) ->
    write(Ctx, "FileKindUnsaved.bt", <<"Value subclass: FileKindUnsaved\n  v => 1\n">>),
    {ok, _, _, _} = beamtalk_edited_project:request(?PERSON, self(), <<"load-path">>, #{
        path => unicode:characters_to_binary(path(Ctx, "FileKindUnsaved.bt"))
    }),
    {value, _} = request(<<"save-method">>, #{
        class => <<"FileKindUnsaved">>, selector => <<"v">>, source => <<"v => 2">>
    }),
    save(?PERSON, <<"guide.md">>, <<"mine\n">>),
    {value, #{<<"files">> := [#{<<"path">> := Path}]}} =
        beamtalk_edited_project:request([read], self(), <<"unsaved-files">>, #{}),
    ?assertEqual(<<"FileKindUnsaved.bt">>, filename:basename(Path)).

one_file_alone(Ctx) ->
    save(?PERSON, <<"a.md">>, <<"a\n">>),
    save(?PERSON, <<"b.md">>, <<"b\n">>),
    {value, _} = request(<<"flush">>, #{file => unicode:characters_to_binary(path(Ctx, "a.md"))}),
    ?assertEqual(<<"a\n">>, disk(Ctx, "a.md")),
    ?assertEqual([<<"b.md">>], beamtalk_workspace_text_files:waiting()),
    save(?PERSON, <<"c.md">>, <<"c\n">>),
    %% By its path in the project, too.
    ?assertMatch({value, #{<<"flushed">> := 1}}, request(<<"flush">>, #{file => <<"c.md">>})),
    ?assertEqual(<<"c\n">>, disk(Ctx, "c.md")),
    ?assertEqual([<<"b.md">>], beamtalk_workspace_text_files:waiting()).

autoflush_waits(Ctx) ->
    ok = beamtalk_workspace_meta:set_setting(autoflush, true),
    write(Ctx, "guide.md", <<"one\n">>),
    save(?AGENT, <<"guide.md">>, <<"mine\n">>),
    ?assertMatch([#{<<"holdsAutoflush">> := true}], rows()),
    save(?PERSON, <<"b.md">>, <<"b\n">>),
    ?assertEqual(<<"one\n">>, disk(Ctx, "guide.md")),
    [First | _] = seqs(),
    {value, _} = undo([First]),
    save(?PERSON, <<"c.md">>, <<"c\n">>),
    ?assertEqual(<<"b\n">>, disk(Ctx, "b.md")),
    ?assertEqual(<<"c\n">>, disk(Ctx, "c.md")).

%% The person's text has the agent's part in it, which nobody has saved.
autoflush_waits_for_a_part(Ctx) ->
    ok = beamtalk_workspace_meta:set_setting(autoflush, true),
    write(Ctx, "guide.md", <<"one\ntwo\n">>),
    save(?AGENT, <<"guide.md">>, <<"mine\ntwo\n">>),
    save(?PERSON, <<"guide.md">>, <<"mine\n2\n">>),
    ?assertEqual(<<"one\ntwo\n">>, disk(Ctx, "guide.md")),
    ?assertEqual([true], [
        Holds
     || #{<<"holdsAutoflush">> := Holds, <<"shadowed">> := false} <- rows()
    ]),
    ?assertMatch(#{conflicts := [], flushed := 1}, flush()),
    save(?PERSON, <<"guide.md">>, <<"yours\n">>),
    ?assertEqual(<<"yours\n">>, disk(Ctx, "guide.md")).

%% One that can't be written is told, and holds up nothing else.
others_are_saved(Ctx) ->
    write(Ctx, "guide.md", <<"one\n">>),
    save(?AGENT, <<"guide.md">>, <<"mine\n">>),
    save(?AGENT, <<"b.md">>, <<"b\n">>),
    write(Ctx, "guide.md", <<"changed\n">>),
    ?assertMatch(#{conflicts := [#{reason := <<"external_edit">>}], flushed := 1}, flush()),
    ?assertEqual(<<"changed\n">>, disk(Ctx, "guide.md")),
    ?assertEqual(<<"b\n">>, disk(Ctx, "b.md")),
    ?assertEqual([<<"guide.md">>], beamtalk_workspace_text_files:waiting()).

closed_by_the_save(#{folder := Folder} = Ctx) ->
    "" = os:cmd("git -C \"" ++ Folder ++ "\" init -q"),
    load(Ctx, <<"FileKindLater">>),
    save(?AGENT, <<".gitignore">>, <<"notes/\n">>),
    save(?AGENT, <<"notes/a.md">>, <<"a\n">>),
    {value, _} = request(<<"save-method">>, #{
        class => <<"FileKindLater">>, selector => <<"v">>, source => <<"v => 2">>
    }),
    ?assertMatch(
        #{conflicts := [#{reason := <<"file_closed">>}], flushed := 2, skipped := []}, flush()
    ),
    ?assertNotEqual(nomatch, binary:match(disk(Ctx, "FileKindLater.bt"), <<"v => 2">>)),
    ?assertEqual([<<"notes/a.md">>], beamtalk_workspace_text_files:waiting()),
    %% Nothing of it is left on disk.
    ?assertEqual([], filelib:wildcard(path(Ctx, "notes/*"))).

class_goes_beside_a_conflict(Ctx) ->
    load(Ctx, <<"FileKindGone">>),
    write(Ctx, "guide.md", <<"one\n">>),
    save(?AGENT, <<"guide.md">>, <<"mine\n">>),
    write(Ctx, "guide.md", <<"theirs\n">>),
    {value, _} = request(<<"remove-class">>, #{class => <<"FileKindGone">>}),
    {ok, Summary} = beamtalk_workspace_flush:flush_including_destructive(),
    ?assertMatch(
        #{conflicts := [#{reason := <<"external_edit">>}], removedClasses := 1}, Summary
    ),
    ?assertNot(filelib:is_file(path(Ctx, "FileKindGone.bt"))),
    ?assertEqual(<<"theirs\n">>, disk(Ctx, "guide.md")).

not_a_dirty_method(_Ctx) ->
    save(?AGENT, <<"guide.md">>, <<"mine\n">>),
    ?assertEqual(#{}, beamtalk_workspace_changelog_views:dirtyMethods()).

not_text(Ctx) ->
    write(Ctx, "a.md", <<255, 254>>),
    write(Ctx, "b.md", <<"a", 0, "b">>),
    write(Ctx, "c.md", binary:copy(<<"x">>, 1048577)),
    [
        refused(invalid_argument, Part, request(<<"read-file">>, #{path => Path}))
     || {Path, Part} <- [
            {<<"a.md">>, <<"UTF-8">>}, {<<"b.md">>, <<"UTF-8">>}, {<<"c.md">>, <<"1 MB">>}
        ]
    ],
    [
        refused(
            invalid_argument, Part, request(<<"save-file">>, #{path => <<"new.md">>, text => Text})
        )
     || {Text, Part} <- [
            {<<255>>, <<"UTF-8">>},
            {<<0>>, <<"UTF-8">>},
            {binary:copy(<<"x">>, 1048577), <<"1 MB">>}
        ]
    ],
    ?assertEqual([], rows()).

%% Reading and changing go through the same check, so each path is tried with both.
closed_names(Ctx) ->
    #{<<"closed">> := Keys, <<"open">> := Open} = conformance(),
    Closed =
        Keys ++
            [
                <<".git/config">>,
                <<".GIT/config">>,
                <<"sub/.git/hooks/pre-commit">>,
                <<".git">>,
                <<"_build/a.md">>,
                <<"_BUILD/a.md">>,
                <<"src/a.bt">>,
                <<"src/a.BT">>,
                <<"native/a.erl">>,
                <<"native/a.hrl">>,
                <<"src/New.bt/x.md">>,
                %% The Kelvin sign is another k, and these letters are the wide ones.
                <<"a.\x{212A}ey"/utf8>>,
                <<".\x{FF45}nv"/utf8>>
            ],
    [closed(Path) || Path <- Closed],
    [write(Ctx, binary_to_list(P), <<"x">>) || P <- [<<"README.md">>, <<"id_rsa.pub">>]],
    [save(?AGENT, Path, <<"mine\n">>) || Path <- Open],
    ?assertEqual(length(Open), length(beamtalk_workspace_text_files:waiting())).

own_folder(_Ctx) ->
    [closed(P) || P <- [<<".beamtalk/ide.toml">>, <<".beamtalk/workspaces/a/changes/a.md">>]].

bad_paths(_Ctx) ->
    [
        refused(invalid_argument, <<"not the path of a file in the project">>, Result)
     || Path <- [
            <<"/etc/hosts">>,
            <<"../a.md">>,
            <<"docs/../../a.md">>,
            <<".">>,
            <<"docs\\a.md">>,
            <<"C:/a.md">>,
            <<"README.md::$DATA">>,
            <<".git./config">>,
            <<".env ">>,
            <<"a", 0, ".md">>,
            <<"a\n.md">>,
            <<".g\x{200C}it/config"/utf8>>,
            <<"a\x{202E}dm.sh"/utf8>>,
            <<255>>
        ],
        Result <- both(Path)
    ].

links(Ctx) ->
    Outside = filename:dirname(path(Ctx, "x")) ++ "-elsewhere",
    write(Ctx, "docs/a.md", <<"a\n">>),
    write(Ctx, "secret/.env", <<"KEY=1\n">>),
    Links = [
        {path(Ctx, "docs"), "linked", <<"linked/a.md">>},
        {path(Ctx, "secret/.env"), "notes.md", <<"notes.md">>},
        {path(Ctx, "docs/a.md"), "a.md", <<"a.md">>},
        {path(Ctx, "nowhere.md"), "b.md", <<"b.md">>}
    ],
    case [ok || {To, From, _} <- Links, file:make_symlink(To, path(Ctx, From)) =:= ok] of
        [_, _, _, _] ->
            [closed(Path) || {_, _, Path} <- Links],
            ok = filelib:ensure_path(Outside),
            ok = file:make_symlink(Outside, path(Ctx, "out")),
            [
                refused(invalid_argument, <<"in the project">>, Result)
             || Result <- both(<<"out/a.md">>)
            ],
            ok = file:del_dir(Outside);
        %% Windows without the right to make links.
        _ ->
            ok
    end,
    [closed(<<"docs">>), closed(<<"docs/a.md/b.md">>)].

ignored_by_git(#{folder := Folder} = Ctx) ->
    write(Ctx, "tracked.log", <<"kept\n">>),
    [
        "" = os:cmd("git -C \"" ++ Folder ++ "\" " ++ Args)
     || Args <- ["init -q", "add tracked.log"]
    ],
    write(Ctx, "ap.log", <<"kept\n">>),
    "" = os:cmd("git -C \"" ++ Folder ++ "\" add ap.log"),
    write(Ctx, ".gitignore", <<"*.log\nprivate/\n">>),
    [closed(Path) || Path <- [<<"a.log">>, <<"docs/a.log">>, <<"private/a.md">>]],
    %% A name that would be a pattern for one that is tracked.
    write(Ctx, "a[p].log", <<"key\n">>),
    [closed(Path) || Path <- [<<"a[p].log">>, <<"trac*.log">>, <<"a?.log">>]],
    ?assertMatch(#{<<"text">> := <<"kept\n">>}, read(<<"tracked.log">>)),
    save(?AGENT, <<"*.md">>, <<"x\n">>).

broken_repository(Ctx) ->
    write(Ctx, "private/a.md", <<"a\n">>),
    write(Ctx, ".git", <<"gitdir: /nowhere/at/all\n">>),
    [refused(permission_denied, <<"Git can't say">>, R) || R <- both(<<"private/a.md">>)],
    %% Git goes up from where a link leads.
    write(Ctx, "deep/repo/.git", <<"gitdir: /nowhere\n">>),
    write(Ctx, "deep/repo/sub/a.md", <<"a\n">>),
    ok = file:delete(path(Ctx, ".git")),
    case file:make_symlink(path(Ctx, "deep/repo/sub"), path(Ctx, "project")) of
        ok -> ?assert(beamtalk_git:has_git_above(path(Ctx, "project")));
        {error, _} -> ok
    end.

long_paths(_Ctx) ->
    Deep = iolist_to_binary([lists:duplicate(4000, <<"d/">>), <<"a.md">>]),
    Long = <<"docs/", (binary:copy(<<"y">>, 300))/binary, ".md">>,
    [
        refused(invalid_argument, <<"not the path of a file in the project">>, Result)
     || Path <- [Deep, Long], Result <- both(Path)
    ].

new_files_that_clash(Ctx) ->
    save(?AGENT, <<"d/a.md">>, <<"a\n">>),
    [
        refused(
            invalid_argument,
            <<"beside the unsaved file d/a.md">>,
            request(<<"save-file">>, #{path => Path, text => <<"x">>})
        )
     || Path <- [<<"d/a.md/b.md">>, <<"D/A.md">>, <<"d">>]
    ],
    save(?AGENT, <<"d/a.md">>, <<"again\n">>),
    save(?AGENT, <<"d/a2.md">>, <<"b\n">>),
    ?assertMatch(#{conflicts := []}, flush()),
    ?assertEqual(<<"again\n">>, disk(Ctx, "d/a.md")).

shown_from_the_change(Ctx) ->
    write(Ctx, "guide.md", <<"one\n">>),
    save(?AGENT, <<"guide.md">>, <<"mine\n">>),
    write(Ctx, "guide.md", <<"KEY=1\n">>),
    ?assertMatch([#{<<"diff">> := <<"- one\n+ mine\n">>, <<"clean">> := false}], rows()).

link_since_the_change(Ctx) ->
    write(Ctx, "guide.md", <<"one\n">>),
    write(Ctx, "secret/.env", <<"mine\n">>),
    save(?AGENT, <<"guide.md">>, <<"mine\n">>),
    ok = file:delete(path(Ctx, "guide.md")),
    case file:make_symlink(path(Ctx, "secret/.env"), path(Ctx, "guide.md")) of
        ok ->
            ?assertMatch(
                [#{<<"diff">> := <<"- one\n+ mine\n">>, <<"clean">> := false}], rows()
            ),
            ?assertMatch(#{conflicts := [#{reason := <<"file_closed">>}]}, flush());
        {error, _} ->
            ok
    end.

changed_during_the_save(Ctx) ->
    write(Ctx, "guide.md", <<"one\n">>),
    save(?AGENT, <<"guide.md">>, <<"mine\n">>),
    [Entry] = beamtalk_workspace_text_files:pending(list_to_binary(path(Ctx, "guide.md"))),
    ?assertEqual(ok, beamtalk_workspace_text_files:check_again([Entry])),
    write(Ctx, "guide.md", <<"theirs\n">>),
    ?assertMatch(
        {conflict, <<"external_edit">>, _}, beamtalk_workspace_text_files:check_again([Entry])
    ).

not_for_observers(Ctx) ->
    write(Ctx, "guide.md", <<"one\n">>),
    [
        ?assertMatch(
            {error, #beamtalk_error{}}, beamtalk_edited_project:request([read], self(), Op, Params)
        )
     || {Op, Params} <- [
            {<<"read-file">>, #{path => <<"guide.md">>}},
            {<<"save-file">>, #{path => <<"new.md">>, text => <<"x">>}}
        ]
    ].

%% The front has the same list for what Claude Code reads itself.
key_patterns_conformance_test() ->
    #{<<"patterns">> := Patterns} = conformance(),
    ?assertEqual(Patterns, beamtalk_workspace_text_files:key_patterns()).

%% So does it with the characters that don't show.
hidden_characters_conformance_test() ->
    #{<<"hidden">> := Hidden} = conformance(),
    Expected = lists:append([lists:seq(First, Last) || [First, Last] <- Hidden]),
    ?assertEqual(
        Expected,
        [
            C
         || C <- lists:seq(0, 16#1FFFF) ++ lists:seq(16#DFF00, 16#E10FF),
            beamtalk_workspace_text_files:is_hidden(C)
        ]
    ).

%%% Helpers

%% The project is empty at the start of each test, but for `.beamtalk`: here it is the home
%% folder too.
in_folder(#{tmp := Tmp}, Test) ->
    {ok, Names} = file:list_dir_all(Tmp),
    [ok = remove(filename:join(Tmp, Name)) || Name <- Names, Name =/= ".beamtalk"],
    ok = ?LOG:clear(),
    ok = beamtalk_workspace_meta:set_setting(autoflush, false),
    Test(#{folder => Tmp}).

remove(Path) ->
    case file:read_link_info(Path) of
        {ok, #file_info{type = directory}} -> file:del_dir_r(Path);
        _ -> file:delete(Path)
    end.

path(#{folder := Folder}, Name) ->
    filename:join(Folder, Name).

write(Ctx, Name, Text) ->
    Path = path(Ctx, Name),
    ok = filelib:ensure_dir(Path),
    ok = file:write_file(Path, Text).

disk(Ctx, Name) ->
    {ok, Text} = file:read_file(path(Ctx, Name)),
    Text.

request(Op, Params) ->
    beamtalk_edited_project:request(?PERSON, self(), Op, Params).

read(Path) ->
    {value, Answer} = request(<<"read-file">>, #{path => Path}),
    Answer.

%% Change the whole text, from the version that is there now.
save(Grant, Path, Text) ->
    Params = #{path => Path, text => Text},
    Based =
        case request(<<"read-file">>, #{path => Path}) of
            {value, #{<<"version">> := Version}} -> Params#{base_version => Version};
            {error, #beamtalk_error{kind = file_not_found}} -> Params
        end,
    {value, #{<<"path">> := Path, <<"unsaved">> := Waits}} =
        beamtalk_edited_project:request(Grant, self(), <<"save-file">>, Based),
    %% Only autoflush has written it already.
    ?assert(Waits orelse beamtalk_workspace_meta:get_setting(autoflush, false)).

%% What reading and changing the file answer.
both(Path) ->
    [
        request(<<"read-file">>, #{path => Path}),
        request(<<"save-file">>, #{path => Path, text => <<"x">>})
    ].

closed(Path) ->
    [refused(permission_denied, <<"can't be read or changed here">>, R) || R <- both(Path)].

refused(Kind, Part, Result) ->
    ?assertMatch({error, #beamtalk_error{kind = Kind}}, Result),
    {error, #beamtalk_error{message = {beamtalk_string, Message}}} = Result,
    ?assertMatch({_, {_, _}}, {Message, binary:match(Message, Part)}).

undo(Seqs) ->
    request(<<"revert-entries">>, #{seqs => Seqs}).

seqs() ->
    [?LOG:entry_seq(E) || E <- ?LOG:active_entries()].

rows() ->
    {value, #{<<"entries">> := Entries}} = request(<<"changes">>, #{}),
    [E || #{<<"active">> := true} = E <- Entries].

flush() ->
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    Summary.

conformance() ->
    beamtalk_test_corpus:load_json_fixture([
        "tests", "conformance", "closed_files_conformance.json"
    ]).
