%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_ops_git_tests).
-beamtalk_path_sensitive(true).

%%% **DDD Context:** REPL Session Context

-moduledoc """
The git ops (BT-5205): `git-status`, `git-diff`, `git-log`, `git-stage`,
`git-unstage`, `git-commit` and `git-revert-file`; and `git-branch` and
`git-new-branch` (BT-7484).

Driven through `beamtalk_repl_ops:request/3`, against a real repository the
workspace's project path points at. The path-refusal tests assert that git did
not run: the working tree is unchanged after each refused call.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

git_ops_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        fun(Ctx) ->
            {"git-status reports the branch and changed files", fun() -> status(Ctx) end}
        end,
        fun(Ctx) -> {"git-diff returns both sides for a path", fun() -> diff(Ctx) end} end,
        fun(Ctx) -> {"git-log lists commits and applies its limit", fun() -> log(Ctx) end} end,
        fun(Ctx) -> {"git-log clamps and validates count", fun() -> log_count(Ctx) end} end,
        fun(Ctx) -> {"stage, unstage and revert change the tree", fun() -> mutations(Ctx) end} end,
        fun(Ctx) -> {"git-commit commits the index", fun() -> commit(Ctx) end} end,
        fun(Ctx) ->
            {"a commit message is one argument, never shell text", fun() ->
                commit_message_is_literal(Ctx)
            end}
        end,
        fun(Ctx) -> {"git-commit refuses a bad message", fun() -> commit_bad_message(Ctx) end} end,
        fun(Ctx) ->
            {"git-commit refuses a branch that is not checked out any more", fun() ->
                commit_on_branch(Ctx)
            end}
        end,
        fun(Ctx) ->
            {"git-new-branch takes the changes along", fun() -> new_branch_changes(Ctx) end}
        end,
        fun(Ctx) ->
            {"git-new-branch refuses a bad or taken name", fun() -> refuses_bad_names(Ctx) end}
        end,
        fun(Ctx) ->
            {"a branch that git takes from settings is no upstream", fun() ->
                new_branch_has_no_upstream(Ctx)
            end}
        end,
        fun(Ctx) ->
            {"a hook that fails after the switch is told", fun() -> hook_after_switch(Ctx) end}
        end,
        fun(Ctx) -> {"git-branch without a remote", fun() -> branch_alone(Ctx) end} end,
        fun(Ctx) ->
            {"git-branch knows the remote's default branch, whatever its name", fun() ->
                branch_main(Ctx)
            end}
        end,
        fun(Ctx) -> {"git-branch goes by git's settings", fun() -> branch_remote(Ctx) end} end,
        fun(Ctx) ->
            {"every path op refuses a bad path without running git", fun() ->
                refuses_bad_paths(Ctx)
            end}
        end,
        fun(Ctx) ->
            {"git-revert-file refuses every spelling of a directory", fun() ->
                revert_refuses_directories(Ctx)
            end}
        end,
        fun(Ctx) ->
            {"git-stage takes the untracked directory the panel shows", fun() ->
                stage_accepts_an_untracked_directory(Ctx)
            end}
        end,
        fun(Ctx) ->
            {"a glob or pathspec magic names a file, never a set", fun() ->
                paths_are_literal(Ctx)
            end}
        end,
        fun(Ctx) -> {"git-diff output is bounded", fun() -> diff_is_bounded(Ctx) end} end,
        fun(Ctx) ->
            {"git-diff text is valid UTF-8 whatever the file holds", fun() ->
                diff_is_utf8(Ctx)
            end}
        end,
        fun(Ctx) -> {"results encode as JSON at the edge", fun() -> encodes_as_json(Ctx) end} end,
        fun(_Ctx) -> {"a workspace that is not a repository errors", fun not_a_repo/0} end
    ]}.

setup() ->
    Top = make_repo(),
    ok = filelib:ensure_dir(filename:join(Top, "src/x")),
    ok = file:write_file(filename:join(Top, "src/counter.bt"), <<"original\n">>),
    git(Top, ["add", "-A"]),
    git(Top, ["commit", "-q", "-m", "init"]),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    {ok, MetaPid} = start_meta(Top),
    #{top => Top, meta => MetaPid}.

cleanup(#{top := Top, meta := MetaPid}) ->
    beamtalk_test_proc:shutdown(MetaPid),
    beamtalk_test_fs:rm_rf(Top),
    ok.

start_meta(Dir) ->
    beamtalk_workspace_meta:start_link(#{
        workspace_id => <<"git-ops-test">>,
        project_path => list_to_binary(Dir),
        created_at => erlang:system_time(second),
        mode => run
    }).

request(Op, Params) ->
    beamtalk_repl_ops:request(Op, Params, self()).

modify(Top) ->
    ok = file:write_file(filename:join(Top, "src/counter.bt"), <<"modified\n">>).

read(Top) ->
    {ok, Bin} = file:read_file(filename:join(Top, "src/counter.bt")),
    Bin.

status_files() ->
    {value, #{<<"files">> := Files}} = request(<<"git-status">>, #{}),
    Files.

%%% reads

status(#{top := Top}) ->
    {value, Clean} = request(<<"git-status">>, #{}),
    ?assertEqual([], maps:get(<<"files">>, Clean)),
    ?assertEqual(false, maps:get(<<"truncated">>, Clean)),
    modify(Top),
    {value, Dirty} = request(<<"git-status">>, #{}),
    ?assertEqual(
        [
            #{
                <<"path">> => <<"src/counter.bt">>,
                <<"index">> => <<"unmodified">>,
                <<"worktree">> => <<"modified">>
            }
        ],
        maps:get(<<"files">>, Dirty)
    ),
    ?assert(maps:is_key(<<"branch">>, Dirty)),
    ?assert(maps:is_key(<<"ahead">>, Dirty)).

diff(#{top := Top}) ->
    modify(Top),
    {value, Diff} = request(<<"git-diff">>, #{<<"path">> => <<"src/counter.bt">>}),
    ?assertEqual(<<"src/counter.bt">>, maps:get(<<"path">>, Diff)),
    ?assertNotEqual(nomatch, binary:match(maps:get(<<"worktree">>, Diff), <<"+modified">>)),
    ?assertEqual(<<>>, maps:get(<<"staged">>, Diff)),
    ?assertEqual(false, maps:get(<<"truncated">>, Diff)),
    ?assertMatch({error, #beamtalk_error{}}, request(<<"git-diff">>, #{})).

log(#{top := Top}) ->
    ok = file:write_file(filename:join(Top, "src/b.bt"), <<"b\n">>),
    git(Top, ["add", "-A"]),
    git(Top, ["commit", "-q", "-m", "second"]),
    {value, All} = request(<<"git-log">>, #{}),
    ?assertEqual(20, maps:get(<<"limit">>, All)),
    ?assertMatch(
        [
            #{<<"subject">> := <<"second">>, <<"sha">> := _, <<"short_sha">> := _, <<"ts">> := _},
            #{<<"subject">> := <<"init">>, <<"author">> := <<"Test">>}
        ],
        maps:get(<<"commits">>, All)
    ),
    {value, One} = request(<<"git-log">>, #{<<"count">> => 1}),
    ?assertMatch([#{<<"subject">> := <<"second">>}], maps:get(<<"commits">>, One)).

log_count(_Ctx) ->
    {value, Big} = request(<<"git-log">>, #{<<"count">> => 100000}),
    ?assertEqual(500, maps:get(<<"limit">>, Big)),
    lists:foreach(
        fun(Bad) ->
            ?assertMatch(
                {error, #beamtalk_error{kind = invalid_argument}},
                request(<<"git-log">>, #{<<"count">> => Bad})
            )
        end,
        [0, -3, <<"5">>, 1.5, null]
    ).

%%% mutations

mutations(#{top := Top}) ->
    modify(Top),
    ?assertEqual(
        {value, #{<<"path">> => <<"src/counter.bt">>}},
        request(<<"git-stage">>, #{<<"path">> => <<"src/counter.bt">>})
    ),
    ?assertMatch([#{<<"index">> := <<"modified">>}], status_files()),
    ?assertEqual(
        {value, #{<<"path">> => <<"src/counter.bt">>}},
        request(<<"git-unstage">>, #{<<"path">> => <<"src/counter.bt">>})
    ),
    ?assertMatch(
        [#{<<"index">> := <<"unmodified">>, <<"worktree">> := <<"modified">>}], status_files()
    ),
    {value, #{<<"version">> := Version}} =
        request(<<"git-diff">>, #{<<"path">> => <<"src/counter.bt">>}),
    lists:foreach(
        fun({Shown, Kind}) ->
            ?assertMatch(
                {error, #beamtalk_error{kind = Kind}},
                request(<<"git-revert-file">>, #{
                    <<"path">> => <<"src/counter.bt">>, <<"shown">> => Shown
                })
            )
        end,
        %% `null` is the version of a cut diff: it never means "discard anyway".
        [{<<"another">>, stale_diff}, {null, invalid_argument}, {<<>>, invalid_argument}]
    ),
    ?assertEqual(
        {value, #{<<"path">> => <<"src/counter.bt">>}},
        request(<<"git-revert-file">>, #{
            <<"path">> => <<"src/counter.bt">>, <<"shown">> => Version
        })
    ),
    ?assertEqual(<<"original\n">>, read(Top)),
    ?assertEqual([], status_files()).

commit(#{top := Top}) ->
    modify(Top),
    {value, _} = request(<<"git-stage">>, #{<<"path">> => <<"src/counter.bt">>}),
    ?assertEqual(
        {value, #{<<"committed">> => true}},
        request(<<"git-commit">>, #{<<"message">> => <<"change counter">>})
    ),
    ?assertEqual([], status_files()),
    {value, #{<<"commits">> := [#{<<"subject">> := Subject} | _]}} = request(<<"git-log">>, #{}),
    ?assertEqual(<<"change counter">>, Subject).

commit_message_is_literal(#{top := Top}) ->
    modify(Top),
    {value, _} = request(<<"git-stage">>, #{<<"path">> => <<"src/counter.bt">>}),
    Marker = filename:join(Top, "pwned"),
    Message = iolist_to_binary([
        <<"x\"; touch ">>, Marker, <<"; $(touch ">>, Marker, <<") `touch ">>, Marker, <<"` -n">>
    ]),
    ?assertEqual(
        {value, #{<<"committed">> => true}}, request(<<"git-commit">>, #{<<"message">> => Message})
    ),
    ?assertNot(filelib:is_file(Marker)),
    {value, #{<<"commits">> := [#{<<"subject">> := Subject} | _]}} = request(<<"git-log">>, #{}),
    ?assertEqual(Message, Subject).

commit_bad_message(#{top := Top}) ->
    modify(Top),
    {value, _} = request(<<"git-stage">>, #{<<"path">> => <<"src/counter.bt">>}),
    lists:foreach(
        fun(Params) ->
            ?assertMatch(
                {error, #beamtalk_error{kind = invalid_argument}},
                request(<<"git-commit">>, Params)
            )
        end,
        [
            #{<<"message">> => 5},
            #{<<"message">> => null},
            #{<<"message">> => binary:copy(<<"a">>, 65537)},
            #{<<"message">> => <<"fix", 0, "secret">>}
        ]
    ),
    %% BT-6243: an absent `message` is `dispatch/4`'s `missing_parameter`.
    ?assertMatch(
        {error, #beamtalk_error{
            kind = missing_parameter,
            details = #{op := <<"git-commit">>, parameter := <<"message">>}
        }},
        request(<<"git-commit">>, #{})
    ),
    %% A blank subject is refused by `beamtalk_git` itself, before git runs.
    ?assertMatch(
        {error, #beamtalk_error{kind = type_error}},
        request(<<"git-commit">>, #{<<"message">> => <<"   ">>})
    ),
    {value, #{<<"commits">> := Commits}} = request(<<"git-log">>, #{}),
    ?assertEqual(1, length(Commits)).

%%% paths

refuses_bad_paths(#{top := Top}) ->
    modify(Top),
    {ok, Outside} = file:get_cwd(),
    Bad = [
        {<<"/etc/passwd">>, absolute},
        {list_to_binary(Outside), absolute},
        {<<"\\windows\\system32">>, absolute},
        {<<"C:\\temp\\x.bt">>, absolute},
        {<<"../outside.bt">>, parent},
        {<<"src/../../outside.bt">>, parent},
        {<<"src\\..\\..\\outside.bt">>, parent},
        {<<"..">>, parent},
        {<<".">>, whole_tree},
        {<<"./">>, whole_tree},
        {<<>>, empty},
        {<<"src/a", 0, "b.bt">>, nul},
        {5, type},
        {null, type},
        {[<<"src/counter.bt">>], type}
    ],
    Ops = [
        <<"git-diff">>, <<"git-stage">>, <<"git-unstage">>, <<"git-revert-file">>
    ],
    lists:foreach(
        fun(Op) ->
            lists:foreach(
                fun({Path, Why}) ->
                    Result = request(Op, #{<<"path">> => Path}),
                    ?assertMatch(
                        {error, #beamtalk_error{kind = invalid_argument}},
                        Result,
                        {Op, Path, Why}
                    ),
                    %% Git did not run: the edit is still there and nothing is staged.
                    ?assertEqual(<<"modified\n">>, read(Top), {Op, Path}),
                    ?assertMatch([#{<<"index">> := <<"unmodified">>}], status_files())
                end,
                Bad
            )
        end,
        Ops
    ),
    %% BT-6243: an absent path is `dispatch/4`'s `missing_parameter`.
    lists:foreach(
        fun(Op) ->
            ?assertMatch(
                {error, #beamtalk_error{
                    kind = missing_parameter, details = #{op := Op, parameter := <<"path">>}
                }},
                request(Op, #{})
            )
        end,
        Ops
    ).

%% `git-revert-file` of a directory would discard every change under it, so it
%% refuses every spelling of one; the stage ops accept a directory, which is
%% how the Git panel stages the `dir/` row `git-status` reports for an
%% untracked directory.
revert_refuses_directories(#{top := Top}) ->
    modify(Top),
    lists:foreach(
        fun(Path) ->
            ?assertMatch(
                {error, #beamtalk_error{}}, request(<<"git-revert-file">>, #{<<"path">> => Path})
            ),
            ?assertEqual(<<"modified\n">>, read(Top), Path)
        end,
        [<<"src">>, <<"src/">>, <<"src/.">>, <<"./src">>, <<"src//">>, <<"missing.bt">>]
    ),
    %% A tracked directory that was deleted is still a directory to git: one call
    %% must not bring back every file under it.
    ok = file:write_file(filename:join(Top, "src/b.bt"), <<"b\n">>),
    git(Top, ["add", "-A"]),
    git(Top, ["commit", "-q", "-m", "second"]),
    beamtalk_test_fs:rm_rf(filename:join(Top, "src")),
    ?assertMatch(
        {error, #beamtalk_error{}}, request(<<"git-revert-file">>, #{<<"path">> => <<"src">>})
    ),
    ?assertNot(filelib:is_file(filename:join(Top, "src/b.bt"))),
    %% ...while one deleted tracked file reverts.
    ?assertEqual(
        {value, #{<<"path">> => <<"src/b.bt">>}},
        request(<<"git-revert-file">>, #{<<"path">> => <<"src/b.bt">>})
    ),
    ?assert(filelib:is_file(filename:join(Top, "src/b.bt"))).

stage_accepts_an_untracked_directory(#{top := Top}) ->
    ok = filelib:ensure_dir(filename:join(Top, "newdir/x")),
    ok = file:write_file(filename:join(Top, "newdir/Foo.bt"), <<"new\n">>),
    ?assertMatch([#{<<"path">> := <<"newdir/">>}], status_files()),
    ?assertEqual(
        {value, #{<<"path">> => <<"newdir/">>}},
        request(<<"git-stage">>, #{<<"path">> => <<"newdir/">>})
    ),
    ?assertMatch(
        [#{<<"path">> := <<"newdir/Foo.bt">>, <<"index">> := <<"added">>}], status_files()
    ).

paths_are_literal(#{top := Top}) ->
    modify(Top),
    %% `*.bt` is a glob, `:(top)` is pathspec magic: neither is a file here, so
    %% neither may select `src/counter.bt`.
    lists:foreach(
        fun(Path) ->
            {error, _} = request(<<"git-revert-file">>, #{<<"path">> => Path}),
            {error, _} = request(<<"git-stage">>, #{<<"path">> => Path}),
            ?assertEqual(<<"modified\n">>, read(Top), Path),
            ?assertMatch([#{<<"index">> := <<"unmodified">>}], status_files())
        end,
        [<<"src/*.bt">>, <<":(top)src/counter.bt">>, <<":/src/counter.bt">>]
    ).

%%% bounds and encoding

diff_is_bounded(#{top := Top}) ->
    Big = binary:copy(<<"line of changed text\n">>, 100000),
    ok = file:write_file(filename:join(Top, "src/counter.bt"), Big),
    {value, Diff} = request(<<"git-diff">>, #{<<"path">> => <<"src/counter.bt">>}),
    ?assertEqual(true, maps:get(<<"truncated">>, Diff)),
    ?assert(byte_size(maps:get(<<"worktree">>, Diff)) =< 1048576),
    ?assertNotEqual(<<>>, maps:get(<<"worktree">>, Diff)),
    ?assertMatch(
        Bin when is_binary(Bin), unicode:characters_to_binary(maps:get(<<"worktree">>, Diff))
    ).

diff_is_utf8(#{top := Top}) ->
    %% A Latin-1 byte, then a cut that falls inside a multi-byte character.
    ok = file:write_file(filename:join(Top, "src/counter.bt"), <<"caf", 233, "\n">>),
    {value, Latin} = request(<<"git-diff">>, #{<<"path">> => <<"src/counter.bt">>}),
    ?assert(is_binary(unicode:characters_to_binary(maps:get(<<"worktree">>, Latin)))),
    Wide = binary:copy(<<"é"/utf8>>, 700000),
    ok = file:write_file(filename:join(Top, "src/counter.bt"), Wide),
    {value, Cut} = request(<<"git-diff">>, #{<<"path">> => <<"src/counter.bt">>}),
    ?assertEqual(true, maps:get(<<"truncated">>, Cut)),
    ?assert(is_binary(unicode:characters_to_binary(maps:get(<<"worktree">>, Cut)))).

encodes_as_json(#{top := Top}) ->
    modify(Top),
    Msg = {protocol_msg, <<"git-status">>, <<"m1">>, <<"s1">>, #{}},
    Json = beamtalk_repl_ops_git:handle(<<"git-status">>, #{}, Msg, self()),
    Decoded = json:decode(Json),
    Value = maps:get(<<"value">>, Decoded),
    ?assertMatch([#{<<"path">> := <<"src/counter.bt">>}], maps:get(<<"files">>, Value)),
    ErrMsg = {protocol_msg, <<"git-diff">>, <<"m2">>, <<"s1">>, #{}},
    ErrJson = beamtalk_repl_ops_git:handle(
        <<"git-diff">>, #{<<"path">> => <<"/etc/hosts">>}, ErrMsg, self()
    ),
    ?assertNotEqual(nomatch, binary:match(ErrJson, <<"project root">>)).

not_a_repo() ->
    Dir = make_dir(),
    try
        beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
        {ok, Meta} = start_meta(Dir),
        try
            ?assertMatch({error, #beamtalk_error{}}, request(<<"git-status">>, #{})),
            ?assertMatch({error, #beamtalk_error{}}, request(<<"git-log">>, #{}))
        after
            beamtalk_test_proc:shutdown(Meta)
        end
    after
        beamtalk_test_fs:rm_rf(Dir)
    end.

%% A side that ends inside a multi-byte character loses those bytes, and says so:
%% the panel warns on `truncated`. Valid text, and text read as Latin-1, is whole.
bounded_text_reports_every_cut_test() ->
    ?assertEqual({<<"abc">>, false}, beamtalk_repl_ops_git:bounded_text(<<"abc">>)),
    ?assertEqual({<<"ab">>, true}, beamtalk_repl_ops_git:bounded_text(<<"ab", 195>>)),
    ?assertEqual(
        {<<"caf", 195, 169, "\n">>, false},
        beamtalk_repl_ops_git:bounded_text(<<"caf", 233, "\n">>)
    ).

%%% branches

branch() ->
    {value, Branch} = request(<<"git-branch">>, #{}),
    Branch.

new_branch(Name) ->
    request(<<"git-new-branch">>, #{<<"name">> => Name}).

commit_on_branch(#{top := Top}) ->
    #{<<"branch">> := Was} = branch(),
    modify(Top),
    {value, _} = request(<<"git-stage">>, #{<<"path">> => <<"src/counter.bt">>}),
    git(Top, ["switch", "-q", "-c", "other"]),
    Commit = fun(Branch) ->
        request(<<"git-commit">>, #{<<"message">> => <<"m">>, <<"branch">> => Branch})
    end,
    {error, #beamtalk_error{kind = stale_branch} = Stale} = Commit(Was),
    ?assertEqual(<<"the branch is other now">>, message(Stale)),
    ?assertMatch({error, #beamtalk_error{kind = stale_branch}}, Commit(<<>>)),
    ?assertMatch({error, #beamtalk_error{kind = invalid_argument}}, Commit(3)),
    ?assertMatch([_], status_files()),
    ?assertEqual({value, #{<<"committed">> => true}}, Commit(<<"other">>)),
    git(Top, ["checkout", "-q", "--detach"]),
    {error, Detached} = Commit(<<"other">>),
    ?assertEqual(<<"no branch is checked out any more">>, message(Detached)).

message(#beamtalk_error{message = {beamtalk_string, Message}}) -> Message.

new_branch(#{top := Top}, Name) ->
    modify(Top),
    ?assertEqual({value, #{<<"branch">> => Name, <<"hook">> => null}}, new_branch(Name)),
    ?assertMatch(#{<<"branch">> := Name}, branch()),
    ?assertEqual(<<"modified\n">>, read(Top)),
    ?assertMatch([#{<<"path">> := <<"src/counter.bt">>}], status_files()).

new_branch_changes(Ctx) ->
    new_branch(Ctx, <<"fix/withdraw">>),
    %% A name is one argument, never shell text.
    new_branch(Ctx, <<"a;touch$(b)">>).

refuses_bad_names(#{top := Top}) ->
    #{<<"branch">> := Was} = branch(),
    git(Top, ["branch", "taken"]),
    lists:foreach(
        fun(Name) ->
            ?assertMatch({error, #beamtalk_error{kind = invalid_argument}}, new_branch(Name), Name)
        end,
        [
            <<>>,
            <<"-f">>,
            <<"--orphan=x">>,
            <<"@">>,
            <<"HEAD">>,
            <<"@{-1}">>,
            <<"two words">>,
            <<"x.lock">>,
            <<"a..b">>,
            <<"a", 0, "b">>,
            <<"a\nb">>,
            binary:copy(<<"a">>, 201)
        ]
    ),
    ?assertMatch({error, #beamtalk_error{}}, new_branch(7)),
    {error, Taken} = new_branch(<<"taken">>),
    ?assertEqual(<<"there is a branch \"taken\" already">>, message(Taken)),
    ?assertMatch({error, _}, new_branch(Was)),
    ?assertMatch(#{<<"branch">> := Was}, branch()).

new_branch_has_no_upstream(#{top := Top}) ->
    git(Top, ["config", "branch.autoSetupMerge", "always"]),
    {value, _} = new_branch(<<"x">>),
    {value, Status} = request(<<"git-status">>, #{}),
    ?assertEqual(null, maps:get(<<"upstream">>, Status)).

hook_after_switch(#{top := Top}) ->
    Hook = filename:join(Top, ".git/hooks/post-checkout"),
    ok = filelib:ensure_dir(Hook),
    ok = file:write_file(Hook, <<"#!/bin/sh\necho the hook minds >&2\nexit 3\n">>),
    ok = file:change_mode(Hook, 8#755),
    {value, #{<<"branch">> := <<"x">>, <<"hook">> := Said}} = new_branch(<<"x">>),
    ?assertNotEqual(nomatch, binary:match(Said, <<"the hook minds">>)),
    %% Refused before the switch, with the hook still there.
    ?assertMatch({error, _}, new_branch(<<"x">>)),
    %% Stopped when its time was up: git had made the branch, or it hadn't.
    Late = {error, beamtalk_error:new(timeout, 'Git', git_new_branch)},
    Project = #{
        dir => list_to_binary(Top), prefix => <<>>, deadline => erlang:monotonic_time(millisecond)
    },
    ?assertMatch(
        {ok, #{branch := <<"x">>, hook := <<"It took too long", _/binary>>}},
        beamtalk_git:made_branch(<<"x">>, Late, Project)
    ),
    ?assertEqual(Late, beamtalk_git:made_branch(<<"y">>, Late, Project)),
    %% It failed when the time for the calls before it was over.
    ?assertMatch(
        {ok, #{branch := <<"x">>, hook := <<"no">>}},
        beamtalk_git:made_branch(<<"x">>, {ok, <<"no">>, 1}, Project)
    ).

branch_alone(#{top := Top}) ->
    ?assertMatch(#{<<"remote">> := null, <<"main">> := null}, branch()),
    git(Top, ["checkout", "-q", "--detach"]),
    ?assertEqual(
        #{<<"branch">> => null, <<"remote">> => null, <<"main">> => null}, branch()
    ).

%% A bare repository beside `Top`, as its remote `Name`, with the branches `Branches`.
add_remote(Top, Name, Branches) ->
    Bare = filename:join(Top, ".git/" ++ Name ++ ".test"),
    git(Top, ["init", "-q", "--bare", Bare]),
    git(Top, ["remote", "add", Name, Bare]),
    [git(Top, ["push", "-q", Name, "HEAD:refs/heads/" ++ B]) || B <- Branches],
    ok.

branch_main(#{top := Top}) ->
    add_remote(Top, "origin", []),
    ?assertMatch(#{<<"remote">> := <<"origin">>, <<"main">> := null}, branch()),
    %% The first push writes no `origin/HEAD`, and there is only this one.
    git(Top, ["push", "-q", "origin", "HEAD:refs/heads/trunk"]),
    ?assertMatch(#{<<"main">> := <<"trunk">>}, branch()),
    git(Top, ["push", "-q", "origin", "HEAD:refs/heads/main"]),
    ?assertMatch(#{<<"main">> := null}, branch()),
    git(Top, ["remote", "set-head", "origin", "trunk"]),
    ?assertMatch(#{<<"main">> := <<"trunk">>}, branch()).

branch_remote(#{top := Top}) ->
    #{<<"branch">> := Branch} = branch(),
    Name = binary_to_list(Branch),
    add_remote(Top, "one", ["a"]),
    ?assertMatch(#{<<"remote">> := <<"one">>, <<"main">> := <<"a">>}, branch()),
    add_remote(Top, "two", ["b"]),
    ?assertMatch(#{<<"remote">> := null}, branch()),
    git(Top, ["config", "branch." ++ Name ++ ".remote", "."]),
    ?assertMatch(#{<<"remote">> := null}, branch()),
    git(Top, ["config", "branch." ++ Name ++ ".remote", "one"]),
    ?assertMatch(#{<<"remote">> := <<"one">>}, branch()),
    git(Top, ["config", "remote.pushDefault", "two"]),
    ?assertMatch(#{<<"remote">> := <<"two">>, <<"main">> := <<"b">>}, branch()),
    git(Top, ["config", "branch." ++ Name ++ ".pushRemote", "https://example.com/x"]),
    ?assertMatch(#{<<"remote">> := null, <<"main">> := null}, branch()),
    git(Top, ["config", "remote.-x.url", "https://example.com/x"]),
    git(Top, ["config", "branch." ++ Name ++ ".pushRemote", "-x"]),
    ?assertMatch(#{<<"remote">> := null}, branch()).

%%% Fixtures

make_dir() ->
    Unique = lists:flatten(io_lib:format("gitops_~s", [beamtalk_test_unique:id()])),
    Dir = filename:join(binary_to_list(element(2, beamtalk_file:'tempDirectory'())), Unique),
    ok = filelib:ensure_dir(filename:join(Dir, "x")),
    Dir.

make_repo() ->
    Dir = make_dir(),
    git(Dir, ["init", "-q"]),
    git(Dir, ["config", "user.email", "test@example.com"]),
    git(Dir, ["config", "user.name", "Test"]),
    git(Dir, ["config", "commit.gpgsign", "false"]),
    %% The tests compare file bytes after a checkout (git-revert-file). A host
    %% `core.autocrlf=true` (the Windows runner's default) would write the
    %% restored file with CRLF, so the fixture repository pins it off (BT-4775).
    git(Dir, ["config", "core.autocrlf", "false"]),
    Dir.

%% Test setup only: the code under test runs git through beamtalk_git.
git(Dir, Args) ->
    Cmd = "git -C " ++ quote(Dir) ++ " " ++ string:join([quote(A) || A <- Args], " "),
    _ = os:cmd(Cmd),
    ok.

quote(S) ->
    case os:type() of
        {win32, _} -> "\"" ++ lists:flatten(string:replace(S, "\"", "\\\"", all)) ++ "\"";
        _ -> "'" ++ lists:flatten(string:replace(S, "'", "'\\''", all)) ++ "'"
    end.
