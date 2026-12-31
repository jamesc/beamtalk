%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_git_planned_commit_tests).
-beamtalk_path_sensitive(true).
-moduledoc """
A hosted agent commits with a permit and in no other way: the files that somebody allowed, as they
were shown, once (ADR 0169 Amendment 6, BT-7490). With a real repository.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-import(beamtalk_edited_project, [in_project/2, request/4]).
-import(beamtalk_agent_repository, [
    in_repository/2,
    git/2,
    path/2,
    write/3,
    append/2,
    hook/3,
    agent/3,
    agent/4,
    person/3,
    permit/3,
    use/2,
    head/1,
    log/2,
    invalid/2,
    nothing_done/3
]).

-define(IDE, [read, change, save, admin]).
-define(KEY, <<"key-1">>).
-define(MINE, <<"src/HoldMine.bt">>).
-define(YOURS, <<"src/HoldYours.bt">>).

commit_test_() ->
    {setup, fun beamtalk_edited_project:setup/0, fun beamtalk_edited_project:cleanup/1, fun(Ctx) ->
        [
            {timeout, 30,
                {Name, fun() -> in_project(Ctx, fun(C) -> in_repository(C, Test) end) end}}
         || {Name, Test} <- [
                {"what was allowed is committed, once", fun once/1},
                {"only its files, and what is staged stays so", fun only_its_files/1},
                {"on a new branch", fun new_branch/1},
                {"a new, a deleted and a file in a folder", fun added_and_deleted/1},
                {"an agent can't plan or permit it itself", fun not_by_itself/1},
                {"a changed file since stops it", fun changed_since/1},
                {"another commit since does", fun committed_since/1},
                {"another branch since does", fun branch_since/1},
                {"what can't be committed", fun refused_files/1},
                {"one that was taken out of Git", fun taken_out/1},
                {"one with a conflict", fun conflict/1},
                {"one that is staged with something else", fun staged_apart/1},
                {"nor what brings another change along", fun file_and_folder/1},
                {"nothing before a squash is committed", fun after_squash/1},
                {"nor what `git replace` hides", fun replaced/1},
                {"somebody else's commit isn't the agent's", fun commit_meanwhile/1},
                {"what can't be a message", fun refused_messages/1},
                {"what can't be a branch", fun refused_branches/1},
                {"nothing during a merge", fun during_a_merge/1},
                {"nothing on no branch", fun detached/1},
                {"a hook that refuses", fun hook_refuses/1},
                {"a hook that changes the files", fun hook_changes_files/1},
                {"a hook that changes the message", fun hook_changes_message/1},
                {"a hook at the new branch", fun hook_at_the_branch/1},
                {"hooks in another folder", fun hooks_elsewhere/1},
                {"the message is taken as it is", fun message_as_it_is/1},
                {"names that Git reads as patterns", fun odd_names/1},
                {"line ends that Git changes", fun line_ends/1},
                {"whose work a file is", fun whose/1},
                {"on top of somebody's unsaved change", fun on_top_of/1},
                {"an edit from outside, whenever it was made", fun from_outside/1},
                {"a mode that changed", fun new_mode/1},
                {"a wrong permit is refused", fun wrong_permit/1}
            ]
        ]
    end}.

%%% Helpers

plan(#{shell := Shell}, Params) ->
    request(?IDE, Shell, <<"plan-commit">>, maps:merge(#{message => <<"Do it">>}, Params)).

planned(Ctx, Params) ->
    {value, Plan} = plan(Ctx, Params),
    Plan.

permit(Ctx, Operation) -> permit(Ctx, <<"commit">>, Operation).

use(Ctx) -> use(Ctx, <<"commit">>).

allow(Ctx, Params) ->
    #{<<"operation">> := Operation} = Plan = planned(Ctx, Params),
    {value, #{<<"kind">> := <<"commit">>}} = permit(Ctx, Operation),
    Plan.

%% Ask, allow and commit.
commit(Ctx, Params) ->
    _ = allow(Ctx, Params),
    use(Ctx).

files_of_head(Ctx) ->
    binary:split(
        git(Ctx, [
            "-c", "core.quotePath=false", "show", "--no-renames", "--name-status", "--format="
        ]),
        <<"\n">>,
        [global, trim_all]
    ).

edit(Ctx, Selector) -> edit(Ctx, fun beamtalk_agent_repository:agent/3, Selector).

edit(Ctx, As, Selector) ->
    {value, _} = As(Ctx, <<"save-method">>, #{
        class => <<"HoldMine">>, selector => Selector, source => <<Selector/binary, " => 77">>
    }),
    ok.

flush(Ctx) ->
    {value, #{<<"conflicts">> := []}} = person(Ctx, <<"flush">>, #{}),
    ok.

turns(Ctx) ->
    #{<<"files">> := [#{<<"turns">> := Turns}]} = planned(Ctx, #{files => [?MINE]}),
    Turns.

%%% Tests

once(Ctx) ->
    append(Ctx, ?MINE),
    Before = head(Ctx),
    ?assertMatch(
        #{
            <<"branch">> := <<"work">>,
            <<"new_branch">> := false,
            %% No remote says which its main branch is.
            <<"on_main">> := true,
            <<"files">> := [
                #{<<"path">> := ?MINE, <<"change">> := <<"changed">>, <<"turns">> := null}
            ],
            <<"hooks">> := []
        },
        allow(Ctx, #{files => [?MINE]})
    ),
    ?assertEqual(Before, head(Ctx)),
    {value, #{<<"commit">> := Id} = Answer} = use(Ctx),
    ?assertMatch(
        #{
            <<"branch">> := <<"work">>,
            <<"files">> := [?MINE],
            <<"hook">> := null,
            <<"differs">> := null
        },
        Answer
    ),
    ?assertEqual(Id, head(Ctx)),
    ?assertEqual(<<"Do it">>, log(Ctx, "%B")),
    ?assertEqual(Before, log(Ctx, "%P")),
    ?assertEqual(<<"q1">>, beamtalk_workspace_agent_work:question_of_commit(Id)),
    append(Ctx, ?MINE),
    nothing_done(Ctx, Id, use(Ctx)).

only_its_files(Ctx) ->
    append(Ctx, ?MINE),
    append(Ctx, ?YOURS),
    git(Ctx, ["add", binary_to_list(?YOURS)]),
    {value, _} = commit(Ctx, #{files => [?MINE]}),
    ?assertEqual([<<"M\t", (?MINE)/binary>>], files_of_head(Ctx)),
    ?assertEqual(<<"M  ", (?YOURS)/binary>>, git(Ctx, ["status", "--porcelain"])).

new_branch(Ctx) ->
    append(Ctx, ?MINE),
    git(Ctx, ["branch", "other"]),
    #{<<"branch">> := <<"fix/it">>, <<"new_branch">> := true} =
        allow(Ctx, #{files => [?MINE], new_branch => <<"fix/it">>}),
    ?assertEqual(<<"work">>, git(Ctx, ["branch", "--show-current"])),
    {value, #{<<"branch">> := <<"fix/it">>, <<"differs">> := null}} = use(Ctx),
    ?assertEqual(<<"fix/it">>, git(Ctx, ["branch", "--show-current"])),
    ?assertEqual(<<"first">>, git(Ctx, ["log", "-1", "--format=%s", "work"])).

added_and_deleted(Ctx) ->
    write(Ctx, "docs/deep/a.md", "a\n"),
    write(Ctx, "docs/b.md", "b\n"),
    ok = file:delete(path(Ctx, ?YOURS)),
    #{<<"files">> := Files} = allow(Ctx, #{files => [<<"docs/deep/a.md">>, ?YOURS]}),
    ?assertMatch(
        [
            #{<<"path">> := <<"docs/deep/a.md">>, <<"change">> := <<"added">>},
            #{<<"path">> := ?YOURS, <<"change">> := <<"deleted">>}
        ],
        Files
    ),
    {value, #{<<"differs">> := null}} = use(Ctx),
    ?assertEqual([<<"A\tdocs/deep/a.md">>, <<"D\t", (?YOURS)/binary>>], files_of_head(Ctx)),
    ?assertEqual(<<"?? docs/b.md">>, git(Ctx, ["status", "--porcelain"])).

not_by_itself(Ctx) ->
    append(Ctx, ?MINE),
    #{<<"operation">> := Operation} = planned(Ctx, #{files => [?MINE]}),
    Before = head(Ctx),
    [
        nothing_done(Ctx, Before, Answer)
     || Answer <- [
            agent(Ctx, <<"plan-commit">>, #{message => <<"m">>, files => [?MINE]}),
            agent(Ctx, <<"git-commit">>, #{message => <<"m">>}),
            agent(Ctx, <<"agent-permit">>, #{
                key => ?KEY, turn => <<"q1">>, kind => <<"commit">>, operation => Operation
            }),
            use(Ctx)
        ]
    ].

changed_since(Ctx) ->
    append(Ctx, ?MINE),
    Before = head(Ctx),
    _ = allow(Ctx, #{files => [?MINE], new_branch => <<"new">>}),
    append(Ctx, ?MINE),
    nothing_done(Ctx, Before, use(Ctx)),
    ?assertEqual(<<"work">>, git(Ctx, ["branch", "--show-current"])).

committed_since(Ctx) ->
    append(Ctx, ?MINE),
    append(Ctx, ?YOURS),
    _ = allow(Ctx, #{files => [?MINE]}),
    git(Ctx, ["commit", "-q", "-m", "theirs", "--", binary_to_list(?YOURS)]),
    nothing_done(Ctx, head(Ctx), use(Ctx)).

branch_since(Ctx) ->
    append(Ctx, ?MINE),
    _ = allow(Ctx, #{files => [?MINE]}),
    git(Ctx, ["checkout", "-q", "-b", "elsewhere"]),
    nothing_done(Ctx, head(Ctx), use(Ctx)).

refused_files(Ctx) ->
    append(Ctx, ?MINE),
    write(Ctx, "docs/-x.md", "x\n"),
    [
        invalid(Part, plan(Ctx, #{files => Files}))
     || {Part, Files} <- [
            {<<"no file">>, []},
            {<<"no changed file">>, [?YOURS]},
            {<<"no changed file">>, [<<"src">>]},
            {<<"no changed file">>, [<<".">>]},
            {<<"no changed file">>, [<<"src/*.bt">>]},
            {<<"no changed file">>, [<<":/src/HoldMine.bt">>]},
            {<<"no changed file">>, [<<"../src/HoldMine.bt">>]},
            {<<"no changed file">>, [path_text(Ctx, ?MINE)]},
            {<<"begins with '-'">>, [<<"-x.md">>]},
            {<<"more than 100">>, [integer_to_binary(N) || N <- lists:seq(1, 101)]}
        ]
    ],
    {error, #beamtalk_error{hint = {beamtalk_string, Hint}}} = plan(Ctx, #{files => [?YOURS]}),
    ?assertNotEqual(nomatch, binary:match(Hint, ?MINE)),
    case file:make_symlink("HoldMine.bt", path(Ctx, "src/link.bt")) of
        ok -> invalid(<<"is a link">>, plan(Ctx, #{files => [<<"src/link.bt">>]}));
        {error, _} -> ok
    end.

path_text(Ctx, Path) -> unicode:characters_to_binary(path(Ctx, Path)).

taken_out(Ctx) ->
    append(Ctx, ?MINE),
    append(Ctx, ?YOURS),
    git(Ctx, ["rm", "-q", "--cached", binary_to_list(?YOURS)]),
    Staged = git(Ctx, ["status", "--porcelain"]),
    invalid(<<"isn't what is on disk">>, plan(Ctx, #{files => [?YOURS]})),
    %% Ignored, it has no record of its own.
    ok = file:write_file(path(Ctx, ".git/info/exclude"), "*\n"),
    invalid(<<"isn't what is on disk">>, plan(Ctx, #{files => [?YOURS]})),
    {value, #{<<"differs">> := null}} = commit(Ctx, #{files => [?MINE]}),
    ok = file:write_file(path(Ctx, ".git/info/exclude"), "/*\n!/src\n"),
    ?assertNotEqual(nomatch, binary:match(Staged, <<"D  src/HoldYours.bt">>)),
    ?assertEqual(
        <<"D  src/HoldYours.bt\n?? src/HoldYours.bt">>, git(Ctx, ["status", "--porcelain"])
    ).

conflict(Ctx) ->
    write(Ctx, ?MINE, "one\n"),
    git(Ctx, ["stash", "-q"]),
    write(Ctx, ?MINE, "two\n"),
    git(Ctx, ["commit", "-q", "-a", "-m", "two"]),
    ?assertError({git, _, _}, git(Ctx, ["stash", "pop"])),
    invalid(<<"a conflict">>, plan(Ctx, #{files => [?MINE]})).

staged_apart(Ctx) ->
    append(Ctx, ?MINE),
    git(Ctx, ["add", "src"]),
    ?assertMatch({value, _}, plan(Ctx, #{files => [?MINE]})),
    append(Ctx, ?MINE),
    invalid(<<"isn't what is on disk">>, plan(Ctx, #{files => [?MINE]})).

file_and_folder(Ctx) ->
    write(Ctx, "docs/a", "a\n"),
    git(Ctx, ["add", "docs"]),
    git(Ctx, ["commit", "-q", "-m", "a"]),
    ok = file:delete(path(Ctx, "docs/a")),
    write(Ctx, "docs/a/.env", "key\n"),
    ?assertMatch({error, #beamtalk_error{}}, plan(Ctx, #{files => [<<"docs/a">>]})),
    invalid(<<"without docs/a">>, plan(Ctx, #{files => [<<"docs/a/.env">>]})).

%% As this tree reads, a file with keys is in the last commit, and so it would be in the next one.
replaced(Ctx) ->
    Real = git(Ctx, ["rev-parse", "HEAD^{tree}"]),
    write(Ctx, ".env", "key\n"),
    git(Ctx, ["add", "--force", ".env"]),
    Other = git(Ctx, ["write-tree"]),
    git(Ctx, ["replace", binary_to_list(Real), binary_to_list(Other)]),
    append(Ctx, ?MINE),
    {value, #{<<"differs">> := null}} = commit(Ctx, #{files => [?MINE]}),
    ?assertEqual(
        <<"src/HoldMine.bt">>,
        git(Ctx, ["--no-replace-objects", "diff-tree", "-r", "--name-only", "HEAD~1", "HEAD"])
    ).

after_squash(Ctx) ->
    git(Ctx, ["switch", "-q", "-c", "other"]),
    append(Ctx, ?YOURS),
    git(Ctx, ["commit", "-q", "-a", "-m", "theirs"]),
    git(Ctx, ["switch", "-q", "work"]),
    git(Ctx, ["merge", "-q", "--squash", "other"]),
    append(Ctx, ?MINE),
    invalid(<<"isn't finished">>, plan(Ctx, #{files => [?MINE]})).

%% The agent's is refused by a hook, during which somebody commits.
commit_meanwhile(Ctx) ->
    append(Ctx, ?MINE),
    Before = head(Ctx),
    hook(Ctx, "pre-commit", [
        "unset GIT_INDEX_FILE",
        "git update-ref HEAD $(git commit-tree -p HEAD -m theirs HEAD^{tree})",
        "echo no",
        "exit 1"
    ]),
    _ = allow(Ctx, #{files => [?MINE]}),
    {error, #beamtalk_error{message = {beamtalk_string, Message}}} = use(Ctx),
    ?assertNotEqual(nomatch, binary:match(Message, <<"no">>)),
    ?assertNotEqual(Before, head(Ctx)),
    ?assertEqual(unknown, beamtalk_workspace_agent_work:question_of_commit(head(Ctx))).

refused_messages(Ctx) ->
    append(Ctx, ?MINE),
    [
        invalid(Part, plan(Ctx, #{files => [?MINE], message => Message}))
     || {Part, Message} <- [
            {<<"empty">>, <<" \n">>},
            {<<"longer">>, binary:copy(<<"x">>, 10001)},
            {<<"control">>, <<"a", 27, "[31m">>}
        ]
    ].

refused_branches(Ctx) ->
    append(Ctx, ?MINE),
    git(Ctx, ["branch", "taken"]),
    [
        invalid(Part, plan(Ctx, #{files => [?MINE], new_branch => Name}))
     || {Part, Name} <- [
            {<<"checked out">>, <<"work">>},
            {<<"taken">>, <<"taken">>},
            {<<"begin with '-'">>, <<"-f">>},
            {<<"a..b">>, <<"a..b">>},
            {<<"a b">>, <<"a b">>}
        ]
    ].

during_a_merge(Ctx) ->
    append(Ctx, ?MINE),
    write(Ctx, ".git/MERGE_HEAD", [head(Ctx), "\n"]),
    invalid(<<"isn't finished">>, plan(Ctx, #{files => [?MINE]})).

detached(Ctx) ->
    append(Ctx, ?MINE),
    git(Ctx, ["checkout", "-q", "--detach"]),
    invalid(<<"no branch">>, plan(Ctx, #{files => [?MINE]})),
    {value, #{<<"branch">> := <<"new">>}} =
        commit(Ctx, #{files => [?MINE], new_branch => <<"new">>}).

hook_refuses(Ctx) ->
    write(Ctx, "docs/a.md", "a\n"),
    hook(Ctx, "pre-commit", ["echo not today", "exit 1"]),
    Before = head(Ctx),
    #{<<"hooks">> := [<<"pre-commit">>]} =
        allow(Ctx, #{files => [<<"docs/a.md">>], new_branch => <<"new">>}),
    {error, #beamtalk_error{message = {beamtalk_string, Message}}} = use(Ctx),
    [
        ?assertNotEqual({Part, nomatch}, {Part, binary:match(Message, Part)})
     || Part <- [<<"not today">>, <<"new is made">>, <<"nothing was committed">>]
    ],
    ?assertEqual(Before, head(Ctx)),
    %% As it was: Git doesn't know of the file.
    ?assertEqual(<<"?? docs/">>, git(Ctx, ["status", "--porcelain"])).

hook_changes_files(Ctx) ->
    append(Ctx, ?MINE),
    append(Ctx, ?YOURS),
    hook(Ctx, "pre-commit", ["git add src/HoldYours.bt"]),
    {value, #{<<"commit">> := Id, <<"differs">> := Differs}} = commit(Ctx, #{files => [?MINE]}),
    ?assertEqual(#{<<"files">> => [?YOURS], <<"message">> => false}, Differs),
    ?assertEqual(Id, head(Ctx)),
    ?assertEqual(unknown, beamtalk_workspace_agent_work:question_of_commit(Id)).

hook_changes_message(Ctx) ->
    append(Ctx, ?MINE),
    hook(Ctx, "commit-msg", ["echo more >> \"$1\""]),
    {value, #{<<"commit">> := Id, <<"differs">> := Differs}} = commit(Ctx, #{files => [?MINE]}),
    ?assertEqual(#{<<"files">> => [], <<"message">> => true}, Differs),
    ?assertEqual(unknown, beamtalk_workspace_agent_work:question_of_commit(Id)).

%% The files are looked at again after it.
hook_at_the_branch(Ctx) ->
    append(Ctx, ?MINE),
    hook(Ctx, "post-checkout", ["echo '// hook' >> src/HoldMine.bt"]),
    Before = head(Ctx),
    #{<<"hooks">> := [<<"post-checkout">>]} =
        allow(Ctx, #{files => [?MINE], new_branch => <<"new">>}),
    invalid(<<"hook changed the files">>, use(Ctx)),
    ?assertEqual(Before, head(Ctx)).

hooks_elsewhere(Ctx) ->
    append(Ctx, ?MINE),
    git(Ctx, ["config", "core.hooksPath", "docs/hooks"]),
    ?assertMatch(#{<<"hooks">> := []}, planned(Ctx, #{files => [?MINE]})),
    write(Ctx, "docs/hooks/commit-msg", "#!/bin/sh\nexit 0\n"),
    ?assertMatch(#{<<"hooks">> := [<<"commit-msg">>]}, planned(Ctx, #{files => [?MINE]})).

message_as_it_is(Ctx) ->
    append(Ctx, ?MINE),
    Message = <<"Grüße\n\n# no comment\n  - two\n\n\nend"/utf8>>,
    {value, #{<<"differs">> := null}} =
        commit(Ctx, #{files => [?MINE], message => <<Message/binary, "\r\n">>}),
    ?assertEqual(Message, log(Ctx, "%B")).

odd_names(Ctx) ->
    write(Ctx, "docs/a.md", "a\n"),
    Names = [<<"docs/[a].md">>, <<"docs/ä b.md"/utf8>>],
    [write(Ctx, beamtalk_native_text:to_native(Name), "x\n") || Name <- Names],
    {value, #{<<"differs">> := null}} = commit(Ctx, #{files => Names}),
    ?assertEqual([<<"A\t", Name/binary>> || Name <- Names], files_of_head(Ctx)).

line_ends(Ctx) ->
    git(Ctx, ["config", "core.autocrlf", "true"]),
    {ok, Text} = file:read_file(path(Ctx, ?MINE)),
    write(Ctx, ?MINE, binary:replace(Text, <<"\n">>, <<"\r\n">>, [global])),
    ?assertMatch({error, #beamtalk_error{kind = invalid_argument}}, plan(Ctx, #{files => [?MINE]})),
    append(Ctx, ?MINE),
    ?assertMatch({value, #{<<"differs">> := null}}, commit(Ctx, #{files => [?MINE]})).

whose(Ctx) ->
    edit(Ctx, <<"m1">>),
    flush(Ctx),
    ?assertEqual([<<"q1">>], turns(Ctx)),
    edit(Ctx, <<"m2">>),
    flush(Ctx),
    ?assertEqual([<<"q1">>], turns(Ctx)),
    %% From the commit on it begins anew.
    {value, _} = commit(Ctx, #{files => [?MINE]}),
    edit(Ctx, <<"m3">>),
    flush(Ctx),
    ?assertEqual([<<"q1">>], turns(Ctx)),
    edit(Ctx, fun beamtalk_agent_repository:person/3, <<"m4">>),
    flush(Ctx),
    ?assertEqual(null, turns(Ctx)),
    edit(Ctx, <<"m5">>),
    flush(Ctx),
    ?assertEqual(null, turns(Ctx)).

on_top_of(Ctx) ->
    edit(Ctx, fun beamtalk_agent_repository:person/3, <<"m1">>),
    {value, _} = agent(Ctx, <<"save-method">>, #{
        class => <<"HoldMine">>, selector => <<"m1">>, source => <<"m1 => 78">>
    }),
    flush(Ctx),
    ?assertEqual(null, turns(Ctx)).

from_outside(Ctx) ->
    append(Ctx, ?MINE),
    edit(Ctx, <<"m1">>),
    flush(Ctx),
    ?assertEqual(null, turns(Ctx)),
    git(Ctx, ["checkout", "-q", "--", "src"]),
    edit(Ctx, <<"m2">>),
    flush(Ctx),
    append(Ctx, ?MINE),
    ?assertEqual(null, turns(Ctx)).

new_mode(Ctx) ->
    case os:type() of
        {win32, _} ->
            ok;
        _ ->
            edit(Ctx, <<"m1">>),
            flush(Ctx),
            ok = file:change_mode(path(Ctx, ?MINE), 8#755),
            ?assertEqual(null, turns(Ctx))
    end.

wrong_permit(Ctx) ->
    append(Ctx, ?MINE),
    #{<<"operation">> := Operation} = planned(Ctx, #{files => [?MINE]}),
    [
        ?assertMatch({error, #beamtalk_error{kind = invalid_argument}}, permit(Ctx, Wrong), Wrong)
     || Wrong <- [
            #{},
            Operation#{<<"files">> := <<"src">>},
            Operation#{<<"tree">> := 1},
            maps:remove(<<"message">>, Operation)
        ]
    ].
