%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_git_planned_push_tests).
-beamtalk_path_sensitive(true).
-moduledoc """
A hosted agent pushes with a permit and in no other way: the commits that somebody allowed, to where
they were told it goes, once (ADR 0169 Amendment 6, BT-7490). The remote is a bare repository on this
machine.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-import(beamtalk_edited_project, [in_project/2, request/4]).
-import(beamtalk_agent_repository, [
    in_repository/2,
    git/2,
    path/2,
    write/3,
    hook/3,
    agent/3,
    permit/3,
    use/2,
    head/1,
    invalid/2
]).

-define(IDE, [read, change, save, admin]).

push_test_() ->
    {setup, fun beamtalk_edited_project:setup/0, fun beamtalk_edited_project:cleanup/1, fun(Ctx) ->
        [
            {timeout, 30,
                {Name, fun() ->
                    in_project(Ctx, fun(C) ->
                        in_repository(C, fun(R) -> with_remote(R, Test) end)
                    end)
                end}}
         || {Name, Test} <- [
                {"what was allowed is pushed, once", fun once/1},
                {"an agent can't plan or permit it itself", fun not_by_itself/1},
                {"not to the main branch", fun main_branch/1},
                {"nor when the remote doesn't say which it is", fun main_unknown/1},
                {"nor over what somebody else pushed", fun remote_ahead/1},
                {"nor to a mirror or two addresses", fun other_places/1},
                {"nor without a commit or a branch", fun nothing_to_push/1},
                {"another commit since stops it", fun committed_since/1},
                {"another branch since does", fun branch_since/1},
                {"another address since does", fun address_since/1},
                {"so does a part of it that isn't shown", fun hidden_since/1},
                {"no address that seems another one", fun unclear_address/1},
                {"nor through another name of the main branch", fun other_name/1},
                {"what `git replace` hides is shown", fun replaced/1},
                {"no push options go along", fun push_options/1},
                {"commits that arrived there meanwhile are no reason", fun arrived_since/1},
                {"the files of each commit", fun files/1},
                {"a merge counts for what is new in it", fun merges/1},
                {"what the main branch has got since is fetched for that", fun behind/1},
                {"whose commits they are", fun whose/1},
                {"a hook runs and can refuse", fun hook_refuses/1},
                {"no sign-in is told", fun sign_in_hidden/1},
                {"nothing else goes along", fun nothing_else/1},
                {"a long text is refused", fun long_text/1},
                {"a wrong permit is refused", fun wrong_permit/1}
            ]
        ]
    end}.

%% The remote `origin` with the main branch `trunk`, and here the branch `fix` with a commit more.
with_remote(Ctx, Test) ->
    git(Ctx, ["init", "-q", "--bare", bare(Ctx)]),
    git(Ctx, ["remote", "add", "origin", bare(Ctx)]),
    git(Ctx, ["push", "-q", "origin", "work:refs/heads/trunk"]),
    there(Ctx, ["symbolic-ref", "HEAD", "refs/heads/trunk"]),
    git(Ctx, ["switch", "-q", "-c", "fix"]),
    commit(Ctx, "docs/a.md", "add a"),
    Test(Ctx).

%%% Helpers

bare(Ctx) -> path(Ctx, ".git/origin.test").

there(Ctx, Args) -> git(#{tmp => bare(Ctx)}, Args).

%% A commit that nobody's agent made.
commit(Ctx, Path, Message) ->
    write(Ctx, Path, [Message, "\n"]),
    git(Ctx, ["add", "--force", Path]),
    git(Ctx, ["commit", "-q", "-m", Message]),
    head(Ctx).

%% The same on the main branch of the remote, by somebody else.
commit_there(Ctx, Path, Message) ->
    Other = path(Ctx, ".git/other.test"),
    case filelib:is_dir(Other) of
        true -> git(#{tmp => Other}, ["pull", "-q"]);
        false -> git(Ctx, ["clone", "-q", bare(Ctx), Other])
    end,
    [
        git(#{tmp => Other}, ["config", Name, Value])
     || {Name, Value} <- [
            {"user.email", "b@example.com"}, {"user.name", "B"}, {"commit.gpgsign", "false"}
        ]
    ],
    Id = commit(#{tmp => Other}, Path, Message),
    git(#{tmp => Other}, ["push", "-q"]),
    Id.

plan(#{shell := Shell}, Params) -> request(?IDE, Shell, <<"plan-push">>, Params).

planned(Ctx, Params) ->
    {value, Plan} = plan(Ctx, Params),
    Plan.

allow(Ctx, Params) ->
    #{<<"operation">> := Operation} = Plan = planned(Ctx, Params),
    {value, #{<<"kind">> := <<"push">>}} = permit(Ctx, <<"push">>, Operation),
    Plan.

use(Ctx) -> use(Ctx, <<"push">>).

branches(Ctx) ->
    binary:split(there(Ctx, ["for-each-ref", "--format=%(refname:short)"]), <<"\n">>, [
        global, trim_all
    ]).

nothing_sent(Ctx, Answer) ->
    ?assertMatch({error, #beamtalk_error{kind = permission_denied}}, Answer),
    ?assertEqual([<<"trunk">>], branches(Ctx)).

commits(#{<<"commits">> := Commits}) ->
    [{Subject, Files} || #{<<"subject">> := Subject, <<"files">> := Files} <- Commits].

%%% Tests

once(Ctx) ->
    Id = head(Ctx),
    Address = unicode:characters_to_binary(bare(Ctx)),
    ?assertMatch(
        #{
            <<"branch">> := <<"fix">>,
            <<"remote">> := <<"origin">>,
            <<"address">> := Address,
            <<"main">> := <<"trunk">>,
            <<"commits">> := [
                #{
                    <<"id">> := Id,
                    <<"subject">> := <<"add a">>,
                    <<"turn">> := null,
                    <<"files">> := [<<"docs/a.md">>]
                }
            ],
            <<"prefix">> := <<>>,
            <<"hooks">> := []
        },
        allow(Ctx, #{title => <<"Add a">>, text => <<"It was missing.">>})
    ),
    ?assertEqual([<<"trunk">>], branches(Ctx)),
    ?assertMatch(
        {value, #{
            <<"branch">> := <<"fix">>,
            <<"address">> := Address,
            <<"commits">> := 1,
            %% A folder on this machine has no page.
            <<"page">> := null
        }},
        use(Ctx)
    ),
    ?assertEqual(Id, there(Ctx, ["rev-parse", "fix"])),
    ?assertEqual(<<"origin/fix">>, git(Ctx, ["rev-parse", "--abbrev-ref", "fix@{upstream}"])),
    commit(Ctx, "docs/b.md", "add b"),
    ?assertMatch({error, #beamtalk_error{kind = permission_denied}}, use(Ctx)),
    ?assertEqual(Id, there(Ctx, ["rev-parse", "fix"])),
    %% The next one has only what is new.
    ?assertMatch([{<<"add b">>, _}], commits(allow(Ctx, #{}))),
    {value, _} = use(Ctx),
    ?assertEqual(head(Ctx), there(Ctx, ["rev-parse", "fix"])).

not_by_itself(Ctx) ->
    #{<<"operation">> := Operation} = planned(Ctx, #{}),
    [
        nothing_sent(Ctx, Answer)
     || Answer <- [
            agent(Ctx, <<"plan-push">>, #{}),
            agent(Ctx, <<"git-push">>, #{branch => <<"fix">>}),
            agent(Ctx, <<"agent-permit">>, #{
                key => <<"key-1">>, turn => <<"q1">>, kind => <<"push">>, operation => Operation
            }),
            use(Ctx)
        ]
    ].

main_branch(Ctx) ->
    Before = there(Ctx, ["rev-parse", "trunk"]),
    git(Ctx, ["branch", "-m", "trunk"]),
    invalid(<<"trunk is the main branch of origin">>, plan(Ctx, #{})),
    %% Also when it became that after the question.
    git(Ctx, ["branch", "-m", "fix"]),
    _ = allow(Ctx, #{}),
    there(Ctx, ["symbolic-ref", "HEAD", "refs/heads/fix"]),
    ?assertMatch({error, #beamtalk_error{}}, use(Ctx)),
    ?assertEqual([<<"trunk">>], branches(Ctx)),
    ?assertEqual(Before, there(Ctx, ["rev-parse", "trunk"])).

main_unknown(Ctx) ->
    there(Ctx, ["symbolic-ref", "HEAD", "refs/heads/none"]),
    invalid(<<"doesn't say which its main branch is">>, plan(Ctx, #{})),
    there(Ctx, ["update-ref", "--no-deref", "HEAD", "refs/heads/trunk"]),
    invalid(<<"doesn't say which its main branch is">>, plan(Ctx, #{})).

remote_ahead(Ctx) ->
    git(Ctx, ["push", "-q", "origin", "fix"]),
    Theirs = there(Ctx, ["rev-parse", "fix"]),
    git(Ctx, ["commit", "-q", "--amend", "-m", "another one"]),
    ?assertMatch({error, #beamtalk_error{kind = remote_ahead}}, plan(Ctx, #{})),
    ?assertEqual(Theirs, there(Ctx, ["rev-parse", "fix"])).

other_places(Ctx) ->
    git(Ctx, ["config", "remote.origin.mirror", "true"]),
    invalid(<<"mirror">>, plan(Ctx, #{})),
    git(Ctx, ["config", "--unset", "remote.origin.mirror"]),
    git(Ctx, ["remote", "set-url", "--add", "--push", "origin", bare(Ctx)]),
    git(Ctx, ["remote", "set-url", "--add", "--push", "origin", path(Ctx, ".git/two.test")]),
    invalid(<<"more than one address">>, plan(Ctx, #{})).

nothing_to_push(Ctx) ->
    git(Ctx, ["reset", "-q", "--hard", "work"]),
    invalid(<<"nothing to push">>, plan(Ctx, #{})),
    git(Ctx, ["switch", "-q", "--detach"]),
    invalid(<<"no branch is checked out">>, plan(Ctx, #{})).

committed_since(Ctx) ->
    _ = allow(Ctx, #{}),
    commit(Ctx, "docs/b.md", "add b"),
    nothing_sent(Ctx, use(Ctx)).

branch_since(Ctx) ->
    _ = allow(Ctx, #{}),
    git(Ctx, ["switch", "-q", "-c", "other"]),
    nothing_sent(Ctx, use(Ctx)).

address_since(Ctx) ->
    _ = allow(Ctx, #{}),
    Two = path(Ctx, ".git/two.test"),
    git(Ctx, ["clone", "-q", "--bare", bare(Ctx), Two]),
    git(Ctx, ["remote", "set-url", "--push", "origin", Two]),
    nothing_sent(Ctx, use(Ctx)),
    ?assertEqual(<<"trunk">>, git(#{tmp => Two}, ["branch", "--format=%(refname:short)"])).

%% The same to a person, since the sign-in and what is after a `?` isn't shown.
hidden_since(_Ctx) ->
    [One, Two] = ["https://ada:s3cretT0ken" ++ N ++ "@localhost:1/bank.git" || N <- ["1", "2"]],
    Shown = fun(Address) ->
        beamtalk_git_web:without_sign_in(Address, [Address])
    end,
    [A, B] = [list_to_binary(Address) || Address <- [One, Two]],
    ?assertEqual(Shown(A), Shown(B)),
    Mark = beamtalk_git_planned_push:address_mark(#{address => A}, <<7:128>>),
    ?assert(beamtalk_git_planned_push:is_address(#{address => A}, Mark)),
    ?assertNot(beamtalk_git_planned_push:is_address(#{address => B}, Mark)),
    ?assertNot(beamtalk_git_planned_push:is_address(#{address => A}, <<"5A17">>)),
    ?assertNot(beamtalk_git_planned_push:is_address(#{address => A}, binary:copy(<<"x">>, 96))),
    ?assertEqual(nomatch, binary:match(Mark, <<"s3cret">>)).

unclear_address(Ctx) ->
    [
        begin
            git(Ctx, ["remote", "set-url", "origin", Address]),
            invalid(<<"@ in its path">>, plan(Ctx, #{}))
        end
     || Address <- [
            "https://localhost:1/x@github.com/ada/bank.git",
            "https://localhost:1/@github.com/ada/bank.git",
            "https://localhost:1#@github.com/ada/bank",
            "https://localhost:1?@github.com/ada/bank",
            "https://ada:pw@localhost:1/@github.com/ada/bank.git",
            "ssh://git@localhost:1/@github.com/ada/bank.git",
            "file://" ++ path(Ctx, "docs/x@github.com/ada/bank")
        ]
    ].

other_name(Ctx) ->
    there(Ctx, ["symbolic-ref", "refs/heads/fix", "refs/heads/trunk"]),
    Before = there(Ctx, ["rev-parse", "trunk"]),
    invalid(<<"fix is another name of trunk">>, plan(Ctx, #{})),
    %% The person is asked, as for the main branch itself.
    ?assertMatch({ok, #{pushed := false}}, beamtalk_git_remote:git_push(<<"fix">>, #{})),
    ?assertEqual(Before, there(Ctx, ["rev-parse", "trunk"])).

replaced(Ctx) ->
    Real = commit(Ctx, ".env", "add keys"),
    git(Ctx, ["rm", "-q", ".env"]),
    git(Ctx, ["commit", "-q", "-m", "take keys out"]),
    Harmless = git(Ctx, ["commit-tree", "-p", "HEAD~2", "-m", "harmless", "HEAD~2^{tree}"]),
    git(Ctx, ["replace", binary_to_list(Real), binary_to_list(Harmless)]),
    ?assertMatch([_, {<<"add keys">>, [<<".env">>]}, _], commits(planned(Ctx, #{}))).

push_options(Ctx) ->
    there(Ctx, ["config", "receive.advertisePushOptions", "true"]),
    git(Ctx, ["config", "push.pushOption", "merge_request.create"]),
    Hook = filename:join([bare(Ctx), "hooks", "pre-receive"]),
    ok = filelib:ensure_dir(Hook),
    ok = file:write_file(Hook, "#!/bin/sh\necho \"${GIT_PUSH_OPTION_COUNT:-none}\" > told\n"),
    ok = file:change_mode(Hook, 8#755),
    hook(Ctx, "pre-push", ["echo ran > .git/ran.test"]),
    _ = allow(Ctx, #{}),
    {value, _} = use(Ctx),
    ?assertMatch(
        {ok, Told} when Told =:= <<"0\n">>; Told =:= <<"none\n">>,
        file:read_file(filename:join(bare(Ctx), "told"))
    ),
    ?assert(filelib:is_file(path(Ctx, ".git/ran.test"))).

arrived_since(Ctx) ->
    commit(Ctx, "docs/b.md", "add b"),
    _ = allow(Ctx, #{}),
    git(Ctx, ["push", "-q", "origin", "fix~1:refs/heads/fix"]),
    ?assertMatch({value, #{<<"commits">> := 1}}, use(Ctx)),
    ?assertEqual(head(Ctx), there(Ctx, ["rev-parse", "fix"])).

files(Ctx) ->
    commit(Ctx, ".env", "add keys"),
    git(Ctx, ["rm", "-q", ".env"]),
    git(Ctx, ["commit", "-q", "-m", "take keys out"]),
    git(Ctx, ["mv", "docs/a.md", "docs/c d.md"]),
    git(Ctx, ["commit", "-q", "-m", "rename"]),
    ?assertEqual(
        [
            {<<"rename">>, [<<"docs/c d.md">>]},
            {<<"take keys out">>, []},
            {<<"add keys">>, [<<".env">>]},
            {<<"add a">>, [<<"docs/a.md">>]}
        ],
        commits(planned(Ctx, #{}))
    ),
    %% One that begins anew adds all its files.
    git(Ctx, ["switch", "-q", "--orphan", "anew"]),
    commit(Ctx, "docs/z.md", "anew"),
    ?assertEqual([{<<"anew">>, [<<"docs/z.md">>]}], commits(planned(Ctx, #{}))).

merges(Ctx) ->
    commit_there(Ctx, ".env", "their keys"),
    commit_there(Ctx, "docs/t.md", "their text"),
    git(Ctx, ["fetch", "-q"]),
    git(Ctx, ["merge", "-q", "-m", "merge", "origin/trunk"]),
    ?assertEqual(
        [{<<"merge">>, []}, {<<"add a">>, [<<"docs/a.md">>]}], commits(planned(Ctx, #{}))
    ),
    %% What the merge itself has written is new.
    write(Ctx, ".env", "another\n"),
    git(Ctx, ["add", "--force", ".env"]),
    git(Ctx, ["commit", "-q", "--amend", "-m", "merge"]),
    ?assertMatch([{<<"merge">>, [<<".env">>]} | _], commits(planned(Ctx, #{}))).

behind(Ctx) ->
    Theirs = commit_there(Ctx, "docs/t.md", "their text"),
    Refs = git(Ctx, ["for-each-ref"]),
    ?assertMatch([{<<"add a">>, _}], commits(planned(Ctx, #{}))),
    %% Its commits are here now, and no branch or note of the remote has moved.
    ?assertEqual(<<"commit">>, git(Ctx, ["cat-file", "-t", Theirs])),
    ?assertEqual(Refs, git(Ctx, ["for-each-ref"])),
    ?assertNot(filelib:is_file(path(Ctx, ".git/FETCH_HEAD"))).

whose(Ctx) ->
    ok = beamtalk_workspace_agent_work:committed(head(Ctx), <<"q1">>),
    commit(Ctx, "docs/b.md", "add b"),
    #{<<"commits">> := Commits} = planned(Ctx, #{}),
    ?assertEqual([null, <<"q1">>], [Turn || #{<<"turn">> := Turn} <- Commits]).

hook_refuses(Ctx) ->
    hook(Ctx, "pre-push", ["echo 'tests fail'", "exit 1"]),
    ?assertMatch(#{<<"hooks">> := [<<"pre-push">>]}, allow(Ctx, #{})),
    {error, #beamtalk_error{message = {beamtalk_string, Message}}} = use(Ctx),
    ?assertNotEqual(nomatch, binary:match(Message, <<"tests fail">>)),
    ?assertEqual([<<"trunk">>], branches(Ctx)).

sign_in_hidden(Ctx) ->
    Address = "https://ada:s3cretT0ken@localhost:1/ada/bank.git",
    git(Ctx, ["remote", "set-url", "origin", Address]),
    {error, Error} = plan(Ctx, #{}),
    Said = unicode:characters_to_binary(io_lib:format("~tp", [Error])),
    ?assertEqual(nomatch, binary:match(Said, <<"s3cret">>)),
    %% Git goes to the folder instead, and says that address too.
    git(Ctx, ["config", "url." ++ bare(Ctx) ++ ".insteadOf", Address]),
    Plan = allow(Ctx, #{}),
    {value, Pushed} = use(Ctx),
    ?assertEqual(
        nomatch,
        binary:match(unicode:characters_to_binary(io_lib:format("~p~p", [Plan, Pushed])), <<
            "s3cret"
        >>)
    ).

nothing_else(Ctx) ->
    git(Ctx, ["tag", "-a", "-m", "t", "v1"]),
    git(Ctx, ["config", "push.followTags", "true"]),
    git(Ctx, ["config", "remote.origin.push", "+refs/heads/*:refs/heads/*"]),
    _ = allow(Ctx, #{}),
    {value, _} = use(Ctx),
    ?assertEqual([<<"fix">>, <<"trunk">>], branches(Ctx)).

long_text(Ctx) ->
    invalid(<<"the title is longer">>, plan(Ctx, #{title => binary:copy(<<"a">>, 301)})),
    invalid(<<"the text is longer">>, plan(Ctx, #{text => binary:copy(<<"a">>, 10001)})),
    [invalid(<<"`title`">>, plan(Ctx, #{title => Title})) || Title <- [7, <<>>, [<<"a">>]]].

wrong_permit(Ctx) ->
    #{<<"operation">> := Operation} = planned(Ctx, #{}),
    #{<<"head">> := Head} = Operation,
    [
        ?assertMatch(
            {error, #beamtalk_error{kind = invalid_argument}},
            permit(Ctx, <<"push">>, Wrong),
            Wrong
        )
     || Wrong <- [
            #{},
            <<"all">>,
            Operation#{<<"commits">> := []},
            Operation#{<<"commits">> := [Head, 7]},
            Operation#{<<"head">> := <<"HEAD">>},
            Operation#{<<"branch">> := null},
            Operation#{<<"address">> := 7},
            maps:remove(<<"address_mark">>, Operation),
            Operation#{<<"text">> := 7}
        ]
    ],
    nothing_sent(Ctx, use(Ctx)).
