%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_git_planned_commit).

%%% **DDD Context:** Workspace Context

-moduledoc """
A commit that is shown to somebody first and then made just so, or not at all (ADR 0169
Amendment 6). A hosted agent asks for it, the IDE shows `plan/1`, and with the person's yes
`commit/2` carries it out.

The person's own `beamtalk_git:git_commit/2` commits what is staged. This one takes the files
it is given and no others, as they are on disk: what somebody has staged stays staged and is not in
it. It can make a new branch first, and never goes to one that exists. It never changes a commit.

The plan puts the files into an index of its own, so the tree of the commit is known
before anybody is asked. `commit/2` works that out again and stops if anything differs: the branch, the
commit it stands on, or a byte or the mode of a file. Git makes the commit itself, with the person's
configuration, and runs the repository's hooks. A hook can change the commit on the way. So
the commit is compared with the plan afterwards, and what differs is in the answer.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([plan/1, commit/2, target/1]).
%% For `beamtalk_git_planned_push`.
-export([hooks/2, git/3, each/2]).
-export_type([request/0, allowed/0]).

-type request() :: #{
    message := binary(), files := [binary()], new_branch := binary() | nil
}.
%% The request, and what it was looked at with. `branch` is the one that is checked out.
-type allowed() :: #{
    message := binary(),
    files := [binary()],
    new_branch := binary() | nil,
    branch := binary() | nil,
    head := binary(),
    tree := binary()
}.
%% `questions` are those that an agent changed the file for, or `unknown` when somebody else did,
%% too, or it can't be told.
-type file() :: #{
    path := binary(),
    change := added | changed | deleted,
    questions := [binary()] | unknown
}.

-define(OP, git_commit).
-define(MAX_FILES, 100).
-define(MAX_MESSAGE_BYTES, 10000).
%% How many of the files that could be named an answer lists.
-define(MAX_NAMED, 20).
%% What git runs at a commit. The last one is for a new branch.
-define(HOOKS, [
    <<"pre-commit">>,
    <<"prepare-commit-msg">>,
    <<"commit-msg">>,
    <<"post-commit">>,
    <<"post-index-change">>,
    <<"pre-auto-gc">>,
    <<"reference-transaction">>
]).

%%% ============================================================================
%%% The plan
%%% ============================================================================

-doc """
What `commit/2` would do now. `on_main` is whether the commit would go to the remote's default
branch, or that isn't known. `hooks` names the hooks that will run.
""".
-spec plan(request()) ->
    {ok, #{
        allowed := allowed(),
        files := [file()],
        on_main := boolean(),
        hooks := [binary()]
    }}
    | {error, #beamtalk_error{}}.
plan(Request) ->
    with_project(fun(Project) ->
        maybe
            {ok, #{changes := Changes} = Looked} ?= look(Request, Project),
            Allowed = maps:remove(changes, Looked),
            {ok, Files} ?= each(fun(Change) -> whose(Change, Project) end, Changes),
            {ok, #{main := Main}} ?= beamtalk_git_remote:git_branch(),
            {ok, Hooks} ?= hooks(hooks_of(Request), Project),
            {ok, #{
                allowed => Allowed,
                files => Files,
                on_main => Main =:= nil orelse Main =:= target(Allowed),
                hooks => Hooks
            }}
        end
    end).

-doc "The branch that the commit goes to.".
-spec target(allowed()) -> binary().
target(#{new_branch := nil, branch := Branch}) -> Branch;
target(#{new_branch := New}) -> New.

-spec look(request(), beamtalk_git:project()) -> {ok, map()} | {error, #beamtalk_error{}}.
look(#{message := Message0, files := Files0, new_branch := New}, Project) ->
    maybe
        {ok, Message} ?= message(Message0),
        ok ?= nothing_under_way(Project),
        {ok, Branch} ?= beamtalk_git:current_branch(?OP, Project),
        ok ?= branch(New, Branch, Project),
        {ok, Head} ?= head(Project),
        {ok, Files} ?= files(Files0, Project),
        {ok, Tree, Changes} ?= tree(Head, Files, Project),
        {ok, #{
            message => Message,
            files => Files,
            new_branch => New,
            branch => Branch,
            head => Head,
            tree => Tree,
            changes => Changes
        }}
    end.

-spec message(binary()) -> {ok, binary()} | {error, #beamtalk_error{}}.
message(Message0) ->
    Message = string:trim(binary:replace(Message0, <<"\r\n">>, <<"\n">>, [global])),
    if
        Message =:= <<>> ->
            {error, refused(<<"the commit message is empty">>)};
        byte_size(Message) > ?MAX_MESSAGE_BYTES ->
            {error, refused(<<"the commit message is longer than 10,000 bytes">>)};
        true ->
            case re:run(Message, <<"[\\x00-\\x08\\x0B-\\x1F\\x7F]">>, [{capture, none}]) of
                nomatch -> {ok, Message};
                match -> {error, refused(<<"the commit message has a control character">>)}
            end
    end.

%% Git makes no commit of single files while a merge or the like is open. After a squash or a
%% `cherry-pick -n` it does, and forgets the message that is prepared for the person's commit.
-spec nothing_under_way(beamtalk_git:project()) -> ok | {error, #beamtalk_error{}}.
nothing_under_way(#{dir := Dir} = Project) ->
    case git([<<"rev-parse">>, <<"--absolute-git-dir">>], Project) of
        {ok, GitDir} ->
            Marks = [
                "MERGE_HEAD",
                "CHERRY_PICK_HEAD",
                "REVERT_HEAD",
                "rebase-merge",
                "rebase-apply",
                "SQUASH_MSG",
                "MERGE_MSG"
            ],
            Within = filename:absname(native(line(GitDir)), native(Dir)),
            case lists:any(fun(Mark) -> filelib:is_file(filename:join(Within, Mark)) end, Marks) of
                false ->
                    ok;
                true ->
                    {error,
                        refused(<<
                            "a merge, a rebase or the like isn't finished in this repository. The "
                            "person has to finish it"
                        >>)}
            end;
        {error, _} = Err ->
            Err
    end.

-spec branch(binary() | nil, binary() | nil, beamtalk_git:project()) ->
    ok | {error, #beamtalk_error{}}.
branch(nil, nil, _Project) ->
    {error, refused(<<"no branch is checked out. Give the name of a new one">>)};
branch(nil, _Current, _Project) ->
    ok;
branch(New, New, _Project) ->
    {error,
        refused(<<
            (beamtalk_git:printable(New))/binary,
            " is the branch that is checked out, so it is no new one. Leave it out to commit there"
        >>)};
branch(New, _Current, Project) ->
    maybe
        ok ?= beamtalk_git:check_branch_name(?OP, New, Project),
        beamtalk_git:check_not_taken(New, Project)
    end.

-spec head(beamtalk_git:project()) -> {ok, binary()} | {error, #beamtalk_error{}}.
head(Project) ->
    Args = [<<"rev-parse">>, <<"--quiet">>, <<"--verify">>, <<"HEAD^{commit}">>],
    case beamtalk_git:run_git_at(?OP, Args, Project) of
        {ok, Head, 0} ->
            {ok, line(Head)};
        {ok, _, _} ->
            {error,
                refused(
                    <<"there is no commit yet in this repository. The person has to make the first">>
                )};
        {error, _} = Err ->
            Err
    end.

%% The files in question, each a changed one of the project. A commit would close the conflict in
%% one, and what of a file is staged apart would be lost.
-spec files([binary()], beamtalk_git:project()) ->
    {ok, [binary()]} | {error, #beamtalk_error{}}.
files([], _Project) ->
    {error, refused(<<"no file is named">>)};
files(Files, _Project) when length(Files) > ?MAX_FILES ->
    {error, refused(<<"these are more than 100 files. The person can commit them">>)};
files(Files0, Project) ->
    Files = lists:usort(Files0),
    maybe
        {ok, Changed} ?= beamtalk_git:every_changed_file(?OP, Project),
        [] ?= [F || <<"-", _/binary>> = F <- Files],
        [] ?= [F || F <- Files, not is_map_key(F, Changed)],
        [] ?=
            [
                {F, S}
             || F <- Files, S <- [state(F, Changed, Project)], S =:= unmerged orelse S =:= split
            ],
        {ok, Files}
    else
        [{Unmerged, unmerged} | _] ->
            {error, refused(<<Unmerged/binary, " has a conflict that isn't resolved">>)};
        [{Split, split} | _] ->
            {error,
                refused(<<
                    Split/binary,
                    ": what is staged of it isn't what is on disk. The person can commit it"
                >>)};
        [<<"-", _/binary>> = Option | _] ->
            {error,
                refused(<<Option/binary, ": a name that begins with '-' can't be committed here">>)};
        [Unchanged | _] ->
            {error, unchanged(Unchanged, Project)};
        {error, _} = Err ->
            Err
    end.

%% Git names no file that it ignores. So one that was taken out of git, and is ignored now, looks
%% like a deleted one.
-spec state(binary(), #{binary() => atom()}, beamtalk_git:project()) -> atom().
state(File, Changed, #{dir := Dir} = Project) ->
    case Changed of
        #{File := known} ->
            Tracked = [<<"ls-files">>, <<"--error-unmatch">>, <<"--">>, File],
            maybe
                {ok, _} ?= file:read_link_info(filename:join(native(Dir), native(File))),
                {ok, _, Code} ?= beamtalk_git:run_git_at(?OP, Tracked, Project),
                true ?= Code =/= 0,
                split
            else
                _ -> known
            end;
        #{File := State} ->
            State
    end.

-spec unchanged(binary(), beamtalk_git:project()) -> #beamtalk_error{}.
unchanged(File, Project) ->
    Hint =
        case beamtalk_git:every_changed_file(?OP, Project) of
            {ok, Changed} when map_size(Changed) > 0 ->
                Names = [beamtalk_git:printable(F) || F <- lists:sort(maps:keys(Changed))],
                More =
                    case length(Names) > ?MAX_NAMED of
                        true -> <<", ...">>;
                        false -> <<>>
                    end,
                [<<"Changed are: ">>, lists:join(<<", ">>, lists:sublist(Names, ?MAX_NAMED)), More];
            _ ->
                <<"No file of the project is changed. Edits have to be saved first.">>
        end,
    beamtalk_error:with_hint(
        refused(<<File/binary, " is no changed file of the project">>), iolist_to_binary(Hint)
    ).

%% The tree that the commit gets, and how it differs from that of `Head`.
-spec tree(binary(), [binary()], beamtalk_git:project()) ->
    {ok, binary(), [map()]} | {error, #beamtalk_error{}}.
tree(Head, Files, #{prefix := Prefix} = Project) ->
    Name = <<"beamtalk-commit-", (binary:encode_hex(crypto:strong_rand_bytes(12)))/binary>>,
    {beamtalk_string, Temp} = beamtalk_file:'tempDirectory'(),
    Index = filename:join(Temp, Name),
    #{env := Env} = Project,
    Apart = Project#{env := Env#{<<"GIT_INDEX_FILE">> => Index}},
    try
        maybe
            {ok, _} ?= git([<<"read-tree">>, Head], Apart),
            %% `--force`, as git refuses a file that it tracks in a folder that it ignores. One that
            %% it ignores is not among these (`files/2`).
            {ok, _} ?= git([<<"add">>, <<"--all">>, <<"--force">>, <<"--">> | Files], Apart),
            {ok, Written} ?= git([<<"write-tree">>], Apart),
            Tree = line(Written),
            {ok, Changes} ?= differences(Head, Tree, Project),
            Names = [Path || #{path := Path} <- Changes],
            Asked = [<<Prefix/binary, File/binary>> || File <- Files],
            case {Asked -- Names, Names -- Asked} of
                {[], []} ->
                    in_the_project(Tree, Changes, Prefix);
                %% Only its line ends differ, for one.
                {[Same | _], _} ->
                    {error,
                        refused(<<
                            (beamtalk_git:printable(Same))/binary,
                            " has nothing that a commit would change"
                        >>)};
                %% A folder is where a file was, or the reverse.
                {[], [Other | _]} ->
                    {error,
                        refused(<<
                            "these files can't be committed without ",
                            (beamtalk_git:printable(Other))/binary
                        >>)}
            end
        end
    after
        [file:delete(native(<<Index/binary, End/binary>>)) || End <- [<<>>, <<".lock">>]]
    end.

-spec in_the_project(binary(), [map()], binary()) ->
    {ok, binary(), [map()]} | {error, #beamtalk_error{}}.
in_the_project(Tree, Changes, Prefix) ->
    case [Path || #{path := Path, special := true} <- Changes] of
        [] ->
            {ok, Tree, [
                Change#{path := File}
             || #{path := Path} = Change <- Changes,
                {ok, File} <- [beamtalk_git:project_relative(Prefix, Path)]
            ]};
        [Path | _] ->
            {error,
                refused(<<
                    (beamtalk_git:printable(Path))/binary,
                    " is a link or a repository of its own. The person can commit it"
                >>)}
    end.

%% Each file by which the two trees differ, with its name in the repository.
-spec differences(binary(), binary(), beamtalk_git:project()) ->
    {ok, [map()]} | {error, #beamtalk_error{}}.
differences(From, To, Project) ->
    Args = [
        <<"diff-tree">>,
        <<"-r">>,
        <<"-z">>,
        <<"--raw">>,
        <<"--no-renames">>,
        <<"--ignore-submodules=none">>,
        From,
        To
    ],
    maybe
        {ok, Output} ?= git([<<"-c">>, <<"diff.relative=false">> | Args], Project),
        {ok, raw(binary:split(Output, <<0>>, [global, trim_all]))}
    end.

%% `:<old mode> <new mode> <old id> <new id> <letter>`, and the path in the next record.
-spec raw([binary()]) -> [map()].
raw([<<":", Record/binary>>, Path | Rest]) ->
    [OldMode, NewMode, _, _, _] = binary:split(Record, <<" ">>, [global]),
    Change =
        case {OldMode, NewMode} of
            {<<"000000">>, _} -> added;
            {_, <<"000000">>} -> deleted;
            _ -> changed
        end,
    [
        #{
            path => Path,
            change => Change,
            special => lists:any(fun is_special/1, [OldMode, NewMode]),
            %% The saves of an agent never make a file one that can be run, nor the reverse.
            new_mode => Change =/= deleted andalso NewMode =/= mode_expected(OldMode)
        }
        | raw(Rest)
    ];
raw([]) ->
    [].

-spec is_special(binary()) -> boolean().
is_special(Mode) -> lists:member(Mode, [<<"120000">>, <<"160000">>]).

-spec mode_expected(binary()) -> binary().
mode_expected(<<"000000">>) -> <<"100644">>;
mode_expected(Mode) -> Mode.

%% Whose work the change is.
-spec whose(map(), beamtalk_git:project()) -> {ok, file()} | {error, #beamtalk_error{}}.
whose(#{path := Path, change := Change, new_mode := true}, _Project) ->
    {ok, #{path => Path, change => Change, questions => unknown}};
whose(#{path := Path, change := Change}, #{dir := Dir} = Project) ->
    maybe
        {ok, Committed} ?= committed(Path, Change, Project),
        Now =
            case file:read_file(filename:join(native(Dir), native(Path))) of
                {ok, Bytes} -> beamtalk_workspace_agent_work:content_of(Bytes);
                {error, _} -> absent
            end,
        Questions = beamtalk_workspace_agent_work:questions_of(Path, Committed, Now),
        {ok, #{path => Path, change => Change, questions => Questions}}
    end.

%% The file as the last commit has it, as git would put it on disk.
-spec committed(binary(), atom(), beamtalk_git:project()) ->
    {ok, beamtalk_workspace_agent_work:content()} | {error, #beamtalk_error{}}.
committed(_Path, added, _Project) ->
    {ok, absent};
committed(Path, _Change, #{prefix := Prefix} = Project) ->
    Args = [<<"cat-file">>, <<"--filters">>, <<"HEAD:", Prefix/binary, Path/binary>>],
    maybe
        {ok, Bytes} ?= git(Args, Project),
        {ok, beamtalk_workspace_agent_work:content_of(Bytes)}
    end.

-spec hooks_of(request()) -> [binary()].
hooks_of(#{new_branch := nil}) -> ?HOOKS;
hooks_of(_Request) -> ?HOOKS ++ [<<"post-checkout">>].

%% Those of the hooks `Names` that the repository has.
-spec hooks([binary()], beamtalk_git:project()) ->
    {ok, [binary()]} | {error, #beamtalk_error{}}.
hooks(Names, #{dir := Dir} = Project) ->
    maybe
        {ok, Common} ?= git([<<"rev-parse">>, <<"--git-common-dir">>], Project),
        {ok, Top} ?= git([<<"rev-parse">>, <<"--show-toplevel">>], Project),
        %% The last value is the one that `beamtalk_git` sets for every other command.
        {ok, Given} ?=
            git([<<"config">>, <<"--path">>, <<"--get-all">>, <<"core.hooksPath">>], Project),
        {ok, Set} ?= config_hooks(Project),
        Folder =
            case lists:reverse(binary:split(Given, <<"\n">>, [global, trim_all])) of
                [_Ours, Path | _] -> filename:absname(native(line(Path)), native(line(Top)));
                _ -> filename:join(filename:absname(native(line(Common)), native(Dir)), "hooks")
            end,
        {ok, [
            Name
         || Name <- Names,
            lists:member(Name, Set) orelse filelib:is_file(filename:join(Folder, native(Name)))
        ]}
    end.

%% `git replace` would show another commit than the one that is there.
-spec with_project(fun((beamtalk_git:project()) -> A)) -> A | {error, #beamtalk_error{}}.
with_project(Fun) ->
    beamtalk_git:with_project(?OP, fun(Project) ->
        Fun(Project#{env => #{<<"GIT_NO_REPLACE_OBJECTS">> => <<"1">>}})
    end).

%% Hooks can be in the configuration, too: `hook.<name>.event`.
-spec config_hooks(beamtalk_git:project()) -> {ok, [binary()]} | {error, #beamtalk_error{}}.
config_hooks(Project) ->
    Args = [<<"config">>, <<"--null">>, <<"--get-regexp">>, <<"^hook\\..*\\.event$">>],
    case beamtalk_git:run_git_at(?OP, Args, Project) of
        {ok, Output, 0} ->
            Records = binary:split(Output, <<0>>, [global, trim_all]),
            {ok, [Event || Record <- Records, [_, Event] <- [binary:split(Record, <<"\n">>)]]};
        {ok, _, _} ->
            {ok, []};
        {error, _} = Err ->
            Err
    end.

%%% ============================================================================
%%% The commit
%%% ============================================================================

-doc """
Make the commit of `plan/1` that somebody allowed, for the question of an agent. `{error, changed}`
and nothing is done when it would be another one by now.

`branch` and `commit` say where it is. `differs` is `nil`, or what isn't as it was allowed:
`files`, relative to the repository, and whether the `message` is another one; neither if only the
place is another, or it can't be told. Such a commit stays, and doesn't count as the agent's. `hook` is what a hook printed that failed after the new branch was made.
""".
-spec commit(allowed(), binary()) ->
    {ok, #{
        branch := binary(),
        commit := binary(),
        files := [binary()],
        hook := binary() | nil,
        differs := nil | #{files := [binary()], message := boolean()}
    }}
    | {error, changed | #beamtalk_error{}}.
commit(#{new_branch := New, tree := Tree, head := Head, files := Files} = Allowed, Question) ->
    maybe
        ok ?= still(Allowed),
        {ok, Hook} ?= make_branch(New),
        %% With the time of an operation of its own, as the hooks of a commit can need it.
        with_project(fun(Project) ->
            maybe
                {ok, Tree, _} ?= tree(Head, Files, Project),
                {ok, Id} ?= made(Allowed, Project),
                Differs = differs(Id, Allowed, beamtalk_git:renewed(Project)),
                ok = own(Id, Differs, Question),
                {ok, #{
                    branch => target(Allowed),
                    commit => Id,
                    files => Files,
                    hook => Hook,
                    differs => Differs
                }}
            else
                {ok, _Tree, _} ->
                    {error, on_new_branch(refused(<<"its hook changed the files">>), New)};
                {error, #beamtalk_error{} = Error} ->
                    {error, on_new_branch(Error, New)}
            end
        end)
    end.

%% The commit is there, whatever comes after. One that can't be compared counts as another one.
-spec differs(binary(), allowed(), beamtalk_git:project()) ->
    nil | #{files := [binary()], message := boolean()}.
differs(Id, Allowed, Project) ->
    case compare(Id, Allowed, Project) of
        {ok, Differs} -> Differs;
        {error, _} -> #{files => [], message => false}
    end.

-spec still(allowed()) -> ok | {error, changed | #beamtalk_error{}}.
still(Allowed) ->
    Request = maps:with([message, files, new_branch], Allowed),
    Now = with_project(fun(Project) -> look(Request, Project) end),
    case Now of
        {ok, Found} ->
            case maps:remove(changes, Found) =:= Allowed of
                true -> ok;
                false -> {error, changed}
            end;
        {error, #beamtalk_error{kind = invalid_argument}} ->
            {error, changed};
        {error, _} = Err ->
            Err
    end.

-spec make_branch(binary() | nil) -> {ok, binary() | nil} | {error, #beamtalk_error{}}.
make_branch(nil) ->
    {ok, nil};
make_branch(New) ->
    case beamtalk_git:git_new_branch(New) of
        {ok, #{hook := nil}} ->
            {ok, nil};
        {ok, #{hook := Text}} ->
            {ok, clean(Text)};
        {error, #beamtalk_error{message = {beamtalk_string, Message}} = Error} ->
            {error, beamtalk_error:with_message(Error, clean(Message))}
    end.

%% What went wrong after the branch was made.
-spec on_new_branch(#beamtalk_error{}, binary() | nil) -> #beamtalk_error{}.
on_new_branch(Error, nil) ->
    Error;
on_new_branch(#beamtalk_error{message = {beamtalk_string, Message}} = Error, New) ->
    beamtalk_error:with_message(Error, <<
        "the branch ",
        New/binary,
        " is made and checked out, but nothing was committed: ",
        Message/binary
    >>).

%% The commit that stands on the one before. A hook that fails after it, or takes too long,
%% doesn't undo it.
-spec made(allowed(), beamtalk_git:project()) -> {ok, binary()} | {error, #beamtalk_error{}}.
made(#{message := Message, files := Files, head := Head} = Allowed, Project) ->
    maybe
        {ok, Changed} ?= beamtalk_git:every_changed_file(?OP, Project),
        New = [F || F <- Files, maps:get(F, Changed, known) =:= new],
        %% Git commits single files only if it knows them.
        ok ?= make_known(New, Project),
        Result = beamtalk_git:run_mutation(
            ?OP,
            [
                <<"-c">>,
                <<"i18n.commitEncoding=UTF-8">>,
                <<"commit">>,
                <<"--only">>,
                <<"--cleanup=verbatim">>,
                <<"-m">>,
                Message,
                <<"--">>
            ] ++ Files,
            Project
        ),
        case head(beamtalk_git:last_look(Project)) of
            {ok, Id} when Id =/= Head ->
                its_own(Id, Result, New, Allowed, Project);
            _ ->
                ok = make_unknown(New, beamtalk_git:renewed(Project)),
                {error, not_made(Result, beamtalk_git:renewed(Project))}
        end
    end.

%% When git says that it failed, the new commit can be somebody else's. It is this one if it is what
%% was allowed: git can fail after it, too.
-spec its_own(
    binary(),
    {ok, binary(), non_neg_integer()} | {error, #beamtalk_error{}},
    [binary()],
    allowed(),
    beamtalk_git:project()
) -> {ok, binary()} | {error, #beamtalk_error{}}.
its_own(Id, {ok, _, Code} = Result, New, Allowed, Project) when Code =/= 0 ->
    case compare(Id, Allowed, beamtalk_git:renewed(Project)) of
        {ok, nil} ->
            {ok, Id};
        _ ->
            ok = make_unknown(New, beamtalk_git:renewed(Project)),
            {error, not_made(Result, beamtalk_git:renewed(Project))}
    end;
its_own(Id, _Result, _New, _Allowed, _Project) ->
    {ok, Id}.

-spec make_known([binary()], beamtalk_git:project()) -> ok | {error, #beamtalk_error{}}.
make_known([], _Project) ->
    ok;
make_known(New, Project) ->
    case git([<<"add">>, <<"--intent-to-add">>, <<"--">> | New], Project) of
        {ok, _} -> ok;
        {error, _} = Err -> Err
    end.

%% As it was. Nothing depends on it: a file that git only knows of is still a new one.
-spec make_unknown([binary()], beamtalk_git:project()) -> ok.
make_unknown([], _Project) ->
    ok;
make_unknown(New, Project) ->
    _ = beamtalk_git:run_git_at(?OP, [<<"reset">>, <<"--quiet">>, <<"--">> | New], Project),
    ok.

-spec not_made(
    {ok, binary(), non_neg_integer()} | {error, #beamtalk_error{}}, beamtalk_git:project()
) -> #beamtalk_error{}.
not_made({ok, Output, Code}, Project) ->
    Told = beamtalk_git_remote:without_sign_ins(Output, Project),
    beamtalk_git:exit_error(?OP, Code, beamtalk_git:with_stderr(<<"git commit failed">>, Told));
not_made({error, Error}, _Project) ->
    Error.

-spec clean(binary()) -> binary().
clean(Text) ->
    Cleaned = with_project(fun(Project) ->
        {ok, beamtalk_git_remote:without_sign_ins(Text, Project)}
    end),
    case Cleaned of
        {ok, Clean} -> Clean;
        {error, _} -> <<>>
    end.

%% What isn't as allowed in the commit `Id`, which may not be the only new one.
-spec compare(binary(), allowed(), beamtalk_git:project()) ->
    {ok, nil | #{files := [binary()], message := boolean()}} | {error, #beamtalk_error{}}.
compare(Id, #{tree := Tree, head := Head, message := Message} = Allowed, Project) ->
    Args = [
        <<"log">>,
        <<"-1">>,
        <<"--no-show-signature">>,
        <<"--encoding=UTF-8">>,
        <<"--format=%T%n%P%n%B">>,
        Id,
        <<"--">>
    ],
    maybe
        {ok, Output} ?= git(Args, Project),
        {ok, Branch} ?= beamtalk_git:current_branch(?OP, Project),
        [Has, After] = binary:split(Output, <<"\n">>),
        [Parents, Text] = binary:split(After, <<"\n">>),
        Said = string:trim(Text, trailing),
        case {Has, Parents, Said, Branch} =:= {Tree, Head, Message, target(Allowed)} of
            true ->
                {ok, nil};
            false ->
                maybe
                    {ok, Differences} ?= differences(Tree, Has, Project),
                    {ok, #{
                        files => [beamtalk_git:printable(P) || #{path := P} <- Differences],
                        message => Said =/= Message
                    }}
                end
        end
    end.

-spec own(binary(), nil | map(), binary()) -> ok.
own(Id, nil, Question) -> beamtalk_workspace_agent_work:committed(Id, Question);
own(_Id, _Differs, _Question) -> ok.

%%% ============================================================================
%%% Helpers
%%% ============================================================================

%% What a command of git prints that has to succeed.
-spec git([binary()], beamtalk_git:project()) -> {ok, binary()} | {error, #beamtalk_error{}}.
git(Args, Project) -> git(?OP, Args, Project).

-spec git(atom(), [binary()], beamtalk_git:project()) ->
    {ok, binary()} | {error, #beamtalk_error{}}.
git(Op, Args, Project) ->
    case beamtalk_git:run_git_at(Op, Args, Project) of
        {ok, Output, 0} ->
            {ok, Output};
        {ok, Output, Code} ->
            Told = beamtalk_git_remote:without_sign_ins(Output, Project),
            {error,
                beamtalk_git:exit_error(Op, Code, beamtalk_git:with_stderr(<<"git failed">>, Told))};
        {error, _} = Err ->
            Err
    end.

-spec each(fun((A) -> {ok, B} | {error, E}), [A]) -> {ok, [B]} | {error, E}.
each(_Fun, []) ->
    {ok, []};
each(Fun, [First | Rest]) ->
    maybe
        {ok, One} ?= Fun(First),
        {ok, Others} ?= each(Fun, Rest),
        {ok, [One | Others]}
    end.

-spec line(binary()) -> binary().
line(Output) -> string:trim(Output, trailing, "\r\n").

-spec native(binary()) -> file:filename().
native(Path) -> beamtalk_native_text:to_native(Path).

-spec refused(binary()) -> #beamtalk_error{}.
refused(Message) ->
    beamtalk_error:with_message(beamtalk_error:new(invalid_argument, 'Git', ?OP), Message).
