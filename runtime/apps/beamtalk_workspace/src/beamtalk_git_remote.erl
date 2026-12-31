%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_git_remote).

%%% **DDD Context:** Workspace Context

-moduledoc """
The project's branch and its remote (BT-7484): which branch is checked out, what of it
the remote doesn't have, and the push.

* `git_branch/0` never asks the remote, so it needs no network and no sign-in.
* `git_push/2` sends the branch that is checked out to the branch of the same name on
  its remote, and makes that one its upstream. Only this and `beamtalk_git_planned_push`,
  which is made of the same parts, talk to a remote.

== The push ==

It is the person's own `git push`, with their configuration, credential helper and ssh
keys, and it runs the repository's `pre-push` hook. It is never forced: git gets one
plain refspec and no option that forces, no tags beside it, and a remote that is set up
as a mirror is refused. Before anything is sent the remote is asked for two things:

* its default branch. A push to that needs `main_too`, else the answer is that it asks.
* the commit its branch of the same name is at. When that isn't one the project has
  below its own, the remote has work that would be lost, and nothing is sent.

Between that question and the push somebody else can push. Then the remote itself
refuses, since the push isn't forced.

A remote that doesn't say which branch is its default is asked about the same way: only the
person can tell then.

Afterwards `git_branch/0` knows the push by git's own note of the remote's branch. In a
clone of a single branch (`--single-branch`, `--depth`) git keeps none for the others, so
it goes on counting their commits as unpushed. A second push then sends nothing.

== No questions ==

There is no terminal here to answer one, so git and ssh are told not to ask: a missing
sign-in is an error that names the command for a terminal. Each call to the remote also
has a deadline.

A workspace starts with a cleared environment. What a sign-in needs from there is the
address of the ssh agent, which the caller passes as `ssh_auth_sock`.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("kernel/include/file.hrl").

-export([git_branch/0, git_push/2]).
%% For `beamtalk_git_planned_commit`.
-export([without_sign_ins/2]).
%% For `beamtalk_git_planned_push`.
-export([with_project/2, target/3, ask_remote/2, nothing_lost/3, fetch_only/3, send/3]).
-export_type([push_options/0, target/0]).

%% How long the remote may take to answer the question before a push.
-define(ASK_MS, 60000).
%% A `pre-push` hook can run a whole test suite.
-define(PUSH_MS, 900000).
-define(MAX_OUTPUT_BYTES, 1048576).
%% What is shown of git's output when it fails; the reason is at its end.
-define(SHOWN_BYTES, 4000).
%% More commits than this are not counted.
-define(MAX_COUNTED, <<"--max-count=1000">>).

-type push_options() :: #{
    main_too => boolean(),
    ssh_auth_sock => binary() | undefined,
    ask_ms => pos_integer(),
    push_ms => pos_integer()
}.

%% Everything but the calls to the remote stays on this machine. In a partial clone git
%% would otherwise fetch a commit that is missing, and ask for a sign-in on the way.
-spec with_project(
    atom(), fun((beamtalk_git:project()) -> {ok, T} | {error, #beamtalk_error{}})
) -> {ok, T} | {error, #beamtalk_error{}}.
with_project(Selector, Fun) ->
    beamtalk_git:with_project(Selector, fun(Project) ->
        Fun(Project#{
            env => (no_questions())#{
                %% The first one is for git 2.45 and later. No protocol is named by "".
                <<"GIT_NO_LAZY_FETCH">> => <<"1">>,
                %% `git replace` would show another commit than the one that a push sends.
                <<"GIT_NO_REPLACE_OBJECTS">> => <<"1">>,
                <<"GIT_ALLOW_PROTOCOL">> => <<>>
            }
        })
    end).

%%% ============================================================================
%%% The branch
%%% ============================================================================

-doc """
Which branch is checked out, where a push of it goes, and what is still to push:

* `branch`: its name, also before its first commit; `nil` when none is checked out.
* `remote`: the remote that a push of the branch goes to, as git picks it, or
  `nil`.
* `main`: that remote's default branch, or `nil` if it isn't known here. Git notes
  it when it clones (`refs/remotes/<remote>/HEAD`). Without that note, a remote with
  one known branch has that one as its default.
* `unpushed`: how many commits the remote's branch of the same name doesn't have, or
  no branch of the remote while there is none of that name. At most 1000.
* `page`: where the branch becomes a pull request, or `nil` before it is pushed.
* `command`: the push as a line for the terminal, or `nil` without a remote.

A branch whose name can't be pushed from here (`-f`) has nothing to push.
""".
-spec git_branch() -> {ok, map()} | {error, #beamtalk_error{}}.
git_branch() ->
    with_project(git_branch, fun(Project) ->
        maybe
            {ok, Branch} ?= beamtalk_git:current_branch(git_branch, Project),
            {ok, Settings} ?= remote_settings(git_branch, Project),
            Remote = remote_of(Branch, Settings),
            {ok, Main} ?= main_branch(git_branch, Remote, Project),
            {ok, Standing} ?= standing(Branch, Remote, Main, Project),
            {ok, Standing#{branch => Branch, remote => Remote, main => Main}}
        end
    end).

-spec standing(binary() | nil, binary() | nil, binary() | nil, beamtalk_git:project()) ->
    {ok, map()} | {error, #beamtalk_error{}}.
standing(Branch, Remote, _Main, _Project) when Branch =:= nil; Remote =:= nil ->
    {ok, #{unpushed => 0, page => nil, command => nil}};
standing(Branch, Remote, Main, Project) ->
    case beamtalk_git:check_branch_name(git_branch, Branch, Project) of
        ok -> standing_of(Branch, Remote, Main, Project);
        {error, #beamtalk_error{kind = invalid_argument}} -> standing(nil, Remote, Main, Project);
        {error, _} = Err -> Err
    end.

-spec standing_of(binary(), binary(), binary() | nil, beamtalk_git:project()) ->
    {ok, map()} | {error, #beamtalk_error{}}.
standing_of(Branch, Remote, Main, Project) ->
    Theirs = <<"refs/remotes/", Remote/binary, "/", Branch/binary>>,
    Known = [<<"show-ref">>, <<"--verify">>, <<"--quiet">>, <<"--">>, Theirs],
    maybe
        {ok, _, Code} ?= beamtalk_git:run_git_at(git_branch, Known, Project),
        Pushed = Code =:= 0,
        Without =
            case Pushed of
                true -> Theirs;
                false -> <<"--remotes=", Remote/binary>>
            end,
        Count = [<<"rev-list">>, <<"--count">>, ?MAX_COUNTED, <<"HEAD">>, <<"--not">>, Without],
        {ok, Counted, CountCode} ?=
            beamtalk_git:run_git_at(git_branch, Count ++ [<<"--">>], Project),
        {ok, Page} ?= page(Pushed, Branch, Remote, Main, Project),
        {ok, #{
            %% Before the first commit there is no HEAD, and nothing to push.
            unpushed => counted(Counted, CountCode),
            page => Page,
            command => command(Branch, Remote)
        }}
    end.

-spec counted(binary(), non_neg_integer()) -> non_neg_integer().
counted(Output, 0) -> binary_to_integer(string:trim(Output));
counted(_Output, _Code) -> 0.

-spec page(boolean(), binary(), binary(), binary() | nil, beamtalk_git:project()) ->
    {ok, binary() | nil} | {error, #beamtalk_error{}}.
page(false, _Branch, _Remote, _Main, _Project) ->
    {ok, nil};
page(true, Branch, Remote, Main, Project) ->
    case addresses(git_branch, [<<"--push">>], Remote, Project) of
        {ok, [Address | _]} -> {ok, beamtalk_git_web:new_pull_request(Address, Branch, Main)};
        {ok, []} -> {ok, nil};
        {error, _} = Err -> Err
    end.

%% A push that is under way: `address` is where it goes, `asked` is what git is asked about
%% before that, `hidden` are the addresses whose sign-in no message may show, and `ask_ms` and
%% `push_ms` are how long the remote may take.
-type target() :: #{
    branch := binary(),
    remote := binary(),
    address := binary(),
    asked := binary(),
    hidden := [binary()],
    env := #{binary() => binary()},
    ask_ms := pos_integer(),
    push_ms := pos_integer(),
    push_options => none
}.
%% What the remote says now; each is left out when it doesn't. `stands_for` is the branch that a
%% push to this one would move there, if it is only another name of it.
-type theirs() :: #{
    main => binary(), main_commit => binary(), commit => binary(), stands_for => binary()
}.

%%% ============================================================================
%%% The push
%%% ============================================================================

-doc """
Push `Branch`, which has to be the one that is checked out, to its remote.

Returns `{ok, #{pushed, branch, remote, main, page}}`. `pushed` is `false` when `Branch`
is the remote's default branch, or the remote didn't say which that is (`main` is `nil`, as
for an empty one), and `main_too` wasn't given: nothing was sent then.
`page` is where the branch becomes a pull request, or the one that is open, or `nil`.

`{error, _}` when git refuses, when the remote has commits that aren't here
(`remote_ahead`), when a sign-in is missing (`sign_in_needed`) and when a deadline
passes (`timeout`).
""".
-spec git_push(binary(), push_options()) -> {ok, map()} | {error, #beamtalk_error{}}.
git_push(Branch, Options) when is_binary(Branch), is_map(Options) ->
    with_project(git_push, fun(Project) ->
        beamtalk_git:on_branch(git_push, Branch, Project, fun() ->
            push(Branch, Options, Project)
        end)
    end).

-spec push(binary(), push_options(), beamtalk_git:project()) ->
    {ok, map()} | {error, #beamtalk_error{}}.
push(Branch, Options, Project) ->
    maybe
        {ok, #{remote := Remote, address := Address} = Target} ?= target(Branch, Options, Project),
        {ok, Theirs} ?= ask_remote(Target, Project),
        %% The remote's own word: what is noted here can be old, or a guess.
        Main = maps:get(main, Theirs, nil),
        Answer = #{branch => Branch, remote => Remote, main => Main},
        ToMain = Main =:= nil orelse maps:get(stands_for, Theirs, Branch) =:= Main,
        case ToMain andalso not maps:get(main_too, Options, false) of
            true ->
                {ok, Answer#{pushed => false, page => nil}};
            false ->
                maybe
                    %% The answer may have taken longer than the calls here have in all.
                    Now = beamtalk_git:renewed(Project),
                    ok ?= nothing_lost(maps:get(commit, Theirs, nil), Target, Now),
                    {ok, Output} ?= send(<<"refs/heads/", Branch/binary>>, Target, Project),
                    {ok, Answer#{
                        pushed => true, page => page_after(Address, Branch, Main, Output)
                    }}
                end
        end
    end.

%% Where a push of `Branch` goes (`<<>>`: none is checked out).
-spec target(binary(), push_options(), beamtalk_git:project()) ->
    {ok, target()} | {error, #beamtalk_error{}}.
target(<<>>, _Options, _Project) ->
    {error, refused(<<"no branch is checked out, so there is none to push">>)};
target(Branch, Options, Project) ->
    maybe
        ok ?= beamtalk_git:check_branch_name(git_push, Branch, Project),
        {ok, Settings} ?= remote_settings(git_push, Project),
        {ok, Remote} ?= remote_to_push(Branch, Settings),
        {ok, Address, Asked} ?= address_to_push(Remote, Project),
        {ok, #{
            branch => Branch,
            remote => Remote,
            address => Address,
            asked => Asked,
            hidden => [Address | [V || {<<"remote.", _/binary>>, V} <- Settings]],
            env => environment(maps:get(ssh_auth_sock, Options, undefined)),
            ask_ms => maps:get(ask_ms, Options, ?ASK_MS),
            push_ms => maps:get(push_ms, Options, ?PUSH_MS)
        }}
    end.

-spec limits(target(), pos_integer()) -> beamtalk_git:limits().
limits(#{env := Env}, Ms) ->
    #{
        deadline => erlang:monotonic_time(millisecond) + Ms,
        max_bytes => ?MAX_OUTPUT_BYTES,
        overflow => drop,
        output => all,
        env => Env
    }.

-spec remote_to_push(binary(), [{binary(), binary()}]) ->
    {ok, binary()} | {error, #beamtalk_error{}}.
remote_to_push(Branch, Settings) ->
    case remote_of(Branch, Settings) of
        nil ->
            {error, no_remote(Branch, remotes(Settings))};
        Remote ->
            Mirror = <<"remote.", Remote/binary, ".mirror">>,
            Url = <<"remote.", Remote/binary, ".url">>,
            %% An empty address clears those before it, and git from 2.46 on then takes the
            %% remote's name for one.
            Cleared = lists:last([V || {K, V} <- Settings, K =:= Url]) =:= <<>>,
            case [V || {K, V} <- Settings, K =:= Mirror, not is_false(V)] of
                [] when Cleared ->
                    {error, no_address(Remote)};
                [] ->
                    {ok, Remote};
                [_ | _] ->
                    {error,
                        refused(
                            <<
                                (shown(Remote))/binary,
                                " is set up as a mirror: a push there would replace "
                                "every branch it has"
                            >>
                        )}
            end
    end.

%% `branch.*.pushRemote` is the setting that wins over the others.
-spec no_remote(binary(), [binary()]) -> #beamtalk_error{}.
no_remote(_Branch, []) ->
    beamtalk_error:with_hint(
        refused(<<"there is no remote to push to">>),
        <<"Add one in a terminal: git remote add origin ADDRESS">>
    );
no_remote(Branch, [_ | _]) ->
    Key = word(<<"branch.", Branch/binary, ".pushRemote">>),
    beamtalk_error:with_hint(
        refused(<<"it isn't clear which remote to push to">>),
        <<"Name one in a terminal: git config ", Key/binary, " REMOTE">>
    ).

-spec no_address(binary()) -> #beamtalk_error{}.
no_address(Remote) ->
    refused(<<(shown(Remote))/binary, " has no address to push to">>).

-spec is_false(binary()) -> boolean().
is_false(Value) ->
    lists:member(string:lowercase(Value), [<<"false">>, <<"no">>, <<"off">>, <<"0">>, <<>>]).

%% The one address that a push goes to, and what to ask about it: the remote's name, or
%% the address when the remote reads from another one.
-spec address_to_push(binary(), beamtalk_git:project()) ->
    {ok, binary(), binary()} | {error, #beamtalk_error{}}.
address_to_push(Remote, Project) ->
    maybe
        {ok, Push} ?= addresses(git_push, [<<"--push">>, <<"--all">>], Remote, Project),
        {ok, Fetch} ?= addresses(git_push, [], Remote, Project),
        case Push of
            [] ->
                {error, no_address(Remote)};
            [Address | _] when Push =:= Fetch ->
                {ok, Address, Remote};
            [Address] ->
                same_place(Address, Remote, Project);
            _ ->
                {error,
                    refused(
                        <<(shown(Remote))/binary, " has more than one address to push to">>
                    )}
        end
    end.

%% Git reads an address through `url.*.insteadOf`, and as the name of a remote if there is
%% one. The question before the push has to go to where the push goes.
-spec same_place(binary(), binary(), beamtalk_git:project()) ->
    {ok, binary(), binary()} | {error, #beamtalk_error{}}.
same_place(Address, Remote, Project) ->
    Args = [<<"ls-remote">>, <<"--get-url">>, <<"--">>, Address],
    case beamtalk_git:run_git_at(git_push, Args, Project) of
        {ok, <<Address:(byte_size(Address))/binary, End/binary>>, 0} when
            End =:= <<"\n">>; End =:= <<"\r\n">>
        ->
            {ok, Address, Address};
        {ok, _, _} ->
            {error,
                refused(
                    <<
                        "git's settings send a push to ",
                        (shown(Remote))/binary,
                        " to an address that they rewrite once more, so it can't be checked first"
                    >>
                )};
        {error, _} = Err ->
            Err
    end.

-spec addresses(atom(), [binary()], binary(), beamtalk_git:project()) ->
    {ok, [binary()]} | {error, #beamtalk_error{}}.
addresses(Selector, Options, Remote, Project) ->
    Args = [<<"remote">>, <<"get-url">>] ++ Options ++ [<<"--">>, Remote],
    case beamtalk_git:run_git_at(Selector, Args, Project) of
        {ok, Output, 0} ->
            {ok, binary:split(Output, [<<"\r">>, <<"\n">>], [global, trim_all])};
        {ok, Output, Code} ->
            {error, beamtalk_git:exit_error(Selector, Code, Output)};
        {error, _} = Err ->
            Err
    end.

-spec environment(binary() | undefined) -> #{binary() => binary()}.
environment(Socket) ->
    case is_socket(Socket) of
        true -> (no_questions())#{<<"SSH_AUTH_SOCK">> => Socket};
        false -> no_questions()
    end.

%% Git and ssh must fail where they would ask: nobody could answer.
%%
%% * `GIT_TERMINAL_PROMPT=0`, and no program that asks (`GIT_ASKPASS`, which also stands
%%   before `core.askPass`, and `SSH_ASKPASS_REQUIRE` for ssh itself).
%% * `GCM_INTERACTIVE=never` for Git Credential Manager.
%% * `LANGUAGE=C`, since the reason of a refusal is read from git's own words.
-spec no_questions() -> #{binary() => binary()}.
no_questions() ->
    #{
        <<"GIT_TERMINAL_PROMPT">> => <<"0">>,
        <<"GIT_ASKPASS">> => <<>>,
        <<"SSH_ASKPASS_REQUIRE">> => <<"never">>,
        <<"GCM_INTERACTIVE">> => <<"never">>,
        <<"LANGUAGE">> => <<"C">>
    }.

%% An agent that is gone, or on another machine than the workspace, is left out.
-spec is_socket(binary() | undefined) -> boolean().
is_socket(<<"/", _/binary>> = Path) ->
    binary:match(Path, <<0>>) =:= nomatch andalso
        case file:read_file_info(Path) of
            {ok, #file_info{type = other}} -> true;
            _ -> false
        end;
is_socket(_) ->
    false.

%% The remote's default branch (`main`) with its commit (`main_commit`), and the commit of
%% its branch `Branch` (`commit`).
-spec ask_remote(target(), beamtalk_git:project()) ->
    {ok, theirs()} | {error, #beamtalk_error{}}.
ask_remote(#{branch := Branch, remote := Remote, asked := Asked} = Target, #{dir := Dir}) ->
    Ref = <<"refs/heads/", Branch/binary>>,
    Args = [<<"ls-remote">>, <<"--symref">>, <<"--">>, Asked, <<"HEAD">>, Ref],
    case beamtalk_git:run_git_in(git_push, Args, Dir, limits(Target, maps:get(ask_ms, Target))) of
        {ok, Output, 0} ->
            Lines = binary:split(Output, [<<"\r">>, <<"\n">>], [global, trim_all]),
            {ok, lists:foldl(fun(Line, Acc) -> told(Line, Ref, Acc) end, #{}, Lines)};
        {ok, Output, _} ->
            {error, failed(<<"git can't reach ", (shown(Remote))/binary>>, Output, Target)};
        {error, Error} ->
            {error, stopped(Error, <<(shown(Remote))/binary, " didn't answer">>, Target)}
    end.

-spec told(binary(), binary(), theirs()) -> theirs().
told(Line, Ref, Acc) ->
    case binary:split(Line, <<"\t">>) of
        [<<"ref: refs/heads/", Main/binary>>, <<"HEAD">>] ->
            Acc#{main => Main};
        [<<"ref: ", Other/binary>>, Ref] ->
            Acc#{stands_for => iolist_to_binary(string:replace(Other, <<"refs/heads/">>, <<>>))};
        [Commit, Of] when Of =:= Ref; Of =:= <<"HEAD">> ->
            Key =
                case Of of
                    Ref -> commit;
                    _ -> main_commit
                end,
            case re:run(Commit, <<"^[0-9a-f]{40,64}$">>, [{capture, none}]) of
                match -> Acc#{Key => Commit};
                nomatch -> Acc
            end;
        _ ->
            Acc
    end.

%% Whether everything the remote's branch has is below the branch here. A commit that
%% was never fetched is unknown to git, which is an answer too.
-spec nothing_lost(binary() | nil, target(), beamtalk_git:project()) ->
    ok | {error, #beamtalk_error{}}.
nothing_lost(nil, _Target, _Project) ->
    ok;
nothing_lost(Commit, #{branch := Branch, remote := Remote}, Project) ->
    Args = [<<"merge-base">>, <<"--is-ancestor">>, Commit, <<"refs/heads/", Branch/binary>>],
    case beamtalk_git:run_git_at(git_push, Args, Project) of
        {ok, _, 0} -> ok;
        {ok, _, _} -> {error, remote_ahead(Branch, Remote)};
        {error, _} = Err -> Err
    end.

%% Get the commits of the remote's branch `Main`. No branch, tag or note of the remote changes
%% here, whatever the configuration says.
-spec fetch_only(binary(), target(), beamtalk_git:project()) -> ok | {error, #beamtalk_error{}}.
fetch_only(Main, #{remote := Remote, asked := Asked} = Target, #{dir := Dir} = Project) ->
    Args = [
        <<"fetch">>,
        <<"--quiet">>,
        <<"--no-tags">>,
        <<"--no-write-fetch-head">>,
        <<"--no-prune">>,
        <<"--no-recurse-submodules">>,
        <<"--refmap=">>,
        <<"--">>,
        Asked,
        <<"refs/heads/", Main/binary>>
    ],
    maybe
        %% The name is the remote's word, and a `:` in it would write a branch here.
        ok ?= beamtalk_git:check_branch_name(git_push, Main, Project),
        Limits = limits(Target, maps:get(ask_ms, Target)),
        {ok, _, 0} ?= beamtalk_git:run_git_in(git_push, Args, Dir, Limits),
        ok
    else
        {ok, Output, _} ->
            {error, failed(<<"git can't fetch from ", (shown(Remote))/binary>>, Output, Target)};
        {error, Error} ->
            {error, stopped(Error, <<(shown(Remote))/binary, " didn't answer">>, Target)}
    end.

%% Push `From`, the branch or a commit, to the branch of the target. A commit alone gives the
%% branch here no upstream.
-spec send(binary(), target(), beamtalk_git:project()) ->
    {ok, binary()} | {error, #beamtalk_error{}}.
send(From, #{branch := Branch, remote := Remote} = Target, #{dir := Dir}) ->
    Without =
        case Target of
            #{push_options := none} -> [<<"-c">>, <<"push.pushOption=">>];
            _ -> []
        end,
    Args = [
        <<"push">>,
        <<"--porcelain">>,
        <<"--set-upstream">>,
        <<"--no-follow-tags">>,
        %% `push.recurseSubmodules=on-demand` would push other repositories as well.
        <<"--recurse-submodules=check">>,
        <<"--">>,
        Remote,
        <<From/binary, ":refs/heads/", Branch/binary>>
    ],
    Limits = limits(Target, maps:get(push_ms, Target)),
    case beamtalk_git:run_git_in(git_push, Without ++ Args, Dir, Limits) of
        {ok, Output, 0} ->
            {ok, Output};
        {ok, Output, _} ->
            %% `!` is a refused branch; the remote's own refusals say `[remote rejected]`.
            case
                re:run(Output, <<"^!\\t[^\\t\\n]*\\t\\[rejected\\]">>, [multiline, {capture, none}])
            of
                match -> {error, remote_ahead(Branch, Remote)};
                nomatch -> {error, failed(<<"git didn't push">>, Output, Target)}
            end;
        {error, Error} ->
            {error, stopped(Error, <<"the push took too long">>, Target)}
    end.

%% GitHub's comparison also shows a pull request that is open. GitLab, and servers that
%% are not known here, print the link that fits.
-spec page_after(binary(), binary(), binary() | nil, binary()) -> binary() | nil.
page_after(_Address, Branch, Branch, _Output) ->
    nil;
page_after(Address, Branch, Main, Output) ->
    case beamtalk_git_web:printed_link(Address, Output) of
        nil -> beamtalk_git_web:new_pull_request(Address, Branch, Main);
        Link -> Link
    end.

%%% ============================================================================
%%% What went wrong
%%% ============================================================================

-spec refused(binary()) -> #beamtalk_error{}.
refused(Message) ->
    beamtalk_error:with_message(
        beamtalk_error:new(invalid_argument, 'Git', git_push), Message
    ).

-spec remote_ahead(binary(), binary()) -> #beamtalk_error{}.
remote_ahead(Branch, Remote) ->
    beamtalk_error:with_hint(
        beamtalk_error:with_message(
            beamtalk_error:new(remote_ahead, 'Git', git_push),
            <<
                (shown(Branch))/binary,
                " on ",
                (shown(Remote))/binary,
                " has commits that aren't here. Nothing was pushed."
            >>
        ),
        <<
            "Get them in a terminal: git pull ",
            (word(Remote))/binary,
            " ",
            (word(<<"refs/heads/", Branch/binary>>))/binary
        >>
    ).

-spec failed(binary(), binary(), target()) -> #beamtalk_error{}.
failed(What, Output0, #{branch := Branch, remote := Remote, hidden := Hidden}) ->
    %% `--porcelain` ends its lines with "Done", also when the remote refused the branch.
    Told = re:replace(Output0, <<"(^!\\t.*\\R)Done\\R">>, <<"\\1">>, [multiline, {return, binary}]),
    Output = beamtalk_git_web:without_sign_in(Told, Hidden),
    case wants_sign_in(Told) of
        true ->
            in_terminal(
                sign_in_needed,
                <<
                    (shown(Remote))/binary,
                    " wants a sign-in that git doesn't have here, and it can't ask for it:\n",
                    (ending(Output))/binary
                >>,
                Branch,
                Remote
            );
        false ->
            in_terminal(
                runtime_error, <<What/binary, ":\n", (ending(Output))/binary>>, Branch, Remote
            )
    end.

-spec stopped(#beamtalk_error{}, binary(), target()) -> #beamtalk_error{}.
stopped(#beamtalk_error{kind = timeout}, What, #{branch := Branch, remote := Remote}) ->
    in_terminal(timeout, <<What/binary, ", so git was stopped">>, Branch, Remote);
stopped(Error, _What, _Target) ->
    Error.

-spec in_terminal(atom(), binary(), binary(), binary()) -> #beamtalk_error{}.
in_terminal(Kind, Message, Branch, Remote) ->
    beamtalk_error:with_hint(
        beamtalk_error:with_message(beamtalk_error:new(Kind, 'Git', git_push), Message),
        <<"In a terminal: ", (command(Branch, Remote))/binary>>
    ).

-spec wants_sign_in(binary()) -> boolean().
wants_sign_in(Output) ->
    binary:match(string:lowercase(shown(Output)), [
        <<"terminal prompts disabled">>,
        <<"could not read username">>,
        <<"could not read password">>,
        <<"authentication failed">>,
        <<"permission denied (publickey">>,
        <<"host key verification failed">>
    ]) =/= nomatch.

%% The end of `Output`, from the start of a line.
-spec ending(binary()) -> binary().
ending(Output0) ->
    Output = string:trim(shown(Output0)),
    case string:length(Output) of
        Length when Length > ?SHOWN_BYTES ->
            Tail = string:slice(Output, Length - ?SHOWN_BYTES),
            case binary:split(Tail, <<"\n">>) of
                [_Cut, Whole] -> Whole;
                [Cut] -> Cut
            end;
        _ ->
            Output
    end.

-spec shown(binary()) -> binary().
shown(Text) -> beamtalk_git:printable(Text).

%% The push for a terminal. The whole refspec, as here: git would read `+x` alone as a
%% forced push of `x`, and `tag` or `heads/x` as something else than that branch.
-spec command(binary(), binary()) -> binary().
command(Branch, Remote) ->
    Ref = <<"refs/heads/", Branch/binary>>,
    <<"git push -u ", (word(Remote))/binary, " ", (word(<<Ref/binary, ":", Ref/binary>>))/binary>>.

%% One word of a shell: git allows `;`, `$` and quotes in the name of a branch.
-spec word(binary()) -> binary().
word(Text0) ->
    Text = shown(Text0),
    case re:run(Text, <<"^[A-Za-z0-9_./@%+=:,-]+$">>, [{capture, none}, dollar_endonly]) of
        match -> Text;
        nomatch -> <<"'", (binary:replace(Text, <<"'">>, <<"'\\''">>, [global]))/binary, "'">>
    end.

%%% ============================================================================
%%% The remote, as far as it is known here
%%% ============================================================================

%% The end of what git or a hook printed, with nothing of a sign-in that is in the address of a
%% remote. If the remotes can't be read, nothing of it.
-spec without_sign_ins(binary(), beamtalk_git:project()) -> binary().
without_sign_ins(Output, Project) ->
    case remote_settings(git_commit, Project) of
        {ok, Settings} ->
            Addresses = [V || {<<"remote.", _/binary>>, V} <- Settings],
            ending(beamtalk_git_web:without_sign_in(Output, Addresses));
        {error, _} ->
            <<>>
    end.

%% Git's settings about remotes, as `[{Key, Value}]` in the order git reads them.
-spec remote_settings(atom(), beamtalk_git:project()) ->
    {ok, [{binary(), binary()}]} | {error, #beamtalk_error{}}.
remote_settings(Selector, Project) ->
    Args = [
        <<"config">>,
        <<"--null">>,
        <<"--get-regexp">>,
        <<"^(remote\\.|branch\\..*\\.(remote|pushremote)$)">>
    ],
    case beamtalk_git:run_git_at(Selector, Args, Project) of
        {ok, Stdout, 0} ->
            {ok, [setting(Record) || Record <- binary:split(Stdout, <<0>>, [global, trim_all])]};
        %% No setting matches.
        {ok, _, 1} ->
            {ok, []};
        {ok, Stdout, Code} ->
            {error,
                beamtalk_git:exit_error(
                    Selector, Code, beamtalk_git:with_stderr(<<"git config failed">>, Stdout)
                )};
        {error, _} = Err ->
            Err
    end.

%% `key\nvalue`; a key that is only named (`[remote "x"] mirror`) means true.
-spec setting(binary()) -> {binary(), binary()}.
setting(Record) ->
    case binary:split(Record, <<"\n">>) of
        [Key, Value] -> {Key, Value};
        [Key] -> {Key, <<"true">>}
    end.

%% The remote that a push of `Branch` goes to. A setting can also hold an address; only
%% the name of a remote that has an address counts, and none that begins with `-`.
-spec remote_of(binary() | nil, [{binary(), binary()}]) -> binary() | nil.
remote_of(Branch, Settings) ->
    Remotes = remotes(Settings),
    Named = [
        lists:last(Values)
     || Key <- remote_keys(Branch),
        [_ | _] = Values <- [
            %% `.` is this repository: the upstream is a local branch.
            [V || {K, V} <- Settings, K =:= Key, V =/= <<".">>]
        ]
    ],
    case {Named, Remotes} of
        {[Remote | _], _} -> known_remote(Remote, Remotes);
        {[], [Only]} -> Only;
        {[], _} -> known_remote(<<"origin">>, Remotes)
    end.

-spec remotes([{binary(), binary()}]) -> [binary()].
remotes(Settings) ->
    lists:usort([Name || {Key, _} <- Settings, Name <- remote_with_url(Key)]).

-spec remote_keys(binary() | nil) -> [binary()].
remote_keys(nil) ->
    [<<"remote.pushdefault">>];
remote_keys(Branch) ->
    [
        <<"branch.", Branch/binary, ".pushremote">>,
        <<"remote.pushdefault">>,
        <<"branch.", Branch/binary, ".remote">>
    ].

-spec known_remote(binary(), [binary()]) -> binary() | nil.
known_remote(Remote, Remotes) ->
    case lists:member(Remote, Remotes) of
        true -> Remote;
        false -> nil
    end.

%% `[Name]` of the key `remote.<name>.url`.
-spec remote_with_url(binary()) -> [binary()].
remote_with_url(<<"remote.-", _/binary>>) ->
    [];
remote_with_url(<<"remote.", Rest/binary>>) when byte_size(Rest) > 4 ->
    Size = byte_size(Rest) - 4,
    case Rest of
        <<Name:Size/binary, ".url">> -> [Name];
        _ -> []
    end;
remote_with_url(_Key) ->
    [].

-spec main_branch(atom(), binary() | nil, beamtalk_git:project()) ->
    {ok, binary() | nil} | {error, #beamtalk_error{}}.
main_branch(_Selector, nil, _Project) ->
    {ok, nil};
main_branch(Selector, Remote, Project) ->
    Below = <<"refs/remotes/", Remote/binary, "/">>,
    case beamtalk_git:symbolic_ref(Selector, <<Below/binary, "HEAD">>, Project) of
        {ok, nil} -> only_branch(Selector, Below, Project);
        {ok, Ref} -> {ok, below(Below, Ref)};
        {error, _} = Err -> Err
    end.

-spec only_branch(atom(), binary(), beamtalk_git:project()) ->
    {ok, binary() | nil} | {error, #beamtalk_error{}}.
only_branch(Selector, Below, Project) ->
    Args = [<<"for-each-ref">>, <<"--count=2">>, <<"--format=%(refname)">>, <<"--">>, Below],
    case beamtalk_git:run_git_at(Selector, Args, Project) of
        {ok, Stdout, 0} ->
            case binary:split(Stdout, [<<"\r">>, <<"\n">>], [global, trim_all]) of
                [Ref] -> {ok, below(Below, Ref)};
                _ -> {ok, nil}
            end;
        {ok, Stdout, Code} ->
            {error,
                beamtalk_git:exit_error(
                    Selector, Code, beamtalk_git:with_stderr(<<"git for-each-ref failed">>, Stdout)
                )};
        {error, _} = Err ->
            Err
    end.

-spec below(binary(), binary()) -> binary() | nil.
below(Below, Ref) ->
    case string:prefix(Ref, Below) of
        nomatch -> nil;
        Name -> Name
    end.
