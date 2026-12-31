%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_git_planned_push).

%%% **DDD Context:** Workspace Context

-moduledoc """
A push that is shown to somebody first and then made just so, or not at all (ADR 0169
Amendment 6). A hosted agent asks for it, the IDE shows `plan/2`, and with the person's yes
`push/2` carries it out.

It is the push of `beamtalk_git_remote`: the checked-out branch goes to the one of the same name,
never forced. Two things are stricter here. A push to the remote's default branch is refused, also
when the remote doesn't say which that is. And the plan has every commit that would be sent, with
the files that each adds or changes, so that the IDE can refuse one with a file that may
hold keys.

Which commits those are goes by what the remote says now, not by what git noted of it at the last
fetch: all that are below neither its default branch nor its branch of the same name. If
the default branch has commits that aren't here, they are fetched, without moving anything.

A file of a commit counts when no parent has it under the same name with the same content. So a merge
of the main branch counts for nothing that the main branch brought, and a file that a later
commit takes out again does count: it stays in the history.

`push/2` works that out again, and stops if the branch, its newest commit or the address is
another one, or if more would be sent. It sends the commit that was shown and not whatever the
branch is at by then.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([plan/2, push/2]).
-export_type([request/0, allowed/0]).

-ifdef(TEST).
-export([address_mark/2, is_address/2]).
-endif.

-type request() :: #{title := binary() | nil, text := binary() | nil}.
%% The request, and what it was looked at with. `commits` are the ids, the newest first.
%% `address_mark` stands for the address with the parts that `address` leaves out.
-type allowed() :: #{
    title := binary() | nil,
    text := binary() | nil,
    branch := binary(),
    remote := binary(),
    address := binary(),
    address_mark => binary(),
    head := binary(),
    commits := [binary()]
}.
-type commit() :: #{
    id := binary(),
    subject := binary(),
    more := boolean(),
    question := binary() | unknown,
    files := [binary()]
}.
-type options() :: #{ssh_auth_sock => binary() | undefined}.

-define(OP, git_push).
-define(MAX_COMMITS, 100).
-define(MAX_TITLE_BYTES, 300).
-define(MAX_TEXT_BYTES, 10000).

-doc """
What `push/2` would send now, the newest commit first. The paths of `files` are those in the
repository, whose folder is `top`; those that begin with `prefix` are in the project. `address` is
without a sign-in. `more` says whether the message of the commit goes on after its `subject`. `hooks`
are those of a push that the repository has.
""".
-spec plan(request(), options()) ->
    {ok, #{
        allowed := allowed(),
        main := binary(),
        top := binary(),
        prefix := binary(),
        commits := [commit()],
        hooks := [binary()]
    }}
    | {error, #beamtalk_error{}}.
plan(Request, Options) ->
    beamtalk_git_remote:with_project(?OP, fun(Project) ->
        maybe
            {ok, Target, Main, Allowed} ?= look(Request, Options, Project),
            Now = beamtalk_git:renewed(Project),
            {ok, Top} ?= git([<<"rev-parse">>, <<"--show-toplevel">>], Now),
            #{commits := Ids} = Allowed,
            {ok, Subjects} ?= subjects(Ids, Now),
            {ok, Commits} ?= each(fun(Id) -> commit(Id, Subjects, Now) end, Ids),
            {ok, Hooks} ?=
                beamtalk_git_planned_commit:hooks(
                    [<<"pre-push">>, <<"reference-transaction">>], Now
                ),
            {ok, #{
                allowed => Allowed#{
                    address_mark => address_mark(Target, crypto:strong_rand_bytes(16))
                },
                main => Main,
                top => line(Top),
                prefix => maps:get(prefix, Project),
                commits => Commits,
                hooks => Hooks
            }}
        end
    end).

-doc """
Make the push of `plan/2` that somebody allowed. `{error, changed}` and nothing is sent when it
would be another one by now.

`page` is where the branch becomes a pull request, with the title and the text filled in as far as
the server's page takes them, or the one that is open; `nil` if no page is known. `text_left_out`
is whether the text was too long for such a link.
""".
-spec push(allowed(), options()) ->
    {ok, #{
        branch := binary(),
        remote := binary(),
        address := binary(),
        commits := pos_integer(),
        page := binary() | nil,
        text_left_out := boolean()
    }}
    | {error, changed | #beamtalk_error{}}.
push(#{commits := Ids, head := Head, address_mark := Mark} = Allowed, Options) ->
    Request = maps:with([title, text], Allowed),
    Result = beamtalk_git_remote:with_project(?OP, fun(Project) ->
        maybe
            {ok, Target, Main, #{commits := Now} = Found} ?= look(Request, Options, Project),
            true ?=
                maps:remove(commits, Found) =:= maps:without([commits, address_mark], Allowed),
            true ?= is_address(Target, Mark),
            %% Fewer are the same push: somebody else has sent some of them meanwhile.
            [] ?= Now -- Ids,
            {ok, Output} ?= beamtalk_git_remote:send(Head, Target, Project),
            ok = note_upstream(Target, beamtalk_git:renewed(Project)),
            Said = maps:with([branch, remote, address], Allowed),
            Page = page(Target, Main, Allowed, Output),
            {ok, maps:merge(Said#{commits => length(Now)}, Page)}
        else
            {error, _} = Err -> Err;
            _Other -> {ok, changed}
        end
    end),
    case Result of
        {ok, changed} -> {error, changed};
        _ -> Result
    end.

%% As `git push --set-upstream` does for a branch. Where git keeps no note of the remote's
%% branch, as in a clone of a single one, there is none to set.
-spec note_upstream(beamtalk_git_remote:target(), beamtalk_git:project()) -> ok.
note_upstream(#{branch := Branch, remote := Remote}, Project) ->
    Theirs = <<"--set-upstream-to=", Remote/binary, "/", Branch/binary>>,
    _ = beamtalk_git:run_git_at(?OP, [<<"branch">>, Theirs, <<"--">>, Branch], Project),
    ok.

-spec look(request(), options(), beamtalk_git:project()) ->
    {ok, beamtalk_git_remote:target(), binary(), allowed()} | {error, #beamtalk_error{}}.
look(#{title := Title, text := Text}, Options, Project) ->
    maybe
        ok ?= short_enough(Title, ?MAX_TITLE_BYTES, <<"title">>),
        ok ?= short_enough(Text, ?MAX_TEXT_BYTES, <<"text">>),
        {ok, Branch} ?= checked_out(Project),
        {ok, #{remote := Remote, address := Address} = Target0} ?=
            beamtalk_git_remote:target(Branch, Options, Project),
        ok ?= clear_address(Address),
        %% One could have the server open or merge the pull request.
        Target = Target0#{push_options => none},
        {ok, Theirs} ?= beamtalk_git_remote:ask_remote(Target, Project),
        Now = beamtalk_git:renewed(Project),
        {ok, Main, Base} ?= not_main(Branch, Remote, Theirs),
        ok ?= beamtalk_git_remote:nothing_lost(maps:get(commit, Theirs, nil), Target, Now),
        ok ?= here(Base, Main, Target, Now),
        Later = beamtalk_git:renewed(Now),
        {ok, Head} ?= git([<<"rev-parse">>, <<"--verify">>, <<"HEAD^{commit}">>], Later),
        {ok, Commits} ?=
            commits(line(Head), [Base | maps:values(maps:with([commit], Theirs))], Later),
        {ok, Target, Main, #{
            title => Title,
            text => Text,
            branch => Branch,
            remote => Remote,
            address => beamtalk_git:printable(beamtalk_git_web:without_sign_in(Address, [Address])),
            head => line(Head),
            commits => Commits
        }}
    end.

-spec short_enough(binary() | nil, pos_integer(), binary()) -> ok | {error, #beamtalk_error{}}.
short_enough(Text, Max, What) when is_binary(Text), byte_size(Text) > Max ->
    {error,
        refused(<<
            "the ", What/binary, " is longer than ", (integer_to_binary(Max))/binary, " bytes"
        >>)};
short_enough(_Text, _Max, _What) ->
    ok.

-spec checked_out(beamtalk_git:project()) -> {ok, binary()} | {error, #beamtalk_error{}}.
checked_out(Project) ->
    case beamtalk_git:current_branch(?OP, Project) of
        {ok, nil} -> {error, refused(<<"no branch is checked out, so there is none to push">>)};
        Found -> Found
    end.

%% Behind an `@` in the path another host could seem to stand: what is before it isn't shown.
-spec clear_address(binary()) -> ok | {error, #beamtalk_error{}}.
clear_address(Address) ->
    maybe
        [_Scheme, Rest] ?= binary:split(Address, <<"://">>),
        [_Host, Path] ?= binary:split(Rest, [<<"/">>, <<"?">>, <<"#">>]),
        true ?= binary:match(Path, <<"@">>) =/= nomatch,
        {error,
            refused(<<
                "the address of the remote has an @ in its path, so it can't be shown safely. "
                "The person can push"
            >>)}
    else
        _ -> ok
    end.

%% Tells whether the address is still the same, with the parts that nobody is shown.
-spec address_mark(#{address := binary(), _ => _}, binary()) -> binary().
address_mark(#{address := Address}, Salt) ->
    binary:encode_hex(<<Salt/binary, (crypto:mac(hmac, sha256, Salt, Address))/binary>>).

-spec is_address(#{address := binary(), _ => _}, binary()) -> boolean().
is_address(Target, <<Salt:32/binary, _/binary>> = Mark) ->
    try binary:decode_hex(Salt) of
        Bytes -> address_mark(Target, Bytes) =:= Mark
    catch
        error:badarg -> false
    end;
is_address(_Target, _Mark) ->
    false.

%% The remote's default branch, which isn't this one, and its newest commit.
-spec not_main(binary(), binary(), map()) ->
    {ok, binary(), binary()} | {error, #beamtalk_error{}}.
not_main(Branch, Remote, #{main := Branch}) ->
    {error,
        refused(<<
            (beamtalk_git:printable(Branch))/binary,
            " is the main branch of ",
            (beamtalk_git:printable(Remote))/binary,
            ". Only the person pushes there. Commit to a new branch"
        >>)};
not_main(Branch, Remote, #{stands_for := Other}) ->
    {error,
        refused(<<
            (beamtalk_git:printable(Branch))/binary,
            " is another name of ",
            (beamtalk_git:printable(Other))/binary,
            " on ",
            (beamtalk_git:printable(Remote))/binary,
            ". Commit to a new branch"
        >>)};
not_main(_Branch, _Remote, #{main := Main, main_commit := Commit}) ->
    {ok, Main, Commit};
not_main(_Branch, Remote, _Theirs) ->
    {error,
        refused(<<
            (beamtalk_git:printable(Remote))/binary,
            " doesn't say which its main branch is. Then only the person can push"
        >>)}.

%% That the newest commit of the default branch is here, fetched if need be.
-spec here(binary(), binary(), beamtalk_git_remote:target(), beamtalk_git:project()) ->
    ok | {error, #beamtalk_error{}}.
here(Commit, Main, Target, Project) ->
    maybe
        {ok, false} ?= is_here(Commit, Project),
        ok ?= beamtalk_git_remote:fetch_only(Main, Target, Project),
        {ok, false} ?= is_here(Commit, beamtalk_git:renewed(Project)),
        {error, refused(<<"the main branch has commits that can't be fetched">>)}
    else
        {ok, true} -> ok;
        {error, _} = Err -> Err
    end.

-spec is_here(binary(), beamtalk_git:project()) -> {ok, boolean()} | {error, #beamtalk_error{}}.
is_here(Commit, Project) ->
    case
        beamtalk_git:run_git_at(
            ?OP, [<<"cat-file">>, <<"-e">>, <<Commit/binary, "^{commit}">>], Project
        )
    of
        {ok, _, Code} -> {ok, Code =:= 0};
        {error, _} = Err -> Err
    end.

%% The commits that the remote doesn't have, the newest first.
-spec commits(binary(), [binary()], beamtalk_git:project()) ->
    {ok, [binary()]} | {error, #beamtalk_error{}}.
commits(Head, Theirs, Project) ->
    Most = <<"--max-count=", (integer_to_binary(?MAX_COMMITS + 1))/binary>>,
    Args = [<<"rev-list">>, <<"--topo-order">>, Most, Head, <<"--not">>] ++ Theirs ++ [<<"--">>],
    maybe
        {ok, Output} ?= git(Args, Project),
        case lines(Output) of
            [] ->
                {error, refused(<<"there is nothing to push: the remote has every commit">>)};
            Commits when length(Commits) > ?MAX_COMMITS ->
                {error, refused(<<"these are more than 100 commits. The person can push them">>)};
            Commits ->
                {ok, Commits}
        end
    end.

-spec subjects([binary()], beamtalk_git:project()) ->
    {ok, #{binary() => {binary(), More :: boolean()}}} | {error, #beamtalk_error{}}.
subjects(Ids, Project) ->
    Args = [
        <<"log">>,
        <<"--no-walk=unsorted">>,
        <<"--no-show-signature">>,
        <<"--encoding=UTF-8">>,
        <<"-z">>,
        <<"--format=%H %s%x00%b">>
    ],
    maybe
        {ok, Output} ?= git(Args ++ Ids ++ [<<"--">>], Project),
        {ok, maps:from_list(subjects_in(binary:split(Output, <<0>>, [global])))}
    end.

-spec subjects_in([binary()]) -> [{binary(), {binary(), boolean()}}].
subjects_in([First, Body | Rest]) ->
    [Id, Subject] = binary:split(First, <<" ">>),
    [{Id, {shortened(beamtalk_git:printable(Subject)), Body =/= <<>>}} | subjects_in(Rest)];
subjects_in(_End) ->
    [].

-spec shortened(binary()) -> binary().
shortened(Text) ->
    case string:slice(Text, 0, 200) of
        Text -> Text;
        Start -> <<Start/binary, "…"/utf8>>
    end.

-spec commit(binary(), #{binary() => {binary(), boolean()}}, beamtalk_git:project()) ->
    {ok, commit()} | {error, #beamtalk_error{}}.
commit(Id, Subjects, Project) ->
    %% `-c` leaves out what a merge took from one of its parents as it was.
    Args = [
        <<"diff-tree">>,
        <<"-r">>,
        <<"-z">>,
        <<"-c">>,
        <<"--root">>,
        <<"--no-renames">>,
        <<"--no-commit-id">>,
        <<"--name-status">>,
        <<"--ignore-submodules=none">>,
        Id
    ],
    maybe
        {ok, Output} ?= git([<<"-c">>, <<"diff.relative=false">> | Args], Project),
        #{Id := {Subject, More}} = Subjects,
        {ok, #{
            id => Id,
            subject => Subject,
            more => More,
            question => beamtalk_workspace_agent_work:question_of_commit(Id),
            files => written(binary:split(Output, <<0>>, [global, trim_all]))
        }}
    end.

%% Of a merge the state has a letter for each parent.
-spec written([binary()]) -> [binary()].
written([State, Path | Rest]) ->
    case binary:replace(State, <<"D">>, <<>>, [global]) of
        <<>> -> written(Rest);
        _ -> [Path | written(Rest)]
    end;
written([]) ->
    [].

%% A pull request that is open has its text already.
-spec page(beamtalk_git_remote:target(), binary(), allowed(), binary()) ->
    #{page := binary() | nil, text_left_out := boolean()}.
page(#{address := Address, branch := Branch}, Main, #{title := Title, text := Text}, Output) ->
    Printed = beamtalk_git_web:printed_link(Address, Output),
    case is_binary(Printed) andalso beamtalk_git_web:is_open_request(Printed) of
        true ->
            #{page => Printed, text_left_out => false};
        false ->
            case beamtalk_git_web:new_pull_request(Address, Branch, Main, Title, Text) of
                nil -> #{page => Printed, text_left_out => is_binary(Text)};
                Page -> Page
            end
    end.

%%% ============================================================================
%%% Helpers
%%% ============================================================================

-spec git([binary()], beamtalk_git:project()) -> {ok, binary()} | {error, #beamtalk_error{}}.
git(Args, Project) -> beamtalk_git_planned_commit:git(?OP, Args, Project).

-spec each(fun((A) -> {ok, B} | {error, E}), [A]) -> {ok, [B]} | {error, E}.
each(Fun, List) -> beamtalk_git_planned_commit:each(Fun, List).

-spec lines(binary()) -> [binary()].
lines(Output) -> binary:split(Output, [<<"\r">>, <<"\n">>], [global, trim_all]).

-spec line(binary()) -> binary().
line(Output) -> string:trim(Output, trailing, "\r\n").

-spec refused(binary()) -> #beamtalk_error{}.
refused(Message) ->
    beamtalk_error:with_message(beamtalk_error:new(invalid_argument, 'Git', ?OP), Message).
