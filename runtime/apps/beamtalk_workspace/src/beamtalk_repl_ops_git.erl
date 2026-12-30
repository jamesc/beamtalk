%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_ops_git).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Op handlers for the git working tree: `git-status`, `git-diff`, `git-log`,
`git-stage`, `git-unstage`, `git-commit` and `git-revert-file` (BT-5205), and
`git-branch`, `git-new-branch` and `git-push` (BT-7484).

Each is the one implementation of a capability the LiveView Git panel used to
reach by calling `beamtalk_git` directly. `beamtalk_git` (with `beamtalk_git_remote`
for what concerns the remote) is the chokepoint: a shell-out to system `git` (never through a shell; every argument is one argv
entry), so hooks, signing and config apply to the mutating ops.

All answer `{value, Map}` (`handle_term/4`), wire-shaped by
`beamtalk_repl_wire:project/1`: binary keys, `null` for an absent value,
status atoms as their names. `handle/4` is the WebSocket-edge JSON wrapper.
They ignore `SessionPid`: the working tree is workspace-global. A failure is
`{error, #beamtalk_error{}}`; a missing project path, a directory that is not
a repository and a `git` that is not installed all arrive that way.

## Paths and limits

Every op is confined to the workspace project (BT-5727). When the project is a
subdirectory of a larger repository, `git-status` and `git-log` report only the
project, `git-commit` refuses while a change outside the project is staged, and
no path outside the project can be diffed, staged or reverted. See
`beamtalk_git`'s moduledoc for how.

A `path` is relative to the project root, the form `git-status` reports. It is
checked by the shared path policy (`beamtalk_repl_paths`) before git runs:
relative, no `..` segment, no NUL byte, not the tree root itself (`.`), and
inside the project root once symlinks are followed. `git-diff` and
`git-revert-file` also accept only a path `git-status` reports. A refused path
is an `invalid_argument` error and git is not started.

`git-stage` and `git-unstage` accept a directory (the Git panel stages an
untracked directory by the `dir/` path `git-status` reports).
`git-revert-file` refuses anything but one tracked file, as `git ls-files`
answers it: a directory in any spelling, deleted or not, is refused. Every
path reaches git as a literal pathspec, so `:(top)`-style magic or a glob in a
name cannot reach outside it.

`git-diff` answers a `version` for the working-tree side (`null` when that side
was cut). `git-revert-file` takes it as `shown`: when the file has changed since,
nothing is discarded and the error is `stale_diff`.

The reply is bounded: `git-diff` returns at most 1 MiB per side
(`truncated` is `true` when it cut), `git-log` at most 500 commits (the
`limit` it applied is in the reply) and `git-status` at most 5000 files
(`truncated`). So is the work (BT-5728): `beamtalk_git` reads at most 1 MiB of
each diff side and 8 MiB of status output, stopping git there (a cut status
also sets `truncated`), drops a mutating command's output past 8 MiB, and
every git call an op makes shares one 30 s deadline. A diff read as Latin-1 is longer than the bytes git printed, so a
side can take up to 2 MiB. Diff text is always valid UTF-8; bytes that are not
are read as Latin-1. A commit message is at most 64 KiB.

## Results

| Op | Params | `{value, Map}` |
|----|--------|----------------|
| `git-status` | none | `branch`, `upstream`, `ahead`, `behind`, `files` (`path`, `index`, `worktree`), `truncated` |
| `git-diff` | `path` | `path`, `worktree`, `staged`, `truncated`, `version` |
| `git-log` | optional `count` (default 20) | `commits` (`sha`, `short_sha`, `subject`, `author`, `ts`), `limit` |
| `git-stage`, `git-unstage` | `path` | `path` |
| `git-revert-file` | `path`, optional `shown` | `path` |
| `git-commit` | `message`, optional `branch` | `committed` (`true`) |
| `git-branch` | none | `branch`, `remote`, `main` (the remote's default branch), `page` (where it becomes a pull request), `command` (the push for a terminal), each `null` if there is none; `unpushed` (a count) |
| `git-new-branch` | `name` | `branch`, `hook` (what a failed `post-checkout` hook printed, else `null`) |
| `git-push` | `branch`, optional `main_too`, `ssh_auth_sock` | `pushed` (`false`: `branch` is the remote's default branch, and nothing was sent), `branch`, `remote`, `main`, `page` |

`git-commit` takes the `branch` that the person saw (`""` for none): when another
one is checked out by now, nothing is committed and the error is `stale_branch`.
`git-push` takes it the same way. It is the one op that talks to a remote and the one
without the 30 s deadline: it can take 60 s for the remote's answer and 15 minutes for
the push with its hook. `beamtalk_git_remote` says what it refuses.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([handle/4, handle_term/4, describe_ops/0]).

%% Exported for white-box tests of the reply bound.
-ifdef(TEST).
-export([bounded_text/1]).
-endif.

-define(MAX_LOG_COUNT, 500).
-define(DEFAULT_LOG_COUNT, 20).
-define(MAX_STATUS_FILES, 5000).
-define(MAX_MESSAGE_BYTES, 65536).

-doc "WebSocket-edge wrapper: encodes the term result to JSON.".
-spec handle(binary(), map(), beamtalk_repl_protocol:protocol_msg(), pid()) -> binary().
handle(Op, Params, Msg, SessionPid) ->
    beamtalk_repl_ops:encode(handle_term(Op, Params, Msg, SessionPid), Msg).

-doc "Term-returning handler for the git ops.".
-spec handle_term(binary(), map(), beamtalk_repl_protocol:protocol_msg(), pid()) ->
    beamtalk_repl_ops:op_result().
handle_term(<<"git-status">>, _Params, _Msg, _SessionPid) ->
    case beamtalk_git:git_status() of
        {ok, Status} -> {value, status(Status)};
        {error, Reason} -> {error, structured(Reason)}
    end;
handle_term(<<"git-diff">>, Params, _Msg, _SessionPid) ->
    with_path(<<"git-diff">>, Params, fun(Path) ->
        case beamtalk_git:git_diff(Path) of
            {ok, #{
                worktree := Worktree, staged := Staged, truncated := GitCut, version := Version
            }} ->
                %% `beamtalk_git` already cut each side at its byte cap.
                {WorktreeText, WorktreeCut} = bounded_text(Worktree),
                {StagedText, StagedCut} = bounded_text(Staged),
                {value, #{
                    <<"path">> => Path,
                    <<"worktree">> => WorktreeText,
                    <<"staged">> => StagedText,
                    <<"truncated">> => GitCut orelse WorktreeCut orelse StagedCut,
                    <<"version">> =>
                        case Version =:= undefined orelse WorktreeCut of
                            true -> null;
                            false -> Version
                        end
                }};
            {error, Reason} ->
                {error, structured(Reason)}
        end
    end);
handle_term(<<"git-log">>, Params, _Msg, _SessionPid) ->
    case log_limit(maps:get(<<"count">>, Params, undefined)) of
        {ok, Limit} ->
            case beamtalk_git:git_log(Limit) of
                {ok, Commits} ->
                    {value, #{
                        <<"commits">> => beamtalk_repl_wire:project(Commits),
                        <<"limit">> => Limit
                    }};
                {error, Reason} ->
                    {error, structured(Reason)}
            end;
        {error, _} = Err ->
            Err
    end;
handle_term(<<"git-stage">>, Params, _Msg, _SessionPid) ->
    mutate_path(<<"git-stage">>, Params, fun beamtalk_git:git_stage/1);
handle_term(<<"git-unstage">>, Params, _Msg, _SessionPid) ->
    mutate_path(<<"git-unstage">>, Params, fun beamtalk_git:git_unstage/1);
handle_term(<<"git-branch">>, _Params, _Msg, _SessionPid) ->
    projected(beamtalk_git_remote:git_branch());
handle_term(<<"git-new-branch">>, Params, _Msg, _SessionPid) ->
    projected(beamtalk_git:git_new_branch(maps:get(<<"name">>, Params, undefined)));
handle_term(<<"git-push">>, Params, _Msg, _SessionPid) ->
    push(
        maps:get(<<"branch">>, Params, undefined),
        maps:get(<<"main_too">>, Params, false),
        maps:get(<<"ssh_auth_sock">>, Params, undefined)
    );
handle_term(<<"git-revert-file">>, Params, _Msg, _SessionPid) ->
    case maps:get(<<"shown">>, Params, any) of
        Shown when Shown =:= any; is_binary(Shown), Shown =/= <<>> ->
            mutate_path(<<"git-revert-file">>, Params, fun(Path) ->
                beamtalk_git:git_revert_file(Path, Shown)
            end);
        _ ->
            {error,
                invalid(
                    <<"git-revert-file: shown must be a non-empty String">>,
                    <<"Pass the version that git-diff answered, or omit it.">>
                )}
    end;
handle_term(<<"git-commit">>, Params, _Msg, _SessionPid) ->
    case maps:get(<<"message">>, Params, undefined) of
        Message when is_binary(Message), byte_size(Message) =< ?MAX_MESSAGE_BYTES ->
            case binary:match(Message, <<0>>) of
                nomatch ->
                    commit(Message, maps:get(<<"branch">>, Params, any));
                _ ->
                    {error,
                        invalid(
                            <<"git-commit: message must not contain a NUL byte">>,
                            <<"Remove the NUL byte from the commit message.">>
                        )}
            end;
        Message when is_binary(Message) ->
            {error,
                invalid(
                    <<"git-commit: message is longer than 64 KiB">>,
                    <<"Shorten the commit message.">>
                )};
        _ ->
            {error,
                invalid(
                    <<"git-commit: message must be a String">>,
                    <<"Pass the commit message as the `message` param.">>
                )}
    end.

-spec commit(binary(), term()) -> beamtalk_repl_ops:op_result().
commit(Message, Branch) when Branch =:= any; is_binary(Branch) ->
    case beamtalk_git:git_commit(Message, Branch) of
        {ok, _} -> {value, #{<<"committed">> => true}};
        {error, Reason} -> {error, structured(Reason)}
    end;
commit(_Message, _Branch) ->
    {error,
        invalid(
            <<"git-commit: branch must be a String">>,
            <<"Pass the branch that git-branch answered, or omit it.">>
        )}.

-spec push(term(), term(), term()) -> beamtalk_repl_ops:op_result().
push(Branch, MainToo, Socket) when
    is_binary(Branch),
    is_boolean(MainToo),
    (is_binary(Socket) orelse Socket =:= undefined)
->
    projected(
        beamtalk_git_remote:git_push(Branch, #{main_too => MainToo, ssh_auth_sock => Socket})
    );
push(_Branch, _MainToo, _Socket) ->
    {error,
        invalid(
            <<"git-push: branch and ssh_auth_sock must be Strings, and main_too a Boolean">>,
            <<"Pass the branch that git-branch answered.">>
        )}.

-spec projected({ok, map()} | {error, #beamtalk_error{}}) -> beamtalk_repl_ops:op_result().
projected({ok, Map}) -> {value, beamtalk_repl_wire:project(Map)};
projected({error, Reason}) -> {error, structured(Reason)}.

%%====================================================================
%% Params
%%====================================================================

-spec with_path(binary(), map(), fun((binary()) -> beamtalk_repl_ops:op_result())) ->
    beamtalk_repl_ops:op_result().
with_path(Op, Params, Fun) ->
    Path = maps:get(<<"path">>, Params, undefined),
    case beamtalk_repl_paths:check_relative(Path) of
        ok -> Fun(Path);
        {error, Refusal} -> {error, refused_path(Op, Refusal)}
    end.

-spec mutate_path(binary(), map(), fun((binary()) -> {ok, term()} | {error, term()})) ->
    beamtalk_repl_ops:op_result().
mutate_path(Op, Params, Git) ->
    with_path(Op, Params, fun(Path) ->
        case Git(Path) of
            {ok, _} -> {value, #{<<"path">> => Path}};
            {error, Reason} -> {error, structured(Reason)}
        end
    end).

%% `count` is absent (the default) or a positive integer, clamped to the cap;
%% anything else is refused rather than read as the default.
-spec log_limit(term()) -> {ok, pos_integer()} | {error, #beamtalk_error{}}.
log_limit(undefined) ->
    {ok, ?DEFAULT_LOG_COUNT};
log_limit(Count) when is_integer(Count), Count > 0 ->
    {ok, min(Count, ?MAX_LOG_COUNT)};
log_limit(_Other) ->
    {error,
        invalid(
            <<"git-log: count must be a positive Integer">>,
            <<"Pass count as a whole number, or omit it for the last 20 commits.">>
        )}.

-spec refused_path(binary(), beamtalk_repl_paths:refusal()) -> #beamtalk_error{}.
refused_path(Op, Refusal) ->
    invalid(
        iolist_to_binary([Op, <<": ">>, refusal_text(Refusal)]),
        <<"Pass a path relative to the project root, as git-status reports it, without '..'.">>
    ).

-spec refusal_text(beamtalk_repl_paths:refusal()) -> binary().
refusal_text(not_a_string) -> <<"path must be a String">>;
refusal_text(empty) -> <<"path must not be empty">>;
refusal_text(nul) -> <<"path must not contain a NUL byte">>;
refusal_text(absolute) -> <<"path must be relative to the project root">>;
refusal_text(parent_segment) -> <<"path must not contain '..'">>;
refusal_text(whole_tree) -> <<"path must name a file, not the whole tree">>.

-spec invalid(binary(), binary()) -> #beamtalk_error{}.
invalid(Message, Hint) ->
    beamtalk_repl_errors:make(invalid_argument, 'Workspace', Message, Hint).

-spec structured(term()) -> #beamtalk_error{}.
structured(Reason) ->
    beamtalk_repl_errors:ensure_structured_error(Reason).

%%====================================================================
%% Results
%%====================================================================

-spec status(map()) -> map().
status(#{files := Files} = Status) ->
    %% `beamtalk_git` already stopped reading past its byte cap.
    GitCut = maps:get(truncated, Status, false),
    {Kept, Truncated} =
        case length(Files) > ?MAX_STATUS_FILES of
            true -> {lists:sublist(Files, ?MAX_STATUS_FILES), true};
            false -> {Files, GitCut}
        end,
    (beamtalk_repl_wire:project(maps:without([files, truncated], Status)))#{
        <<"files">> => beamtalk_repl_wire:project(Kept),
        <<"truncated">> => Truncated
    }.

%% One side of a diff (already cut at its cap by `beamtalk_git`) made valid
%% UTF-8, since the wire is JSON.
-spec bounded_text(binary()) -> {binary(), boolean()}.
bounded_text(Bin) ->
    Text = utf8(Bin),
    %% Whole characters only: bytes dropped from an incomplete tail are a cut too.
    {Text, byte_size(Text) < byte_size(Bin)}.

-spec utf8(binary()) -> binary().
utf8(Bin) ->
    case unicode:characters_to_binary(Bin, utf8, utf8) of
        Valid when is_binary(Valid) ->
            Valid;
        %% Cut inside a multi-byte character: keep the whole characters.
        {incomplete, Valid, _Rest} ->
            Valid;
        {error, _Valid, _Rest} ->
            unicode:characters_to_binary(Bin, latin1, utf8)
    end.

%%====================================================================
%% Op descriptors for dynamic describe
%%====================================================================

-doc "Return op descriptors for the git ops.".
-spec describe_ops() -> map().
describe_ops() ->
    beamtalk_repl_op_table:describe_for(?MODULE).
