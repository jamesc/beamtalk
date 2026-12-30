%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_git).

%%% **DDD Context:** Workspace Context

-moduledoc """
Git operations on the workspace project root (ADR 0082 Amendment 1).

The cockpit's post-flush, human-facing VCS surface. Beamtalk's `.bt` files
*are* the git working tree (ADR 0004), so this is a thin shell-out to the
system `git` binary rather than a libgit2 NIF: a subprocess isolates failures
to an OS process (preserving the BEAM fault-isolation thesis) and mutating ops
honour the user's GPG signing, credential helpers and `git config`, and a commit
the repository's hooks, for free.

Runs on the workspace node (where the `.bt` working tree lives). The git
working tree is resolved from `beamtalk_workspace_meta:get_metadata/0` →
`project_path`.

== Scope: the project, not the repository (BT-5727) ==

Every git command runs with cwd = the workspace *project root*, and every path
in and out of this module is relative to it. When the project is a
subdirectory of a larger repository (a monorepo, or a package beside others),
nothing outside the project is listed, diffed, staged, reverted or committed:

* `git_status/0` and `git_log/1` are limited to the project (`-- .`), and
  status paths, which git prints relative to the repository toplevel, are
  stripped of the project's prefix (`git rev-parse --show-prefix`, cached in
  `beamtalk_workspace_meta`).
* A path argument is resolved against the project root by
  `beamtalk_repl_paths:resolve/2`: relative, no `..`, and still inside the root
  once symlinks are followed (`beamtalk_workspace_file:path_inside/2`, which
  ignores case on a case-insensitive file system). It reaches git as a literal
  pathspec relative to the project root, and git itself refuses a pathspec
  beyond a symbolic link.
* `git_diff/1` and `git_revert_file/1` accept only a path `git_status/0`
  reports.
* `git_commit/1` refuses while the index holds a staged change outside the
  project, so a commit never carries files the panel did not show. The check
  reads the index before `git commit` runs: a pre-commit hook that stages more
  files, or a concurrent `git add`, can still widen that commit.

Whole-repository scope is not offered: a workspace edits its own project, and
the rest of the repository is for the user's own git tools.

== Operations ==

Read ops parse machine formats into typed Erlang maps at this seam:

* `git_status/0` → `#{branch, upstream, ahead, behind, files => [#{path, index, worktree}]}`
  (parsed from `git status --porcelain=v2 -b -z`).
* `git_diff/1` (Path) → `#{worktree, staged, version}`: unified-diff binaries
  (verbatim), and what `git_revert_file/2` takes to discard just that.
* `git_log/1` (Count) → `[#{sha, short_sha, subject, author, ts}]`
  (parsed from `git log -n <count> --format=...`).
* `git_branch/0` → `#{branch, remote, main}`: what is checked out, the remote it
  goes to, and that remote's default branch as far as it is known here. It never
  asks the remote.

Mutating ops invoke system `git` so signing/credentials/config apply:

* `git_new_branch/1` (Name) makes a branch and goes to it; what is not committed
  comes along. There is no operation to go to a branch that exists already, as
  that changes files under a running program.
* `git_stage/1` (Path), `git_unstage/1` (Path), `git_commit/1,2` (Message, and
  the branch it is meant for),
  `git_revert_file/1,2` (Path, and the version of the diff that was shown) —
  the human counterpart to the agent ChangeLog `revert:`.

Only `git_commit/2` and `git_new_branch/1` run the repository's hooks. Every other
command runs without them, without a file system monitor program and without external diff
or text conversion programs, so that looking at a project or discarding a
change starts no program that the project names. The exception are the clean and
smudge filters in Git's own configuration, which Git LFS needs.

Every function returns `{ok, Term} | {error, #beamtalk_error{}}`. A missing
project path, a directory that is not a git repository, or `git` absent from
`$PATH` all produce a structured error for graceful degradation — the node is
never crashed.

== References ==

* ADR 0082 Amendment 1 — surface split: cockpit = git-first (humans)
* ADR 0004 — `.bt` files are the source of truth (the git working tree)
* ADR 0051 — subprocess execution (the `beamtalk_exec` port reused here)
* ADR 0097 — workspace node seam
""".

-include_lib("kernel/include/logger.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%% Read ops (Observer-visible)
-export([git_status/0, git_diff/1, git_log/1, git_branch/0]).
%% For the files that the workspace itself opens.
-export([git_ignored/1]).
%% Mutating ops (Owner-gated)
-export([
    git_stage/1,
    git_unstage/1,
    git_commit/1,
    git_commit/2,
    git_new_branch/1,
    git_revert_file/1,
    git_revert_file/2
]).

-ifdef(TEST).
-export([
    parse_status/1,
    parse_log/1,
    classify_xy/1,
    %% Subprocess seams exposed for the subdirectory-project regression tests:
    %% they drive a real git repo without the workspace_meta
    %% gen_server, exercising cwd/pathspec consistency end to end.
    run_git_in/3,
    run_git_in/4,
    mutate/4,
    made_branch/3,
    diff/2,
    whole_records/1,
    repo_prefix/2,
    project_relative/2,
    reported_alone/4,
    has_git_above/1
]).
-endif.

%% Field separator (US) and record separator (RS) used in the log format.
-define(FS, 16#1f).
-define(RS, 16#1e).

%% Every pathspec is a literal path: a name that looks like `:(top)` magic or a
%% glob is a file name, so a path the op layer vetted cannot name anything else
%% (BT-5205).
-define(LITERAL_PATHSPECS, <<"--literal-pathspecs">>).

%% `git commit` and `git switch` run the repository's hooks; every other command
%% runs with these.
%% `git restore` would run `post-checkout`, and `core.fsmonitor` names a program.
-define(NO_HOOKS, [<<"-c">>, <<"core.hooksPath=/dev/null">>, <<"-c">>, <<"core.fsmonitor=false">>]).

%% The bytes of the file itself, compared by git itself: a conversion to text
%% can hide a change, and what is shown is what a discard goes by.
-define(PLAIN_DIFF, <<"--no-ext-diff">>, <<"--no-textconv">>).

%% Upper bound on how long one public operation, every git invocation it makes
%% included, may run before we give up and return a structured timeout error
%% rather than blocking the caller. The calls of one operation share a single
%% deadline (BT-5728), so an op that runs git several times (`git_diff/1`: the
%% prefix, status and both diff sides) still ends within this budget. A
%% mutating command (stage, commit, revert) gets `?GIT_MUTATE_EXTRA_MS` more:
%% see `mutate/4`.
-define(GIT_TIMEOUT_MS, 30000).
%% Extra time a mutating command gets past the operation's read deadline, so a
%% commit hook has room to finish. The op still ends within 55 s of its start,
%% under the 60 s tier LiveView waits on (`@rpc_long_timeout`), so a client
%% always gets this structured timeout rather than an RPC cut-off.
-define(GIT_MUTATE_EXTRA_MS, 25000).

%% Most bytes of output kept from one git invocation (BT-5728). Past it the
%% child is killed and the call is cut, so a huge output is never buffered:
%% `git_status/0` and `git_diff/1` report the cut as `truncated`; any other
%% call fails with a structured error.
-define(MAX_OUTPUT_BYTES, 8388608).
%% Most bytes of one diff side (`git_diff/1`).
-define(MAX_DIFF_BYTES, 1048576).
%% Longer than any branch's name a person types; a file system stops at 255.
-define(MAX_BRANCH_BYTES, 200).
%% Most bytes of stderr kept; git's message is at its start.
-define(MAX_STDERR_BYTES, 65536).

%%% ============================================================================
%%% Read operations (Observer-visible)
%%% ============================================================================

-doc """
Working-tree status as a typed map.

Returns `{ok, #{branch, upstream, ahead, behind, files}}` where `files` is a
list of `#{path, index, worktree}`. `index`/`worktree` are short status
classifications (e.g. `modified`, `added`, `untracked`, `unmodified`).

Parsed from `git status --porcelain=v2 -b -z`; NUL-delimited so paths with
spaces or unicode are handled without whitespace splitting.
""".
-spec git_status() -> {ok, map()} | {error, #beamtalk_error{}}.
git_status() ->
    with_project(git_status, fun(Project) -> project_status(git_status, Project) end).

%% Status of the project's files only, paths relative to the project root. When
%% the whole project directory is untracked, git lists it as one `<prefix>`
%% entry, which names no file inside the project, so status is asked again with
%% every untracked file listed.
-spec project_status(atom(), project()) -> {ok, map()} | {error, #beamtalk_error{}}.
project_status(Selector, Project) ->
    {_Mode, Result} = project_listing(Selector, Project),
    Result.

%% `project_status/2` with the untracked mode the listing used: `normal` (git's
%% default, an untracked directory listed as one `dir/` entry) or `all` (every
%% untracked file listed).
-spec project_listing(atom(), project()) ->
    {untracked_mode(), {ok, map()} | {error, #beamtalk_error{}}}.
project_listing(Selector, #{prefix := Prefix} = Project) ->
    case status_in(Selector, Project, untracked_args(normal)) of
        {ok, #{files := Files} = Status} when Prefix =/= <<>> ->
            case lists:any(fun(#{path := P}) -> P =:= Prefix end, Files) of
                true ->
                    {all,
                        strip_status(
                            status_in(Selector, Project, untracked_args(all)), Prefix
                        )};
                false ->
                    {normal, {ok, strip_status(Status, Prefix)}}
            end;
        Other ->
            {normal, Other}
    end.

-type untracked_mode() :: normal | all.

%% The mode is always passed, so a user's `status.showUntrackedFiles` cannot
%% make the listing and the per-path check below disagree (BT-5814).
-spec untracked_args(untracked_mode()) -> [binary()].
untracked_args(normal) -> [<<"--untracked-files=normal">>];
untracked_args(all) -> [<<"--untracked-files=all">>].

-spec status_in(atom(), project(), [binary()]) -> {ok, map()} | {error, #beamtalk_error{}}.
status_in(Selector, #{prefix := Prefix} = Project, Extra) ->
    status_in(Selector, Project, Extra, project_pathspec(Prefix)).

-spec status_in(atom(), project(), [binary()], [binary()]) ->
    {ok, map()} | {error, #beamtalk_error{}}.
status_in(Selector, Project, Extra, Pathspec) ->
    Args = [<<"status">>, <<"--porcelain=v2">>, <<"-b">>, <<"-z">>] ++ Extra ++ Pathspec,
    case run_git_at(Selector, Args, Project, ?MAX_OUTPUT_BYTES) of
        {ok, Stdout, 0} ->
            {ok, (parse_status(Stdout))#{truncated => false}};
        {truncated, Stdout} ->
            %% Only whole (NUL-terminated) records: a cut one is dropped.
            {ok, (parse_status(whole_records(Stdout)))#{truncated => true}};
        {ok, Stdout, Code} ->
            {error, exit_error(Selector, Code, with_stderr(<<"git status failed">>, Stdout))};
        {error, _} = Err ->
            Err
    end.

%% The NUL-terminated records at the start of a cut `-z` output.
-spec whole_records(binary()) -> binary().
whole_records(Bin) ->
    whole_records(Bin, byte_size(Bin)).

-spec whole_records(binary(), non_neg_integer()) -> binary().
whole_records(_Bin, 0) ->
    <<>>;
whole_records(Bin, Size) ->
    case binary:at(Bin, Size - 1) of
        0 -> binary:part(Bin, 0, Size);
        _ -> whole_records(Bin, Size - 1)
    end.

%% Status paths come back relative to the repository toplevel: keep the
%% project's, relative to the project root.
-spec strip_status
    (map(), binary()) -> map();
    ({ok, map()} | {error, #beamtalk_error{}}, binary()) ->
        {ok, map()} | {error, #beamtalk_error{}}.
strip_status({ok, Status}, Prefix) ->
    {ok, strip_status(Status, Prefix)};
strip_status({error, _} = Err, _Prefix) ->
    Err;
strip_status(#{files := Files} = Status, Prefix) ->
    Status#{
        files => [
            File#{path => Rel}
         || #{path := P} = File <- Files, {ok, Rel} <- [project_relative(Prefix, P)]
        ]
    }.

%% `Path` (relative to the repository toplevel) relative to the project root,
%% or `error` when it is not below the project.
-spec project_relative(binary(), binary()) -> {ok, binary()} | error.
project_relative(<<>>, Path) ->
    {ok, Path};
project_relative(Prefix, Path) ->
    Size = byte_size(Prefix),
    case Path of
        <<Prefix:Size/binary, Rel/binary>> when Rel =/= <<>> -> {ok, Rel};
        _ -> error
    end.

%% `-- .` limits a command to the project directory (the cwd). At the
%% repository root it would change nothing but `git log`'s history
%% simplification, so it is left off there.
-spec project_pathspec(binary()) -> [binary()].
project_pathspec(<<>>) -> [];
project_pathspec(_Prefix) -> [<<"--">>, <<".">>].

-doc """
Whether Git ignores the file `Path` of the project, which need not exist. One that is
tracked isn't ignored, whatever the rules say, and neither is any without a repository.
""".
-spec git_ignored(binary()) -> {ok, boolean()} | {error, #beamtalk_error{}}.
git_ignored(Path) ->
    Ask = fun(Project) ->
        case
            run_git_at(
                git_ignored,
                [<<"check-ignore">>, <<"-q">>, <<"--">>, <<"./", Path/binary>>],
                Project
            )
        of
            {ok, _, 0} ->
                {ok, true};
            {ok, _, 1} ->
                {ok, false};
            {ok, Out, Code} ->
                {error,
                    exit_error(git_ignored, Code, with_stderr(<<"git check-ignore failed">>, Out))};
            {error, _} = Err ->
                Err
        end
    end,
    case with_project(git_ignored, Ask) of
        {error, #beamtalk_error{kind = file_not_found}} = Err ->
            %% Git says the same of a repository that is broken, as of a worktree whose main
            %% folder isn't there. Then nobody knows what it ignores.
            case project_dir() of
                {ok, Dir} ->
                    case has_git_above(filename:absname(beamtalk_native_text:to_native(Dir))) of
                        false -> {ok, false};
                        true -> Err
                    end;
                {error, _} ->
                    Err
            end;
        Result ->
            Result
    end.

%% Git goes up from where a link leads, so both ways are looked at.
-spec has_git_above(file:filename_all()) -> boolean().
has_git_above(Dir) ->
    Linked =
        case file:read_link_all(Dir) of
            {ok, Target} -> has_git_above(filename:absname(Target, filename:dirname(Dir)));
            {error, _} -> false
        end,
    Linked orelse has_git_at_or_above(Dir).

-spec has_git_at_or_above(file:filename_all()) -> boolean().
has_git_at_or_above(Dir) ->
    case file:read_link_info(filename:join(Dir, ".git")) of
        {error, enoent} ->
            case filename:dirname(Dir) of
                Dir -> false;
                Above -> has_git_above(Above)
            end;
        _ ->
            true
    end.

-doc """
Unified diff for a single path: working-tree-vs-HEAD and staged-vs-HEAD.

Returns `{ok, #{worktree => Binary, staged => Binary, truncated => boolean(),
version => Binary | undefined}}`,
the diff text passed through verbatim. An empty binary means no change on that
side. A side longer than 1 MiB is cut there (git is stopped, not read to the
end) and `truncated` is `true`.

`version` stands for the working-tree side: `git_revert_file/2` takes it and
discards the change only while it is still the same one. It is `undefined` when
that side was cut, since then not all of it was shown.
""".
-spec git_diff(binary()) -> {ok, map()} | {error, #beamtalk_error{}}.
git_diff(Path) when is_binary(Path) ->
    with_reported_path(git_diff, Path, fun(Project) -> diff(Project, Path) end);
git_diff(_Path) ->
    {error, arg_error(git_diff, <<"path must be a String">>)}.

-spec diff(project(), binary()) -> {ok, map()} | {error, #beamtalk_error{}}.
diff(Project, Path) ->
    case worktree_side(Project, Path) of
        {ok, Worktree, WorktreeCut} ->
            case
                diff_side(
                    Project,
                    [<<"diff">>, <<"--staged">>, ?PLAIN_DIFF, <<"--">>, Path],
                    <<"git diff --staged failed">>
                )
            of
                {ok, Staged, StagedCut} ->
                    {ok, #{
                        worktree => Worktree,
                        staged => Staged,
                        truncated => WorktreeCut orelse StagedCut,
                        version => diff_version(Worktree, WorktreeCut)
                    }};
                {error, _} = Err ->
                    Err
            end;
        {error, _} = Err ->
            Err
    end.

-spec worktree_side(project(), binary()) ->
    {ok, binary(), boolean()} | {error, #beamtalk_error{}}.
worktree_side(Project, Path) ->
    diff_side(Project, [<<"diff">>, ?PLAIN_DIFF, <<"--">>, Path], <<"git diff failed">>).

-spec diff_version(binary(), boolean()) -> binary() | undefined.
diff_version(_Diff, true) -> undefined;
diff_version(Diff, false) -> binary:encode_hex(crypto:hash(sha256, Diff), lowercase).

-spec diff_side(project(), [binary()], binary()) ->
    {ok, binary(), boolean()} | {error, #beamtalk_error{}}.
diff_side(Project, Args, FailMsg) ->
    case run_git_at(git_diff, Args, Project, ?MAX_DIFF_BYTES) of
        {ok, Diff, 0} -> {ok, Diff, false};
        {truncated, Diff} -> {ok, Diff, true};
        {ok, Out, Code} -> {error, exit_error(git_diff, Code, with_stderr(FailMsg, Out))};
        {error, _} = Err -> Err
    end.

-doc """
The most recent `Count` commits.

Returns `{ok, [#{sha, short_sha, subject, author, ts}]}` parsed from
`git log` with a NUL/US/RS-delimited custom format so subjects with arbitrary
punctuation parse cleanly.
""".
-spec git_log(integer()) -> {ok, [map()]} | {error, #beamtalk_error{}}.
git_log(Count) when is_integer(Count), Count > 0 ->
    %% Subject (%s) is arbitrary user text and is placed LAST so that, even if it
    %% contains a literal US byte, the trailing fields rejoin unambiguously into
    %% the subject (parse_log_record reassembles everything past the 4th field).
    Format = <<"--format=%H", ?FS, "%h", ?FS, "%an", ?FS, "%aI", ?FS, "%s", ?RS>>,
    with_project(git_log, fun(#{prefix := Prefix} = Project) ->
        Args = [<<"log">>, <<"-n">>, integer_to_binary(Count), Format | project_pathspec(Prefix)],
        case run_git_at(git_log, Args, Project) of
            {ok, Stdout, 0} ->
                {ok, parse_log(Stdout)};
            {ok, Stdout, Code} ->
                {error, exit_error(git_log, Code, with_stderr(<<"git log failed">>, Stdout))};
            {error, _} = Err ->
                Err
        end
    end);
git_log(_Count) ->
    {error, arg_error(git_log, <<"count must be a positive Integer">>)}.

%%% ============================================================================
%%% Mutating operations (Owner-gated)
%%% ============================================================================

-doc "Stage a single path (`git add -- <path>`). Returns `{ok, nil}`.".
-spec git_stage(binary()) -> {ok, nil} | {error, #beamtalk_error{}}.
git_stage(Path) when is_binary(Path) ->
    with_project_path(git_stage, Path, fun(Project) ->
        mutate(git_stage, [<<"add">>, <<"--">>, Path], <<"git add failed">>, Project)
    end);
git_stage(_Path) ->
    {error, arg_error(git_stage, <<"path must be a String">>)}.

-doc "Unstage a single path (`git restore --staged -- <path>`). Returns `{ok, nil}`.".
-spec git_unstage(binary()) -> {ok, nil} | {error, #beamtalk_error{}}.
git_unstage(Path) when is_binary(Path) ->
    with_project_path(git_unstage, Path, fun(Project) ->
        mutate(
            git_unstage,
            [<<"restore">>, <<"--staged">>, <<"--">>, Path],
            <<"git restore --staged failed">>,
            Project
        )
    end);
git_unstage(_Path) ->
    {error, arg_error(git_unstage, <<"path must be a String">>)}.

-doc """
Commit the staged index with `Message` (`git commit -m <message>`).

Invokes system `git` so commit hooks, GPG signing and `user.name`/`user.email`
config apply. Returns `{ok, nil}`.
""".
-spec git_commit(binary()) -> {ok, nil} | {error, #beamtalk_error{}}.
git_commit(Message) ->
    git_commit(Message, any).

-doc """
`git_commit/1`, but only while `Branch` is checked out (`<<>>`: none is). When
another one is by now, nothing is committed and the error is `stale_branch`. The
check and the commit are two git invocations, so a switch in between is not seen.
""".
-spec git_commit(binary(), binary() | any) -> {ok, nil} | {error, #beamtalk_error{}}.
git_commit(Message, Branch) when is_binary(Message) ->
    %% Reject a blank subject (empty or whitespace-only). The LiveView handler
    %% already trims, but this guards direct callers (REPL/MCP, future surfaces).
    case string:trim(Message) of
        <<>> ->
            {error, arg_error(git_commit, <<"commit message must not be empty">>)};
        _ ->
            with_project(git_commit, fun(Project) ->
                on_branch(git_commit, Branch, Project, fun() ->
                    commit_staged(Message, Project)
                end)
            end)
    end;
git_commit(_Message, _Branch) ->
    {error, arg_error(git_commit, <<"commit message must be a String">>)}.

-spec commit_staged(binary(), project()) -> {ok, nil} | {error, #beamtalk_error{}}.
commit_staged(Message, Project) ->
    case staged_outside(Project) of
        {ok, []} ->
            mutate(
                git_commit, [<<"commit">>, <<"-m">>, Message], <<"git commit failed">>, Project
            );
        {ok, Outside} ->
            {error, outside_staged_error(Outside)};
        {error, _} = Err ->
            Err
    end.

-doc """
Discard a working-tree change for a single path (`git restore -- <path>`).
Anything but one tracked file is refused (a directory, an untracked path): one
call must not discard every change under a directory. The check and the
restore are two git invocations, so a change to the index in between is not
seen (best-effort).

The human counterpart to the agent ChangeLog `revert:`. Returns `{ok, nil}`.
""".
-spec git_revert_file(binary()) -> {ok, nil} | {error, #beamtalk_error{}}.
git_revert_file(Path) ->
    git_revert_file(Path, any).

-doc """
`git_revert_file/1`, but only while the change is still the one that was shown:
`Shown` is the `version` that `git_diff/1` answered. When the file has changed
since, nothing is discarded and the error is `stale_diff`. The comparison and
the restore are two git invocations, so a write in between is not seen.
""".
-spec git_revert_file(binary(), binary() | any) -> {ok, nil} | {error, #beamtalk_error{}}.
git_revert_file(Path, Shown) when is_binary(Path) ->
    %% `git restore -- <dir>` discards every change under the directory; this op
    %% reverts one file (BT-5205).
    with_reported_path(git_revert_file, Path, fun(Project) ->
        case is_one_tracked_file(git_revert_file, Path, Project) of
            {ok, true} ->
                restore_shown(Path, Shown, Project);
            {ok, false} ->
                {error,
                    arg_error(
                        git_revert_file,
                        <<"path is not one tracked file; revert one file at a time">>
                    )};
            {error, _} = Err ->
                Err
        end
    end);
git_revert_file(_Path, _Shown) ->
    {error, arg_error(git_revert_file, <<"path must be a String">>)}.

-spec restore_shown(binary(), binary() | any, project()) ->
    {ok, nil} | {error, #beamtalk_error{}}.
restore_shown(Path, any, Project) ->
    mutate(git_revert_file, [<<"restore">>, <<"--">>, Path], <<"git restore failed">>, Project);
restore_shown(Path, Shown, Project) ->
    case worktree_side(Project, Path) of
        {ok, Diff, Cut} ->
            case diff_version(Diff, Cut) of
                Shown -> restore_shown(Path, any, Project);
                _ -> {error, stale_diff_error(Path)}
            end;
        {error, _} = Err ->
            Err
    end.

-spec stale_diff_error(binary()) -> #beamtalk_error{}.
stale_diff_error(Path) ->
    beamtalk_error:with_hint(
        beamtalk_error:with_message(
            beamtalk_error:new(stale_diff, 'Git', git_revert_file),
            <<(printable(Path))/binary, " has changed since its diff was read">>
        ),
        <<"Nothing was discarded. Read the diff again and look at what would be lost.">>
    ).

%% Whether `Path` is exactly one tracked file. Git answers, not the file system:
%% `git ls-files -z -- Path` lists the index entries under the path, which is
%% `Path` itself for one tracked file (deleted or not, a symlink included) and
%% every file for a directory, whatever its spelling (`src`, `src/.`, `./src`),
%% present or deleted. A conflicted file is listed once per stage, so the
%% entries are de-duplicated. Nothing is listed for an untracked path; that is
%% not a file to revert either, so `git restore` is never run on it.
%% `git ls-files` prints paths relative to the cwd, the project root.
-spec is_one_tracked_file(atom(), binary(), project()) ->
    {ok, boolean()} | {error, #beamtalk_error{}}.
is_one_tracked_file(Selector, Path, Project) ->
    case run_git_at(Selector, [<<"ls-files">>, <<"-z">>, <<"--">>, Path], Project) of
        {ok, Stdout, 0} ->
            {ok, lists:usort(binary:split(Stdout, <<0>>, [global, trim_all])) =:= [Path]};
        {ok, Stdout, Code} ->
            {error, exit_error(Selector, Code, with_stderr(<<"git ls-files failed">>, Stdout))};
        {error, _} = Err ->
            Err
    end.

%%% ============================================================================
%%% Branches
%%% ============================================================================

-doc """
The branch that is checked out, and where it goes.

* `branch`: its name, or `nil` when none is checked out.
* `remote`: the remote a push of it goes to, by git's own settings
  (`branch.<name>.pushRemote`, `remote.pushDefault`, `branch.<name>.remote`), else
  `origin`, else the only one. `nil` when there is none, or none that is clear.
* `main`: that remote's default branch, or `nil` when it is not known here. It is
  what `refs/remotes/<remote>/HEAD` says, which `git clone` writes. Without it, as
  after `git init` and a first push, the only branch known of the remote.

The remote is not asked, so this needs no network and no sign-in.
""".
-spec git_branch() -> {ok, map()} | {error, #beamtalk_error{}}.
git_branch() ->
    with_project(git_branch, fun(Project) ->
        maybe
            {ok, Branch} ?= current_branch(git_branch, Project),
            {ok, Settings} ?= remote_settings(git_branch, Project),
            Remote = remote_of(Branch, Settings),
            {ok, Main} ?= main_branch(git_branch, Remote, Project),
            {ok, #{branch => Branch, remote => Remote, main => Main}}
        end
    end).

-doc """
Make the branch `Name` where the project is now, and go to it (`git switch
--create`). What is not committed comes along. A name that is taken is refused by
git, so this never goes to another branch that exists.

Returns `{ok, #{branch => Name, hook => Text | nil}}`. `hook` is what git printed
when the repository's `post-checkout` hook failed: the branch is made and checked
out by then.
""".
-spec git_new_branch(binary()) -> {ok, map()} | {error, #beamtalk_error{}}.
git_new_branch(Name) when is_binary(Name) ->
    with_project(git_new_branch, fun(Project) ->
        maybe
            ok ?= check_branch_name(git_new_branch, Name, Project),
            ok ?= check_not_taken(Name, Project),
            %% `--no-track`: with `branch.autoSetupMerge=always` the new branch would
            %% have the local one it is made from as its upstream.
            Args = [<<"switch">>, <<"--no-track">>, <<"--create">>, Name, <<"--">>],
            made_branch(Name, run_mutation(git_new_branch, Args, Project), Project)
        end
    end);
git_new_branch(_Name) ->
    {error, arg_error(git_new_branch, <<"the branch's name must be a String">>)}.

%% `git switch` refuses the name as well; this says it in plain words.
-spec check_not_taken(binary(), project()) -> ok | {error, #beamtalk_error{}}.
check_not_taken(Name, Project) ->
    Ref = <<"refs/heads/", Name/binary>>,
    Args = [<<"show-ref">>, <<"--verify">>, <<"--quiet">>, <<"--">>, Ref],
    case run_git_at(git_new_branch, Args, Project) of
        {ok, _, 0} ->
            {error,
                beamtalk_error:with_message(
                    beamtalk_error:new(invalid_argument, 'Git', git_new_branch),
                    <<"there is a branch \"", (printable(Name))/binary, "\" already">>
                )};
        {ok, _, _} ->
            ok;
        {error, _} = Err ->
            Err
    end.

-spec made_branch(
    binary(), {ok, binary(), non_neg_integer()} | {error, #beamtalk_error{}}, project()
) ->
    {ok, map()} | {error, #beamtalk_error{}}.
made_branch(Name, {ok, _Output, 0}, _Project) ->
    {ok, #{branch => Name, hook => nil}};
made_branch(Name, {error, #beamtalk_error{kind = timeout}} = Err, Project) ->
    %% A `post-checkout` hook that takes too long is stopped after the switch.
    case current_branch(git_new_branch, Project#{deadline => deadline()}) of
        {ok, Name} ->
            {ok, #{branch => Name, hook => <<"It took too long, so it was stopped.">>}};
        _ ->
            Err
    end;
made_branch(_Name, {error, _} = Err, _Project) ->
    Err;
made_branch(Name, {ok, Output, Code}, Project) ->
    %% `git switch` answers 1 when only its `post-checkout` hook failed, after the
    %% switch, and 128 when it refused, as for a name that is taken.
    case current_branch(git_new_branch, Project#{deadline => deadline()}) of
        {ok, Name} when Code =:= 1 ->
            {ok, #{branch => Name, hook => printable(string:trim(Output))}};
        _ ->
            {error, exit_error(git_new_branch, Code, with_stderr(<<"git switch failed">>, Output))}
    end.

%% A name that git takes for a branch, and that no command can take for an option or
%% for another way to say a commit (`-f`, `@`, `@{-1}`).
-spec check_branch_name(atom(), binary(), project()) -> ok | {error, #beamtalk_error{}}.
check_branch_name(Selector, <<>>, _Project) ->
    {error, branch_name_error(Selector, <<"the new branch needs a name">>)};
check_branch_name(Selector, <<"-", _/binary>>, _Project) ->
    {error, branch_name_error(Selector, <<"a branch's name can't begin with '-'">>)};
check_branch_name(Selector, Name, _Project) when byte_size(Name) > ?MAX_BRANCH_BYTES ->
    {error, branch_name_error(Selector, <<"the branch's name is longer than 200 bytes">>)};
check_branch_name(Selector, Name, Project) ->
    case Name =:= <<"@">> orelse Name =:= <<"HEAD">> orelse has_control(Name) of
        true ->
            {error, not_a_branch_name(Selector, Name)};
        false ->
            Args = [<<"check-ref-format">>, <<"refs/heads/", Name/binary>>],
            case run_git_at(Selector, Args, Project) of
                {ok, _, 0} -> ok;
                {ok, _, _} -> {error, not_a_branch_name(Selector, Name)};
                {error, _} = Err -> Err
            end
    end.

%% Checked here as well, since a NUL can't be handed to a program at all.
-spec has_control(binary()) -> boolean().
has_control(Name) ->
    lists:any(fun(Byte) -> Byte < 32 orelse Byte =:= 127 end, binary_to_list(Name)).

-spec not_a_branch_name(atom(), binary()) -> #beamtalk_error{}.
not_a_branch_name(Selector, Name) ->
    branch_name_error(
        Selector, <<"git doesn't take \"", (printable(Name))/binary, "\" as a branch's name">>
    ).

-spec branch_name_error(atom(), binary()) -> #beamtalk_error{}.
branch_name_error(Selector, Message) ->
    beamtalk_error:with_hint(
        beamtalk_error:with_message(
            beamtalk_error:new(invalid_argument, 'Git', Selector), Message
        ),
        <<"Use letters, digits, '-' and '/', without spaces, as in fix/withdraw.">>
    ).

%% The branch that is checked out, also one without a commit yet, or `nil`.
-spec current_branch(atom(), project()) -> {ok, binary() | nil} | {error, #beamtalk_error{}}.
current_branch(Selector, Project) ->
    case symbolic_ref(Selector, <<"HEAD">>, Project) of
        {ok, <<"refs/heads/", Branch/binary>>} -> {ok, Branch};
        {ok, _} -> {ok, nil};
        {error, _} = Err -> Err
    end.

%% What the symbolic ref `Ref` stands for, or `nil` when it is none.
-spec symbolic_ref(atom(), binary(), project()) ->
    {ok, binary() | nil} | {error, #beamtalk_error{}}.
symbolic_ref(Selector, Ref, Project) ->
    case run_git_at(Selector, [<<"symbolic-ref">>, <<"--quiet">>, <<"--">>, Ref], Project) of
        {ok, Stdout, 0} ->
            {ok, strip_line_end(Stdout)};
        {ok, _, 1} ->
            {ok, nil};
        {ok, Stdout, Code} ->
            {error, exit_error(Selector, Code, with_stderr(<<"git symbolic-ref failed">>, Stdout))};
        {error, _} = Err ->
            Err
    end.

%% Run `Fun` only while `Branch` is checked out (`<<>>`: no branch; `any`: whatever is).
-spec on_branch(
    atom(), binary() | any, project(), fun(() -> {ok, T} | {error, #beamtalk_error{}})
) -> {ok, T} | {error, #beamtalk_error{}}.
on_branch(_Selector, any, _Project, Fun) ->
    Fun();
on_branch(Selector, Branch, Project, Fun) ->
    case current_branch(Selector, Project) of
        {ok, Branch} -> Fun();
        {ok, nil} when Branch =:= <<>> -> Fun();
        {ok, Now} -> {error, stale_branch_error(Selector, Now)};
        {error, _} = Err -> Err
    end.

-spec stale_branch_error(atom(), binary() | nil) -> #beamtalk_error{}.
stale_branch_error(Selector, Now) ->
    Message =
        case Now of
            nil -> <<"no branch is checked out any more">>;
            _ -> <<"the branch is ", (printable(Now))/binary, " now">>
        end,
    beamtalk_error:with_message(beamtalk_error:new(stale_branch, 'Git', Selector), Message).

%% Git's settings about remotes, as `[{Key, Value}]` in the order git reads them.
-spec remote_settings(atom(), project()) ->
    {ok, [{binary(), binary()}]} | {error, #beamtalk_error{}}.
remote_settings(Selector, Project) ->
    Args = [
        <<"config">>,
        <<"--null">>,
        <<"--get-regexp">>,
        <<"^(remote\\.|branch\\..*\\.(remote|pushremote)$)">>
    ],
    case run_git_at(Selector, Args, Project) of
        {ok, Stdout, 0} ->
            {ok, [setting(Record) || Record <- split_nul(Stdout)]};
        %% No setting matches.
        {ok, _, 1} ->
            {ok, []};
        {ok, Stdout, Code} ->
            {error, exit_error(Selector, Code, with_stderr(<<"git config failed">>, Stdout))};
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

%% The remote that a push of `Branch` goes to. A setting can also hold an address; only the
%% name of a remote that has an address counts, and none that begins with `-`.
-spec remote_of(binary() | nil, [{binary(), binary()}]) -> binary() | nil.
remote_of(Branch, Settings) ->
    Remotes = lists:usort([Name || {Key, _} <- Settings, Name <- remote_with_url(Key)]),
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

-spec main_branch(atom(), binary() | nil, project()) ->
    {ok, binary() | nil} | {error, #beamtalk_error{}}.
main_branch(_Selector, nil, _Project) ->
    {ok, nil};
main_branch(Selector, Remote, Project) ->
    Below = <<"refs/remotes/", Remote/binary, "/">>,
    case symbolic_ref(Selector, <<Below/binary, "HEAD">>, Project) of
        {ok, nil} -> only_branch(Selector, Below, Project);
        {ok, Ref} -> {ok, below(Below, Ref)};
        {error, _} = Err -> Err
    end.

-spec only_branch(atom(), binary(), project()) ->
    {ok, binary() | nil} | {error, #beamtalk_error{}}.
only_branch(Selector, Below, Project) ->
    Args = [<<"for-each-ref">>, <<"--count=2">>, <<"--format=%(refname)">>, <<"--">>, Below],
    case run_git_at(Selector, Args, Project) of
        {ok, Stdout, 0} ->
            case binary:split(Stdout, [<<"\r">>, <<"\n">>], [global, trim_all]) of
                [Ref] -> {ok, below(Below, Ref)};
                _ -> {ok, nil}
            end;
        {ok, Stdout, Code} ->
            {error, exit_error(Selector, Code, with_stderr(<<"git for-each-ref failed">>, Stdout))};
        {error, _} = Err ->
            Err
    end.

-spec below(binary(), binary()) -> binary() | nil.
below(Below, Ref) ->
    case string:prefix(Ref, Below) of
        nomatch -> nil;
        Name -> Name
    end.

%%% ============================================================================
%%% Mutating helper
%%% ============================================================================

%% Repository-relative paths of every change staged outside the project (none
%% when the project is the repository root). `--no-renames` lists both sides of
%% a rename, so a file moved into the project from outside counts as outside.
-spec staged_outside(project()) -> {ok, [binary()]} | {error, #beamtalk_error{}}.
staged_outside(#{prefix := <<>>}) ->
    {ok, []};
staged_outside(#{prefix := Prefix} = Project) ->
    %% `diff.relative=false`: a user's `diff.relative=true` would otherwise
    %% print only the project's paths, relative to the cwd. Set with `-c`
    %% rather than `--no-relative`, which needs git 2.28 or later.
    Args = [
        <<"-c">>,
        <<"diff.relative=false">>,
        <<"diff">>,
        <<"--cached">>,
        <<"--name-only">>,
        <<"--no-renames">>,
        <<"-z">>
    ],
    case run_git_at(git_commit, Args, Project) of
        {ok, Stdout, 0} ->
            {ok, [P || P <- split_nul(Stdout), project_relative(Prefix, P) =:= error]};
        {ok, Stdout, Code} ->
            {error,
                exit_error(git_commit, Code, with_stderr(<<"git diff --cached failed">>, Stdout))};
        {error, _} = Err ->
            Err
    end.

-spec outside_staged_error([binary()]) -> #beamtalk_error{}.
outside_staged_error(Outside0) ->
    %% A path is bytes and need not be UTF-8; the error's text must be.
    Outside = [printable(P) || P <- Outside0],
    Shown = lists:sublist(Outside, 5),
    More =
        case length(Outside) > length(Shown) of
            true -> <<", ...">>;
            false -> <<>>
        end,
    beamtalk_error:with_details(
        beamtalk_error:with_hint(
            beamtalk_error:with_message(
                beamtalk_error:new(invalid_argument, 'Git', git_commit),
                iolist_to_binary([
                    <<
                        "the index holds staged changes outside the project (paths relative to "
                        "the repository root): "
                    >>,
                    lists:join(<<", ">>, Shown),
                    More
                ])
            ),
            <<"Unstage them, or commit them with git outside the workspace.">>
        ),
        #{paths => Outside}
    ).

%% `Bin` as valid UTF-8 text: unchanged when it already is, else read as
%% Latin-1 (every byte sequence is), as `git-diff` does with its text.
-spec printable(binary()) -> binary().
printable(Bin) ->
    case unicode:characters_to_binary(Bin) of
        Text when is_binary(Text) -> Text;
        _ -> unicode:characters_to_binary(Bin, latin1)
    end.

%% A mutating command's stdout is only read for an error message, so past the
%% cap it is dropped, never a reason to stop git midway (BT-5728). `git commit`
%% holds `.git/index.lock` while its hooks run, and killing it there can leave
%% the lock behind, so a mutation gets `?GIT_MUTATE_EXTRA_MS` past the
%% operation's read deadline: a hook gets at least 25 s, and the op stays
%% bounded. A hook that outlives even that is stopped, and may leave the lock.
-spec mutate(atom(), [binary()], binary(), project()) -> {ok, nil} | {error, #beamtalk_error{}}.
mutate(Selector, Args, FailMsg, Project) ->
    case run_mutation(Selector, Args, Project) of
        {ok, _Stdout, 0} ->
            {ok, nil};
        {ok, Stdout, Code} ->
            {error, exit_error(Selector, Code, with_stderr(FailMsg, Stdout))};
        {error, _} = Err ->
            Err
    end.

%% `mutate/4` for a caller that reads git's exit status and output itself.
-spec run_mutation(atom(), [binary()], project()) ->
    {ok, binary(), non_neg_integer()} | {error, #beamtalk_error{}}.
run_mutation(Selector, Args, #{dir := Dir, deadline := Deadline}) ->
    run_git_in(Selector, Args, Dir, #{
        deadline => Deadline + ?GIT_MUTATE_EXTRA_MS,
        max_bytes => ?MAX_OUTPUT_BYTES,
        overflow => drop
    }).

%%% ============================================================================
%%% Subprocess execution (ADR 0051 — reuses the beamtalk_exec port)
%%% ============================================================================

%% Run `git` with the given argument list in the project root, blocking until
%% the child exits. Returns the combined stdout (verbatim bytes — NULs and
%% newlines preserved) plus the exit code, or a structured error when the
%% project path is missing, `git` is absent, or the call times out. stderr is
%% captured and folded into error messages.
%%
%% Every command runs with cwd = the project root, so a pathspec names a file
%% relative to it and `-- .` limits a command to it (BT-5727). Paths git prints
%% relative to the repository toplevel (`status --porcelain`, `diff
%% --name-only`) are mapped back with the cached prefix.

%% The project root (absolute, the cwd of every git command) and its path
%% below the repository toplevel (`<<>>` at the root, else `<<"a/b/">>`).
%% `deadline` (monotonic ms) bounds every git call of the operation.
-type project() :: #{dir := binary(), prefix := binary(), deadline := integer()}.

%% The bounds of one git call: an absolute deadline (monotonic ms) and the most
%% stdout bytes kept. Past `max_bytes` git is killed and the call answers
%% `{truncated, _}` (`overflow => kill`, the default), or the rest of stdout is
%% dropped and git runs to its exit (`overflow => drop`).
-type limits() :: #{
    deadline := integer(),
    max_bytes := pos_integer(),
    overflow => kill | drop,
    %% When `collect/4` started waiting (monotonic ms), for the timeout log.
    started => integer()
}.

-spec with_project(atom(), fun((project()) -> {ok, T} | {error, #beamtalk_error{}})) ->
    {ok, T} | {error, #beamtalk_error{}}.
with_project(Selector, Fun) ->
    case project_dir() of
        {ok, Dir} ->
            Deadline = deadline(),
            case cached_repo_prefix(Selector, Dir, Deadline) of
                {ok, Prefix} -> Fun(#{dir => Dir, prefix => Prefix, deadline => Deadline});
                {error, _} = Err -> Err
            end;
        {error, _} = Err ->
            Err
    end.

%% `with_project/2` for an op on one client path: the path must resolve inside
%% the project root (`beamtalk_repl_paths:resolve_entry/2`: its directory with
%% symlinks followed, its last component as written, since git never follows a
%% tracked symlink) before git runs.
-spec with_project_path(
    atom(), binary(), fun((project()) -> {ok, T} | {error, #beamtalk_error{}})
) ->
    {ok, T} | {error, #beamtalk_error{}}.
with_project_path(Selector, Path, Fun) ->
    with_project(Selector, fun(#{dir := Dir} = Project) ->
        case beamtalk_repl_paths:resolve_entry(Dir, Path) of
            {ok, _Abs} -> Fun(Project);
            {error, Refusal} -> {error, path_error(Selector, Refusal)}
        end
    end).

%% `with_project_path/3` for an op that may only touch a changed file: the path
%% must be one `git_status/0` reports.
-spec with_reported_path(
    atom(), binary(), fun((project()) -> {ok, T} | {error, #beamtalk_error{}})
) ->
    {ok, T} | {error, #beamtalk_error{}}.
with_reported_path(Selector, Path, Fun) ->
    with_project_path(Selector, Path, fun(Project) ->
        case is_reported(Selector, Project, Path) of
            {ok, true} -> Fun(Project);
            {ok, false} -> {error, path_error(Selector, not_reported)};
            {error, _} = Err -> Err
        end
    end).

%% Whether `git_status/0` reports `Path`. When the project's status was cut at
%% its byte cap (BT-5728), a path past the cut is asked about on its own.
-spec is_reported(atom(), project(), binary()) -> {ok, boolean()} | {error, #beamtalk_error{}}.
is_reported(Selector, Project, Path) ->
    case project_listing(Selector, Project) of
        {Mode, {ok, #{files := Files} = Status}} ->
            case lists:any(fun(#{path := P}) -> P =:= Path end, Files) of
                true ->
                    {ok, true};
                false when map_get(truncated, Status) ->
                    reported_alone(Selector, Project, Path, Mode);
                false ->
                    {ok, false}
            end;
        {_Mode, {error, _} = Err} ->
            Err
    end.

%% Whether the uncut listing, in untracked mode `Mode`, would report `Path`,
%% asked about `Path` alone (BT-5814). A pathspec makes git descend into an
%% untracked directory even in `normal` mode, where the whole listing names
%% only the directory (`dir/`), so an untracked hit is also checked against
%% what the listing would show.
-spec reported_alone(atom(), project(), binary(), untracked_mode()) ->
    {ok, boolean()} | {error, #beamtalk_error{}}.
reported_alone(Selector, #{prefix := Prefix} = Project, Path, Mode) ->
    case status_in(Selector, Project, untracked_args(Mode), [<<"--">>, Path]) of
        {ok, #{files := Own}} ->
            case [F || #{path := P} = F <- Own, project_relative(Prefix, P) =:= {ok, Path}] of
                [] ->
                    {ok, false};
                [#{worktree := untracked} | _] when Mode =:= normal ->
                    listed_alone(Selector, Project, Path);
                [_ | _] ->
                    {ok, true}
            end;
        {error, _} = Err ->
            Err
    end.

%% In `normal` mode git lists an untracked file (or an untracked directory, as
%% `dir/`) on its own only when its parent is the project root or holds a
%% tracked file. Otherwise it is inside an untracked directory, which the
%% listing names as one `dir/` entry, so the path itself is not reported.
-spec listed_alone(atom(), project(), binary()) -> {ok, boolean()} | {error, #beamtalk_error{}}.
listed_alone(Selector, Project, Path) ->
    case filename:dirname(string:trim(Path, trailing, "/")) of
        <<".">> ->
            {ok, true};
        Dir ->
            %% One byte of output is enough to know the directory holds a
            %% tracked file; past it git is stopped.
            case run_git_at(Selector, [<<"ls-files">>, <<"-z">>, <<"--">>, Dir], Project, 1) of
                {ok, Stdout, 0} ->
                    {ok, Stdout =/= <<>>};
                {truncated, _} ->
                    {ok, true};
                {ok, Stdout, Code} ->
                    {error,
                        exit_error(Selector, Code, with_stderr(<<"git ls-files failed">>, Stdout))};
                {error, _} = Err ->
                    Err
            end
    end.

-spec path_error(atom(), beamtalk_repl_paths:resolve_refusal() | not_reported) ->
    #beamtalk_error{}.
path_error(Selector, Refusal) ->
    beamtalk_error:with_hint(
        %% `new/4`'s fourth argument is a hint; the refusal is the message.
        beamtalk_error:with_message(
            beamtalk_error:new(invalid_argument, 'Git', Selector), path_refusal_text(Refusal)
        ),
        <<"Pass a path inside the project, relative to the project root, as git-status reports it.">>
    ).

-spec path_refusal_text(beamtalk_repl_paths:resolve_refusal() | not_reported) -> binary().
path_refusal_text(not_reported) -> <<"path is not a changed file git-status reports">>;
path_refusal_text(outside) -> <<"path resolves outside the project root">>;
path_refusal_text(not_a_string) -> <<"path must be a String">>;
path_refusal_text(empty) -> <<"path must not be empty">>;
path_refusal_text(nul) -> <<"path must not contain a NUL byte">>;
path_refusal_text(absolute) -> <<"path must be relative to the project root">>;
path_refusal_text(parent_segment) -> <<"path must not contain '..'">>;
path_refusal_text(whole_tree) -> <<"path must name a file, not the whole tree">>.

%% A git call of the operation `Project` belongs to: within its deadline, and
%% failing with a structured error past `?MAX_OUTPUT_BYTES` of output.
-spec run_git_at(atom(), [binary()], project()) ->
    {ok, binary(), non_neg_integer()} | {error, #beamtalk_error{}}.
run_git_at(Selector, Args, Project) ->
    case run_git_at(Selector, Args, Project, ?MAX_OUTPUT_BYTES) of
        {truncated, _Partial} -> {error, output_too_large_error(Selector)};
        Result -> Result
    end.

%% `run_git_at/3` keeping at most `MaxBytes` of output: past it git is stopped
%% and the call answers `{truncated, FirstMaxBytes}`.
-spec run_git_at(atom(), [binary()], project(), pos_integer()) ->
    {ok, binary(), non_neg_integer()} | {truncated, binary()} | {error, #beamtalk_error{}}.
run_git_at(Selector, Args, #{dir := Dir, deadline := Deadline}, MaxBytes) ->
    run_git_in(Selector, Args, Dir, #{deadline => Deadline, max_bytes => MaxBytes}).

-spec output_too_large_error(atom()) -> #beamtalk_error{}.
output_too_large_error(Selector) ->
    beamtalk_error:with_hint(
        beamtalk_error:new(
            runtime_error, 'Git', Selector, <<"git printed more output than can be read">>
        ),
        <<"Run the command with git directly.">>
    ).

%% The deadline (monotonic ms) of an operation starting now.
-spec deadline() -> integer().
deadline() ->
    erlang:monotonic_time(millisecond) + ?GIT_TIMEOUT_MS.

%% The prefix is static for a given project path, so it is resolved once and
%% cached in beamtalk_workspace_meta (keyed by project path). Error results
%% (not a git repository, git absent) are left uncached so a later `git init`
%% is picked up.
-spec cached_repo_prefix(atom(), binary(), integer()) ->
    {ok, binary()} | {error, #beamtalk_error{}}.
cached_repo_prefix(Selector, Dir, Deadline) ->
    case beamtalk_workspace_meta:get_git_prefix(Dir) of
        {ok, Prefix} ->
            {ok, Prefix};
        miss ->
            case repo_prefix(Selector, Dir, Deadline) of
                {ok, Prefix} = Ok ->
                    beamtalk_workspace_meta:set_git_prefix(Dir, Prefix),
                    Ok;
                {error, _} = Err ->
                    Err
            end
    end.

%% The project directory's path below the repository toplevel, as git spells
%% the paths it prints: `<<>>` at the root, else with a trailing `/`.
-ifdef(TEST).
%% Test seam: `repo_prefix/3` as an operation of its own.
-spec repo_prefix(atom(), binary()) -> {ok, binary()} | {error, #beamtalk_error{}}.
repo_prefix(Selector, Dir) ->
    repo_prefix(Selector, Dir, deadline()).
-endif.

-spec repo_prefix(atom(), binary(), integer()) -> {ok, binary()} | {error, #beamtalk_error{}}.
repo_prefix(Selector, Dir, Deadline) ->
    Project = #{dir => Dir, prefix => <<>>, deadline => Deadline},
    case run_git_at(Selector, [<<"rev-parse">>, <<"--show-prefix">>], Project) of
        {ok, Stdout, 0} ->
            {ok, strip_line_end(Stdout)};
        {ok, Stdout, Code} ->
            %% finish/4 already maps "not a git repository" to a structured
            %% file_not_found error; for any other non-zero exit fall through
            %% to a generic error carrying git's own stderr.
            case is_not_a_repo(Stdout) of
                true ->
                    {error, not_a_repo_error(Selector)};
                false ->
                    {error,
                        exit_error(
                            Selector,
                            Code,
                            with_stderr(<<"git rev-parse --show-prefix failed">>, Stdout)
                        )}
            end;
        {error, _} = Err ->
            Err
    end.

%% git ends its output with `\n`, or `\r\n` on some Windows setups.
-spec strip_line_end(binary()) -> binary().
strip_line_end(Bin) ->
    case binary:split(Bin, [<<"\r">>, <<"\n">>]) of
        [Line | _] -> Line
    end.

-ifdef(TEST).
%% Test seam: one git call as an operation of its own (a fresh deadline),
%% failing past `?MAX_OUTPUT_BYTES` of output.
-spec run_git_in(atom(), [binary()], binary()) ->
    {ok, binary(), non_neg_integer()} | {error, #beamtalk_error{}}.
run_git_in(Selector, Args, Dir) ->
    run_git_at(Selector, Args, #{dir => Dir, prefix => <<>>, deadline => deadline()}).
-endif.

%% Run git, keeping at most `max_bytes` of stdout and giving up at `deadline`
%% (monotonic ms). Past `max_bytes` the child is killed and the call answers
%% `{truncated, FirstMaxBytes}`; git is never read to the end (BT-5728).
-spec run_git_in(atom(), [binary()], binary(), limits()) ->
    {ok, binary(), non_neg_integer()} | {truncated, binary()} | {error, #beamtalk_error{}}.
run_git_in(Selector, Args, Dir, #{deadline := Deadline} = Limits) ->
    case Deadline > erlang:monotonic_time(millisecond) of
        true -> spawn_git(Selector, Args, Dir, Limits);
        false -> {error, timeout_error(Selector)}
    end.

-spec git_args([binary()]) -> [binary()].
git_args([Command | _] = Args) when Command =:= <<"commit">>; Command =:= <<"switch">> ->
    [?LITERAL_PATHSPECS | Args];
%% It takes no pathspecs and refuses the option. `./` in front keeps a `:` from having a meaning.
git_args([<<"check-ignore">> | _] = Args) ->
    ?NO_HOOKS ++ Args;
git_args(Args) ->
    [?LITERAL_PATHSPECS | ?NO_HOOKS ++ Args].

-spec spawn_git(atom(), [binary()], binary(), limits()) ->
    {ok, binary(), non_neg_integer()} | {truncated, binary()} | {error, #beamtalk_error{}}.
spawn_git(Selector, Args, Dir, Limits) ->
    ChildId = 0,
    try beamtalk_exec_port:open() of
        Port ->
            try
                beamtalk_exec_port:spawn_child(
                    Port, ChildId, <<"git">>, git_args(Args), #{dir => Dir}
                ),
                collect(Selector, Port, ChildId, Limits)
            after
                try
                    beamtalk_exec_port:close(Port)
                catch
                    _:_ -> ok
                end,
                %% Drain any trailing {Port, _} messages (e.g. the one-shot exec
                %% binary's own {exit_status} delivered after the child's {exit},
                %% or messages from a timed-out child) so they never linger in the
                %% caller's mailbox. Harmless on the short-lived rpc proxy, but
                %% keeps the helper safe to call from a long-lived process too.
                flush_port(Port)
            end
    catch
        error:{exec_not_found, _} ->
            {error,
                beamtalk_error:with_hint(
                    beamtalk_error:new(
                        runtime_error,
                        'Git',
                        Selector,
                        <<"the git subprocess runner is unavailable">>
                    ),
                    <<"the beamtalk-exec helper binary was not found">>
                )};
        Kind:Reason ->
            ?LOG_ERROR("git subprocess failed to start", #{
                selector => Selector,
                error => {Kind, Reason},
                domain => [beamtalk, runtime]
            }),
            {error,
                beamtalk_error:new(
                    runtime_error, 'Git', Selector, <<"failed to start git subprocess">>
                )}
    end.

%% Receive-loop accumulating raw stdout/stderr bytes until the child exits.
%% {exit, ...} is the child's last event: beamtalk-exec sends it once the
%% output pipes close, or once they have been quiet for 2 s if a grandchild
%% holds them (BT-5195), and drops any output after it. The wait ends at the
%% absolute deadline (each packet does not restart it), and stdout is bounded
%% by `max_bytes`: past it the child is killed and its first `max_bytes` are
%% the answer, so a huge output is never buffered (BT-5728).
-spec collect(atom(), port(), non_neg_integer(), limits()) ->
    {ok, binary(), non_neg_integer()} | {truncated, binary()} | {error, #beamtalk_error{}}.
collect(Selector, Port, ChildId, Limits) ->
    Started = erlang:monotonic_time(millisecond),
    collect(Selector, Port, ChildId, Limits#{started => Started}, <<>>, <<>>).

-spec collect(atom(), port(), non_neg_integer(), limits(), binary(), binary()) ->
    {ok, binary(), non_neg_integer()} | {truncated, binary()} | {error, #beamtalk_error{}}.
collect(Selector, Port, ChildId, Limits, Stdout, Stderr) ->
    #{deadline := Deadline, max_bytes := MaxBytes, started := Started} = Limits,
    Remaining = max(0, Deadline - erlang:monotonic_time(millisecond)),
    receive
        {Port, {data, Packet}} ->
            case erlang:binary_to_term(Packet, [safe]) of
                {stdout, ChildId, Data} when byte_size(Stdout) + byte_size(Data) > MaxBytes ->
                    overflow(Selector, Port, ChildId, Limits, Stdout, Data, Stderr);
                {stdout, ChildId, Data} ->
                    collect(
                        Selector, Port, ChildId, Limits, <<Stdout/binary, Data/binary>>, Stderr
                    );
                {stderr, ChildId, Data} ->
                    collect(Selector, Port, ChildId, Limits, Stdout, append_stderr(Stderr, Data));
                {exit, ChildId, Code} when is_integer(Code) ->
                    finish(Selector, Code, Stdout, Stderr);
                {error, ChildId, _Command, Reason} when is_binary(Reason) ->
                    %% The exec port refused a command (e.g. a failed spawn,
                    %% which is followed by `{exit, ChildId, -1}`): keep its
                    %% reason with git's own stderr.
                    collect(
                        Selector,
                        Port,
                        ChildId,
                        Limits,
                        Stdout,
                        append_stderr(Stderr, <<$\n, Reason/binary, $\n>>)
                    );
                _Other ->
                    collect(Selector, Port, ChildId, Limits, Stdout, Stderr)
            end;
        {Port, {exit_status, _N}} ->
            %% The exec binary itself exited before sending an {exit} event.
            {error,
                beamtalk_error:new(
                    runtime_error, 'Git', Selector, <<"git subprocess terminated unexpectedly">>
                )}
    after Remaining ->
        %% BT-5814: how long this git call waited in all, not the time left
        %% at the last receive (each packet starts a new `after`). The
        %% deadline is the operation's, so earlier calls may have used part
        %% of it.
        ?LOG_WARNING("git subprocess timed out", #{
            selector => Selector,
            elapsed_ms => erlang:monotonic_time(millisecond) - Started,
            domain => [beamtalk, runtime]
        }),
        {error, timeout_error(Selector)}
    end.

%% stdout has passed `max_bytes`: keep its first `max_bytes`, then kill git
%% and answer `{truncated, _}`, or drop the rest and wait for git's exit.
-spec overflow(atom(), port(), non_neg_integer(), limits(), binary(), binary(), binary()) ->
    {ok, binary(), non_neg_integer()} | {truncated, binary()} | {error, #beamtalk_error{}}.
overflow(Selector, Port, ChildId, #{max_bytes := MaxBytes} = Limits, Stdout, Data, Stderr) ->
    Room = MaxBytes - byte_size(Stdout),
    Full = <<Stdout/binary, (binary:part(Data, 0, max(0, Room)))/binary>>,
    case maps:get(overflow, Limits, kill) of
        kill ->
            beamtalk_exec_port:kill_child(Port, ChildId),
            {truncated, Full};
        drop ->
            collect(Selector, Port, ChildId, Limits, Full, Stderr)
    end.

%% stderr past `?MAX_STDERR_BYTES` is dropped: git's message is at its start.
-spec append_stderr(binary(), binary()) -> binary().
append_stderr(Stderr, Data) ->
    Room = max(0, ?MAX_STDERR_BYTES - byte_size(Stderr)),
    <<Stderr/binary, (binary:part(Data, 0, min(Room, byte_size(Data))))/binary>>.

-spec timeout_error(atom()) -> #beamtalk_error{}.
timeout_error(Selector) ->
    beamtalk_error:with_message(
        beamtalk_error:new(timeout, 'Git', Selector), <<"git command timed out">>
    ).

%% Non-blockingly drain any remaining messages from this port out of the mailbox.
-spec flush_port(port()) -> ok.
flush_port(Port) ->
    receive
        {Port, _} -> flush_port(Port)
    after 0 ->
        ok
    end.

%% On a clean (zero) exit return stdout. On a non-zero exit, surface stderr in
%% the error so callers can show git's own message (e.g. "not a git repository").
-spec finish(atom(), integer(), binary(), binary()) ->
    {ok, binary(), non_neg_integer()} | {error, #beamtalk_error{}}.
finish(_Selector, 0, Stdout, _Stderr) ->
    {ok, Stdout, 0};
finish(Selector, Code, Stdout, Stderr) ->
    case is_not_a_repo(Stderr) of
        true ->
            {error, not_a_repo_error(Selector)};
        false ->
            %% Return the combined stdout/stderr so the non-zero path still
            %% carries git's own message; callers fold it into the error.
            {ok, with_stderr(Stdout, Stderr), Code}
    end.

%%% ============================================================================
%%% Status parsing (git status --porcelain=v2 -b -z)
%%% ============================================================================

%% Porcelain v2 with `-b` emits header lines (`# branch.oid`, `# branch.head`,
%% `# branch.upstream`, `# branch.ab`) then one entry per changed path. With
%% `-z`, records are NUL-terminated. Ordinary/changed entries (`1`/`2`) carry an
%% `<XY>` two-char status field; untracked (`?`) and ignored (`!`) entries carry
%% only a path.
-spec parse_status(binary()) -> map().
parse_status(Bin) ->
    Records = split_nul(Bin),
    fold_status(Records, #{
        branch => nil,
        upstream => nil,
        ahead => 0,
        behind => 0,
        files => []
    }).

-spec fold_status([binary()], map()) -> map().
fold_status([], Acc) ->
    %% Files were prepended for O(1) accumulation; restore source order.
    Acc#{files => lists:reverse(maps:get(files, Acc))};
fold_status([<<"# branch.head ", Head/binary>> | Rest], Acc) ->
    Branch =
        case Head of
            <<"(detached)">> -> nil;
            _ -> Head
        end,
    fold_status(Rest, Acc#{branch => Branch});
fold_status([<<"# branch.upstream ", Up/binary>> | Rest], Acc) ->
    fold_status(Rest, Acc#{upstream => Up});
fold_status([<<"# branch.ab ", AB/binary>> | Rest], Acc) ->
    {Ahead, Behind} = parse_ahead_behind(AB),
    fold_status(Rest, Acc#{ahead => Ahead, behind => Behind});
fold_status([<<"# ", _/binary>> | Rest], Acc) ->
    %% Other header lines (branch.oid, etc.) — ignored.
    fold_status(Rest, Acc);
fold_status([<<"? ", Path/binary>> | Rest], Acc) ->
    add_file(Rest, Acc, #{path => Path, index => unmodified, worktree => untracked});
fold_status([<<"! ", Path/binary>> | Rest], Acc) ->
    add_file(Rest, Acc, #{path => Path, index => unmodified, worktree => ignored});
fold_status([<<"1 ", Entry/binary>> | Rest], Acc) ->
    %% Ordinary entry: 6 metadata fields precede the path.
    add_ordinary(Rest, Acc, Entry, 6);
fold_status([<<"2 ", Entry/binary>> | Rest], Acc) ->
    %% Rename/copy entry: 7 metadata fields precede the path (the extra field is
    %% the `<X><score>` rename/copy score). Under `-z` the *original* path is
    %% emitted as a separate NUL record (never tab-joined to the new path), which
    %% we skip — the new path stays verbatim, tabs and all.
    Rest1 =
        case Rest of
            [_OrigPath | RestAfterOrig] -> RestAfterOrig;
            [] -> []
        end,
    add_ordinary(Rest1, Acc, Entry, 7);
fold_status([<<"u ", Entry/binary>> | Rest], Acc) ->
    %% Unmerged (merge-conflict) entry. After the `xy` pair, 8 metadata fields
    %% precede the path — "<xy> <sub> <m1> <m2> <m3> <mW> <h1> <h2> <h3> <path>"
    %% (4 modes + 3 hashes + sub). The XY pair carries the conflict columns
    %% (e.g. `UU`), which classify_xy maps to `unmerged`.
    add_ordinary(Rest, Acc, Entry, 8);
fold_status([_Unknown | Rest], Acc) ->
    fold_status(Rest, Acc).

%% Ordinary/changed entry body. For `1`:
%%   "<XY> <sub> <mH> <mI> <mW> <hH> <hI> <path>"          (6 fields before path)
%% For `2` (rename/copy):
%%   "<XY> <sub> <mH> <mI> <mW> <hH> <hI> <Xscore> <path>" (7 fields before path)
%% For `u` (unmerged):
%%   "<xy> <sub> <m1> <m2> <m3> <mW> <h1> <h2> <h3> <path>" (8 fields before path)
%% We only need XY and the path, both space-delimited up to the path. Under `-z`
%% the path is the final field and is taken verbatim (it may contain spaces and
%% tabs), so nothing past `drop_fields` ever splits it.
-spec add_ordinary([binary()], map(), binary(), non_neg_integer()) -> map().
add_ordinary(Rest, Acc, Entry, MetaFields) ->
    case parse_ordinary(Entry, MetaFields) of
        {ok, XY, Path} ->
            {Index, Worktree} = classify_xy(XY),
            add_file(Rest, Acc, #{path => Path, index => Index, worktree => Worktree});
        error ->
            fold_status(Rest, Acc)
    end.

-spec parse_ordinary(binary(), non_neg_integer()) -> {ok, binary(), binary()} | error.
parse_ordinary(Entry, MetaFields) ->
    case binary:split(Entry, <<" ">>) of
        [XY, RestFields] ->
            %% After splitting off XY, drop the remaining metadata fields so only
            %% the path (verbatim — spaces and tabs preserved) is left.
            case drop_fields(RestFields, MetaFields) of
                {ok, Path} -> {ok, XY, Path};
                error -> error
            end;
        _ ->
            error
    end.

%% Drop N leading space-delimited fields, returning the remainder (the path,
%% which may itself contain spaces and is taken verbatim).
-spec drop_fields(binary(), non_neg_integer()) -> {ok, binary()} | error.
drop_fields(Bin, 0) ->
    {ok, Bin};
drop_fields(Bin, N) when N > 0 ->
    case binary:split(Bin, <<" ">>) of
        [_Field, Rest] -> drop_fields(Rest, N - 1);
        _ -> error
    end.

-spec add_file([binary()], map(), map()) -> map().
add_file(Rest, Acc, File) ->
    Files = maps:get(files, Acc),
    fold_status(Rest, Acc#{files => [File | Files]}).

%% "# branch.ab +A -B" → {A, B}.
-spec parse_ahead_behind(binary()) -> {integer(), integer()}.
parse_ahead_behind(AB) ->
    case binary:split(AB, <<" ">>) of
        [<<"+", A/binary>>, <<"-", B/binary>>] ->
            {to_int(A, 0), to_int(B, 0)};
        _ ->
            {0, 0}
    end.

%% Map a porcelain XY status pair to {IndexState, WorktreeState}.
%% X = index/staged column, Y = working-tree column.
-spec classify_xy(binary()) -> {atom(), atom()}.
classify_xy(<<X, Y>>) ->
    {classify_char(X), classify_char(Y)};
classify_xy(_) ->
    {unmodified, unmodified}.

-spec classify_char(char()) -> atom().
classify_char($.) -> unmodified;
classify_char($M) -> modified;
classify_char($A) -> added;
classify_char($D) -> deleted;
classify_char($R) -> renamed;
classify_char($C) -> copied;
classify_char($U) -> unmerged;
classify_char($T) -> type_changed;
classify_char(_) -> unmodified.

%%% ============================================================================
%%% Log parsing (git log --format=%H<FS>%h<FS>%an<FS>%aI<FS>%s<RS>)
%%% ============================================================================

-spec parse_log(binary()) -> [map()].
parse_log(Bin) ->
    Records = binary:split(Bin, <<?RS>>, [global]),
    lists:filtermap(fun parse_log_record/1, Records).

-spec parse_log_record(binary()) -> {true, map()} | false.
parse_log_record(Record) ->
    %% Records are separated by RS; git emits a newline between records too,
    %% so trim leading whitespace before parsing the fields.
    case string:trim(Record, leading) of
        <<>> ->
            false;
        Trimmed ->
            %% Fields: %H, %h, %an, %aI, %s. Subject is last, so rejoin any
            %% trailing fields (a subject containing US) back into the subject.
            case binary:split(Trimmed, <<?FS>>, [global]) of
                [Sha, Short, Author, Ts | SubjectParts] when SubjectParts =/= [] ->
                    {true, #{
                        sha => Sha,
                        short_sha => Short,
                        subject => iolist_to_binary(lists:join(<<?FS>>, SubjectParts)),
                        author => Author,
                        ts => Ts
                    }};
                _ ->
                    false
            end
    end.

%%% ============================================================================
%%% Project directory resolution
%%% ============================================================================

-spec project_dir() -> {ok, binary()} | {error, #beamtalk_error{}}.
project_dir() ->
    case beamtalk_repl_paths:project_root() of
        {ok, Root} ->
            {ok, Root};
        {error, no_project} ->
            {error,
                beamtalk_error:with_hint(
                    beamtalk_error:new(
                        file_not_found, 'Git', git, <<"the workspace has no project path">>
                    ),
                    <<"open a project directory to use the git panel">>
                )};
        {error, not_started} ->
            {error,
                beamtalk_error:new(
                    runtime_error, 'Git', git, <<"the workspace is not running">>
                )}
    end.

%%% ============================================================================
%%% Error/byte helpers
%%% ============================================================================

-spec arg_error(atom(), binary()) -> #beamtalk_error{}.
arg_error(Selector, Hint) ->
    beamtalk_error:with_hint(
        beamtalk_error:new(type_error, 'Git', Selector, <<"invalid git argument">>),
        Hint
    ).

%% Structured error for "the workspace project is not a git repository".
-spec not_a_repo_error(atom()) -> #beamtalk_error{}.
not_a_repo_error(Selector) ->
    beamtalk_error:with_hint(
        beamtalk_error:new(
            file_not_found,
            'Git',
            Selector,
            <<"the workspace project is not a git repository">>
        ),
        <<"run `git init` in the project root to enable the git panel">>
    ).

-spec exit_error(atom(), integer(), binary()) -> #beamtalk_error{}.
exit_error(Selector, Code, Message) ->
    beamtalk_error:with_details(
        %% `new/4`'s fourth argument is a hint; what git said is the message.
        beamtalk_error:with_message(beamtalk_error:new(runtime_error, 'Git', Selector), Message),
        #{exit_code => Code}
    ).

%% True when git's stderr indicates the directory is not a repository. Anchored
%% to git's actual `fatal: not a git repository` message so a path/content that
%% merely mentions the phrase is not misclassified.
-spec is_not_a_repo(binary()) -> boolean().
is_not_a_repo(Stderr) ->
    nomatch =/= binary:match(Stderr, <<"fatal: not a git repository">>).

%% Append trimmed stderr to a base message when present.
-spec with_stderr(binary(), binary()) -> binary().
with_stderr(Base, Extra) ->
    case string:trim(Extra) of
        <<>> -> Base;
        Trimmed -> <<Base/binary, ": ", Trimmed/binary>>
    end.

%% Split NUL-terminated records, dropping empty records.
-spec split_nul(binary()) -> [binary()].
split_nul(Bin) ->
    [R || R <- binary:split(Bin, <<0>>, [global]), R =/= <<>>].

-spec to_int(binary(), integer()) -> integer().
to_int(Bin, Default) ->
    try
        binary_to_integer(Bin)
    catch
        error:badarg -> Default
    end.
