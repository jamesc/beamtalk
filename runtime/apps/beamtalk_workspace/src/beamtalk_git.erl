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
honour the user's hooks, GPG signing, credential helpers and `git config` for
free.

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
* `git_diff/1` (Path) → `#{worktree, staged}` unified-diff binaries (verbatim).
* `git_log/1` (Count) → `[#{sha, short_sha, subject, author, ts}]`
  (parsed from `git log -n <count> --format=...`).

Mutating ops invoke system `git` so hooks/signing/credentials/config apply:

* `git_stage/1` (Path), `git_unstage/1` (Path), `git_commit/1` (Message),
  `git_revert_file/1` (Path) — the human counterpart to the agent ChangeLog
  `revert:`.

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
-export([git_status/0, git_diff/1, git_log/1]).
%% Mutating ops (Owner-gated)
-export([git_stage/1, git_unstage/1, git_commit/1, git_revert_file/1]).

-ifdef(TEST).
-export([
    parse_status/1,
    parse_log/1,
    classify_xy/1,
    %% Subprocess seams exposed for the subdirectory-project regression tests:
    %% they drive a real git repo without the workspace_meta
    %% gen_server, exercising cwd/pathspec consistency end to end.
    run_git_in/3,
    repo_prefix/2,
    project_relative/2
]).
-endif.

%% Field separator (US) and record separator (RS) used in the log format.
-define(FS, 16#1f).
-define(RS, 16#1e).

%% Every pathspec is a literal path: a name that looks like `:(top)` magic or a
%% glob is a file name, so a path the op layer vetted cannot name anything else
%% (BT-5205).
-define(LITERAL_PATHSPECS, <<"--literal-pathspecs">>).

%% Upper bound on how long a single git invocation may run before we give up
%% and return a structured timeout error rather than blocking the caller.
-define(GIT_TIMEOUT_MS, 30000).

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
project_status(Selector, #{prefix := Prefix} = Project) ->
    case status_in(Selector, Project, []) of
        {ok, #{files := Files} = Status} when Prefix =/= <<>> ->
            case lists:any(fun(#{path := P}) -> P =:= Prefix end, Files) of
                true ->
                    strip_status(
                        status_in(Selector, Project, [<<"--untracked-files=all">>]), Prefix
                    );
                false ->
                    {ok, strip_status(Status, Prefix)}
            end;
        Other ->
            Other
    end.

-spec status_in(atom(), project(), [binary()]) -> {ok, map()} | {error, #beamtalk_error{}}.
status_in(Selector, #{prefix := Prefix} = Project, Extra) ->
    Args =
        [<<"status">>, <<"--porcelain=v2">>, <<"-b">>, <<"-z">>] ++ Extra ++
            project_pathspec(Prefix),
    case run_git_at(Selector, Args, Project) of
        {ok, Stdout, 0} ->
            {ok, parse_status(Stdout)};
        {ok, Stdout, Code} ->
            {error, exit_error(Selector, Code, with_stderr(<<"git status failed">>, Stdout))};
        {error, _} = Err ->
            Err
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
Unified diff for a single path: working-tree-vs-HEAD and staged-vs-HEAD.

Returns `{ok, #{worktree => Binary, staged => Binary}}`, the diff text passed
through verbatim. An empty binary means no change on that side.
""".
-spec git_diff(binary()) -> {ok, map()} | {error, #beamtalk_error{}}.
git_diff(Path) when is_binary(Path) ->
    with_reported_path(git_diff, Path, fun(Project) -> diff(Project, Path) end);
git_diff(_Path) ->
    {error, arg_error(git_diff, <<"path must be a String">>)}.

-spec diff(project(), binary()) -> {ok, map()} | {error, #beamtalk_error{}}.
diff(Project, Path) ->
    case run_git_at(git_diff, [<<"diff">>, <<"--">>, Path], Project) of
        {ok, WorktreeDiff, 0} ->
            case run_git_at(git_diff, [<<"diff">>, <<"--staged">>, <<"--">>, Path], Project) of
                {ok, StagedDiff, 0} ->
                    {ok, #{worktree => WorktreeDiff, staged => StagedDiff}};
                {ok, StagedOut, Code} ->
                    {error,
                        exit_error(
                            git_diff, Code, with_stderr(<<"git diff --staged failed">>, StagedOut)
                        )};
                {error, _} = Err ->
                    Err
            end;
        {ok, WorktreeOut, Code} ->
            {error, exit_error(git_diff, Code, with_stderr(<<"git diff failed">>, WorktreeOut))};
        {error, _} = Err ->
            Err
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
git_commit(Message) when is_binary(Message) ->
    %% Reject a blank subject (empty or whitespace-only). The LiveView handler
    %% already trims, but this guards direct callers (REPL/MCP, future surfaces).
    case string:trim(Message) of
        <<>> ->
            {error, arg_error(git_commit, <<"commit message must not be empty">>)};
        _ ->
            with_project(git_commit, fun(Project) ->
                case staged_outside(Project) of
                    {ok, []} ->
                        mutate(
                            git_commit,
                            [<<"commit">>, <<"-m">>, Message],
                            <<"git commit failed">>,
                            Project
                        );
                    {ok, Outside} ->
                        {error, outside_staged_error(Outside)};
                    {error, _} = Err ->
                        Err
                end
            end)
    end;
git_commit(_Message) ->
    {error, arg_error(git_commit, <<"commit message must be a String">>)}.

-doc """
Discard a working-tree change for a single path (`git restore -- <path>`).
Anything but one tracked file is refused (a directory, an untracked path): one
call must not discard every change under a directory. The check and the
restore are two git invocations, so a change to the index in between is not
seen (best-effort).

The human counterpart to the agent ChangeLog `revert:`. Returns `{ok, nil}`.
""".
-spec git_revert_file(binary()) -> {ok, nil} | {error, #beamtalk_error{}}.
git_revert_file(Path) when is_binary(Path) ->
    %% `git restore -- <dir>` discards every change under the directory; this op
    %% reverts one file (BT-5205).
    with_reported_path(git_revert_file, Path, fun(Project) ->
        case is_one_tracked_file(git_revert_file, Path, Project) of
            {ok, true} ->
                mutate(
                    git_revert_file,
                    [<<"restore">>, <<"--">>, Path],
                    <<"git restore failed">>,
                    Project
                );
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
git_revert_file(_Path) ->
    {error, arg_error(git_revert_file, <<"path must be a String">>)}.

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

-spec mutate(atom(), [binary()], binary(), project()) -> {ok, nil} | {error, #beamtalk_error{}}.
mutate(Selector, Args, FailMsg, Project) ->
    case run_git_at(Selector, Args, Project) of
        {ok, _Stdout, 0} ->
            {ok, nil};
        {ok, Stdout, Code} ->
            {error, exit_error(Selector, Code, with_stderr(FailMsg, Stdout))};
        {error, _} = Err ->
            Err
    end.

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
-type project() :: #{dir := binary(), prefix := binary()}.

-spec with_project(atom(), fun((project()) -> {ok, T} | {error, #beamtalk_error{}})) ->
    {ok, T} | {error, #beamtalk_error{}}.
with_project(Selector, Fun) ->
    case project_dir() of
        {ok, Dir} ->
            case cached_repo_prefix(Selector, Dir) of
                {ok, Prefix} -> Fun(#{dir => Dir, prefix => Prefix});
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
        case project_status(Selector, Project) of
            {ok, #{files := Files}} ->
                case lists:any(fun(#{path := P}) -> P =:= Path end, Files) of
                    true -> Fun(Project);
                    false -> {error, path_error(Selector, not_reported)}
                end;
            {error, _} = Err ->
                Err
        end
    end).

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

-spec run_git_at(atom(), [binary()], project()) ->
    {ok, binary(), non_neg_integer()} | {error, #beamtalk_error{}}.
run_git_at(Selector, Args, #{dir := Dir}) ->
    run_git_in(Selector, Args, Dir).

%% The prefix is static for a given project path, so it is resolved once and
%% cached in beamtalk_workspace_meta (keyed by project path). Error results
%% (not a git repository, git absent) are left uncached so a later `git init`
%% is picked up.
-spec cached_repo_prefix(atom(), binary()) -> {ok, binary()} | {error, #beamtalk_error{}}.
cached_repo_prefix(Selector, Dir) ->
    case beamtalk_workspace_meta:get_git_prefix(Dir) of
        {ok, Prefix} ->
            {ok, Prefix};
        miss ->
            case repo_prefix(Selector, Dir) of
                {ok, Prefix} = Ok ->
                    beamtalk_workspace_meta:set_git_prefix(Dir, Prefix),
                    Ok;
                {error, _} = Err ->
                    Err
            end
    end.

%% The project directory's path below the repository toplevel, as git spells
%% the paths it prints: `<<>>` at the root, else with a trailing `/`.
-spec repo_prefix(atom(), binary()) -> {ok, binary()} | {error, #beamtalk_error{}}.
repo_prefix(Selector, Dir) ->
    case run_git_in(Selector, [<<"rev-parse">>, <<"--show-prefix">>], Dir) of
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

-spec run_git_in(atom(), [binary()], binary()) ->
    {ok, binary(), non_neg_integer()} | {error, #beamtalk_error{}}.
run_git_in(Selector, Args, Dir) ->
    ChildId = 0,
    try beamtalk_exec_port:open() of
        Port ->
            try
                beamtalk_exec_port:spawn_child(
                    Port, ChildId, <<"git">>, [?LITERAL_PATHSPECS | Args], #{dir => Dir}
                ),
                collect(Selector, Port, ChildId)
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
%% holds them (BT-5195), and drops any output after it.
-spec collect(atom(), port(), non_neg_integer()) ->
    {ok, binary(), non_neg_integer()} | {error, #beamtalk_error{}}.
collect(Selector, Port, ChildId) ->
    collect(Selector, Port, ChildId, <<>>, <<>>).

-spec collect(atom(), port(), non_neg_integer(), binary(), binary()) ->
    {ok, binary(), non_neg_integer()} | {error, #beamtalk_error{}}.
collect(Selector, Port, ChildId, Stdout, Stderr) ->
    receive
        {Port, {data, Packet}} ->
            case erlang:binary_to_term(Packet, [safe]) of
                {stdout, ChildId, Data} ->
                    collect(Selector, Port, ChildId, <<Stdout/binary, Data/binary>>, Stderr);
                {stderr, ChildId, Data} ->
                    collect(Selector, Port, ChildId, Stdout, <<Stderr/binary, Data/binary>>);
                {exit, ChildId, Code} when is_integer(Code) ->
                    finish(Selector, Code, Stdout, Stderr);
                {error, ChildId, _Command, Reason} when is_binary(Reason) ->
                    %% The exec port refused a command (e.g. a failed spawn,
                    %% which is followed by `{exit, ChildId, -1}`): keep its
                    %% reason with git's own stderr.
                    collect(
                        Selector, Port, ChildId, Stdout, <<Stderr/binary, $\n, Reason/binary, $\n>>
                    );
                _Other ->
                    collect(Selector, Port, ChildId, Stdout, Stderr)
            end;
        {Port, {exit_status, _N}} ->
            %% The exec binary itself exited before sending an {exit} event.
            {error,
                beamtalk_error:new(
                    runtime_error, 'Git', Selector, <<"git subprocess terminated unexpectedly">>
                )}
    after ?GIT_TIMEOUT_MS ->
        ?LOG_WARNING("git subprocess timed out", #{
            selector => Selector, timeout_ms => ?GIT_TIMEOUT_MS, domain => [beamtalk, runtime]
        }),
        {error, beamtalk_error:new(timeout, 'Git', Selector, <<"git command timed out">>)}
    end.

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
        beamtalk_error:new(runtime_error, 'Git', Selector, Message),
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
