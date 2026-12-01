%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_staging).

%%% **DDD Context:** Workspace Context

-moduledoc """
In-flight staging files a flush writes into the user's source tree (BT-5409).

Flush stages each target as `<file>.bt-staging.<unique>.tmp` next to it and
renames it into place (`beamtalk_workspace_flush`). The rename is atomic, so
the source file is always the old one or the new one. But a workspace stopped
between the staging write and the rename used to leave the staging file in
`src/`, where `git add -A` picks it up, and the hour-old sweep
(`beamtalk_workspace_file:sweep_stale_temps/1`) never runs again for it.

A flush also outlives a client that dies mid-call: the node runs the op to
the end, so an MCP server killed during `flush` hands its caller a cut-off
call while the node is still between the staging write and the rename
(BT-5648). So a target inside the workspace's project is staged in the
project's `_build/flush-staging/`, not next to it: same filesystem, so the
commit is still one atomic rename, but never in `src/`. A target outside the
project, or a workspace with no project, stages next to the target as before;
a commit that meets `exdev` stages again next to the target and renames that.

This server records every staging file from the moment it is named until it
is renamed into place or deleted, and deletes whatever is still recorded when
the workspace stops:

  - **SIGTERM.** `init/1` adds `beamtalk_workspace_sigterm` to OTP's
    `erl_signal_server`. Its handler runs `abort_all/0` before OTP's own
    handler calls `init:stop/0`, so the files are gone before any client
    connection closes.
  - **Orderly stop** (`init:stop/0`, a supervisor shutdown). `terminate/2`
    deletes every recorded file. The server starts early in
    `beamtalk_workspace_sup`, so it stops after the sessions that run
    flushes.

A flush's commit pass claims its files first (`begin_commit/1`), and the
SIGTERM handler leaves claimed files alone, so a multi-file flush that has
started renaming finishes instead of being torn. A flush still in its
staging phase is refused from then on and leaves the tree as it was.

`abort_all/0` first closes staging (`stage/2` refuses from then on), then
deletes the recorded files. `stage/2` records the name before it creates the
file and checks the closed flag after writing it, so a file is never missed:
either `abort_all/0` sees the record after the file exists, or `stage/2` sees
the flag (or the table gone with the stopped server) and deletes its own file. A SIGKILL still leaves a file behind; the
hour-old sweep is the backstop for that.

With no server running (a unit test calling the flush modules directly),
`stage/2`, `commit/2` and `discard/1` are plain `write_temp`, `rename` and
`delete`.
""".

-behaviour(gen_server).

-include_lib("kernel/include/logger.hrl").

-export([
    start_link/0, start_link/1, stage/2, begin_commit/1, commit/2, discard/1, abort_all/0, staged/0
]).
-export([init/1, handle_call/3, handle_cast/2, terminate/2]).

-ifdef(TEST).
-export([commit_via_sibling/2]).
-endif.

-define(TABLE, beamtalk_workspace_staging).
-define(CLOSED_KEY, '$closed').
%% `{?ROOT_KEY, ProjectRoot, StagingDir}`: where files of the project are
%% staged. A 3-tuple, so the `{Tmp, Tag}` scans of recorded files skip it.
-define(ROOT_KEY, '$staging_root').

%%% Public API

-doc "Start with no project: every file is staged next to its target.".
-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() ->
    start_link(#{}).

-doc """
Start for the workspace's project. With a `project_path`, a target inside the
project is staged in `staging_dir/1` of it, outside the source tree (BT-5648).
""".
-spec start_link(#{project_path => binary() | string() | undefined}) ->
    {ok, pid()} | {error, term()}.
start_link(Config) ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, Config, []).

-doc """
Where files of the project at `ProjectRoot` are staged: `_build/flush-staging`.
It sits beside `src/` on the same filesystem, so the commit is still one
`rename/2`, and outside every directory the build or the user's `git add -A`
reads sources from.
""".
-spec staging_dir(string()) -> string().
staging_dir(ProjectRoot) ->
    filename:join([ProjectRoot, "_build", "flush-staging"]).

-doc """
Write `Data` to a fresh staging file next to `Path` and record it. Returns the
staging path for `commit/2` or `discard/1`. Refused with
`{error, {write, workspace_stopping}}` once the workspace is stopping.
""".
-spec stage(string(), iodata()) -> {ok, string()} | {error, {write, term()}}.
stage(Path, Data) ->
    Tmp = beamtalk_workspace_file:temp_path(staging_name(Path)),
    case record(Tmp) of
        closed ->
            {error, {write, workspace_stopping}};
        Recorded ->
            case beamtalk_workspace_file:write_temp_to(Tmp, Path, Data, #{}) of
                {ok, Tmp} ->
                    case is_closed(Recorded) of
                        true ->
                            discard(Tmp),
                            {error, {write, workspace_stopping}};
                        false ->
                            {ok, Tmp}
                    end;
                {error, _} = Err ->
                    forget(Recorded, Tmp),
                    Err
            end
    end.

-doc """
Claim `Tmps` for a commit pass that is about to rename them into place. From
then on the SIGTERM handler leaves them alone, so the pass finishes as one
(`terminate/2` still deletes whatever a dead pass left). Refused with
`{error, workspace_stopping}` once the workspace is stopping; the caller then
commits nothing and discards its files.
""".
-spec begin_commit([string()]) -> ok | {error, workspace_stopping}.
begin_commit(Tmps) ->
    try
        %% Mark first, then check: `abort_all/0` closes before it reads, so
        %% either it sees these marks or this sees it closed.
        true = ets:insert(?TABLE, [{Tmp, committing} || Tmp <- Tmps]),
        case ets:member(?TABLE, ?CLOSED_KEY) of
            true -> {error, workspace_stopping};
            false -> ok
        end
    catch
        error:badarg -> ok
    end.

-doc """
Rename a `stage/2` file into place and stop tracking it. When the staging
directory turns out to be on another filesystem than `Path` (`_build` a
symlink to another volume, say), the body is staged again next to `Path` and
renamed from there, so the commit is still atomic.
""".
-spec commit(string(), string()) -> ok | {error, term()}.
commit(Tmp, Path) ->
    Result =
        case file:rename(Tmp, Path) of
            {error, exdev} -> commit_via_sibling(Tmp, Path);
            Other -> Other
        end,
    _ = file:delete(Tmp),
    forget(recorded, Tmp),
    Result.

-doc "Delete a `stage/2` file and stop tracking it.".
-spec discard(string()) -> ok.
discard(Tmp) ->
    _ = file:delete(Tmp),
    forget(recorded, Tmp),
    ok.

-doc """
Close staging and delete every recorded staging file that no commit pass has
claimed (`begin_commit/1`). Idempotent. Called by the SIGTERM handler, while
flushes may still be running; returns the paths it deleted.
""".
-spec abort_all() -> [string()].
abort_all() ->
    abort(fun(Tag) -> Tag =:= staged end).

-doc """
`abort_all/0` that also deletes files a commit pass claimed: for
`terminate/2`, when every flushing process has already stopped.
""".
-spec abort_everything() -> [string()].
abort_everything() ->
    abort(fun(_Tag) -> true end).

-spec abort(fun((staged | committing) -> boolean())) -> [string()].
abort(Selects) ->
    try
        %% Close before reading: see `stage/2` and `begin_commit/1`.
        true = ets:insert(?TABLE, {?CLOSED_KEY, closed}),
        Tmps = [
            Tmp
         || {Tmp, Tag} <- ets:tab2list(?TABLE), Tmp =/= ?CLOSED_KEY, Selects(Tag)
        ],
        Deleted = [Tmp || Tmp <- Tmps, file:delete(Tmp) =:= ok],
        lists:foreach(fun(Tmp) -> ets:delete(?TABLE, Tmp) end, Tmps),
        Deleted
    catch
        error:badarg -> []
    end.

-doc "The staging files currently recorded (for tests).".
-spec staged() -> [string()].
staged() ->
    try
        [Tmp || {Tmp, _Tag} <- ets:tab2list(?TABLE), Tmp =/= ?CLOSED_KEY]
    catch
        error:badarg -> []
    end.

%%% gen_server callbacks

-spec init(map()) -> {ok, #{}}.
init(Config) ->
    process_flag(trap_exit, true),
    logger:set_process_metadata(#{domain => [beamtalk, runtime]}),
    _ = ets:new(?TABLE, [named_table, public, set, {write_concurrency, true}]),
    case maps:get(project_path, Config, undefined) of
        Root when is_binary(Root), Root =/= <<>>; is_list(Root), Root =/= [] ->
            RootStr = unicode:characters_to_list(Root),
            true = ets:insert(?TABLE, {?ROOT_KEY, RootStr, staging_dir(RootStr)});
        _ ->
            ok
    end,
    ok = beamtalk_workspace_sigterm:install(),
    {ok, #{}}.

-spec handle_call(term(), gen_server:from(), map()) -> {reply, term(), map()}.
handle_call(_Request, _From, State) ->
    {reply, {error, unknown_request}, State}.

-spec handle_cast(term(), map()) -> {noreply, map()}.
handle_cast(_Msg, State) ->
    {noreply, State}.

-spec terminate(term(), map()) -> ok.
terminate(_Reason, _State) ->
    ok = beamtalk_workspace_sigterm:uninstall(),
    case abort_everything() of
        [] ->
            ok;
        Deleted ->
            ?LOG_INFO("Removed in-flight flush staging files on stop", #{files => Deleted})
    end,
    ok.

%%% Internal

%% The name `temp_path/1` is built from: `<staging dir>/<basename>` for a
%% target inside the project, so the staging file is never in the source tree
%% (BT-5648: a flush outlives a client that dies mid-call, and that client, or
%% a `git add -A`, must not find `src/<file>.bt-staging.*.tmp`); else `Path`
%% itself, staging next to the target as before. The directory is created
%% here; if it cannot be, the file is staged next to the target.
-spec staging_name(string()) -> string().
staging_name(Path) ->
    case staging_root() of
        {ok, Root, Dir} ->
            case
                beamtalk_workspace_file:path_inside(Root, Path) andalso
                    filelib:ensure_path(Dir) =:= ok
            of
                true -> filename:join(Dir, filename:basename(Path));
                false -> Path
            end;
        none ->
            Path
    end.

-spec staging_root() -> {ok, string(), string()} | none.
staging_root() ->
    try ets:lookup(?TABLE, ?ROOT_KEY) of
        [{?ROOT_KEY, Root, Dir}] -> {ok, Root, Dir};
        [] -> none
    catch
        error:badarg -> none
    end.

%% `commit/2` across filesystems: stage the body again next to `Path` (claimed
%% for the commit pass, like the file it replaces) and rename that.
-spec commit_via_sibling(string(), string()) -> ok | {error, term()}.
commit_via_sibling(Tmp, Path) ->
    case file:read_file(Tmp) of
        {ok, Data} ->
            Sibling = beamtalk_workspace_file:temp_path(Path),
            Recorded = record_as(Sibling, committing),
            Result =
                case beamtalk_workspace_file:write_temp_to(Sibling, Path, Data, #{}) of
                    {ok, Sibling} ->
                        case file:rename(Sibling, Path) of
                            ok ->
                                ok;
                            {error, _} = RenameErr ->
                                _ = file:delete(Sibling),
                                RenameErr
                        end;
                    {error, {write, Reason}} ->
                        {error, Reason}
                end,
            forget(Recorded, Sibling),
            Result;
        {error, _} = ReadErr ->
            ReadErr
    end.

%% Record `Tmp` before it exists. `closed` once the workspace is stopping,
%% `untracked` when no server runs (nothing to record into).
-spec record(string()) -> recorded | untracked | closed.
record(Tmp) ->
    try
        case ets:member(?TABLE, ?CLOSED_KEY) of
            true ->
                closed;
            false ->
                true = ets:insert(?TABLE, {Tmp, staged}),
                recorded
        end
    catch
        error:badarg -> untracked
    end.

%% Record a file a commit pass creates itself: claimed from the start, and
%% recorded even once the workspace is stopping, since the pass finishes.
-spec record_as(string(), committing) -> recorded | untracked.
record_as(Tmp, Tag) ->
    try
        true = ets:insert(?TABLE, {Tmp, Tag}),
        recorded
    catch
        error:badarg -> untracked
    end.

%% A file recorded in a table that has since gone was recorded by a server
%% that stopped meanwhile (its `terminate/2` may have run before the file
%% existed): that is closed too.
-spec is_closed(recorded | untracked) -> boolean().
is_closed(Recorded) ->
    try
        ets:member(?TABLE, ?CLOSED_KEY)
    catch
        error:badarg -> Recorded =:= recorded
    end.

-spec forget(recorded | untracked, string()) -> ok.
forget(untracked, _Tmp) ->
    ok;
forget(recorded, Tmp) ->
    try
        true = ets:delete(?TABLE, Tmp),
        ok
    catch
        error:badarg -> ok
    end.
