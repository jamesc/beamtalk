%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_staging).

%%% **DDD Context:** Workspace Context

-moduledoc """
In-flight staging files a flush writes (BT-5409, BT-5648).

Flush stages each target as `<file>.bt-staging.<unique>.tmp` and renames it
into place (`beamtalk_workspace_flush`). The rename is atomic, so
the source file is always the old one or the new one. But a workspace stopped
between the staging write and the rename used to leave the staging file in
`src/`, where `git add -A` picks it up, and the hour-old sweep
(`beamtalk_workspace_file:sweep_stale_temps/1`) never runs again for it.

A flush also outlives a client that dies mid-call: the node runs the op to
the end, so an MCP server killed during `flush` hands its caller a cut-off
call while the node is still between the staging write and the rename
(BT-5648). So a target inside the workspace's project is staged in the
project's `_build/flush-staging/`, not next to it: the same filesystem, so the
commit is still one atomic rename, but never in `src/`. The target's own
directory is the fallback: for a target outside the project, a workspace with
no project, a `_build` on another device than the project (checked once, at
start), or a staging directory that cannot be created or written. A commit
that still meets `exdev` stages again next to the target and renames that.
A `beamtalk clean` that deletes `_build` between the staging write and the
rename makes that flush fail with `rename_failed`; its entries stay pending
and the next flush writes them.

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
the flag (or the table gone with the stopped server) and deletes its own file.
A SIGKILL still leaves a file behind. The backstop is the hour-old sweep: of
the target's directory after each commit (`beamtalk_workspace_flush`), and of
the project's staging directory at start and after each commit through it.

With no server running (a unit test calling the flush modules directly),
`stage/2`, `commit/2` and `discard/1` are plain `write_temp`, `rename` and
`delete`.
""".

-behaviour(gen_server).

-include_lib("kernel/include/file.hrl").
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
%% `{?ROOT_KEY, ProjectRoot, StagingDir, MarkerToken}`: where files of the project are
%% staged. Not a 2-tuple, so the `{Tmp, Tag}` scans of recorded files skip it.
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
Write `Data` to a fresh staging file for `Path` and record it: in the
project's staging directory, or next to `Path` (see the moduledoc). Returns
the staging path for `commit/2` or `discard/1`. Refused with
`{error, {write, workspace_stopping}}` once the workspace is stopping.
""".
-spec stage(string(), iodata()) -> {ok, string()} | {error, {write, term()}}.
stage(Path, Data) ->
    case staging_name(Path) of
        Path ->
            stage_as(beamtalk_workspace_file:temp_path(Path), Path, Data);
        Name ->
            %% A staging directory that refuses the write (a `_build` another
            %% user owns, say) must not fail a flush that would work in place.
            case stage_as(beamtalk_workspace_file:temp_path(Name), Path, Data) of
                {error, {write, workspace_stopping}} = Stopping ->
                    Stopping;
                {error, {write, _}} ->
                    stage_as(beamtalk_workspace_file:temp_path(Path), Path, Data);
                Ok ->
                    Ok
            end
    end.

-spec stage_as(string(), string(), iodata()) -> {ok, string()} | {error, {write, term()}}.
stage_as(Tmp, Path, Data) ->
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
    sweep_after(Tmp),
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
    ok = set_staging_root(maps:get(project_path, Config, undefined)),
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
            case in_project(Root, Path) andalso filelib:ensure_path(Dir) =:= ok of
                true -> filename:join(Dir, filename:basename(Path));
                false -> Path
            end;
        none ->
            Path
    end.

%% Is `Path` in the project at `Root`? Lexically (`path_inside/2`), or, when
%% the two are spelled differently for the same directory, by marker: some
%% ancestor of `Path` holds this node's root marker (`marker_file/1`), so it is
%% the project root whatever its spelling. A spelling `path_inside/2` cannot
%% equate (a Windows 8.3 short name such as `RUNNER~1` against the long one)
%% must not send the staging file into `src/`, where a hard kill (Windows
%% `taskkill /F` runs no SIGTERM handler) leaves it behind (BT-5878). A marker,
%% not an inode: OTP reports inode 0 on Windows. The target's directory must be
%% on the project's device (the staging directory was checked against it at start),
%% or the commit could not be one rename.
-spec in_project(string(), string()) -> boolean().
in_project(Root, Path) ->
    beamtalk_workspace_file:path_inside(Root, Path) orelse
        (not lists:member("..", filename:split(Path)) andalso
            same_device(filename:dirname(Path), Root) andalso
            marked_project(Root, filename:dirname(Path))).

%% `has_marker_above/2` after making sure the marker exists. `_build` is not
%% ours to keep: `beamtalk clean` (or anything else) deletes it while the node
%% runs, and with the marker gone every differently spelled path would stage
%% beside its target, in `src/`, for a hard kill to leave behind (BT-6026).
%% `staging_name/1` has just recreated the staging directory, so the marker
%% is written back with the token the node already holds.
-spec marked_project(string(), string()) -> boolean().
marked_project(Root, Dir) ->
    case root_token() of
        undefined ->
            false;
        Token ->
            ensure_marker(Root, Token),
            has_marker_above(Token, Dir)
    end.

-spec ensure_marker(string(), binary()) -> ok.
ensure_marker(Root, Token) ->
    Marker = marker_file(Root),
    case file:read_file(Marker) of
        {ok, Token} ->
            ok;
        _ ->
            %% Stages run in their callers, so another may be reading the marker
            %% now: write a temp file and rename it over, never truncate in place.
            Tmp = Marker ++ "." ++ integer_to_list(erlang:unique_integer([positive])) ++ ".tmp",
            _ = filelib:ensure_path(filename:dirname(Marker)),
            case file:write_file(Tmp, Token) of
                ok ->
                    case file:rename(Tmp, Marker) of
                        ok ->
                            ok;
                        {error, _} ->
                            _ = file:delete(Tmp),
                            ok
                    end;
                {error, _} ->
                    ok
            end
    end.

%% The file in `<root>/_build/` that proves a directory is this workspace's
%% project root: it holds the random token this node wrote at start.
-spec marker_file(string()) -> string().
marker_file(Root) ->
    filename:join([Root, "_build", ".bt-flush-staging-root"]).

-spec has_marker_above(binary(), string()) -> boolean().
has_marker_above(Token, Dir) ->
    case file:read_file(marker_file(Dir)) of
        {ok, Token} ->
            true;
        _ ->
            case filename:dirname(Dir) of
                Dir -> false;
                Parent -> has_marker_above(Token, Parent)
            end
    end.

-spec root_token() -> binary() | undefined.
root_token() ->
    try ets:lookup(?TABLE, ?ROOT_KEY) of
        [{?ROOT_KEY, _Root, _Dir, Token}] -> Token;
        _ -> undefined
    catch
        error:badarg -> undefined
    end.

%% Record the project's staging directory, if it can serve: it exists (or can
%% be made) on the project's own device, so a commit is one rename. Leftovers
%% of a SIGKILLed node are swept now, while no flush can own them.
-spec set_staging_root(binary() | string() | undefined) -> ok.
set_staging_root(Root) when is_binary(Root), Root =/= <<>>; is_list(Root), Root =/= [] ->
    RootStr = unicode:characters_to_list(Root),
    Dir = staging_dir(RootStr),
    case filelib:ensure_path(Dir) =:= ok andalso same_device(RootStr, Dir) of
        true ->
            _ = beamtalk_workspace_file:sweep_stale_temps_in(Dir),
            Token = binary:encode_hex(crypto:strong_rand_bytes(16), lowercase),
            %% Best effort: without the marker only the lexical check applies.
            _ = file:write_file(marker_file(RootStr), Token),
            true = ets:insert(?TABLE, {?ROOT_KEY, RootStr, Dir, Token}),
            ok;
        false ->
            ?LOG_INFO("Flush staging falls back to each file's own directory", #{
                staging_dir => Dir
            }),
            ok
    end;
set_staging_root(_None) ->
    ok.

-spec same_device(string(), string()) -> boolean().
same_device(A, B) ->
    case {file:read_file_info(A), file:read_file_info(B)} of
        {{ok, InfoA}, {ok, InfoB}} ->
            InfoA#file_info.major_device =:= InfoB#file_info.major_device;
        _ ->
            false
    end.

%% After a commit through the project's staging directory, sweep it of
%% leftovers old enough that no live flush can own them.
-spec sweep_after(string()) -> ok.
sweep_after(Tmp) ->
    case staging_root() of
        {ok, _Root, Dir} ->
            case filename:dirname(Tmp) =:= Dir of
                true ->
                    _ = beamtalk_workspace_file:sweep_stale_temps_in(Dir),
                    ok;
                false ->
                    ok
            end;
        none ->
            ok
    end.

-spec staging_root() -> {ok, string(), string()} | none.
staging_root() ->
    try ets:lookup(?TABLE, ?ROOT_KEY) of
        [{?ROOT_KEY, Root, Dir, _Token}] -> {ok, Root, Dir};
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
