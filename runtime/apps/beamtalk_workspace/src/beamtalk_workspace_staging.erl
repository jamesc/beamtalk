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
project's `_build/flush-staging/`, not next to it: normally the same
filesystem, so the commit is one atomic rename, and never in `src/`.

**No fallback into the source tree (BT-6282).** A hard kill (Windows has no
SIGTERM: the harness's kill is `TerminateProcess`) runs no cleanup, so the
only way no temporary file is left in `src/` is that none is ever put there.
Every target of a workspace with a project is therefore staged under `_build/`
or the flush fails (`{error, {write, _}}`, its entries stay pending and the next
flush writes them); it is never staged beside the target because the staging
directory could not be created or written, because a device check said `_build`
is elsewhere, or because a test said the target is not inside the project.
That last test (BT-6348) is gone: four fixes (BT-5409, BT-5878, BT-6026,
BT-6282) made it recognise more spellings of one directory (Windows 8.3 names,
a marker file), and each remaining spelling it missed put a file in `src/`.
Only a workspace with no project stages beside the target. A commit that meets
`exdev` (a `_build` that really is on another volume, or a target outside the
project on another one) stages again next to the target and renames that at
once; that is the one window where a file is in the target's directory, and it
is as long as one `write` and one `rename`.
A file a killed writer still left in `src/` or `test/` (that `exdev` window, or
a build from before BT-6348) is reclaimed at the next start (BT-6379,
`reclaim_source_trees/1`). That is a backstop only: it cannot make a check right
after a kill true, which is why the staging directory is never `src/`.
An `erl-<hex>-<hex>.tmp` that may hold the only copy of a source text is kept.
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

-include_lib("kernel/include/logger.hrl").

-export([
    start_link/0, start_link/1,
    stage/2,
    begin_commit/1,
    commit/2, commit/3,
    discard/1,
    abort_all/0,
    staged/0,
    kept_warnings/0
]).
-export([init/1, handle_call/3, handle_cast/2, terminate/2]).

-ifdef(TEST).
-export([commit_via_sibling/2]).
-endif.

-define(TABLE, beamtalk_workspace_staging).
-define(CLOSED_KEY, '$closed').
%% `{?ROOT_KEY, StagingDir, root}`: where files of the project are staged. Not a
%% 2-tuple, so the `{Tmp, Tag}` scans of recorded files skip it.
-define(ROOT_KEY, '$staging_root').
%% `{?KEPT_KEY, Files, kept}`: what `kept_warnings/0` tells of.
-define(KEPT_KEY, '$kept').
%% A file in `src/` must be this old at start to be reclaimed: a live writer of
%% another process, or one that outlives a restart of this server, renames its
%% file within moments (BT-6379).
-define(RECLAIM_MIN_AGE_SECONDS, 120).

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
        beside ->
            stage_as(beamtalk_workspace_file:temp_path(Path), Path, Data);
        {ok, Name} ->
            %% No retry beside the target when this write fails (BT-6282): a
            %% file in `src/` is exactly what a hard kill leaves behind.
            stage_as(beamtalk_workspace_file:temp_path(Name), Path, Data);
        {error, Reason} ->
            {error, {write, Reason}}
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
    commit(own, Tmp, Path).

-doc "`commit/2` with the helper of `beamtalk_file_replace:with_replacer/1`.".
-spec commit(beamtalk_file_replace:replacer(), string(), string()) -> ok | {error, term()}.
commit(Replacer, Tmp, Path) ->
    Result =
        case beamtalk_file_replace:rename(Replacer, Tmp, Path) of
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

%% Where `temp_path/1` builds the staging name: `{ok, <staging dir>/<basename>}`
%% for every target of a workspace that has a project, `beside` only when the
%% workspace has no project, `{error, _}` when the staging directory cannot be
%% created.
%%
%% There is deliberately NO "is this target inside the project?" test (BT-6348).
%% It was asked four times (BT-5409, BT-5878, BT-6026, BT-6282), each time with a
%% better way to compare two spellings of one directory (lexical, device+inode,
%% a marker file), and each time "no" meant `beside`: a file in `src/` that a
%% hard kill (Windows `taskkill /F`/`TerminateProcess` runs no handler) leaves
%% behind. A predicate whose wrong answer puts a file in `src/` is only as good
%% as the worst path spelling the platform produces. Staging under `_build/`
%% needs no answer to it: a target on another filesystem than `_build` (inside
%% the project or not) is handled at commit by the `exdev` path, whose window is
%% one `write` and one `rename`. A file in `src/` now needs a workspace with no
%% project, or that `exdev` window.
-spec staging_name(string()) -> {ok, string()} | beside | {error, term()}.
staging_name(Path) ->
    case staging_root() of
        {ok, Dir} ->
            case filelib:ensure_path(Dir) of
                ok -> {ok, filename:join(Dir, filename:basename(Path))};
                {error, Reason} -> {error, {staging_dir, Reason}}
            end;
        none ->
            beside
    end.

%% Record the project's staging directory. It is recorded even when it cannot
%% be created now: `stage/2` then fails the flush rather than staging in
%% `src/` (BT-6282), and it is made again at each stage (`beamtalk clean` may
%% delete `_build`). Leftovers of a SIGKILLed node are swept now, while no
%% flush can own them.
-spec set_staging_root(binary() | string() | undefined) -> ok.
set_staging_root(Root) when is_binary(Root), Root =/= <<>>; is_list(Root), Root =/= [] ->
    Dir = staging_dir(beamtalk_native_text:to_native(Root)),
    case filelib:ensure_path(Dir) of
        ok ->
            _ = beamtalk_workspace_file:sweep_stale_temps_in(Dir),
            _ = reclaim_source_trees(beamtalk_native_text:to_native(Root));
        {error, Reason} ->
            ?LOG_WARNING("Flush staging directory cannot be created; flushes will fail", #{
                staging_dir => Dir, reason => Reason
            })
    end,
    true = ets:insert(?TABLE, {?ROOT_KEY, Dir, root}),
    ok;
set_staging_root(_None) ->
    ok.

%% A killed writer can leave a staging file in the project's source trees: the
%% `exdev` window of `commit_via_sibling/2`, or a build that predates BT-6348
%% (BT-6379), or OTP's own `erl-<hex>-<hex>.tmp` rename scratch file (see
%% `beamtalk_file_replace`). A hard kill runs no cleanup, so the
%% next start reclaims it once it is `?RECLAIM_MIN_AGE_SECONDS` old, which keeps
%% a live writer's file safe. This cannot satisfy a check made right after the kill; that
%% holds only because nothing is staged in `src/` (see `staging_name/1`).
%% A scratch file of OTP that may be the only copy of the user's text is never
%% deleted: the user is told of it at each start.
-spec reclaim_source_trees(string()) -> [string()].
reclaim_source_trees(Root) ->
    {Deleted0, Kept0} = lists:unzip([
        beamtalk_workspace_file:sweep_stale_temps_tree(
            filename:join(Root, Sub), ?RECLAIM_MIN_AGE_SECONDS
        )
     || Sub <- ["src", "test"]
    ]),
    Deleted = lists:append(Deleted0),
    Kept = lists:append(Kept0),
    Deleted =/= [] andalso
        ?LOG_INFO("Removed flush staging files a killed writer left in the source tree", #{
            files => Deleted
        }),
    true = ets:insert(?TABLE, {?KEPT_KEY, Kept, kept}),
    Kept =/= [] andalso ?LOG_WARNING("~ts", [kept_text(Kept)]),
    Deleted.

-doc """
What to tell the user of the files that the start kept in the project's source
trees and that are still there: no text or one.
""".
-spec kept_warnings() -> [binary()].
kept_warnings() ->
    try ets:lookup(?TABLE, ?KEPT_KEY) of
        [{?KEPT_KEY, Kept, kept}] ->
            case lists:filter(fun filelib:is_regular/1, Kept) of
                [] -> [];
                Left -> [kept_text(Left)]
            end;
        [] ->
            []
    catch
        error:badarg -> []
    end.

-spec kept_text([string(), ...]) -> binary().
kept_text(Files) ->
    beamtalk_error:format_text(
        "~ts: may be the previous text of a file whose save was interrupted; "
        "compare it, then rename or delete it",
        [lists:join(", ", [beamtalk_native_text:shown_path(File) || File <- Files])]
    ).

%% After a commit through the project's staging directory, sweep it of
%% leftovers old enough that no live flush can own them.
-spec sweep_after(string()) -> ok.
sweep_after(Tmp) ->
    case staging_root() of
        {ok, Dir} ->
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

-spec staging_root() -> {ok, string()} | none.
staging_root() ->
    try ets:lookup(?TABLE, ?ROOT_KEY) of
        [{?ROOT_KEY, Dir, root}] -> {ok, Dir};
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
                        case beamtalk_file_replace:rename(Sibling, Path) of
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
