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

-export([start_link/0, stage/2, begin_commit/1, commit/2, discard/1, abort_all/0, staged/0]).
-export([init/1, handle_call/3, handle_cast/2, terminate/2]).

-define(TABLE, beamtalk_workspace_staging).
-define(CLOSED_KEY, '$closed').

%%% Public API

-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

-doc """
Write `Data` to a fresh staging file next to `Path` and record it. Returns the
staging path for `commit/2` or `discard/1`. Refused with
`{error, {write, workspace_stopping}}` once the workspace is stopping.
""".
-spec stage(string(), iodata()) -> {ok, string()} | {error, {write, term()}}.
stage(Path, Data) ->
    Tmp = beamtalk_workspace_file:temp_path(Path),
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

-doc "Rename a `stage/2` file into place and stop tracking it.".
-spec commit(string(), string()) -> ok | {error, term()}.
commit(Tmp, Path) ->
    Result = file:rename(Tmp, Path),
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

-spec init([]) -> {ok, #{}}.
init([]) ->
    process_flag(trap_exit, true),
    logger:set_process_metadata(#{domain => [beamtalk, runtime]}),
    _ = ets:new(?TABLE, [named_table, public, set, {write_concurrency, true}]),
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
