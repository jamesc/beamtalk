%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_kept_runs).

%%% **DDD Context:** Workspace Context

-moduledoc """
What the person ran in the IDE, kept as long as the workspace runs (BT-7376), so that the
list is there again when they come back. The IDE's own process ends with its window.

This process can't read what it keeps: the IDE encrypts each run, and says in
`BtAttachWeb.Live.Next.Runs` against what that helps and against what it doesn't.

  - **It is on no wire.** `beamtalk_repl_ops` has the functions for the IDE, which is
    attached over distribution; no operation leads here, so that `beamtalk-mcp`, the
    REPL and other clients have none to ask with.
  - **It is in memory only,** and gone with this process.

The last `?MAX_RUNS` are kept, and at most `?MAX_BYTES`; the oldest go first.

This process runs in workspace mode only.
""".

-behaviour(gen_server).

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([start_link/0, keep/1, kept/0, forget/0]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2]).

-define(MAX_RUNS, 200).
-define(MAX_RUN_BYTES, 1_048_576).
-define(MAX_BYTES, 2_097_152).
-define(CALL_TIMEOUT_MS, 2000).

-type state() :: [Sealed :: binary()].

-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

-doc "Keep the encrypted run `Sealed` as the latest one.".
-spec keep(binary()) -> ok | {error, #beamtalk_error{}}.
keep(Sealed) when is_binary(Sealed), byte_size(Sealed) =< ?MAX_RUN_BYTES ->
    call({keep, Sealed});
keep(Sealed) when is_binary(Sealed) ->
    {error, beamtalk_repl_errors:make(not_kept, 'REPL', <<"This is too long to be kept">>)}.

-doc "The runs that are kept, the oldest first.".
-spec kept() -> {ok, [binary()]} | {error, #beamtalk_error{}}.
kept() ->
    call(kept).

-doc "Forget all runs.".
-spec forget() -> ok | {error, #beamtalk_error{}}.
forget() ->
    call(forget).

-spec call(term()) -> term().
call(Request) ->
    try
        gen_server:call(?MODULE, Request, ?CALL_TIMEOUT_MS)
    catch
        exit:{timeout, _} ->
            {error, beamtalk_repl_errors:make(timeout, 'REPL', <<"The workspace is busy">>)};
        exit:_ ->
            {error,
                beamtalk_repl_errors:make(
                    not_kept, 'REPL', <<"This workspace keeps no runs">>
                )}
    end.

%%% gen_server callbacks. The state are the runs, the newest first.

-doc false.
-spec init([]) -> {ok, state()}.
init([]) ->
    logger:set_process_metadata(#{domain => [beamtalk, runtime]}),
    {ok, []}.

-doc false.
handle_call({keep, Sealed}, _From, Runs) ->
    %% A copy: this may be a part of a larger message, which would stay with it.
    {reply, ok, newest([binary:copy(Sealed) | Runs], ?MAX_RUNS, ?MAX_BYTES)};
handle_call(kept, _From, Runs) ->
    {reply, {ok, lists:reverse(Runs)}, Runs};
handle_call(forget, _From, _Runs) ->
    {reply, ok, []};
handle_call(_Request, _From, Runs) ->
    {reply, {error, unknown_request}, Runs}.

-doc false.
handle_cast(_Message, Runs) ->
    {noreply, Runs}.

-doc false.
handle_info(_Message, Runs) ->
    {noreply, Runs}.

%% Up to the first that is too much, so that the list has no gaps.
-spec newest(state(), non_neg_integer(), integer()) -> state().
newest([Run | Older], Count, Bytes) when Count > 0, byte_size(Run) =< Bytes ->
    [Run | newest(Older, Count - 1, Bytes - byte_size(Run))];
newest(_, _Count, _Bytes) ->
    [].
