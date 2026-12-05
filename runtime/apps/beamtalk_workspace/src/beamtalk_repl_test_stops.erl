%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_test_stops).

%%% **DDD Context:** REPL Session Context

-moduledoc """
The stops recorded for stoppable test runs (BT-5826).

`cancel-tests` records a stop for its `run` id before it kills the run's
process, so a run that has not registered yet does not start
(`beamtalk_repl_test_runs`, "Stop before start"). This server holds those
stops: one map from run id to the time the stop expires, owned by the
workspace supervisor. Before BT-5826 each stop was a process of its own, one
per `cancel-tests`, outside any supervisor.

  - `mark/1` records a stop, or restarts its period if one is recorded.
  - `is_stopped/1` answers whether a live stop is recorded. It does not
    clear it.
  - `consume/1` answers the same and clears the stop, so the run it ended is
    the only one it ends.

A stop lasts `?TTL_MS` after its last `mark/1`, far longer than the gap it
covers. An expired stop counts as absent; a sweep every `?SWEEP_MS` drops
expired ones, so the map holds only stops of the last minute or so.

Every call goes through this process, so calls are applied one at a time, in
the order they reach it.

With no server running (a node whose supervisor does not start it, or the
moment it is restarting), no stop can be recorded: `mark/1` answers
`{error, not_running}` and the reads answer false. A restarted server starts
with no stops; a supervisor restarts it only if it crashes, which a map
lookup or update does not do.
""".

-behaviour(gen_server).

-include_lib("kernel/include/logger.hrl").

-export([start_link/0, start_link/1, mark/1, is_stopped/1, consume/1]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2]).

%% How long a stop is remembered for a run that has not registered yet.
-define(TTL_MS, 60000).
%% How often expired stops are dropped.
-define(SWEEP_MS, 10000).
%% A call is a map lookup or update.
-define(CALL_TIMEOUT_MS, 5000).

-doc "Start the server, registered locally under this module's name.".
-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() ->
    start_link(#{}).

-doc """
`start_link/0` with the stop period (`ttl_ms`) and the sweep interval
(`sweep_ms`) given, for tests that cannot wait a minute.
""".
-spec start_link(#{ttl_ms => pos_integer(), sweep_ms => pos_integer()}) ->
    {ok, pid()} | {error, term()}.
start_link(Opts) when is_map(Opts) ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, Opts, []).

-doc "Record a stop for `RunId`, or restart the period of the one recorded.".
-spec mark(binary()) -> ok | {error, not_running}.
mark(RunId) when is_binary(RunId) ->
    call({mark, RunId}, {error, not_running}).

-doc "Whether a live stop is recorded for `RunId`. Leaves it recorded.".
-spec is_stopped(binary()) -> boolean().
is_stopped(RunId) when is_binary(RunId) ->
    call({is_stopped, RunId}, false).

-doc "Whether a live stop is recorded for `RunId`; clears it if so.".
-spec consume(binary()) -> boolean().
consume(RunId) when is_binary(RunId) ->
    call({consume, RunId}, false).

%%% gen_server callbacks

-doc false.
init(Opts) ->
    logger:set_process_metadata(#{domain => [beamtalk, runtime]}),
    {ok, #{
        stops => #{},
        sweep => undefined,
        ttl_ms => maps:get(ttl_ms, Opts, ?TTL_MS),
        sweep_ms => maps:get(sweep_ms, Opts, ?SWEEP_MS)
    }}.

-doc false.
handle_call({mark, RunId}, _From, #{stops := Stops, ttl_ms := Ttl} = State) ->
    NewState = State#{stops := Stops#{RunId => now_ms() + Ttl}},
    {reply, ok, ensure_sweep(NewState)};
handle_call({is_stopped, RunId}, _From, #{stops := Stops} = State) ->
    {reply, live(RunId, Stops), State};
handle_call({consume, RunId}, _From, #{stops := Stops} = State) ->
    {reply, live(RunId, Stops), State#{stops := maps:remove(RunId, Stops)}};
handle_call(Request, _From, State) ->
    ?LOG_WARNING("unexpected call: ~p", [Request]),
    {reply, {error, unknown_request}, State}.

-doc false.
handle_cast(_Msg, State) ->
    {noreply, State}.

-doc false.
handle_info(sweep, #{stops := Stops} = State) ->
    Now = now_ms(),
    Live = maps:filter(fun(_RunId, Expires) -> Expires > Now end, Stops),
    {noreply, ensure_sweep(State#{stops := Live, sweep := undefined})};
handle_info(_Msg, State) ->
    {noreply, State}.

%%% Internals

%% `Default` also when the server ends or restarts during the call (a
%% restarted server holds no stops), or does not answer in time: the callers
%% are a request process and a run, neither of which may crash for it.
-spec call(term(), Default) -> term() when Default :: term().
call(Request, Default) ->
    case whereis(?MODULE) of
        undefined ->
            Default;
        Pid ->
            try
                gen_server:call(Pid, Request, ?CALL_TIMEOUT_MS)
            catch
                %% Whatever ended the server (killed, a supervisor's
                %% shutdown, a timeout): only the call failed, not the caller.
                exit:{_Reason, {gen_server, call, _}} ->
                    Default
            end
    end.

-spec live(binary(), #{binary() => integer()}) -> boolean().
live(RunId, Stops) ->
    case Stops of
        #{RunId := Expires} -> Expires > now_ms();
        #{} -> false
    end.

%% A sweep is scheduled only while there is something to sweep.
-spec ensure_sweep(map()) -> map().
ensure_sweep(#{stops := Stops, sweep := undefined, sweep_ms := Every} = State) when
    map_size(Stops) > 0
->
    State#{sweep := erlang:send_after(Every, self(), sweep)};
ensure_sweep(State) ->
    State.

-spec now_ms() -> integer().
now_ms() ->
    erlang:monotonic_time(millisecond).
