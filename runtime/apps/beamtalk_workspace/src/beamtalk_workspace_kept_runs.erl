%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_kept_runs).

%%% **DDD Context:** Workspace Context

-moduledoc """
What a person ran in the IDE, kept as long as the workspace runs (BT-7376), so that
the list is there again when they come back. The IDE's own process ends with its window.

This process can't read what it keeps. The IDE encrypts each run
(`BtAttachWeb.Live.Next.Runs`), and gives it here under a name that only it can work out
for the person. So a run needs no guarding here: not from code that is evaluated in this
node, not in a report of a crash or a dump of the node.

  - **It is on no wire.** `beamtalk_repl_ops` has the functions for the IDE, which is
    attached over distribution; no operation leads here, so that `beamtalk-mcp`, the
    REPL and other clients have none to ask with.
  - **Nothing is listed.** The table is private, and there is no function that says for
    whom something is kept.
  - **It is in memory only,** and gone with this process.

For one person the last `?MAX_RUNS` are kept, and at most `?MAX_BYTES`; the oldest go
first. With more than `?MAX_PEOPLE`, all of the person who ran nothing for the longest
time goes.

This process runs in workspace mode only.
""".

-behaviour(gen_server).

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([start_link/0, keep/2, kept/1, forget/1]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2]).

-define(MAX_RUNS, 200).
-define(MAX_RUN_BYTES, 1_048_576).
-define(MAX_BYTES, 2_097_152).
-define(MAX_PEOPLE, 50).
-define(WHOSE_BYTES, 32).
-define(CALL_TIMEOUT_MS, 2000).

%% The number and the size of a run, the newest first.
-type runs() :: [{Number :: pos_integer(), Bytes :: non_neg_integer()}].
-type state() :: #{
    table := ets:table(), next := pos_integer(), people := #{binary() => runs()}
}.

-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

-doc "Keep the encrypted run `Sealed` as the latest one of `Whose`.".
-spec keep(binary(), binary()) -> ok | {error, #beamtalk_error{}}.
keep(Whose, Sealed) when
    byte_size(Whose) =:= ?WHOSE_BYTES, is_binary(Sealed), byte_size(Sealed) =< ?MAX_RUN_BYTES
->
    call({keep, Whose, Sealed});
keep(Whose, Sealed) when is_binary(Whose), is_binary(Sealed) ->
    {error, beamtalk_repl_errors:make(not_kept, 'REPL', <<"This can't be kept">>)}.

-doc "The runs that are kept for `Whose`, the oldest first.".
-spec kept(binary()) -> {ok, [binary()]} | {error, #beamtalk_error{}}.
kept(Whose) when is_binary(Whose) ->
    call({kept, Whose}).

-doc "Forget all runs of `Whose`.".
-spec forget(binary()) -> ok | {error, #beamtalk_error{}}.
forget(Whose) when is_binary(Whose) ->
    call({forget, Whose}).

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

%%% gen_server callbacks

-doc false.
-spec init([]) -> {ok, state()}.
init([]) ->
    logger:set_process_metadata(#{domain => [beamtalk, runtime]}),
    {ok, #{table => ets:new(?MODULE, [set, private]), next => 1, people => #{}}}.

-doc false.
handle_call({keep, Whose, Sealed}, _From, #{table := Table, next := N, people := People} = State) ->
    %% A copy: this may be a part of a larger message, which would stay with it.
    true = ets:insert(Table, {N, binary:copy(Sealed)}),
    {Runs, Old} = newest([{N, byte_size(Sealed)} | maps:get(Whose, People, [])]),
    drop(Table, Old),
    {reply, ok, State#{next := N + 1, people := fewer(Table, People#{binary:copy(Whose) => Runs})}};
handle_call({kept, Whose}, _From, #{table := Table, people := People} = State) ->
    Runs = lists:reverse(maps:get(Whose, People, [])),
    {reply, {ok, [ets:lookup_element(Table, N, 2) || {N, _Bytes} <- Runs]}, State};
handle_call({forget, Whose}, _From, #{table := Table, people := People} = State) ->
    drop(Table, maps:get(Whose, People, [])),
    {reply, ok, State#{people := maps:remove(Whose, People)}};
handle_call(_Request, _From, State) ->
    {reply, {error, unknown_request}, State}.

-doc false.
handle_cast(_Message, State) ->
    {noreply, State}.

-doc false.
handle_info(_Message, State) ->
    {noreply, State}.

-spec newest(runs()) -> {Kept :: runs(), Dropped :: runs()}.
newest(Runs) ->
    {Kept, _Count, _Bytes} = lists:foldl(
        fun
            ({_N, Bytes} = Run, {Kept, Count, Sum}) when
                Count < ?MAX_RUNS, Sum + Bytes =< ?MAX_BYTES
            ->
                {[Run | Kept], Count + 1, Sum + Bytes};
            (_Run, {Kept, _Count, Sum}) ->
                %% No older one either, even if it is small: the list has no gaps.
                {Kept, ?MAX_RUNS, Sum}
        end,
        {[], 0, 0},
        Runs
    ),
    lists:split(length(Kept), Runs).

-spec fewer(ets:table(), #{binary() => runs()}) -> #{binary() => runs()}.
fewer(Table, People) when map_size(People) > ?MAX_PEOPLE ->
    [{_Latest, Whose} | _] = lists:sort([{N, Who} || Who := [{N, _} | _] <- People]),
    drop(Table, maps:get(Whose, People)),
    maps:remove(Whose, People);
fewer(_Table, People) ->
    People.

-spec drop(ets:table(), runs()) -> ok.
drop(Table, Runs) ->
    lists:foreach(fun({N, _Bytes}) -> ets:delete(Table, N) end, Runs).
