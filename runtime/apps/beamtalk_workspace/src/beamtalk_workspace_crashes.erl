%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_crashes).

%%% **DDD Context:** Workspace Context

-moduledoc """
The actors of this workspace that crashed last, for the IDE's Inspector (BT-7386).

## How a crash gets here

This process installs a logger handler for errors. OTP reports an actor that ends with
an error through `logger`, in the process that ends, so `log/2` runs there: it makes
the texts to show (`beamtalk_actor_crash`, also for what is hidden) and casts them here.
So an actor costs nothing when it starts, stops or gets a message, and nothing has to
watch it. What makes no such report is not listed: a normal end, a shutdown, a kill, and
an actor that ends because one it is linked to does. Nor is anything while the
node's log level is above `error`.

The runtime's own actors, such as the Transcript, are left out.

## Limits

- The list has the last `?MAX_ENTRIES`, and only texts of bounded length.
- An actor that its supervisor starts again and again is one entry with a number: crashes
  of the same class, under the same supervisor's module and with the same registered name.
  It has what the last of them says, the pids of the last `?MAX_PIDS`, and how many other
  reasons there were, as the first is often the cause of the rest. It counts up to
  `?MAX_REASONS`, and two whose text is hidden differ only by the kind of error.
- At most `?MAX_A_SECOND` crashes a second are described, in all. Of the rest only
  the number is kept (`left_out`), so a storm costs a crashing actor one addition and never fills
  this process's mailbox.
- Subscribers get `beamtalk_crashes_changed` at once, and then at most once a second.

## Who can read it

Term-only (`beamtalk_repl_ops:crashes/0`): the IDE's front asks over Erlang
distribution. It is no operation of the REPL's protocol, so `beamtalk-mcp` and with it the
IDE's agent are not offered it.

This process runs in workspace mode only. The list goes with it.
""".

-behaviour(gen_server).

-include_lib("kernel/include/logger.hrl").

-export([start_link/0, list/0, subscribe/1]).
-export([log/2]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2]).
-export_type([entry/0, crashes/0]).

-define(MAX_ENTRIES, 20).
-define(MAX_PIDS, 20).
-define(MAX_REASONS, 20).
-define(MAX_A_SECOND, 20).
-define(TELL_EVERY_MS, 1000).
-define(CALL_TIMEOUT_MS, 5000).

%% The places in the counter that all crashing actors share.
-define(SECOND, 1).
-define(IN_SECOND, 2).
-define(LEFT_OUT, 3).

-type entry() :: #{
    %% Grows with every crash, so a client can tell what is new to it.
    id := pos_integer(),
    count := pos_integer(),
    %% How many reasons it had besides this one.
    other_reasons := non_neg_integer(),
    %% The newest first, as this node prints them.
    pids := [binary()],
    %% Milliseconds since the epoch.
    at := integer(),
    class := binary(),
    name := binary() | nil,
    supervised := boolean(),
    error := binary(),
    reason := binary() | hidden,
    place := beamtalk_actor_crash:place() | nil,
    held := [{binary(), binary()}]
}.
-type crashes() :: #{entries := [entry()], left_out := non_neg_integer()}.

-type key() :: {supervised, atom(), binary(), binary() | nil} | {single, pos_integer()}.
%% With the hash of each reason that it had.
-type listed() :: {key(), entry(), [non_neg_integer()]}.
-type state() :: #{
    counter := atomics:atomics_ref(),
    last := non_neg_integer(),
    entries := [listed()],
    subscribers := #{pid() => reference()},
    %% Whether somebody was told less than `?TELL_EVERY_MS` ago, and what came since.
    quiet := boolean(),
    news := boolean()
}.

-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

-doc "The last crashes, the newest first, and how many were left out in a storm.".
-spec list() -> crashes().
list() ->
    try
        gen_server:call(?MODULE, list, ?CALL_TIMEOUT_MS)
    catch
        exit:_ -> #{entries => [], left_out => 0}
    end.

-doc """
Send `Subscriber` the message `beamtalk_crashes_changed` when the list has changed. To subscribe
again changes nothing. The subscription ends with the subscriber, but also, without a word to it,
when this process restarts or the connection to the subscriber's node is lost, and one made while
this process is down is lost. No message comes then, so a client must not wait for one: it
subscribes again when it opens its view and when it connects again, each time before it reads
the list, so that no crash falls in between.
""".
-spec subscribe(pid()) -> ok.
subscribe(Subscriber) when is_pid(Subscriber) ->
    gen_server:cast(?MODULE, {subscribe, Subscriber}).

%%% The logger handler, in the process that crashed

-doc false.
-spec log(logger:log_event(), logger:handler_config()) -> ok.
log(Event, #{config := #{server := Server, counter := Counter}}) ->
    %% `logger` removes a handler that raises. A crash that can't be described is counted.
    try
        maybe
            {ok, Class} ?= beamtalk_runtime_api:actor_crashed(Event),
            false ?= beamtalk_workspace_actors:is_system(self()),
            true ?= has_room(Counter),
            At = erlang:system_time(millisecond),
            Crash = beamtalk_runtime_api:describe_actor_crash(Event, Class),
            gen_server:cast(Server, {crashed, At, Crash})
        else
            _ -> ok
        end
    catch
        _:_ -> atomics:add(Counter, ?LEFT_OUT, 1)
    end;
log(_Event, _Config) ->
    ok.

%% Several actors can see a new second at once, and each starts it. Then a few more than
%% the limit get through, which does no harm.
-spec has_room(atomics:atomics_ref()) -> boolean().
has_room(Counter) ->
    Now = erlang:monotonic_time(second),
    case atomics:get(Counter, ?SECOND) of
        Now ->
            ok;
        _Earlier ->
            atomics:put(Counter, ?SECOND, Now),
            atomics:put(Counter, ?IN_SECOND, 0)
    end,
    case atomics:add_get(Counter, ?IN_SECOND, 1) of
        N when N =< ?MAX_A_SECOND ->
            true;
        _ ->
            atomics:add(Counter, ?LEFT_OUT, 1),
            false
    end.

%%% gen_server callbacks

-doc false.
-spec init([]) -> {ok, state()}.
init([]) ->
    logger:set_process_metadata(#{domain => [beamtalk, runtime]}),
    process_flag(trap_exit, true),
    Counter = atomics:new(3, [{signed, true}]),
    %% One that was killed left its handler behind.
    _ = logger:remove_handler(?MODULE),
    case
        logger:add_handler(?MODULE, ?MODULE, #{
            level => error, config => #{server => self(), counter => Counter}
        })
    of
        ok -> ok;
        {error, Reason} -> ?LOG_WARNING("Crashes of actors are not listed", #{reason => Reason})
    end,
    {ok, #{
        counter => Counter,
        last => 0,
        entries => [],
        subscribers => #{},
        quiet => false,
        news => false
    }}.

-doc false.
handle_call(list, _From, #{entries := Entries, counter := Counter} = State) ->
    Crashes = #{
        entries => shown([Entry || {_Key, Entry, _Reasons} <- Entries]),
        left_out => atomics:get(Counter, ?LEFT_OUT)
    },
    {reply, Crashes, State};
handle_call(_Request, _From, State) ->
    {reply, {error, unknown_request}, State}.

-doc false.
handle_cast({crashed, At, Crash}, State) ->
    {noreply, tell(note(At, Crash, State))};
handle_cast({subscribe, Pid}, #{subscribers := Subscribers} = State) when
    not is_map_key(Pid, Subscribers)
->
    Ref = erlang:monitor(process, Pid),
    {noreply, State#{subscribers := Subscribers#{Pid => Ref}}};
handle_cast(_Message, State) ->
    {noreply, State}.

-doc false.
handle_info(tell_again, #{news := News} = State) ->
    Rested = State#{quiet := false, news := false},
    case News of
        true -> {noreply, tell(Rested)};
        false -> {noreply, Rested}
    end;
handle_info({'DOWN', _Ref, process, Pid, _Reason}, #{subscribers := Subscribers} = State) ->
    {noreply, State#{subscribers := maps:remove(Pid, Subscribers)}};
handle_info(_Message, State) ->
    {noreply, State}.

-doc false.
terminate(_Reason, _State) ->
    _ = logger:remove_handler(?MODULE),
    ok.

%%% The list

%% A crash with its text is from a time when nothing was declared secret. If something is by
%% now, that text may quote it, and what the actor held may be it.
-spec shown([entry()]) -> [entry()].
shown(Entries) ->
    case
        lists:any(fun has_text/1, Entries) andalso beamtalk_runtime_api:project_may_have_secrets()
    of
        true ->
            [
                case has_text(Entry) of
                    true -> Entry#{reason := hidden, held := []};
                    false -> Entry
                end
             || Entry <- Entries
            ];
        false ->
            Entries
    end.

-spec has_text(entry()) -> boolean().
has_text(#{reason := Reason}) ->
    Reason =/= hidden.

-spec note(integer(), beamtalk_actor_crash:crash(), state()) -> state().
note(At, #{pid := Pid, error := Error, reason := Reason} = Crash, #{last := Last} = State) ->
    #{entries := Entries} = State,
    Id = Last + 1,
    Key = key(Crash, Id),
    Hash = erlang:phash2({Error, Reason}),
    {Count, Pids, Others} =
        case lists:keyfind(Key, 1, Entries) of
            {Key, #{count := N, pids := Earlier}, Hashes} ->
                {N + 1, Earlier, lists:delete(Hash, Hashes)};
            false ->
                {1, [], []}
        end,
    Entry = (maps:without([pid, supervisor], Crash))#{
        id => Id,
        at => At,
        count => Count,
        other_reasons => length(Others),
        pids => lists:sublist([Pid | Pids], ?MAX_PIDS),
        supervised => maps:get(supervisor, Crash) =/= nil
    },
    Listed = {Key, Entry, lists:sublist([Hash | Others], ?MAX_REASONS)},
    Rest = lists:keydelete(Key, 1, Entries),
    State#{last := Id, entries := lists:sublist([Listed | Rest], ?MAX_ENTRIES)}.

-spec key(beamtalk_actor_crash:crash(), pos_integer()) -> key().
key(#{supervisor := nil}, Id) ->
    {single, Id};
key(#{supervisor := Module, class := Class, name := Name}, _Id) ->
    {supervised, Module, Class, Name}.

-spec tell(state()) -> state().
tell(#{quiet := true} = State) ->
    State#{news := true};
tell(#{subscribers := Subscribers} = State) ->
    _ = [Pid ! beamtalk_crashes_changed || Pid <- maps:keys(Subscribers)],
    _ = erlang:send_after(?TELL_EVERY_MS, self(), tell_again),
    State#{quiet := true}.
