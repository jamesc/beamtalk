%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_class_lock).

%%% **DDD Context:** Workspace Context

-moduledoc """
Serialise the live edits of one class (BT-5415).

A method save reads the class's stored source, compiles the merged class and
loads its module (`beamtalk_repl_loader_methods`). Several sessions saving
methods of one class at once used to overlap there, with two results:

  - the later `code:load_binary/3` found the earlier load's old code still in
    use and failed with `not_purged`, so its method was lost;
  - two saves that read the same stored source each compiled it with only
    their own method, and the later load dropped the earlier one's method
    from the live class.

`with_class/2` runs the whole read, compile, load and source update holding
one lock per class, so edits of one class run one after another while edits
of different classes still run side by side. `with_classes/2` takes several
(a protocol fan-out recompiles every user of the protocol), always in sorted
order, so two multi-class holders never wait on each other in a cycle.

This server holds the locks. Waiters are served first come, first served,
and a holder that dies releases its locks. A lock is re-entrant for the
process holding it, so a locked edit can call another locked path. With no
server running (a unit test that never started the workspace supervisor),
`with_class/2` just runs the fun.

Two limits. A restart of this server forgets every lock, so an edit that
starts then may overlap one still in flight (the holder's release just logs).
And keys are sorted within one `with_classes/2` call only: a holder that
nests a second call for a class sorting before one it already holds can
deadlock against another holder doing the reverse. No path nests that way;
keep it so.
""".

-behaviour(gen_server).

-include_lib("kernel/include/logger.hrl").

-export([start_link/0, with_class/2, with_classes/2]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2]).

%% Per class: the holder, its monitor, how many times it re-entered, and
%% the waiters in arrival order.
-record(lock, {
    holder :: pid(),
    mon :: reference(),
    depth = 1 :: pos_integer(),
    waiters = queue:new() :: queue:queue({gen_server:from(), pid()})
}).

%%% Public API

-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

-doc "Run `Fun` holding the edit lock for class `ClassName`.".
-spec with_class(binary() | atom(), fun(() -> T)) -> T.
with_class(ClassName, Fun) ->
    with_classes([ClassName], Fun).

-doc "Run `Fun` holding the edit locks for every class in `ClassNames`.".
-spec with_classes([binary() | atom()], fun(() -> T)) -> T.
with_classes(ClassNames, Fun) ->
    Keys = lists:usort([key(N) || N <- ClassNames]),
    case whereis(?MODULE) of
        undefined ->
            Fun();
        _ ->
            Taken = acquire_all(Keys, []),
            try
                Fun()
            after
                lists:foreach(fun release/1, Taken)
            end
    end.

%%% gen_server callbacks

-spec init([]) -> {ok, #{binary() => #lock{}}}.
init([]) ->
    logger:set_process_metadata(#{domain => [beamtalk, runtime]}),
    {ok, #{}}.

-spec handle_call(term(), gen_server:from(), map()) ->
    {reply, term(), map()} | {noreply, map()}.
handle_call({acquire, Key}, {Pid, _} = From, Locks) ->
    case maps:find(Key, Locks) of
        error ->
            {reply, ok, Locks#{Key => new_lock(Pid)}};
        {ok, #lock{holder = Pid, depth = D} = L} ->
            {reply, ok, Locks#{Key := L#lock{depth = D + 1}}};
        {ok, #lock{waiters = W} = L} ->
            {noreply, Locks#{Key := L#lock{waiters = queue:in({From, Pid}, W)}}}
    end;
handle_call({release, Key}, {Pid, _}, Locks) ->
    case maps:find(Key, Locks) of
        {ok, #lock{holder = Pid, depth = D} = L} when D > 1 ->
            {reply, ok, Locks#{Key := L#lock{depth = D - 1}}};
        {ok, #lock{holder = Pid, mon = Mon, waiters = W}} ->
            erlang:demonitor(Mon, [flush]),
            {reply, ok, hand_over(Key, W, Locks)};
        _ ->
            {reply, {error, not_held}, Locks}
    end;
handle_call(_Request, _From, Locks) ->
    {reply, {error, unknown_request}, Locks}.

-spec handle_cast(term(), map()) -> {noreply, map()}.
handle_cast(_Msg, Locks) ->
    {noreply, Locks}.

-spec handle_info(term(), map()) -> {noreply, map()}.
handle_info({'DOWN', Mon, process, _Pid, _}, Locks) ->
    %% A holder died: hand its lock on. A dead waiter is skipped when its
    %% turn comes (`hand_over/3`).
    case [K || K := #lock{mon = M} <- Locks, M =:= Mon] of
        [Key] ->
            #lock{waiters = W} = maps:get(Key, Locks),
            {noreply, hand_over(Key, W, Locks)};
        [] ->
            {noreply, Locks}
    end;
handle_info(_Info, Locks) ->
    {noreply, Locks}.

%%% Internal

-spec key(binary() | atom()) -> binary().
key(Name) when is_atom(Name) -> atom_to_binary(Name, utf8);
key(Name) when is_binary(Name) -> Name.

-spec acquire_all([binary()], [binary()]) -> [binary()].
acquire_all([], Taken) ->
    Taken;
acquire_all([Key | Rest], Taken) ->
    try gen_server:call(?MODULE, {acquire, Key}, infinity) of
        ok -> acquire_all(Rest, [Key | Taken])
    catch
        Class:Reason:Stack ->
            lists:foreach(fun release/1, Taken),
            erlang:raise(Class, Reason, Stack)
    end.

-spec release(binary()) -> ok.
release(Key) ->
    try
        _ = gen_server:call(?MODULE, {release, Key}, infinity),
        ok
    catch
        exit:Reason ->
            %% The server restarted (and forgot every lock) or is stopping.
            ?LOG_WARNING("Class edit lock release failed", #{class => Key, reason => Reason}),
            ok
    end.

-spec new_lock(pid()) -> #lock{}.
new_lock(Pid) ->
    #lock{holder = Pid, mon = erlang:monitor(process, Pid)}.

%% Give `Key` to the first live waiter in `W`, or free it.
-spec hand_over(binary(), queue:queue(), map()) -> map().
hand_over(Key, W, Locks) ->
    case queue:out(W) of
        {empty, _} ->
            maps:remove(Key, Locks);
        {{value, {From, Pid}}, Rest} ->
            case is_process_alive(Pid) of
                true ->
                    gen_server:reply(From, ok),
                    L = new_lock(Pid),
                    Locks#{Key => L#lock{waiters = Rest}};
                false ->
                    hand_over(Key, Rest, Locks)
            end
    end.
