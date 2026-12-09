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

Every path that installs a class's code or writes its stored source holds
the lock for that class (BT-5724): method save and remove, REPL class and
method definitions, `save-class`/new class, file load, reload (`Workspace
load:`, `reload-file`, `:reload`, flush's reload), protocol install and
fan-out, and rename/rewrite. The two chokepoints every such path goes
through, `beamtalk_repl_loader_support:load_binary_scoped/4` and
`store_class_source/2`, run under `with_available/2`, so even a path that
forgot its own lock loads and stores one class at a time.

Lock order is canonical and enforced. Keys are taken in sorted order, and a
process that already holds locks may take more only if every new key sorts
after every key it holds: `with_classes/2` raises `{class_lock_order, New,
Held}` otherwise, instead of risking a deadlock against another holder.
`with_available/2` (the chokepoints) waits only for keys it may take in order;
a key that sorts before one the caller holds is taken only if it is free at
once, and otherwise raises `{class_lock_busy, Key}`, so nothing runs unlocked
and nothing can deadlock. Entry points lock every class of a shared module up
front (`beamtalk_repl_loader_support:with_module_classes_locked/2`), so that
case is left to a class the caller could not know in advance (a rename's new
name). `with_discovered/2` computes a multi-class key set under the lock: it
re-runs the discovery once the keys are held and widens the set until it is
stable (a protocol fan-out's users, a module's classes).

`removeFromSystem` takes the same lock through the runtime's workspace
callback (`beamtalk_workspace_callback:with_class_edit_lock/2`, BT-5743), and
a class load that `uses:` a protocol re-checks the protocol's source under
the protocol's lock after it installs
(`beamtalk_repl_loader_protocol:recheck_users/3`).

A key can also be held shared (`with_free/3`, BT-5858): a `ClassBuilder`
registration holds its superclass this way, so sibling registrations share it.
A shared hold excludes an exclusive one both ways. New shared holds are refused
while an exclusive request is queued (unless the process already reads the
key), and an exclusive take waits for the shared holders to leave. Shared keys
are not in `held/0`, so the lock-order check cannot see them. A shared holder
therefore must not take further locks, and this is enforced: `with_classes/2`,
`with_available/2` and `with_free/3` raise `{class_lock_shared_holder, NewKeys,
SharedKeys}` instead of waiting or taking a key (re-entering a key it already
holds shared is allowed). A lone reader that takes the key exclusively is
granted it ahead of queued waiters.

A restart of this server forgets every lock, so an edit that starts then may
overlap one still in flight (the holder's release just logs).
""".

-behaviour(gen_server).

-include_lib("kernel/include/logger.hrl").

-export([
    start_link/0,
    with_class/2,
    with_classes/2,
    with_available/2,
    with_free/2,
    with_free/3,
    with_discovered/2,
    with_discovered_payload/2,
    held/0,
    held_shared/0,
    queued/1,
    key/1
]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2]).

%% Per class: the holder, its monitor, how many times it re-entered, and
%% the waiters in arrival order.
%% `holder` is the exclusive holder (`undefined` while only shared holders
%% remain), `readers` the shared holders: pid => {monitor, re-entry depth}.
-record(lock, {
    holder :: pid() | undefined,
    mon :: reference() | undefined,
    depth = 1 :: pos_integer(),
    readers = #{} :: #{pid() => {reference(), pos_integer()}},
    waiters = queue:new() :: queue:queue({gen_server:from(), pid()})
}).

%%% Public API

-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

-doc "Run `Fun` holding the edit lock for class `ClassName`.".
-spec with_class(binary() | atom() | string(), fun(() -> T)) -> T.
with_class(ClassName, Fun) ->
    with_classes([ClassName], Fun).

-doc """
Run `Fun` holding the edit locks for every class in `ClassNames`. Keys the
caller already holds are kept; the rest are taken in sorted order, and must
all sort after every key the caller holds, else this raises
`{class_lock_order, NewKeys, HeldKeys}` (a nested call that could deadlock).
""".
-spec with_classes([binary() | atom() | string()], fun(() -> T)) -> T.
with_classes(ClassNames, Fun) ->
    Held = held(),
    ToTake = [K || K <- keys(ClassNames), not lists:member(K, Held)],
    ok = check_no_shared_holder(ToTake),
    case in_order(ToTake, Held) of
        true -> run_holding(ToTake, Fun);
        false -> erlang:error({class_lock_order, ToTake, Held})
    end.

-doc """
`with_classes/2` for a chokepoint inside a locked path, which may need a key
its caller could not take in order. Keys that sort after every held key are
waited for as usual. A key that sorts before one is taken only if it is free
at once (waiting could deadlock); if it is not, this raises
`{class_lock_busy, Key}` before running `Fun`. With no lock held it is
`with_classes/2`.
""".
-spec with_available([binary() | atom() | string()], fun(() -> T)) -> T.
with_available(ClassNames, Fun) ->
    Held = held(),
    Max = lists:max([<<>> | Held]),
    Missing = [K || K <- keys(ClassNames), not lists:member(K, Held)],
    {Early, Late} = lists:partition(fun(K) -> K < Max end, Missing),
    case whereis(?MODULE) of
        undefined ->
            Fun();
        _ ->
            ok = check_no_shared_holder(Missing),
            Tried = [K || {K, exclusive} <- try_acquire_all([{K, exclusive} || K <- Early], [])],
            mark_held(Tried),
            try
                run_holding(Late, Fun)
            after
                unmark_held(Tried),
                lists:foreach(fun release/1, Tried)
            end
    end.

-doc """
Run `Fun` holding the locks for `ClassNames`, taking each one the caller does
not already hold only if it is free now. If one is held by another process,
this raises `{class_lock_busy, Key}` before running `Fun`, never waits. For a
change that must not wait behind an edit, because its caller has a deadline
(a `ClassBuilder` registration runs inside the builder actor's 5-second call,
BT-5844).
""".
-spec with_free([binary() | atom() | string()], fun(() -> T)) -> T.
with_free(ClassNames, Fun) ->
    with_free(ClassNames, [], Fun).

-doc """
`with_free/2` that also takes `SharedNames` in shared mode (BT-5858). Any
number of processes hold one key shared at once; a shared key and an
exclusive hold of the same key (another process's edit, rename or removal)
refuse each other. A `ClassBuilder` registration takes its own class
exclusively and its superclass shared: two subclasses of one superclass
register side by side, while a rename or removal of the superclass (which
holds its key exclusively) still runs wholly before or after the registration.
A key named in both lists is taken exclusively. A shared holder must not take
further locks (it is not in `held/0`, so the lock-order check does not see it,
and two shared holders upgrading the same key would wait for each other); the
registration `Fun` takes none. Taking one raises `{class_lock_shared_holder,
NewKeys, SharedKeys}`, except re-entering a key already held shared. A key the
caller already holds exclusively is kept (it covers a shared request).
""".
-spec with_free(
    [binary() | atom() | string()], [binary() | atom() | string()], fun(() -> T)
) -> T.
with_free(ClassNames, SharedNames, Fun) ->
    Held = held(),
    Exclusive = [K || K <- keys(ClassNames), not lists:member(K, Held)],
    Shared = [
        K
     || K <- keys(SharedNames), not lists:member(K, Held), not lists:member(K, Exclusive)
    ],
    Wanted = lists:sort(
        [{K, exclusive} || K <- Exclusive] ++ [{K, shared} || K <- Shared]
    ),
    case whereis(?MODULE) of
        undefined ->
            Fun();
        _ ->
            SharedHeld = held_shared(),
            ok = check_no_shared_holder(
                Exclusive ++ [K || K <- Shared, not lists:member(K, SharedHeld)]
            ),
            Tried = try_acquire_all(Wanted, []),
            ExclusiveTaken = [K || {K, exclusive} <- Tried],
            SharedTaken = [K || {K, shared} <- Tried],
            mark_held(ExclusiveTaken),
            mark_shared(SharedTaken),
            try
                Fun()
            after
                unmark_held(ExclusiveTaken),
                unmark_shared(SharedTaken),
                lists:foreach(fun release/1, Tried)
            end
    end.

-doc """
Run `Fun(Keys)` holding the locks for `Keys = Discover()`, where the set
depends on state the locks protect (a protocol's users). The keys are
discovered, taken, then discovered again under the lock; if the set grew, the
locks are released and the wider set is taken, until it is stable. A caller
that already holds locks cannot release them, so it gets `with_available/2`
over the discovered set instead.
""".
-spec with_discovered(fun(() -> [binary() | atom()]), fun(([binary()]) -> T)) -> T.
with_discovered(Discover, Fun) ->
    case held() of
        [] ->
            discover_loop(
                keys(Discover()),
                fun() -> {Discover(), undefined} end,
                fun(Keys, undefined) -> Fun(Keys) end
            );
        _ ->
            Keys = keys(Discover()),
            with_available(Keys, fun() -> Fun(Keys) end)
    end.

-doc """
`with_discovered/2` for a discovery that finds more than the keys:
`Discover()` answers `{ClassNames, Payload}`, and `Fun(Keys, Payload)` gets
the `Payload` of a `Discover()` run while `Keys` were held, so a caller that
needs what it found under the locks (a rename's rewrite sites, BT-5824) does
not discover a third time.

`Payload`'s classes are all in `Keys` once the set is stable. For a caller
that already holds locks (`with_available/2`, which takes the set once), the
discovery under the lock may name a class outside `Keys`: the caller checks
for that.
""".
-spec with_discovered_payload(
    fun(() -> {[binary() | atom()], P}), fun(([binary()], P) -> T)
) -> T.
with_discovered_payload(Discover, Fun) ->
    {ClassNames, _} = Discover(),
    case held() of
        [] ->
            discover_loop(keys(ClassNames), Discover, Fun);
        _ ->
            Keys = keys(ClassNames),
            with_available(Keys, fun() ->
                {_, Payload} = Discover(),
                Fun(Keys, Payload)
            end)
    end.

-doc """
The processes queued for the exclusive lock of `ClassName`, oldest first. For
tests and diagnostics that wait until an edit is blocked on the lock; they must
not read the server's state by position.
""".
-spec queued(binary() | atom() | string()) -> [pid()].
queued(ClassName) ->
    %% The server may stop between any check and the call: `[]` is the answer
    %% whenever it is not running, so catch the exit instead of guarding.
    try sys:get_state(?MODULE) of
        Locks ->
            case maps:find(key(ClassName), Locks) of
                {ok, #lock{waiters = W}} -> [Pid || {_From, Pid} <- queue:to_list(W)];
                error -> []
            end
    catch
        exit:_ -> []
    end.

-doc "The class keys the calling process holds, sorted.".
-spec held() -> [binary()].
held() ->
    lists:sort(maps:keys(held_map())).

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
        {ok, #lock{holder = undefined} = L} ->
            case readers_only(L, Pid) of
                true -> {reply, ok, Locks#{Key := grant(Pid, L)}};
                false -> {noreply, queue_waiter(Key, From, Pid, L, Locks)}
            end;
        {ok, L} ->
            {noreply, queue_waiter(Key, From, Pid, L, Locks)}
    end;
handle_call({try_acquire, Key}, {Pid, _}, Locks) ->
    case maps:find(Key, Locks) of
        error ->
            {reply, ok, Locks#{Key => new_lock(Pid)}};
        {ok, #lock{holder = Pid, depth = D} = L} ->
            {reply, ok, Locks#{Key := L#lock{depth = D + 1}}};
        {ok, #lock{holder = undefined} = L} ->
            case readers_only(L, Pid) of
                true -> {reply, ok, Locks#{Key := grant(Pid, L)}};
                false -> {reply, busy, Locks}
            end;
        {ok, _Held} ->
            {reply, busy, Locks}
    end;
handle_call({try_acquire_shared, Key}, {Pid, _}, Locks) ->
    case maps:find(Key, Locks) of
        error ->
            {reply, ok, Locks#{Key => add_reader(Pid, #lock{holder = undefined})}};
        {ok, #lock{holder = Pid} = L} ->
            {reply, ok, Locks#{Key := add_reader(Pid, L)}};
        {ok, #lock{holder = undefined, waiters = W, readers = Readers} = L} ->
            %% A queued exclusive request (an edit or rename waiting for the
            %% readers to leave) is not starved by newly arriving readers; a
            %% process that already reads the key may re-enter. A waiter that
            %% died while queued does not count.
            case no_live_waiter(W) orelse is_map_key(Pid, Readers) of
                true -> {reply, ok, Locks#{Key := add_reader(Pid, L)}};
                false -> {reply, busy, Locks}
            end;
        {ok, _Held} ->
            {reply, busy, Locks}
    end;
handle_call({release, Key}, {Pid, _}, Locks) ->
    case maps:find(Key, Locks) of
        {ok, #lock{holder = Pid, depth = D} = L} when D > 1 ->
            {reply, ok, Locks#{Key := L#lock{depth = D - 1}}};
        {ok, #lock{holder = Pid, mon = Mon} = L} ->
            erlang:demonitor(Mon, [flush]),
            {reply, ok, settle(Key, L#lock{holder = undefined, mon = undefined, depth = 1}, Locks)};
        _ ->
            {reply, {error, not_held}, Locks}
    end;
handle_call({release_shared, Key}, {Pid, _}, Locks) ->
    case maps:find(Key, Locks) of
        {ok, #lock{readers = #{Pid := {Mon, D}} = Readers} = L} ->
            case D > 1 of
                true ->
                    {reply, ok, Locks#{Key := L#lock{readers = Readers#{Pid := {Mon, D - 1}}}}};
                false ->
                    erlang:demonitor(Mon, [flush]),
                    {reply, ok, settle(Key, L#lock{readers = maps:remove(Pid, Readers)}, Locks)}
            end;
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
    %% turn comes (`settle/3`).
    case [{K, L} || K := #lock{} = L <- Locks, owns_monitor(L, Mon)] of
        [{Key, #lock{mon = Mon} = L}] ->
            {noreply, settle(Key, L#lock{holder = undefined, mon = undefined, depth = 1}, Locks)};
        [{Key, #lock{readers = Readers} = L}] ->
            Rest = maps:filter(fun(_, {M, _}) -> M =/= Mon end, Readers),
            {noreply, settle(Key, L#lock{readers = Rest}, Locks)};
        [] ->
            {noreply, Locks}
    end;
handle_info(_Info, Locks) ->
    {noreply, Locks}.

%%% Internal

-define(HELD_KEY, '$beamtalk_class_locks').
-define(SHARED_KEY, '$beamtalk_class_locks_shared').

-spec discover_loop(
    [binary()], fun(() -> {[binary() | atom()], P}), fun(([binary()], P) -> T)
) -> T.
discover_loop(Keys, Discover, Fun) ->
    Outcome = with_classes(Keys, fun() ->
        {ClassNames, Payload} = Discover(),
        Now = keys(ClassNames),
        case Now -- Keys of
            [] -> {done, Fun(Now, Payload)};
            _ -> {retry, lists:umerge(Keys, Now)}
        end
    end),
    case Outcome of
        {done, Result} -> Result;
        {retry, Wider} -> discover_loop(Wider, Discover, Fun)
    end.

%% Take `ToTake` (sorted, none held yet), run `Fun`, release them. With no
%% server running (a unit test without the workspace supervisor) just run.
-spec run_holding([binary()], fun(() -> T)) -> T.
run_holding([], Fun) ->
    Fun();
run_holding(ToTake, Fun) ->
    case whereis(?MODULE) of
        undefined ->
            Fun();
        _ ->
            Taken = acquire_all(ToTake, []),
            mark_held(Taken),
            try
                Fun()
            after
                unmark_held(Taken),
                lists:foreach(fun release/1, Taken)
            end
    end.

-spec in_order([binary()], [binary()]) -> boolean().
in_order([], _Held) -> true;
in_order(_ToTake, []) -> true;
in_order(ToTake, Held) -> lists:min(ToTake) > lists:max(Held).

-spec keys([binary() | atom() | string()]) -> [binary()].
keys(ClassNames) ->
    lists:usort([key(N) || N <- ClassNames]).

-spec held_map() -> #{binary() => true}.
held_map() ->
    case erlang:get(?HELD_KEY) of
        undefined -> #{};
        Map -> Map
    end.

-spec mark_held([binary()]) -> ok.
mark_held(Keys) ->
    erlang:put(?HELD_KEY, maps:merge(held_map(), maps:from_keys(Keys, true))),
    ok.

%% The keys the calling process holds shared, sorted (`with_free/3`).
-spec held_shared() -> [binary()].
held_shared() ->
    case erlang:get(?SHARED_KEY) of
        undefined -> [];
        Map -> lists:sort(maps:keys(Map))
    end.

-spec mark_shared([binary()]) -> ok.
mark_shared(Keys) ->
    Map =
        case erlang:get(?SHARED_KEY) of
            undefined -> #{};
            M -> M
        end,
    erlang:put(
        ?SHARED_KEY,
        lists:foldl(fun(K, Acc) -> Acc#{K => maps:get(K, Acc, 0) + 1} end, Map, Keys)
    ),
    ok.

-spec unmark_shared([binary()]) -> ok.
unmark_shared(Keys) ->
    Map =
        case erlang:get(?SHARED_KEY) of
            undefined -> #{};
            M -> M
        end,
    Rest = lists:foldl(
        fun(K, Acc) ->
            case Acc of
                #{K := N} when N > 1 -> Acc#{K := N - 1};
                _ -> maps:remove(K, Acc)
            end
        end,
        Map,
        Keys
    ),
    case map_size(Rest) of
        0 -> erlang:erase(?SHARED_KEY);
        _ -> erlang:put(?SHARED_KEY, Rest)
    end,
    ok.

%% A process holding a key shared may not take another lock: its shared key is
%% not in `held/0`, so neither the order check nor the busy fallback sees it,
%% and a nested take can deadlock against an exclusive waiter on that key.
-spec check_no_shared_holder([binary()]) -> ok.
check_no_shared_holder([]) ->
    ok;
check_no_shared_holder(NewKeys) ->
    case held_shared() of
        [] -> ok;
        Shared -> erlang:error({class_lock_shared_holder, NewKeys, Shared})
    end.

-spec unmark_held([binary()]) -> ok.
unmark_held(Keys) ->
    case maps:without(Keys, held_map()) of
        Empty when map_size(Empty) =:= 0 -> erlang:erase(?HELD_KEY);
        Rest -> erlang:put(?HELD_KEY, Rest)
    end,
    ok.

-doc """
The lock key, and stored-source key, for a class name given as an atom, a
binary or a string: its UTF-8 binary. The one normaliser
(`beamtalk_repl_loader_support:normalize_class_source_key/1` delegates here).
""".
-spec key(binary() | atom() | string()) -> binary().
key(Name) when is_atom(Name) -> atom_to_binary(Name, utf8);
key(Name) when is_binary(Name) -> Name;
key(Name) when is_list(Name) -> unicode:characters_to_binary(Name).

%% Take each of `Wanted` (`{Key, exclusive | shared}`, sorted) only if it is
%% free now; on the first busy one release what was taken and raise.
-spec try_acquire_all([{binary(), exclusive | shared}], [{binary(), exclusive | shared}]) ->
    [{binary(), exclusive | shared}].
try_acquire_all([], Taken) ->
    Taken;
try_acquire_all([{Key, Mode} = Want | Rest], Taken) ->
    Request =
        case Mode of
            exclusive -> try_acquire;
            shared -> try_acquire_shared
        end,
    case gen_server:call(?MODULE, {Request, Key}, infinity) of
        ok ->
            try_acquire_all(Rest, [Want | Taken]);
        busy ->
            lists:foreach(fun release/1, Taken),
            erlang:error({class_lock_busy, Key})
    end.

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

-spec release(binary() | {binary(), exclusive | shared}) -> ok.
release({Key, shared}) ->
    release_request(release_shared, Key);
release({Key, exclusive}) ->
    release(Key);
release(Key) ->
    release_request(release, Key).

-spec release_request(release | release_shared, binary()) -> ok.
release_request(Request, Key) ->
    try
        _ = gen_server:call(?MODULE, {Request, Key}, infinity),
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

-spec add_reader(pid(), #lock{}) -> #lock{}.
add_reader(Pid, #lock{readers = Readers} = L) ->
    case Readers of
        #{Pid := {Mon, D}} -> L#lock{readers = Readers#{Pid := {Mon, D + 1}}};
        _ -> L#lock{readers = Readers#{Pid => {erlang:monitor(process, Pid), 1}}}
    end.

%% True when no process other than `Pid` holds `L` shared.
-spec readers_only(#lock{}, pid()) -> boolean().
readers_only(#lock{readers = Readers}, Pid) ->
    maps:keys(Readers) -- [Pid] =:= [].

-spec grant(pid(), #lock{}) -> #lock{}.
grant(Pid, L) ->
    L#lock{holder = Pid, mon = erlang:monitor(process, Pid), depth = 1}.

-spec queue_waiter(binary(), gen_server:from(), pid(), #lock{}, map()) -> map().
queue_waiter(Key, From, Pid, #lock{waiters = W} = L, Locks) ->
    Locks#{Key := L#lock{waiters = queue:in({From, Pid}, W)}}.

-spec no_live_waiter(queue:queue({gen_server:from(), pid()})) -> boolean().
no_live_waiter(W) ->
    not lists:any(fun({_From, WPid}) -> is_process_alive(WPid) end, queue:to_list(W)).

-spec owns_monitor(#lock{}, reference()) -> boolean().
owns_monitor(#lock{mon = Mon}, Mon) ->
    true;
owns_monitor(#lock{readers = Readers}, Mon) ->
    lists:any(fun({M, _}) -> M =:= Mon end, maps:values(Readers)).

%% `L` has no exclusive holder: give it to the first live waiter once no other
%% process holds it shared, or free the key when nothing holds or waits.
-spec settle(binary(), #lock{}, map()) -> map().
settle(Key, #lock{holder = undefined, waiters = W, readers = Readers} = L, Locks) ->
    case queue:out(W) of
        {empty, _} when map_size(Readers) =:= 0 ->
            maps:remove(Key, Locks);
        {empty, _} ->
            Locks#{Key := L};
        {{value, {From, Pid}}, Rest} ->
            case is_process_alive(Pid) of
                false ->
                    settle(Key, L#lock{waiters = Rest}, Locks);
                true ->
                    case readers_only(L, Pid) of
                        true ->
                            gen_server:reply(From, ok),
                            Locks#{Key => (grant(Pid, L))#lock{waiters = Rest}};
                        false ->
                            Locks#{Key => L}
                    end
            end
    end;
%% A process that took a key shared and then exclusively (an upgrade) has two
%% monitors; whichever DOWN or release comes first leaves a holder behind.
settle(Key, #lock{} = L, Locks) ->
    Locks#{Key => L}.
