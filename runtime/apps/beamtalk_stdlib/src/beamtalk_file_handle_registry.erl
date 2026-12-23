%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_file_handle_registry).
-behaviour(gen_server).

%%% **DDD Context:** Object System Context

-moduledoc """
Handle-registry for `File open:mode:`.

`open:mode:` hands the caller a `FileHandle` it must close itself — see
`beamtalk_file:'open:mode:'/2`. Without this registry an unclosed handle
could survive the caller's death, because the descriptor may be opened by a
process other than the caller (the File class gen_server, or a holder process
standing in for a REPL session). This server is the reclamation and
diagnostics substrate: it tracks every outstanding `open:mode:` handle
against an *owner*, and closes an owner's handles when the owner dies.

## Ownership

`beamtalk_file:resolve_owner/0` picks the owner before calling `register/2`,
by one rule that does not depend on boot context or dispatch path:

1. The REPL/workspace session shell pid (survives across eval-worker turns).
2. Otherwise, the calling process's pid — any process, actor or not.

Nothing here is actor-specific: any pid is monitored the same way. An
`undefined` owner — an unowned handle, listed for diagnostics
(`open_handles/0` / `File openHandles`) but reclaimed only by an explicit
`close` or node shutdown — remains accepted for defensiveness, but
`open:mode:` never registers one.

## Lifecycle

Registering a handle against a pid owner arms a monitor on that owner the
first time it appears; further handles from the same owner share it. When
the owner dies, every handle still registered under it is dropped from the
registry and closed (via `beamtalk_file_handle:close_handle/1`, already
idempotent). `unregister/1` (called from `beamtalk_file_handle:close/1` on
every close, whatever opened the handle) removes a handle immediately, so a
closed handle never lingers and a later owner death can never double-close it.

The bookkeeping half of that reclamation is synchronous — the dead owner's
handles are gone from `open_handles/0` the moment the `'DOWN'` is handled —
but the `file:close/1` calls themselves are handed to a transient process.
Each close is a round-trip to that handle's `file_io_server`, and
`register/2`, `unregister/1` and `open_handles/0` are all calls to *this*
process; doing the closes inline would block the registry's mailbox — and so
every concurrent `File open:mode:` / `close` / `openHandles` node-wide — until
one dying owner's descriptors finished closing. See `handle_owner_down/3`. On
a node at its process limit the descriptors stay open until there is room for
that process (BT-6917).

This is a supervised `one_for_one` worker (`beamtalk_runtime_sup`, alongside
`beamtalk_object_watch` — the same monitor-owner/react-to-'DOWN' shape); if it
crashes and restarts, all bookkeeping is lost and every previously-registered
handle becomes untracked (still open, no longer reclaimed on owner death, no
longer listed). Handles opened after the restart are tracked normally.
`terminate/2` logs a warning on an abnormal exit so this loss is at least
observable, rather than a silent regression back to the original leak.

`register/2` and `unregister/1` never let a registry failure (crashed
mid-call, or too slow to reply) propagate out of `open:mode:` / `close` — a
handle that was actually opened or closed must never be lost or turned into a
raised error just because bookkeeping failed; see the `catch exit:_` in each.
""".

-include_lib("kernel/include/logger.hrl").

-export([start_link/0, register/2, unregister/1, open_handles/0]).

%% gen_server callbacks
-export([
    init/1,
    handle_call/3,
    handle_cast/2,
    handle_info/2,
    terminate/2,
    code_change/3
]).

-define(SERVER, ?MODULE).

%% `undefined` is accepted defensively; `beamtalk_file:'open:mode:'/2` always
%% passes a pid (see `beamtalk_file:resolve_owner/0`).
-type owner() :: pid() | undefined.
%% The handle's own atomics state cell (`beamtalk_file_handle:new/3`) — a
%% unique identity per handle instance, already used by the handle itself to
%% track open/closed state.
-type handle_key() :: atomics:atomics_ref().

-record(state, {
    %% HandleKey => {Handle, Owner}
    handles = #{} :: #{handle_key() => {beamtalk_file_handle:t(), owner()}},
    %% Owner pid => set of HandleKeys it owns, for O(1) cleanup on 'DOWN'.
    by_owner = #{} :: #{pid() => #{handle_key() => true}},
    %% Monitor ref => owner pid. One monitor per distinct owner, shared
    %% across every handle it owns.
    monitors = #{} :: #{reference() => pid()}
}).

%%% ============================================================================
%%% Public API
%%% ============================================================================

-doc "Start the handle registry with a registered name.".
-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() ->
    gen_server:start_link({local, ?SERVER}, ?MODULE, [], []).

-doc """
Register an outstanding `FileHandle` against its resolved `Owner`.

`Owner` is a pid (session shell or calling process) or `undefined` (unowned;
accepted defensively). Synchronous: the registration is committed before this returns, so a
handle is never briefly "open but unlisted" between `open:mode:` returning and
a subsequent `File openHandles` call. A no-op returning `ok` when the registry
is not running, malformed (missing the `state` cell `beamtalk_file_handle:new/3`
always sets — never true for a real handle, only a defensive guard), or the
call itself fails (registry crashed or was too slow to reply within the
default timeout) — a bookkeeping failure must never fail the open itself, nor
leak the descriptor the caller was just handed by silently discarding it.
""".
-spec register(beamtalk_file_handle:t(), owner()) -> ok.
register(Handle, Owner) when
    is_map(Handle), is_map_key(state, Handle), Owner =:= undefined orelse is_pid(Owner)
->
    case erlang:whereis(?SERVER) of
        undefined ->
            ok;
        Server ->
            try
                gen_server:call(Server, {register, Handle, Owner})
            catch
                exit:_ -> ok
            end
    end;
register(_Handle, _Owner) ->
    ok.

-doc """
Unregister a `FileHandle`, whatever opened it.

Called from `beamtalk_file_handle:close/1` on every close, so handles never
registered here (from `open:do:` / `open:mode:do:`) simply miss — a harmless
no-op — while a registered handle is dropped immediately, closing the window
where a closed handle could still appear in `open_handles/0` or be
double-closed by a later owner `'DOWN'`. Like `register/2`, never lets a
missing/crashed/slow registry turn a handle that really did close into a
raised error from `close`.
""".
-spec unregister(beamtalk_file_handle:t()) -> ok.
unregister(Handle) when is_map(Handle), is_map_key(state, Handle) ->
    case erlang:whereis(?SERVER) of
        undefined ->
            ok;
        Server ->
            try
                gen_server:call(Server, {unregister, Handle})
            catch
                exit:_ -> ok
            end
    end;
unregister(_Handle) ->
    ok.

-doc """
List every outstanding registered handle as `{Path, Mode, Owner}`.

`Owner` is the session or calling-process pid, `undefined` for an unowned
handle. Backs `File openHandles`. Returns `[]` when the registry is
not running or fails to reply — a diagnostic read must never raise.
""".
-spec open_handles() -> [{binary(), beamtalk_file_handle:mode(), owner()}].
open_handles() ->
    case erlang:whereis(?SERVER) of
        undefined ->
            [];
        Server ->
            try
                gen_server:call(Server, open_handles)
            catch
                exit:_ -> []
            end
    end.

%%% ============================================================================
%%% gen_server callbacks
%%% ============================================================================

init([]) ->
    beamtalk_logging_config:set_domain(stdlib),
    {ok, #state{}}.

handle_call({register, Handle, Owner}, _From, State) ->
    {reply, ok, do_register(Handle, Owner, State)};
handle_call({unregister, Handle}, _From, State) ->
    {reply, ok, do_unregister(Handle, State)};
handle_call(open_handles, _From, State) ->
    {reply, do_open_handles(State), State};
handle_call(_Request, _From, State) ->
    {reply, {error, unknown_request}, State}.

handle_cast(_Msg, State) ->
    {noreply, State}.

handle_info({'DOWN', MonRef, process, Owner, _Reason}, State) ->
    {noreply, handle_owner_down(MonRef, Owner, State)};
handle_info({close_owned_handles, Handles}, State) ->
    ok = close_owned_handles_async(again, Handles),
    {noreply, State};
handle_info(_Info, State) ->
    {noreply, State}.

terminate(Reason, _State) when Reason =:= normal; Reason =:= shutdown ->
    ok;
terminate({shutdown, _}, _State) ->
    ok;
terminate(Reason, #state{handles = Handles}) ->
    %% One_for_one/permanent: the supervisor restarts this process empty.
    %% Every handle tracked here becomes untracked — reachable via `close`,
    %% but no longer reclaimed on its owner's death or listed in
    %% `File openHandles`. Log it: a safety net that fails silently is worse
    %% than one that fails loudly.
    ?LOG_WARNING(
        "beamtalk_file_handle_registry terminating abnormally — losing "
        "ownership/reclamation tracking for outstanding FileHandles",
        #{reason => Reason, tracked_handles => map_size(Handles)}
    ),
    ok.

code_change(_OldVsn, State, _Extra) ->
    {ok, State}.

%%% ============================================================================
%%% Internal functions
%%% ============================================================================

-spec handle_key(beamtalk_file_handle:t()) -> handle_key().
handle_key(Handle) ->
    maps:get(state, Handle).

-spec do_register(beamtalk_file_handle:t(), owner(), #state{}) -> #state{}.
do_register(Handle, Owner, State0) ->
    %% Defensive: register/2 has a single production caller (`open:mode:`,
    %% once per freshly-opened handle) and duplicate registration of the same
    %% handle should not happen — but if it ever did with a *different* Owner,
    %% not clearing the old entry first would leave a stale key in the old
    %% owner's by_owner set, which a later unrelated death would incorrectly
    %% walk. Unregistering first keeps the invariant "each handle key is
    %% indexed under at most one owner" true unconditionally.
    State = do_unregister(Handle, State0),
    do_register_new(Handle, Owner, State).

-spec do_register_new(beamtalk_file_handle:t(), owner(), #state{}) -> #state{}.
do_register_new(Handle, undefined, State) ->
    Key = handle_key(Handle),
    State#state{handles = maps:put(Key, {Handle, undefined}, State#state.handles)};
do_register_new(Handle, Owner, State) when is_pid(Owner) ->
    #state{handles = Handles, by_owner = ByOwner, monitors = Monitors} = State,
    Key = handle_key(Handle),
    Handles1 = maps:put(Key, {Handle, Owner}, Handles),
    {ByOwner1, Monitors1} =
        case maps:find(Owner, ByOwner) of
            {ok, Keys} ->
                {ByOwner#{Owner => Keys#{Key => true}}, Monitors};
            error ->
                %% First handle for this owner: arm its monitor.
                Ref = erlang:monitor(process, Owner),
                {ByOwner#{Owner => #{Key => true}}, Monitors#{Ref => Owner}}
        end,
    State#state{handles = Handles1, by_owner = ByOwner1, monitors = Monitors1}.

-spec do_unregister(beamtalk_file_handle:t(), #state{}) -> #state{}.
do_unregister(Handle, State) ->
    Key = handle_key(Handle),
    case maps:take(Key, State#state.handles) of
        {{_Handle, undefined}, Handles1} ->
            State#state{handles = Handles1};
        {{_Handle, Owner}, Handles1} ->
            {ByOwner1, Monitors1} = drop_owner_key(
                Owner, Key, State#state.by_owner, State#state.monitors
            ),
            State#state{handles = Handles1, by_owner = ByOwner1, monitors = Monitors1};
        error ->
            %% Already unregistered (or never registered) — no-op.
            State
    end.

%% Remove Key from Owner's set, demonitoring and dropping the owner entry
%% entirely once its last handle is gone.
-spec drop_owner_key(pid(), handle_key(), map(), map()) -> {map(), map()}.
drop_owner_key(Owner, Key, ByOwner, Monitors) ->
    case maps:find(Owner, ByOwner) of
        {ok, Keys0} ->
            Keys1 = maps:remove(Key, Keys0),
            case map_size(Keys1) of
                0 -> {maps:remove(Owner, ByOwner), demonitor_owner(Owner, Monitors)};
                _ -> {ByOwner#{Owner => Keys1}, Monitors}
            end;
        error ->
            {ByOwner, Monitors}
    end.

-spec demonitor_owner(pid(), map()) -> map().
demonitor_owner(Owner, Monitors) ->
    maps:filter(
        fun
            (Ref, P) when P =:= Owner ->
                erlang:demonitor(Ref, [flush]),
                false;
            (_Ref, _P) ->
                true
        end,
        Monitors
    ).

%% Reclaim a dead owner's handles: drop the bookkeeping here and now, close the
%% descriptors elsewhere. `file:close/1` on a non-raw descriptor is a
%% round-trip to that handle's `file_io_server` process, so closing inline
%% would hold this gen_server's mailbox — blocking every concurrent register /
%% unregister / open_handles call node-wide — for as long as one dying owner's
%% descriptors take, and indefinitely for a wedged one.
-spec handle_owner_down(reference(), pid(), #state{}) -> #state{}.
handle_owner_down(MonRef, Owner, State) ->
    #state{handles = Handles, by_owner = ByOwner, monitors = Monitors} = State,
    Keys = maps:keys(maps:get(Owner, ByOwner, #{})),
    ok = close_owned_handles_async(first, owned_handles(Keys, Handles)),
    State#state{
        handles = maps:without(Keys, Handles),
        by_owner = maps:remove(Owner, ByOwner),
        monitors = maps:remove(MonRef, Monitors)
    }.

-spec owned_handles([handle_key()], map()) -> [beamtalk_file_handle:t()].
owned_handles(Keys, Handles) ->
    lists:filtermap(
        fun(Key) ->
            case maps:find(Key, Handles) of
                {ok, {Handle, _Owner}} -> {true, Handle};
                error -> false
            end
        end,
        Keys
    ).

%% One transient, unlinked process per dying owner — unlinked so a wedged
%% descriptor can never take the registry down with it, and per-owner so one
%% owner's stuck close does not delay another's reclamation. The handles are
%% already out of the registry's state by the time this runs, so nothing else
%% will reach for them; a concurrent explicit `close` is harmless because
%% `close_handle/1` claims its atomics cell exactly once. With no room for the
%% process the registry gets `{close_owned_handles, Handles}` later and tries again.
-spec close_owned_handles_async(beamtalk_late_spawn:turn(), [beamtalk_file_handle:t()]) -> ok.
close_owned_handles_async(_Try, []) ->
    ok;
close_owned_handles_async(Try, Handles) ->
    Close = fun() -> lists:foreach(fun close_owned_handle/1, Handles) end,
    _ = beamtalk_late_spawn:attempt_or_later(
        Try, fun() -> spawn(Close) end, {close_owned_handles, Handles}
    ),
    ok.

-spec close_owned_handle(beamtalk_file_handle:t()) -> ok.
close_owned_handle(Handle) ->
    %% close_handle/1 is idempotent (atomics exchange) and does not
    %% raise on I/O failure — best-effort reclamation on owner death.
    try
        beamtalk_file_handle:close_handle(Handle)
    catch
        _:_ -> ok
    end,
    ok.

-spec do_open_handles(#state{}) -> [{binary(), beamtalk_file_handle:mode(), owner()}].
do_open_handles(#state{handles = Handles}) ->
    [
        {maps:get(path, Handle), maps:get(mode, Handle), Owner}
     || {Handle, Owner} <- maps:values(Handles)
    ].
