%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_session_table).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Session registry backed by a named ETS table.

Single owner of the `beamtalk_sessions` ETS table.  All create, insert,
delete, and lookup operations go through this module so that:

  * The table atom is not scattered across every op handler.
  * Tests can pre-populate the table via `insert/2` without touching ETS
    internals.
  * The common "resolve session ID → live PID" pattern lives in one place.
""".

-export([
    new/0,
    insert/2,
    delete/1, delete/2,
    delete_pid/1,
    lookup/1,
    lookup_alive/1,
    resolve_pid/2,
    list_alive/0,
    valid_id/1,
    printable_id/1
]).

-define(MAX_ID_BYTES, 128).

-doc """
Create the session ETS table if it does not already exist.
Idempotent — safe to call on supervisor restart or test re-runs.
""".
-spec new() -> ok.
new() ->
    case ets:whereis(beamtalk_sessions) of
        undefined ->
            ets:new(beamtalk_sessions, [named_table, public, {read_concurrency, true}]);
        _ ->
            ok
    end,
    ok.

-doc "Register a session PID under its ID.".
-spec insert(binary(), pid()) -> true.
insert(SessionId, Pid) when is_binary(SessionId), is_pid(Pid) ->
    ets:insert(beamtalk_sessions, {SessionId, Pid}).

-doc "Remove a session from the registry.".
-spec delete(binary()) -> true.
delete(SessionId) when is_binary(SessionId) ->
    ets:delete(beamtalk_sessions, SessionId).

-doc """
Remove a session row only if it still points at `Pid`.

Used by a stopping session shell so it can never remove a row that was
re-registered for the same id by another process. Safe when the table does not
exist (unit tests that start a bare shell).
""".
-spec delete(binary(), pid()) -> ok.
delete(SessionId, Pid) when is_binary(SessionId), is_pid(Pid) ->
    try
        ets:delete_object(beamtalk_sessions, {SessionId, Pid}),
        ok
    catch
        error:badarg -> ok
    end.

-doc "Remove every row that points at `Pid` (when the session id is unknown).".
-spec delete_pid(pid()) -> ok.
delete_pid(Pid) when is_pid(Pid) ->
    try
        ets:match_delete(beamtalk_sessions, {'_', Pid}),
        ok
    catch
        error:badarg -> ok
    end.

-doc """
Look up a session by ID.
Returns `{ok, Pid}` if the entry exists (the process may have died),
or `error` if not found.
""".
-spec lookup(binary()) -> {ok, pid()} | error.
lookup(SessionId) when is_binary(SessionId) ->
    case ets:lookup(beamtalk_sessions, SessionId) of
        [{_, Pid}] -> {ok, Pid};
        [] -> error
    end.

-doc """
Look up a session by ID, returning the PID only if its process is alive.

ADR 0081 Phase 3: the liveness-checked variant of `lookup/1`.  Unlike
`lookup/1` (which can return a dead PID) and `resolve_pid/2` (which substitutes
a default), this returns `{ok, Pid}` only when the registered process is alive,
and `error` for not-found, dead-process, or ETS-unavailable cases.  Used by the
factory `withId/1` primitive so a captured `Session` never carries a dead PID.
""".
-spec lookup_alive(binary()) -> {ok, pid()} | error.
lookup_alive(SessionId) when is_binary(SessionId) ->
    try
        case ets:lookup(beamtalk_sessions, SessionId) of
            [{_, Pid}] when is_pid(Pid) ->
                case is_process_alive(Pid) of
                    true -> {ok, Pid};
                    false -> error
                end;
            _ ->
                error
        end
    catch
        _:_ -> error
    end.

-doc """
Whether `Id` is well-formed as a session id a client may name (BT-5768): a
non-empty binary of at most 128 bytes of letters, digits and `_ - . :`.
Generated ids (`session_<timestamp>_<hex>`) always pass. This is a shape check,
not a lookup: a well-formed id may still be unknown.
""".
-spec valid_id(term()) -> boolean().
valid_id(Id) when is_binary(Id), byte_size(Id) > 0, byte_size(Id) =< ?MAX_ID_BYTES ->
    lists:all(fun id_byte/1, binary_to_list(Id));
valid_id(_) ->
    false.

-doc """
`Id` as JSON-safe text for an error naming it (BT-5768): at most 128 characters
of valid UTF-8, or `<<>>` for anything else. The one place a client-supplied id
is made printable, shared by the WebSocket refusal and the structured error.
""".
-spec printable_id(term()) -> binary().
printable_id(Id) when is_binary(Id) ->
    case unicode:characters_to_binary(Id) of
        Bin when is_binary(Bin) -> string:slice(Bin, 0, ?MAX_ID_BYTES);
        _ -> <<>>
    end;
printable_id(_) ->
    <<>>.

-spec id_byte(byte()) -> boolean().
id_byte(C) when C >= $a, C =< $z -> true;
id_byte(C) when C >= $A, C =< $Z -> true;
id_byte(C) when C >= $0, C =< $9 -> true;
id_byte(C) -> lists:member(C, "_-.:").

-doc """
Every registered session whose process is alive, as `{SessionId, Pid}` sorted
by id (BT-5807).

These are exactly the ids `lookup_alive/1`, `resume`, `close` with a `session`
field and `Session withId:` can act on, so the `sessions` op lists this set and
nothing else. Returns `[]` when the table does not exist.
""".
-spec list_alive() -> [{binary(), pid()}].
list_alive() ->
    try
        lists:sort([
            {Id, Pid}
         || {Id, Pid} <- ets:tab2list(beamtalk_sessions), is_pid(Pid), is_process_alive(Pid)
        ])
    catch
        error:badarg -> []
    end.

-doc """
Resolve a session ID to a live PID, falling back to `Default`.

If `IdOrUndefined` is `undefined`, returns `Default` unchanged.
If the session is found and its process is alive, returns that PID.
Otherwise (not found, dead process, ETS unavailable) returns `Default`.
""".
-spec resolve_pid(binary() | undefined, pid()) -> pid().
resolve_pid(undefined, Default) ->
    Default;
resolve_pid(SessionId, Default) when is_binary(SessionId) ->
    try
        case ets:lookup(beamtalk_sessions, SessionId) of
            [{_, Pid}] when is_pid(Pid) ->
                case is_process_alive(Pid) of
                    true -> Pid;
                    false -> Default
                end;
            _ ->
                Default
        end
    catch
        _:_ -> Default
    end.
