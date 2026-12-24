%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_session).

%%% **DDD Context:** Object System Context

-moduledoc """
Session-context and group-leader seeding for class-method dispatch.

A class method such as `Session current` or `Workspace currentSession` reads the
caller's session keys (`beamtalk_session_pid`, `beamtalk_session_id`,
`beamtalk_session_meta`, `beamtalk_entry_group_leader`) from the process
dictionary, but a constructor can run in another process than its caller. These
functions mirror the caller's context into the process that runs the method for the
caller, the class's constructor owner
(`beamtalk_constructor_owner`, ADR 0167 §4).

* `with_caller/3` runs a fun with the caller's context and pid mirrored: what the
  owner uses.
* `caller_context/0` is the context a constructor's caller sends.
* `seed_session_context_from/1` seeds from the context carried in the
  message, adopts the entry group leader and returns a closure that restores the previous
  values.

They mutate the process dictionary and group leader of `self()`, so they must
only be called from the process that runs the method.
""".

-export([
    with_caller/3,
    caller_context/0,
    dispatch_caller_pid/0,
    dispatch_caller_pid/1,
    seed_session_context_from/1
]).

-type context() ::
    {pid() | undefined, binary() | undefined, map() | undefined, pid() | undefined}.
-export_type([context/0]).

-doc """
Run `Fun` with the session context `Context` and the pid of the caller mirrored into this
process, and restore what was there, also when `Fun` raises: a later call from another
session never sees a stale context.

The pid (`dispatch_caller_pid/0`) lets `File open:mode:` name the calling actor as the owner
of a handle when there is no session (tier 2 of its rule). `Context` can be any term: one that
is not recognised seeds nothing.
""".
-spec with_caller(pid() | undefined, context() | term(), fun(() -> T)) -> T.
with_caller(CallerPid, Context, Fun) ->
    Restore = seed_session_context_from(Context),
    PrevCaller = put(beamtalk_dispatch_caller_pid, CallerPid),
    try
        Fun()
    after
        restore_dict_key(beamtalk_dispatch_caller_pid, PrevCaller),
        Restore()
    end.

-doc """
The caller's pid that `with_caller/3` mirrored for the call this process is answering, or
`undefined` outside one (or on a path that reaches a class method another way: a self-send,
`perform:`, a method that runs in the caller).

Consumers use this rather than the process-dictionary key, so that the coupling between
writer and reader is visible to xref.
""".
-spec dispatch_caller_pid() -> pid() | undefined.
dispatch_caller_pid() ->
    case get(beamtalk_dispatch_caller_pid) of
        Pid when is_pid(Pid) -> Pid;
        _ -> undefined
    end.

-doc "`dispatch_caller_pid/0` as the local process `Pid` would answer it.".
-spec dispatch_caller_pid(pid()) -> pid() | undefined.
dispatch_caller_pid(Pid) ->
    case erlang:process_info(Pid, {dictionary, beamtalk_dispatch_caller_pid}) of
        {_, Caller} when is_pid(Caller) -> Caller;
        _ -> undefined
    end.

-doc """
The context a constructor's caller sends to the constructor owner: this process's session
context (`beamtalk_class_dispatch:local_session_context/0`), with its own group leader as the
sink when no entry group leader is set, so what the constructor prints goes where it would
if the constructor ran here.
""".
-spec caller_context() -> context().
caller_context() ->
    case beamtalk_class_dispatch:local_session_context() of
        {SessionPid, SessionId, Meta, undefined} -> {SessionPid, SessionId, Meta, group_leader()};
        Context -> Context
    end.

-doc """
Seed this process (a constructor owner) with a session context passed explicitly in the
constructor's message, returning a zero-arity restore closure.

ADR 0081: factory class methods like `Session current` /
`Workspace currentSession` read `beamtalk_session_pid` / `beamtalk_session_id` /
`beamtalk_session_meta` from the process dictionary. Class-method dispatch hops
from the eval worker to this gen_server, so the worker now sends its context
keys in the message tuple (`beamtalk_class_dispatch:local_session_context/0`)
rather than having us copy its entire dictionary via `process_info/2`. We
`put/2` them locally and restore the previous values (or erase) on the way out.

The 4-tuple shape adds the *entry group leader* — the IO sink a
connected `beamtalk run … --connect` dispatch streams its `Console` output to.
This gen_server is long-lived, so it inherited the node's group leader at spawn
and a class method's `Console` writes miss the dispatching session's IO capture
entirely. Adopting the caller's sink for the duration of the call fixes that;
`gen_server` serialises calls, so a concurrent call from another session queues
behind this one and adopts *its own* caller's sink rather than seeing ours. The
key is only ever set by the `run-entry` op, so every other dispatch path keeps
the group leader it has today.

The 3-tuple shape carries the origin metadata (`Meta`) so `Session current kind`
reports the real client surface. The 3- and 2-tuple clauses remain for in-flight
messages sent by a pre-upgrade caller across a hot-code reload (no metadata →
`Session current` falls back to `kind => unknown`); both delegate to the 4-tuple
clause with the missing fields as `undefined`, so every clause manages the same
key set as a unit and no stale value from a previous call can leak into this one.
""".
-spec seed_session_context_from(
    {pid() | undefined, binary() | undefined, map() | undefined, pid() | undefined}
    | {pid() | undefined, binary() | undefined, map() | undefined}
    | {pid() | undefined, binary() | undefined}
    | term()
) -> fun(() -> ok).
seed_session_context_from({SessionPid, SessionId, SessionMeta, EntryGroupLeader} = Ctx) ->
    case session_context_unchanged(Ctx) of
        true ->
            %% BT-4771: the process already holds exactly this context, so the
            %% put/restore pair would write back what is there. A pid sink is
            %% excluded (see `session_context_unchanged/1`).
            fun() -> ok end;
        false ->
            seed_session_context_changed(
                SessionPid, SessionId, SessionMeta, EntryGroupLeader
            )
    end;
seed_session_context_from({SessionPid, SessionId, SessionMeta}) ->
    seed_session_context_from({SessionPid, SessionId, SessionMeta, undefined});
seed_session_context_from({SessionPid, SessionId}) ->
    %% A 2-tuple context carries no metadata, so clear any leftover `meta` for
    %% the duration of this call (and restore it after). Managing all the keys
    %% as a unit means `Session current kind` inside this call can never read a
    %% stale other-session's metadata, regardless of what ran before.
    seed_session_context_from({SessionPid, SessionId, undefined, undefined});
seed_session_context_from(_Other) ->
    %% Unrecognised context shape: seed nothing rather than crash the call.
    fun() -> ok end.

%% True when the process dictionary already holds exactly `Ctx`. Readers use
%% `get/1`, so an absent key and one holding `undefined` are the same. An
%% entry group leader that is a pid is never "unchanged": adopting it also
%% depends on the live group leader and the sink's liveness, so that path
%% always runs in full.
-spec session_context_unchanged(
    {pid() | undefined, term(), term(), term()}
) -> boolean().
session_context_unchanged({SessionPid, SessionId, SessionMeta, EntryGroupLeader}) ->
    not is_pid(EntryGroupLeader) andalso
        get(beamtalk_session_pid) =:= SessionPid andalso
        get(beamtalk_session_id) =:= SessionId andalso
        get(beamtalk_session_meta) =:= SessionMeta andalso
        get(beamtalk_entry_group_leader) =:= EntryGroupLeader.

-spec seed_session_context_changed(term(), term(), term(), term()) -> fun(() -> ok).
seed_session_context_changed(SessionPid, SessionId, SessionMeta, EntryGroupLeader) ->
    PrevPid = put(beamtalk_session_pid, SessionPid),
    PrevId = put(beamtalk_session_id, SessionId),
    PrevMeta = put(beamtalk_session_meta, SessionMeta),
    %% Keep the key in the dictionary as well as adopting the sink, so
    %% a nested class-method call made from inside this one re-emits it via
    %% `beamtalk_class_dispatch:local_session_context/0` and keeps streaming.
    PrevEntryGl = put(beamtalk_entry_group_leader, EntryGroupLeader),
    RestoreGroupLeader = adopt_entry_group_leader(EntryGroupLeader),
    fun() ->
        RestoreGroupLeader(),
        restore_dict_key(beamtalk_session_pid, PrevPid),
        restore_dict_key(beamtalk_session_id, PrevId),
        restore_dict_key(beamtalk_session_meta, PrevMeta),
        restore_dict_key(beamtalk_entry_group_leader, PrevEntryGl),
        ok
    end.

-doc """
Adopt `EntryGroupLeader` as this process's group leader for the duration of one
class-method call, returning a zero-arity closure that restores the
previous one.

A no-op — returning a no-op closure — unless the caller passed a live local pid
that differs from the group leader we already have. The liveness check matters:
`group_leader/2` happily accepts a dead pid, and a method that then writes to
`standard_io` blocks until the io call gives up, so a client that disconnected
mid-dispatch would turn every `Console` write in the entry into an error. Falling
back to the group leader we already have loses the (undeliverable) output
instead. `group_leader/2` still raises `badarg` for a non-local pid and the sink
can exit between the check and the swap, so both the swap and the restore are
wrapped: losing the output sink must never crash this process.
""".
-spec adopt_entry_group_leader(pid() | undefined | term()) -> fun(() -> ok).
adopt_entry_group_leader(EntryGroupLeader) when
    is_pid(EntryGroupLeader), node(EntryGroupLeader) =:= node()
->
    Previous = group_leader(),
    Adopt =
        EntryGroupLeader =/= Previous andalso
            is_process_alive(EntryGroupLeader) andalso
            set_group_leader(EntryGroupLeader),
    case Adopt of
        true ->
            fun() ->
                _ = set_group_leader(Previous),
                ok
            end;
        false ->
            fun() -> ok end
    end;
adopt_entry_group_leader(_Other) ->
    fun() -> ok end.

%% Point this process's group leader at `Pid`, reporting whether it took effect.
%% `false` (rather than a crash) when `group_leader/2` rejects `Pid` — the same
%% defensive shape `beamtalk_io_capture:stop/1` uses when resetting inherited
%% group leaders.
-spec set_group_leader(pid()) -> boolean().
set_group_leader(Pid) ->
    try
        group_leader(Pid, self())
    catch
        error:badarg -> false
    end.

%% Restore a process-dictionary key to its previous value, or erase it if it had
%% none. `put/2` returns `undefined` for a key that was unset, which is exactly
%% the value we erase back to.
-spec restore_dict_key(atom(), term()) -> ok.
restore_dict_key(Key, undefined) ->
    erase(Key),
    ok;
restore_dict_key(Key, Prev) ->
    put(Key, Prev),
    ok.
