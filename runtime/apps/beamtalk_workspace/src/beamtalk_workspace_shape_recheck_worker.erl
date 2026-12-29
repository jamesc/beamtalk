%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_shape_recheck_worker).
-behaviour(gen_server).

%%% **DDD Context:** Workspace Context

-moduledoc """
Single-worker queue for ADR 0105 Phase 2's shape re-check.

`beamtalk_repl_loader_activate:activate_module/3` fires on *every* ordinary
class-body install — far more often than the method-signature path's
`maybe_trigger_recheck/4`, which only runs on an explicit `>>` patch or
removal (see that function's doc). Running its shape re-check
(`beamtalk_repl_loader_recheck:maybe_trigger_shape_recheck/1`, in turn
`beamtalk_recheck:trigger_shape/2`) synchronously on the install's response
path measurably regressed a heavy sequential-reload scenario (the
`repl_protocol` e2e suite): the per-reload caller-cap's up-to-20 compiler
round trips, serialised in front of every subsequent REPL response, was
enough to trip a client-side timeout.

Moving to a bare `spawn/1` per reload fixes *that* regression but trades it
for a subtler one (found in adversarial review): with no cap on concurrently
spawned rechecks, a burst of shape-changing reloads can have many of these
processes hammer `beamtalk_compiler_server` (ADR 0022) at once — the same
single, request-serialising process that also carries the still-synchronous
method-signature recheck and ordinary editor/LSP diagnostic requests. That
does not remove the latency risk, it just relocates it from "this reload's
own response" onto "an unrelated concurrent request sharing the same
compiler port."

This module is the fix for *that*: a single dedicated `gen_server` whose
mailbox **is** the queue. `enqueue/1` is a `cast` — it never blocks the
caller — and the worker runs one re-check to completion before looking at the
next queued message, so at most one shape re-check is ever
mid-flight through the compiler port from this path at a time (the same
order of magnitude as the synchronous method-signature path's own
footprint), no matter how many class-body installs happen back to back.
Shape and alias re-checks drain in order; leaf changes are collected and may
run after later re-checks (see "One sweep for all waiting leaf changes"
below). Nothing here needs to know about backpressure or cancellation because
there is no unbounded fan-out left to bound.

**ADR 0107 Phase A** reuses this same queue for the leaf-change
re-check (`beamtalk_repl_loader_recheck:maybe_trigger_leaf_change_recheck/1`,
enqueued via `enqueue_leaf_change/1`) instead of a second dedicated worker:
`trigger_leaf_change/1` is at least as expensive a compiler-port sweep as a
shape re-check (a whole-image recompile, per its own doc), so it needs the
exact same "at most one in flight" guarantee, and the event that triggers
it (a class gaining its first subclass) is rarer still than an ordinary
shape-changing reload — sharing one mailbox/queue is strictly simpler than
running two independent single-worker queues for two ADR 0105 mechanisms
with the identical contention concern.

## One sweep for all waiting leaf changes

A leaf-change re-check recompiles the whole image, however many superclasses
it is for. So `{leaf_change, _}` only adds its superclasses to the state, and
the sweep runs for all of them once no other message waits (`noreply/1`'s
timeout of 0). Loading a directory of classes queues one leaf change for each
class that gets its first subclass; a sweep for each would keep every other
re-check behind it waiting for minutes.

The sweep reads the image when it runs, so a later one judges the newest
classes. Two things must not overtake it:

* a shape re-check of one of its superclasses: both write the findings of the
  same `{owner, changed class}` origin, and the later one replaces the
  earlier one's. `{recheck, _}` for such a class runs the sweep first.
* `sync/1`, which promises that everything queued before it is done.

## Held back while a sync loads

Between two loads of a sync no message waits, so a sync that loads many new classes got
a sweep after every few of them. Each held the one compiler while the next file waited for
it, and all but the last were for nothing: for 280 test files that was more than a third of
the time (BT-7374). So a sync takes `hold/0` first, and the sweep runs once after `release/1`,
or when the process that holds it ends.

The sync also says which classes it has just compiled, and for which new subclasses. All
files of a sync are compiled against the new version of each other, so those classes were
already checked with these subclasses, and the sweep leaves them out.

## Crash isolation

`beamtalk_repl_loader_recheck:maybe_trigger_shape_recheck_for_class/1` and
`maybe_trigger_leaf_change_recheck_for_class/1` are both already documented
as self-swallowing end-to-end (store read/compute, the `trigger_*/*` call,
and publish are each wrapped in their own `try/catch`), so this worker
should never see an exception escape either call. `handle_cast/2` wraps
both in `try/catch` anyway, defensively: an uncaught crash here would take
down this `gen_server` (permanent restart under `beamtalk_workspace_sup`,
matching every sibling ADR 0105 store), and because a crashed process's
mailbox is discarded on restart, any *other* reloads' rechecks still
queued behind the crashing one would be silently dropped rather than
retried — a plain `try/catch` costs nothing here and avoids ever exercising
that path.

## Session-only, never persisted

The state is only the superclasses that wait for a sweep, and who holds it back — mirrors every other
ADR 0105 store (`beamtalk_workspace_signature_store`,
`beamtalk_workspace_shape_store`, `beamtalk_workspace_findings_store`),
supervised under `beamtalk_workspace_sup`, REPL-mode only (there is no live
class-body reload path in run mode for this to guard).
""".

-include_lib("kernel/include/logger.hrl").

-export([
    start_link/0,
    enqueue/1,
    enqueue_leaf_change/1,
    enqueue_alias_change/1,
    hold/0,
    release/1,
    sync/1
]).

%% gen_server callbacks
-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2, code_change/3]).

%% What a sync has compiled together: the classes, and the superclasses of these.
-type compiled() :: #{classes := [binary()], superclasses := [binary()]}.
-export_type([compiled/0]).

%% The superclasses that wait for a sweep, and who holds it back.
-type state() :: [binary()] | {held, {pid(), reference()}, [binary()]}.

%%====================================================================
%% API
%%====================================================================

-doc "Start the shape re-check worker (one per workspace).".
-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

-doc """
Queue a shape re-check for `Classes` (the same list `activate_module/3`
passes through) and return immediately. See the moduledoc: this is a
`cast`, so the caller never waits on the compiler-port round trips a
genuine shape change triggers, and concurrent `enqueue/1` calls drain
strictly one at a time through this worker's mailbox.
""".
-spec enqueue([map()]) -> ok.
enqueue(Classes) ->
    gen_server:cast(?MODULE, {recheck, Classes}).

-doc """
ADR 0107 Phase A: queue a leaf-change re-check for
`NewlyNonLeafSuperclasses` (the same list
`beamtalk_repl_loader_recheck:superclasses_losing_leaf_status/1` produces) and
return immediately — see the moduledoc's "reuses this same queue" note for
why this shares `enqueue/1`'s worker rather than getting its own.
""".
-spec enqueue_leaf_change([binary()]) -> ok.
enqueue_leaf_change(NewlyNonLeafSuperclasses) ->
    gen_server:cast(?MODULE, {leaf_change, NewlyNonLeafSuperclasses}).

-doc """
ADR 0108 hot-reload re-check trigger: queue an alias-change
re-check for `AliasNameBins` (the redefined alias name, primary first — see
`beamtalk_repl_loader_recheck:maybe_trigger_alias_change_recheck/1`) and return
immediately — reuses this worker's queue for the same reason
`enqueue_leaf_change/1` does: `beamtalk_recheck:trigger_alias_change/1`'s
`diagnostics/3` round trips per candidate would otherwise compete with a
concurrent shape/leaf-change reload's round trips for the same
`beamtalk_compiler_server` mailbox.
""".
-spec enqueue_alias_change([binary()]) -> ok.
enqueue_alias_change(AliasNameBins) ->
    gen_server:cast(?MODULE, {alias_change, AliasNameBins}).

-doc """
Hold the leaf-change sweep back until the calling process calls `release/1` or ends. Does
nothing without a worker (run mode), or while another process holds it. A cast, so that the
caller does not wait for a sweep that runs already.
""".
-spec hold() -> ok.
hold() ->
    gen_server:cast(?MODULE, {hold, self()}).

-doc """
End the `hold/0` of the calling process. The sweep leaves out the classes of `Compiled` when
it is for no other superclass than those in it.
""".
-spec release(compiled()) -> ok.
release(Compiled) ->
    gen_server:cast(?MODULE, {release, self(), Compiled}).

-doc """
Block until every shape/leaf-change/alias-change re-check enqueued before
this call has run to completion, then return `ok`.

A `gen_server:call` is handled in mailbox order behind every `cast` queued
ahead of it, so when this returns, the worker has processed each prior
`enqueue/1`/`enqueue_leaf_change/1`/`enqueue_alias_change/1`, including
the `capture/1` each one performs. `beamtalk_repl_loader:
precheck_class_shape/2` uses this (best-effort, BT-3945) to close the race
where a precheck issued right after `handle_load/3` returned read
`beamtalk_workspace_shape_store:previous/1` before the install's own
asynchronous capture had run and reported `{ok, []}` ("no baseline").

Best-effort contract: callers must tolerate `exit:{noproc, _}` (worker not
started, e.g. run mode has no live class-body reload path) and
`exit:{timeout, _}` (a congested backlog) by falling back to whatever the
store currently holds, exactly as before this call existed. Never call
this from the worker process itself (a `call` to self deadlocks); it is
only for processes outside this `gen_server`, which never re-enters it.

`Timeout` (ms) is explicit (BT-4382): a caller on an interactive path
picks a short bound, rather than inheriting `gen_server:call`'s 5 s
default behind a long re-check backlog.
""".
-spec sync(timeout()) -> ok.
sync(Timeout) ->
    gen_server:call(?MODULE, sync, Timeout).

%%====================================================================
%% gen_server callbacks
%%====================================================================

init([]) ->
    beamtalk_logging_config:set_domain(runtime),
    {ok, []}.

-spec handle_cast(term(), state()) -> {noreply, state()} | {noreply, state(), 0}.
handle_cast({leaf_change, Superclasses}, State) ->
    Pending = pending(State),
    noreply(with_pending(Pending ++ (lists:uniq(Superclasses) -- Pending), State));
handle_cast({hold, Pid}, Pending) when is_list(Pending) ->
    noreply({held, {Pid, monitor(process, Pid)}, Pending});
handle_cast({release, Pid, Compiled}, {held, {Pid, Monitor}, Pending}) ->
    true = demonitor(Monitor, [flush]),
    noreply(sweep(Pending, Compiled));
handle_cast({recheck, Classes}, State) ->
    Pending = pending(State),
    Left =
        case lists:any(fun(Class) -> waits(Class, Pending) end, Classes) of
            true -> with_pending(sweep(Pending), State);
            false -> State
        end,
    try
        beamtalk_repl_loader_recheck:maybe_trigger_shape_recheck(Classes)
    catch
        %% Defensive only — see the moduledoc's "Crash isolation" section.
        %% maybe_trigger_shape_recheck/1 is already self-swallowing, so this
        %% should be unreachable in practice.
        Class:Reason:Stack ->
            ?LOG_WARNING(
                "Shape re-check worker: unexpected crash swallowed (queue continues)",
                #{
                    error_class => Class,
                    reason => Reason,
                    stack => Stack,
                    domain => [beamtalk, runtime]
                }
            )
    end,
    noreply(Left);
handle_cast({alias_change, AliasNameBins}, State) ->
    try
        beamtalk_repl_loader_recheck:maybe_trigger_alias_change_recheck(AliasNameBins)
    catch
        %% Defensive only — see the moduledoc's "Crash isolation" section.
        %% maybe_trigger_alias_change_recheck/1 is already self-swallowing,
        %% so this should be unreachable in practice.
        Class:Reason:Stack ->
            ?LOG_WARNING(
                "Alias-change re-check worker: unexpected crash swallowed (queue continues)",
                #{
                    error_class => Class,
                    reason => Reason,
                    stack => Stack,
                    domain => [beamtalk, runtime]
                }
            )
    end,
    noreply(State);
handle_cast(_Msg, State) ->
    noreply(State).

-spec handle_call(term(), gen_server:from(), state()) ->
    {reply, term(), state()} | {reply, term(), state(), 0}.
handle_call(sync, _From, State) ->
    {reply, ok, with_pending(sweep(pending(State)), State)};
handle_call(_Request, _From, State) ->
    case noreply(State) of
        {noreply, State} -> {reply, {error, unknown_request}, State};
        {noreply, State, 0} -> {reply, {error, unknown_request}, State, 0}
    end.

-spec handle_info(term(), state()) -> {noreply, state()} | {noreply, state(), 0}.
handle_info(timeout, Pending) when is_list(Pending) ->
    {noreply, sweep(Pending)};
handle_info({'DOWN', Monitor, process, Pid, _}, {held, {Pid, Monitor}, Pending}) ->
    noreply(Pending);
handle_info(_Info, State) ->
    noreply(State).

terminate(_Reason, _State) ->
    ok.

code_change(_OldVsn, State, _Extra) ->
    {ok, State}.

%% Whether a sweep for the class of this `{recheck, _}` entry waits. Never raises
%% (the moduledoc's "Crash isolation"): the re-check itself reports a bad entry.
-spec waits(map(), [binary()]) -> boolean().
waits(Class, Pending) ->
    try beamtalk_repl_loader_support:normalize_class_source_key(maps:get(name, Class)) of
        Name -> lists:member(Name, Pending)
    catch
        _:_ -> false
    end.

-spec pending(state()) -> [binary()].
pending({held, _Holder, Pending}) -> Pending;
pending(Pending) -> Pending.

-spec with_pending([binary()], state()) -> state().
with_pending(Pending, {held, Holder, _}) -> {held, Holder, Pending};
with_pending(Pending, _) -> Pending.

%% With superclasses waiting and nobody holding the sweep back, the timeout of 0 makes `gen_server` send
%% `timeout` as soon as the mailbox is empty.
-spec noreply(state()) -> {noreply, state()} | {noreply, state(), 0}.
noreply([]) -> {noreply, []};
noreply({held, _, _} = State) -> {noreply, State};
noreply(Pending) -> {noreply, Pending, 0}.

%% One leaf-change re-check for all of `Superclasses`; answers what waits then.
-spec sweep([binary()]) -> [].
sweep(Superclasses) ->
    sweep(Superclasses, #{classes => [], superclasses => []}).

-spec sweep([binary()], compiled()) -> [].
sweep([], _Compiled) ->
    [];
sweep(Superclasses, #{classes := Classes, superclasses := Known}) ->
    Except =
        case Superclasses -- Known of
            [] -> Classes;
            _ -> []
        end,
    try
        beamtalk_repl_loader_recheck:maybe_trigger_leaf_change_recheck(Superclasses, Except)
    catch
        %% Defensive only — see the moduledoc's "Crash isolation" section.
        %% maybe_trigger_leaf_change_recheck/2 is already self-swallowing, so
        %% this should be unreachable in practice.
        Class:Reason:Stack ->
            ?LOG_WARNING(
                "Leaf-change re-check worker: unexpected crash swallowed (queue continues)",
                #{
                    error_class => Class,
                    reason => Reason,
                    stack => Stack,
                    domain => [beamtalk, runtime]
                }
            )
    end,
    [].
