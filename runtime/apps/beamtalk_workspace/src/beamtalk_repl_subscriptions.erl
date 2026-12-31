%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_subscriptions).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Stable subscription facade for the workspace live push streams (ADR
0017 Phase 3).

The curated op layer (`beamtalk_repl_ops`) covers request/response ops, but the
workspace also pushes **live streams** — Transcript output, actor lifecycle,
class loads, bindings changes, flush completions, and reload-induced
re-check outcomes (ADR 0105). Previously those were
wired only inside `beamtalk_ws_handler`, which called each underlying event
module (`TranscriptStream >> subscribe:`, the actor registry's subscribe,
…) directly. A dist-attached client (Phoenix LiveView, runtime-attached LSP)
had no stable surface and would otherwise cast `{subscribe, self()}` tuples at
the gen_servers — coupling to internal message shapes.

This module is that stable surface: one place that names the streams and owns
the subscribe/unsubscribe calls. The **calling process** (or an explicit pid)
becomes the subscriber, so over Erlang distribution a LiveView process subscribes
its own location-transparent pid and receives the push messages natively.

## Substrate: SystemAnnouncer (ADR 0093)

The actor/class/bindings/flush streams ride the typed Announcements bus
(`SystemAnnouncer`). The facade registers the subscriber pid on the bus
(`beamtalk_announcements:subscribe/4`) against each stream's announcement
class(es) with an **inert handler term** (`?PUSH_HANDLER`); the bus delivers the
native announcement message to the subscriber's mailbox (the inert-handler branch
of `dispatch_one_veneer/5`). The bespoke per-stream gen_servers
(`beamtalk_class_events` / `beamtalk_bindings_events` / `beamtalk_flush_events`
and the actor registry's lifecycle casts) have been retired. The
`transcript` stream is *not* on the bus — it is line-rate and stays on
`TranscriptStream` (ADR 0093 §5).

`beamtalk_repl_subscriptions` is the only sanctioned entry point (and the future
ADR 0091 RBAC seam): clients never call `beamtalk_announcements:subscribe/4`
themselves. pg plays no role — membership is the bus's workspace-local ETS table
and remote delivery is via explicit-pid registration (ADR 0093, later
corrected to workspace-local scope).

## Stream → announcement class → push message

| Stream | Announcement class(es) | Native push message to the subscriber |
|--------|------------------------|---------------------------------------|
| `transcript` | _(bespoke, not on the bus)_ | `{transcript_output, Text :: binary()}` |
| `actors` | `ActorSpawned`, `ActorStopped` | `{beamtalk_announcement, SubRef, Class, Handler, Event}` |
| `classes` | `ClassLoaded`, `ClassRemoved`, `ChangeLogChanged` (BT-6951), `ApplicationChanged` (BT-7373), `NativeModuleLoaded` (BT-7473) | `{beamtalk_announcement, SubRef, Class, Handler, Event}` |
| `bindings` | `BindingChanged` | `{beamtalk_announcement, SubRef, 'BindingChanged', Handler, Event}` |
| `flush` | `FlushCompleted` | `{beamtalk_announcement, SubRef, 'FlushCompleted', Handler, Event}` |
| `reload_check` | `ReloadCheckCompleted`, `ShapeReloadFindingsCompleted` (ADR 0123 §4, BT-3538) | `{beamtalk_announcement, SubRef, 'ReloadCheckCompleted' \| 'ShapeReloadFindingsCompleted', Handler, Event}` |

`Class` is the *announced* class atom; `Event` is the typed announcement payload
(a tagged map, e.g. `#{'$beamtalk_class' => 'ActorSpawned', actorClass => …,
pid => …}`). `Handler` is the inert `?PUSH_HANDLER` term and carries no meaning
for these consumers — they discriminate on the class atom. The browser edge
re-encodes these to JSON push frames in `beamtalk_ws_handler`.

## Subscribing on behalf of a remote pid (Attach topology)

The `subscribe/1` / `subscribe_all/0` forms register `self()`, which is correct
when the caller *is* the long-lived consumer (the WebSocket handler runs on the
workspace node, so `self()` is the handler pid). A **dist-attached** client
(Phoenix LiveView) cannot use those forms over `rpc:call/4`: the RPC
proxy spawned on the workspace node would become the (short-lived) subscriber
instead of the LiveView pid. The `subscribe/2` / `subscribe_all/1` forms take an
**explicit subscriber pid**: a LiveView passes its own location-transparent pid
and the bus pushes messages to it directly over distribution.

## Reconnect contract (D5)

No replay. A dist-attached subscriber's rows are pruned by the bus's cross-node
monitor on disconnect (up to ~`net_ticktime` lag), and the client **re-subscribes
on reconnect** — the same rule `beamtalk_object_watch` documents for its per-object
stream.

## Ordering contract (D6)

Dispatch is caller-side (per-announcer), so there is **no cross-announcer ordering
guarantee** — weaker than the retired serialised gen_servers. This is acceptable:
every consumer of these streams is refresh-trigger driven.

## Logs stream (BT-5206)

`subscribe-logs` / `unsubscribe-logs` stream OTP logger events to one WebSocket
client. It is a diagnostic stream with a *level* and a bounded mailbox, not one of
the `stream()` values `subscribe_all/0` covers, and only the WebSocket transport
has it (LiveView has no log pane). `subscribe_logs/1` / `unsubscribe_logs/0` name
it here, so the WebSocket handler reaches every push stream through this module
and not `beamtalk_ws_log_handler` directly. Like `subscribe/1` they act for the
calling process.

## Per-object change subscriptions (ADR 0095 §5)

The streams above are *system-wide* (every transcript line, every class load).
The **live Inspector** (Cockpit Phase 3) needs a narrower, *per-object* stream: a
pane watching one actor's pid wants `{object_changed, Pid, ChangedSlots}` only
for that actor. Because it is parameterised by a target pid it does not fit the
`stream()` enum; `subscribe_object/2` / `unsubscribe_object/2` take the watched
actor pid **and** an explicit subscriber pid (the same dist-attach explicit-pid
form `subscribe/2` uses). It is opt-in — an actor only *publishes* while watched,
so an unwatched actor's dispatch pays just a single message-free `ets:member/2`
membership read and never builds or sends an event (see `beamtalk_object_watch`).

## References

* `docs/development/repl-op-term-contract.md` — the op + subscription contract.
* `docs/research/phoenix-topology-spike.md` — "One genuine gap: push-stream
  subscription".
* ADR 0017 Phase 3 (Browser Connectivity).
""".

-export([
    streams/0,
    subscribe/1,
    subscribe/2,
    unsubscribe/1,
    unsubscribe/2,
    subscribe_all/0,
    subscribe_all/1,
    unsubscribe_all/0,
    unsubscribe_all/1,
    subscribe_object/2,
    unsubscribe_object/2,
    subscribe_crashes/1,
    subscribe_test_runs/1,
    subscribe_logs/1,
    unsubscribe_logs/0
]).

%% Inert handler term registered for every workspace push-stream subscriber on the
%% SystemAnnouncer bus. `beamtalk_announcements` recognises it as a
%% non-runnable handler and delivers the native `{beamtalk_announcement, …}`
%% message to the subscriber's mailbox instead of trying to run it.
-define(PUSH_HANDLER, repl_push_subscription).

-type stream() :: transcript | actors | classes | bindings | flush | reload_check.

-export_type([stream/0]).

-doc "The ordered list of live push streams a client can subscribe to.".
-spec streams() -> [stream()].
streams() ->
    [transcript, actors, classes, bindings, flush, reload_check].

-doc """
Subscribe the calling process to a single live push stream. The subscriber
receives the stream's push messages (see the module doc table).
""".
-spec subscribe(stream()) -> ok.
subscribe(transcript) ->
    transcript_subscribe(self());
subscribe(Stream) ->
    subscribe_bus(Stream, self()).

-doc "Unsubscribe the calling process from a single live push stream.".
-spec unsubscribe(stream()) -> ok.
unsubscribe(transcript) ->
    transcript_unsubscribe(self());
unsubscribe(Stream) ->
    unsubscribe_bus(Stream, self()).

-doc """
Subscribe the calling process to every live push stream. Used by the WebSocket
handler on connect/resume, and the one call a dist-attached client makes to
mirror the browser's live surface.
""".
-spec subscribe_all() -> ok.
subscribe_all() ->
    lists:foreach(fun subscribe/1, streams()).

-doc "Unsubscribe the calling process from every live push stream.".
-spec unsubscribe_all() -> ok.
unsubscribe_all() ->
    lists:foreach(fun unsubscribe/1, streams()).

-doc """
Subscribe an explicit `Pid` to a single live push stream. Used by dist-attached
clients (Phoenix LiveView, Attach topology) that call this over `rpc:call/4` and
must register their own location-transparent pid rather than the short-lived RPC
proxy. The registered pid receives the stream's push messages (see the module
doc table).
""".
-spec subscribe(stream(), pid()) -> ok.
subscribe(transcript, Pid) when is_pid(Pid) ->
    transcript_subscribe(Pid);
subscribe(Stream, Pid) when is_pid(Pid) ->
    subscribe_bus(Stream, Pid).

-doc "Unsubscribe an explicit `Pid` from a single live push stream.".
-spec unsubscribe(stream(), pid()) -> ok.
unsubscribe(transcript, Pid) when is_pid(Pid) ->
    transcript_unsubscribe(Pid);
unsubscribe(Stream, Pid) when is_pid(Pid) ->
    unsubscribe_bus(Stream, Pid).

-doc """
Subscribe an explicit `Pid` to every live push stream. The one call a
dist-attached client makes over RPC to mirror the browser's live surface with
its own pid as the subscriber.
""".
-spec subscribe_all(pid()) -> ok.
subscribe_all(Pid) when is_pid(Pid) ->
    lists:foreach(fun(Stream) -> subscribe(Stream, Pid) end, streams()).

-doc "Unsubscribe an explicit `Pid` from every live push stream.".
-spec unsubscribe_all(pid()) -> ok.
unsubscribe_all(Pid) when is_pid(Pid) ->
    lists:foreach(fun(Stream) -> unsubscribe(Stream, Pid) end, streams()).

%%====================================================================
%% Internal — SystemAnnouncer bus registration
%%====================================================================

-doc """
The announcement class(es) a bus-backed stream subscribes to. A stream
that fans into more than one class (`actors`, `classes`) registers one
subscription per class so each announced event reaches the subscriber.
""".
-spec announcement_classes(actors | classes | bindings | flush | reload_check) -> [atom(), ...].
announcement_classes(actors) ->
    ['ActorSpawned', 'ActorStopped'];
%% 'ChangeLogChanged' comes once a write to the ChangeLog can be read. 'ClassLoaded' comes before
%% the entry of the same edit, so it is not the time to read the ChangeLog (BT-6951).
%% 'ApplicationChanged' comes when the project's application has started, or has not
%% (`beamtalk_workspace_application`). 'NativeModuleLoaded' comes when an Erlang module of the
%% project was loaded with other code than before (`beamtalk_workspace_native_build`). They are
%% for the tooling only, and so have no `Announcement` class.
announcement_classes(classes) ->
    [
        'ClassLoaded',
        'ClassRemoved',
        'ChangeLogChanged',
        'ApplicationChanged',
        'NativeModuleLoaded'
    ];
announcement_classes(bindings) ->
    ['BindingChanged'];
announcement_classes(flush) ->
    ['FlushCompleted'];
%% ADR 0123 §4 (BT-3538): 'ShapeReloadFindingsCompleted' rides the same
%% `reload_check` stream as 'ReloadCheckCompleted' — a distinct announcement
%% class (a different finding schema; see
%% `beamtalk_repl_loader_recheck:publish_reload_findings/2`'s doc), not a second
%% subscription a client would have to know to ask for separately.
announcement_classes(reload_check) ->
    ['ReloadCheckCompleted', 'ShapeReloadFindingsCompleted'].

-doc """
Register `Pid` on the SystemAnnouncer bus for every announcement class of
`Stream`, with the inert `?PUSH_HANDLER` term so the bus delivers the native
`{beamtalk_announcement, …}` message to `Pid`'s mailbox.

Idempotent per pid+class: each class is detached (`system_unsubscribe/2`) before
re-subscribing, so a LiveView that re-mounts within `net_ticktime` of a
disconnect — before the bus monitor-prunes its old rows — does not accumulate
duplicate subscriptions (which would deliver the same event twice).

Tolerant of a momentarily-unavailable bus: registration is a `gen_server:call`
to `beamtalk_announcements`, and this is on the WebSocket connect path
(`subscribe_all/0` runs as the handler authenticates). A `noproc`/timeout/error
there must **never** crash the connect — that would fail the workspace's WS health
check — so a missing bus is skipped (the consumer simply gets no pushes until it
re-subscribes) and any mid-call failure is swallowed. This restores the
crash-immunity the legacy `gen_server:cast` channels had.
""".
-spec subscribe_bus(actors | classes | bindings | flush | reload_check, pid()) -> ok.
subscribe_bus(Stream, Pid) ->
    case whereis(beamtalk_announcements) of
        undefined ->
            ok;
        _ ->
            lists:foreach(
                fun(Class) ->
                    try
                        beamtalk_announcements:system_unsubscribe(Class, Pid),
                        beamtalk_announcements:subscribe(Class, Pid, ?PUSH_HANDLER, false)
                    of
                        _ -> ok
                    catch
                        _:_ -> ok
                    end
                end,
                announcement_classes(Stream)
            )
    end.

-doc "Remove `Pid`'s bus subscriptions for every announcement class of `Stream`.".
-spec unsubscribe_bus(actors | classes | bindings | flush | reload_check, pid()) -> ok.
unsubscribe_bus(Stream, Pid) ->
    lists:foreach(
        fun(Class) ->
            try beamtalk_announcements:system_unsubscribe(Class, Pid) of
                _ -> ok
            catch
                _:_ -> ok
            end
        end,
        announcement_classes(Stream)
    ).

-doc """
Subscribe `Subscriber` to committed state-change events on a single actor
`ActorPid` (ADR 0095 §5). The subscriber receives
`{object_changed, ActorPid, ChangedSlots}` after each state write on the actor.

Parameterised by the watched pid (unlike the system-wide streams), so it takes
both pids explicitly; the LiveView passes its own location-transparent pid as
`Subscriber` over `rpc:call/4`. Delegates to the runtime `beamtalk_object_watch`
server, which keys the opt-in (only watched actors publish).
""".
-spec subscribe_object(pid(), pid()) -> ok.
subscribe_object(ActorPid, Subscriber) when is_pid(ActorPid), is_pid(Subscriber) ->
    beamtalk_object_watch:subscribe(ActorPid, Subscriber).

-doc "Unsubscribe `Subscriber` from state-change events on the actor `ActorPid`.".
-spec unsubscribe_object(pid(), pid()) -> ok.
unsubscribe_object(ActorPid, Subscriber) when is_pid(ActorPid), is_pid(Subscriber) ->
    beamtalk_object_watch:unsubscribe(ActorPid, Subscriber).

-doc """
Tell `Subscriber` when an actor has crashed (BT-7386): it gets the message
`beamtalk_crashes_changed`, at most about once a second, and reads the list again with
`beamtalk_repl_ops:crashes/0`. A subscription can be lost without a message:
`beamtalk_workspace_crashes:subscribe/1` says when to subscribe again. Only for the IDE's front, so it is
not one of `streams/0`, which a client of the REPL's protocol can ask for.
""".
-spec subscribe_crashes(pid()) -> ok.
subscribe_crashes(Subscriber) when is_pid(Subscriber) ->
    beamtalk_workspace_crashes:subscribe(Subscriber).

-doc """
Tell `Subscriber` when a test run of the workspace starts, whoever started it (BT-7497): it gets
`{beamtalk_test_run_started, Number}` and asks for the run with the op `test-runs`. Only for the IDE's
front, as `subscribe_crashes/1` is.
""".
-spec subscribe_test_runs(pid()) -> ok.
subscribe_test_runs(Subscriber) when is_pid(Subscriber) ->
    beamtalk_workspace_test_runs:subscribe(Subscriber).

-doc """
Subscribe the calling process to live log events at `Level` (an OTP logger
level; `debug` is everything). A repeat call from the same process only changes
the level. The WebSocket handler's `subscribe-logs` op.
""".
-spec subscribe_logs(logger:level()) -> ok.
subscribe_logs(Level) when is_atom(Level) ->
    beamtalk_ws_log_handler:subscribe(Level).

-doc """
Unsubscribe the calling process from log events. Idempotent: a process that was
never subscribed is unaffected. Called on `unsubscribe-logs` and on every WebSocket
exit path.
""".
-spec unsubscribe_logs() -> ok.
unsubscribe_logs() ->
    beamtalk_ws_log_handler:unsubscribe().

%% The Transcript stream is a Beamtalk actor registered as `'Transcript'`;
%% subscribing is a send of `subscribe:` with the subscriber's pid (the actor
%% cannot see its caller). A stream that is not running is a no-op, as before.
-spec transcript_subscribe(pid()) -> ok.
transcript_subscribe(Pid) ->
    transcript_send('subscribe:', Pid).

-spec transcript_unsubscribe(pid()) -> ok.
transcript_unsubscribe(Pid) ->
    transcript_send('unsubscribe:', Pid).

-spec transcript_send(atom(), pid()) -> ok.
transcript_send(Selector, Pid) ->
    %% Fire-and-forget, as the old cast was: a handler connecting during an
    %% output burst must not wait behind the stream's mailbox. The stream must
    %% be the workspace's TranscriptStream (not a user actor registered as
    %% `#Transcript`); a stream that is down is a no-op.
    case beamtalk_transcript_facade:stream() of
        {ok, Stream} -> beamtalk_actor:cast_send(Stream, Selector, [Pid]);
        none -> ok
    end.
