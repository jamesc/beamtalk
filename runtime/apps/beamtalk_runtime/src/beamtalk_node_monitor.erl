%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_node_monitor).
-behaviour(gen_server).

%%% **DDD Context:** Runtime Context

-moduledoc """
Cluster membership events (ADR 0126 §8, Phase 1).

Subscribes to `net_kernel:monitor_nodes(true, [nodedown_reason])` and
re-announces each membership change on `SystemAnnouncer current` as a typed
`NodeUp` / `NodeDown` announcement, so node up/down is observable through the
ordinary announcement substrate instead of a per-caller `monitor_node/2` or a
per-node process.

Only **visible** nodes announce: `monitor_nodes/2` without a `node_type`
option reports visible nodes only, so hidden (tooling) nodes never produce an
event (§8, §9 item 5). The local node's own `nodeup` — delivered when this VM
becomes distributed after the monitor started (e.g. `net_kernel:start/1` at
runtime) — is not a membership change and is dropped.

Starting on a non-distributed node is fine: node monitoring is handled by the
VM, not by `net_kernel`, so the subscription is taken at boot and simply
starts delivering once distribution comes up.

Announcements stay node-local (ADR 0093): each node announces its own view
of membership.

## Shape-version skew (ADR 0126 §5.3, Phase 4)

Alongside membership, this module makes shape-version skew between
connected nodes visible *proactively* — an early-warning `NodeShapeSkew`
announcement — rather than only discovered reactively when a wire send
actually fails on it (the strict per-envelope version check, `shape_version_ahead`
etc., is Phase 3b/BT-3601's safety net and is untouched here). It never
gates a connection: refusing on skew would make ADR 0125's rolling-upgrade
procedure impossible.

Two triggers, both funnelled through `check_shape_skew_on_connect/3` /
`check_shape_skew_on_reload/4`:

- **Connect** (`nodeup`, alongside the `NodeUp` announcement above, and
  again on the peer's `hello`, below): fetch
  the peer's full manifest via `erpc` (`beamtalk_node:remote_shape_manifest/1`
  — the same helper `Node>>shapeManifest` uses) and compare every class this
  node also has, via `beamtalk_release:shape_manifest/0` — the exact BT-3575
  projection, never re-derived.
- **Reload**: this module also subscribes to `ClassLoaded` and
  `ClassRemoved` (the handler fun forwards each to this process as an
  ordinary message, matching the `nodeup`/`nodedown` handling above). A
  changed class joins a `pending` set in each currently-connected visible
  peer's entry. A short timer (`?RELOAD_COALESCE_MS`, pushed back by each
  further change up to `?RELOAD_COALESCE_MAX_MS`) then starts one **reload
  round** per peer, which re-queries that peer's entries for *those
  classes* in a single `erpc` (`beamtalk_release_shapes:class_shape_entry/1`,
  the same per-class primitive `shape_manifest/0` folds over) and announces
  any result that changed (BT-5729). A bulk load therefore costs one round
  trip per peer, not one per class. A peer runs one round at a time;
  changes that arrive meanwhile wait for the next.

The pending set records only *which* classes to re-check, not how they
changed: `ClassRemoved` and a following `ClassLoaded` come from separate
announcement processes and can arrive in either order, so the round
re-reads each class (`local_class_state/1`). A class confirmed gone from
this node (no process and no registry row), or one the peer confirms it no
longer has, is no longer shared and cannot be skewed: any result the tally
holds for it is cleared (`classes_unshared`). When it is gone from this
node, the peer is told too (`peer_class_checked` with `removed`), so its
tally clears as well. A class a round cannot settle is re-read in a later
round, a few times, at least `?RELOAD_RETRY_MS` apart, and otherwise left
as it was: one only momentarily unregistered (its process restarting),
one a `ClassRemoved` named that does not yet read as gone (the removal is
still tearing down), one whose read raised, and every class of a batch
the peer did not answer in time, or had no room for a process to answer
(BT-6962). A connect-time check also clears any
tallied class that is not in both manifests, which catches a removal whose
event was missed (BT-5729).

A peer on an earlier release does not know `removed` and drops it, and
cannot answer `class_shape_states/1`: its count keeps a class removed here,
and this node's count keeps a class removed there, until the connection is
re-established (BT-5729).

Both paths announce a `NodeShapeSkew` when a (peer, class) pair becomes
skewed, or its versions change, and not again for the same skew on the
same connection (BT-5265);
they are best-effort (a fault-isolated `try`/`catch`, matching `announce/2`
below — a skew check must never crash the monitor or block `NodeUp`/`NodeDown`),
and only ever consider *visible* peers, matching this module's existing
hidden-node exclusion. Each check also runs in its own spawned
process (not inline in `handle_info`) — a slow or partitioned peer's bounded
but still multi-second `erpc` round trip must never delay this single
gen_server's delivery of some *other* node's `NodeUp`/`NodeDown`/reload event,
which is exactly the scenario a rolling upgrade (ADR 0125) with several
peers at different versions is most likely to hit.

On a node at its process limit such a process cannot start (BT-6917). The
check is not dropped: a reload round's classes stay `pending` for the next
round, and any other check is tried again (`start_check/4`) until it starts or
its connection is over. A check that starts late keeps the stamp of its
dispatch, so a newer check's result still wins.

## Queryable skew snapshot (ADR 0126 §8, Phase 7 / BT-3605)

`NodeShapeSkew` above is a push-only announcement — useful for "tell me when
skew appears", useless for "how much skew is there right now" (the question
the `nodes` cross-surface op answers). `announce_if_skewed/6` therefore also
casts this process a `skew_detected` / `skew_cleared` message per class it
checks, kept in `#state.skew` (per peer, each checked class and whether it
is currently skewed) and read back via `skew_count/1` (`Node>>shapeSkew`) — the tally is
exactly "what this module's own checks have found and not yet found
resolved again", not a re-derivation of `NodeShapeSkew`'s own criteria.

The tally only holds entries for connected peers: `nodeup` (and `init/1`,
for peers already connected) opens an empty entry, `nodedown` removes it.
Each entry carries a **generation**, a fresh `make_ref()` per connection,
and every check is spawned with the generation of the connection it checks
(BT-5240). A `skew_detected` / `skew_cleared` cast whose generation is not
the peer's current one is dropped, so a check that finishes after its peer
has gone, or after the peer has reconnected, never changes the current
connection's tally.

Within one connection, each check also carries a **stamp**, taken from a
monotonic counter when the monitor dispatches it. The tally keeps, per
class, the stamp of the result it holds, and drops an older result that
arrives late: the checks run in separate processes, so their casts are not
ordered. Every change on either side is followed by a check dispatched
after it (a reload here, or a peer's reload notification below), and that
check reads the changed side after the change, so the result of the last
check dispatched is the current one.

The checks never announce themselves. A check casts its result, with the
versions it compared and an announce mode, and the monitor announces in
the same callback that applies the generation and stamp tests. So nothing
from a stale or superseded check is announced: no shape skew that a newer
check has already found resolved, no version event for a peer after its
`NodeDown`, and no second version event when a read outlives a reconnect.

## Hello (BT-5265)

When a monitor opens an entry for a peer, it casts the peer's monitor
`{hello, Node, Gen, WantReply}` with that entry's generation. The peer
stores it in its own entry for this node as `peer_gen`. OTP delivers
`nodeup` before any message over the new connection, and `nodedown` after
the last one, so a `hello` always lands in the entry for the connection it
came over. The generation it carries can still be an earlier connection's:
if the link flaps before the sender has handled the `nodedown`, the
`hello` goes out on the new connection. So the sender pairs each
generation with the stamp of its last `hello` (`hello_at`), and notifies
the peer only for checks dispatched after it: those read both sides after
that connection was up. On a `hello` the receiver also runs a connect-time shape check:
the sender has handled its `nodeup` by then, so anything it reloaded first
is in place.

A connection therefore gets two connect-time shape checks on each side:
one at `nodeup` and one at the peer's `hello`. A peer too old to say
`hello` (0.6.0) still gets the first. A check that the peer does not answer
in time is run again, a few times, while the peer stays connected
(BT-6792). Every shape check, at connect or
reload, announces only a result that differs from the one the tally holds
(`should_announce/3`), so a skew is announced once whichever check finds it
first.

When the monitor (re)starts, peers that are already connected get a fresh
entry, a connect-time shape check and a `hello` asking for one back
(`WantReply`), so their counts are rebuilt and their reload notifications
accepted without waiting for a reconnect. The connection is not new, so
the state these checks find is not announced, and `NodeVersionSkew` is
not read at all; a later change on the connection is announced
(`baseline`, see `should_announce/3`).

A reload-time check updates **both** sides: after comparing its own entry
with a peer's, the reloading node casts the pair to the peer's monitor
(`{peer_class_checked, Node, Gen, ...}` with its generation, its new entry
and the reload stamp), which re-reads its own entry and runs the same
`announce_if_skewed/6` against its own tally and bus. The reloader's own
monitor sends that cast, and only while the check's generation is still
current there. The receiver accepts it only when `Gen` is the `peer_gen`
of its current entry. If the link drops and comes back before the sender
has handled the `nodedown`, a notification for the old connection can
still go out on the new one, but it arrives before the sender's new
`hello`, so the receiver's entry holds no `peer_gen` or a newer one and
drops it. It is sent with `noconnect`, so a peer that has dropped is not
re-dialled. The peer's monitor keeps the newest reload stamp seen per
class and ignores an older one, so two quick reloads of one class that
arrive out of order leave the newer result.

A peer too old to know `hello` or the new `peer_class_checked` ignores
them (`handle_cast/2`'s catch-all): 0.6.0 sends no reload notifications at
all, and only gets connect-time checks. The two earlier forms, without the
sender's generation (BT-5232 and BT-5240, nightly builds only), are still
accepted, unchecked against `peer_gen`; a node that says `hello` never
sends them. This node sends only the new form, so such a nightly peer
drops this node's reload notifications.

## Version skew at connect (ADR 0126 Amendment (BT-5193) D3)

On `nodeup` a second spawned check reads the peer's
`beamtalk_version:dist_versions/0` (`{wireVersion, beamtalkVersion}`) and
compares it with this node's. On a mismatch it announces one
`NodeVersionSkew`. A peer that answers with an error (too old to export the
function, say) is announced too, with `nil` remote fields: that is the
rolling-upgrade case the event exists for. A read that **times out** is
only logged as a warning, not announced: a slow peer is not evidence of
skew (BT-5240). Nor is a peer that dropped during the read, or one at its
process limit (BT-6962). The connection is never refused.
""".

-include("beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

%% API
-export([start_link/0, skew_count/1, class_shape_states/1]).
-ifdef(TEST).
-export([
    normalize_reason/1,
    check_shape_skew_on_reload/4,
    check_version_skew_on_connect/2,
    version_read_outcome/1,
    version_skew_fields/3,
    peer_entry/1,
    peer_entry/2,
    should_announce/3,
    initial_state/0,
    new_stamp/0,
    note_class_change/4
]).
-endif.
%% gen_server callbacks
-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2]).

-record(state, {
    %% This VM's own current distributed identity, pending its matching
    %% `nodedown` — not a membership change and never announced. Only the
    %% single most recent self-identity is tracked (not a growing history):
    %% if distribution restarts under a different name later, a genuine peer
    %% that reuses an old self-name must still be able to announce.
    own_name = undefined :: node() | undefined,
    %% This process's own `ClassLoaded` (Phase 4) and `ClassRemoved`
    %% (BT-5729) subscription refs, so `terminate/2` can unsubscribe them
    %% symmetrically with `monitor_nodes(false, ...)` below.
    class_subs = [] :: [reference()],
    %% Queryable per-peer shape-skew tally (ADR 0126 §8, Phase 7 / BT-3605):
    %% each connected peer's `peer_entry()` (connection generation, the
    %% latest kept result per checked class, peer reload stamps), kept in
    %% sync by the same fault-isolated `announce_if_skewed/6` check that
    %% fires the `NodeShapeSkew` announcement below — the `nodes` surface op
    %% needs a snapshot to *read*, not just the fire-and-forget event stream
    %% `NodeShapeSkew` already is. An entry exists exactly while the peer is
    %% connected: opened on `nodeup`, removed on `nodedown` (BT-5232).
    skew = #{} :: #{node() => peer_entry()},
    %% The timer that starts the next reload rounds, and the latest time it
    %% may fire, while any peer entry holds `pending` class changes
    %% (BT-5729, see `schedule_reload_round/1`).
    reload_timer = undefined :: {reference(), integer()} | undefined,
    %% The timer that moves each entry's due `retry` classes back into
    %% `pending`, armed for the earliest due time while any entry holds
    %% some (BT-5729, BT-5818; see `queue_retries/4`).
    retry_timer = undefined :: reference() | undefined
}).

%% How long the monitor waits after a class change for more before it starts
%% a reload round (BT-5729): a bulk load's changes arrive in quick
%% succession, and each extends the wait, up to `?RELOAD_COALESCE_MAX_MS`
%% after the first.
-define(RELOAD_COALESCE_MS, 50).
-define(RELOAD_COALESCE_MAX_MS, 500).

%% How many more reload rounds may re-read a class that a round could not
%% settle (BT-5729, see `check_shape_skew_on_reload/4`): unsettled here,
%% removed and not yet read as gone, unreadable, or in a batch the peer did
%% not answer in time or had no room to answer. A retry round starts no sooner than
%% `?RELOAD_RETRY_MS` after the round that asked for it, so a removal's
%% teardown has time to finish between them, unless a newer change to the
%% class moves it back into `pending` sooner (`note_class_change/4`, BT-5823):
%% that round reads it with a fresh budget, so a read that comes too early is
%% retried again.
-define(RELOAD_RETRIES, 3).
-define(RELOAD_RETRY_MS, 100).

%% How many more times a connect-time check fetches the manifest of a peer
%% that did not answer in time (BT-6792, see `check_shape_skew_on_connect/3`),
%% or had no room to answer (BT-6962). Each fetch already waits out the
%% remote-call timeout (`beamtalk_call_failure:when_room/2` for a full peer), so
%% no pause is added between them.
-define(CONNECT_RETRIES, 3).

%% The most classes one reload round reads from a peer in one `erpc`, so a
%% timeout loses (and retries) at most this many (BT-5729).
-define(RELOAD_BATCH_SIZE, 100).

%% One connected peer's tally entry (BT-5240). `gen` is this connection's
%% generation; `baseline` is `pending` on a connection that was already up
%% when this monitor started, until its first connect-time shape check has
%% finished, and `done` otherwise (see `should_announce/3`); `peer_gen` is the peer
%% monitor's generation for it, from its `hello` (BT-5265), `undefined`
%% until one arrives; `hello_at` is the stamp of the last `hello` this
%% monitor sent the peer with `gen`; `classes` holds, per checked class, the stamp of the
%% check whose result is kept and that result; `reload_seq` holds the newest
%% reload stamp the peer has sent per class (`peer_class_checked`);
%% `pending` holds the classes changed here (loaded or removed) since the
%% last reload round against the peer was dispatched, each with its
%% `reload_ask()`; `retry` the classes a round asked to re-read, each with
%% the `erlang:monotonic_time(millisecond)` from which it may go back into
%% `pending` (BT-5818), waiting for the retry timer; and `reload_worker`
%% the process running the peer's round, if one is (BT-5729). `pending` and
%% `retry` share no class: a class queued for a retry while pending merges
%% into `pending` (`queue_retries/4`), and a change to a waiting class moves
%% it out of `retry` (`note_class_change/4`, BT-5823).
-type peer_entry() :: #{
    gen := reference(),
    baseline := pending | done,
    peer_gen := reference() | undefined,
    hello_at := integer(),
    classes := #{atom() => {integer(), check_result()}},
    reload_seq := #{atom() => integer()},
    pending := #{atom() => reload_ask()},
    retry := #{atom() => {integer(), reload_ask()}},
    reload_worker := pid() | undefined
}.

%% Why a class is to be re-read, and how many more rounds may retry it
%% (BT-5729). `removed`: a `ClassRemoved` was seen for it since it was last
%% read as gone, so a round that still finds it (removal not yet torn down,
%% or in either order with a new `ClassLoaded`) re-reads it again. The
%% event is never trusted on its own: only a read decides.
-type reload_ask() :: {non_neg_integer(), loaded | removed}.

%% A check that runs in a process of its own (`start_check/4`): the connect-time
%% shape and version comparisons, or a peer's reload of one class.
-type check() ::
    {connect, integer()} | version | {peer_reload, integer(), atom(), notified_entry()}.

%% What a reload round finds about a class on this node (BT-5729, see
%% `local_class_state/1`).
-type local_class_state() ::
    {present, beamtalk_release_shapes:shape_entry()} | absent | not_project | unsettled.

%% What `class_shape_states/1` answers for a class on the peer.
-type peer_class_state() :: beamtalk_release_shapes:shape_entry() | absent | unknown.

%% A peer's entry for a class, as a reload notification carries it:
%% `removed` when the peer no longer has the class (BT-5729).
-type notified_entry() :: beamtalk_release_shapes:shape_entry() | removed.

%% One check's result for a class: `clear`, or skewed with this node's and
%% the peer's shape versions.
-type check_result() :: clear | {skewed, term(), term()}.

%%% ============================================================================
%%% Public API
%%% ============================================================================

-doc "Start the node monitor (called by beamtalk_runtime_sup).".
-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

-doc """
Normalise a `nodedown_reason` to the `NodeDown` event's `reason :: Symbol`
field. OTP documents every reason as an atom (`connection_closed`,
`disconnect`, `net_tick_timeout`, `connection_setup_failed`, …); anything
else collapses to `unknown`, the field's declared default.
""".
-spec normalize_reason(term()) -> atom().
normalize_reason(Reason) when is_atom(Reason), Reason =/= undefined -> Reason;
normalize_reason(_Reason) -> unknown.

-doc """
The number of classes currently skewed against `Node` (ADR 0126 §8, Phase 7)
— `0` for a node with no detected skew, including one this VM isn't even
connected to. Backs `Node>>shapeSkew` (BT-3633); the `nodes` tool maps it over
`Node connected`.
""".
-spec skew_count(node()) -> non_neg_integer().
skew_count(Node) ->
    gen_server:call(?MODULE, {skew_count, Node}).

%%% ============================================================================
%%% gen_server callbacks
%%% ============================================================================

init([]) ->
    beamtalk_logging_config:set_domain(runtime),
    ok = net_kernel:monitor_nodes(true, [nodedown_reason]),
    ClassSubs = lists:append([
        subscribe_class_change(first, EventClass)
     || EventClass <- ['ClassLoaded', 'ClassRemoved']
    ]),
    OwnName =
        case is_alive() of
            true -> node();
            false -> undefined
        end,
    %% Peers already connected when the monitor (re)starts get a fresh
    %% entry and a connect-time shape check (BT-5240), so their counts are
    %% rebuilt now rather than on their next reconnect. Checks still running
    %% from a previous monitor carry that monitor's generations and are
    %% dropped. The connection is not new, so nothing is announced. Each
    %% peer also gets a `hello` asking for its own in return (BT-5265).
    Skew = maps:from_list([{Peer, open_peer_check(Peer, existing)} || Peer <- nodes()]),
    {ok, #state{own_name = OwnName, class_subs = ClassSubs, skew = Skew}}.

handle_call({skew_count, Node}, _From, #state{skew = Skew} = State) ->
    {reply, skew_count_of(maps:get(Node, Skew, undefined)), State};
handle_call(_Request, _From, State) ->
    {reply, {error, unknown_request}, State}.

handle_cast({skew_detected, Node, Gen, Stamp, ClassName, {LocalV, RemoteV}}, State) ->
    %% Announced here, in the callback that keeps the result, so a stale or
    %% superseded check never announces (BT-5240).
    Result = {skewed, LocalV, RemoteV},
    case record_result(Node, Gen, Stamp, ClassName, Result, State) of
        {kept, Previous, Baseline, NewState} ->
            case should_announce(Baseline, Previous, Result) of
                true ->
                    announce('NodeShapeSkew', #{
                        node => beamtalk_node:from_atom(Node),
                        className => ClassName,
                        localVersion => LocalV,
                        remoteVersion => RemoteV
                    });
                false ->
                    ok
            end,
            {noreply, NewState};
        dropped ->
            {noreply, State}
    end;
handle_cast({skew_cleared, Node, Gen, Stamp, ClassName}, State) ->
    case record_result(Node, Gen, Stamp, ClassName, clear, State) of
        {kept, _Previous, _Baseline, NewState} -> {noreply, NewState};
        dropped -> {noreply, State}
    end;
handle_cast({connect_check_done, Node, Gen}, #state{skew = Skew} = State) ->
    %% The baseline of a connection this monitor found already up is in
    %% place: from now on a class's first result is announced too.
    case maps:find(Node, Skew) of
        {ok, #{gen := Gen, baseline := pending} = Entry} ->
            {noreply, State#state{skew = Skew#{Node := Entry#{baseline := done}}}};
        _ ->
            {noreply, State}
    end;
handle_cast({version_skew, Node, Gen, Fields}, #state{skew = Skew} = State) ->
    %% Only for the connection the read was made on (BT-5240): not after the
    %% peer's NodeDown, and not twice when a read outlives a reconnect.
    case is_current_gen(Node, Gen, Skew) of
        true -> announce('NodeVersionSkew', Fields);
        false -> ok
    end,
    {noreply, State};
handle_cast(
    {send_peer_class_checked, PeerNode, Gen, ClassName, LocalEntry, Seq},
    #state{skew = Skew} = State
) ->
    %% A reload check's notification to the peer (BT-5232), sent from here so
    %% that it goes out only while the check's connection is current
    %% (BT-5240); see `notify_peer_class_checked/6`.
    notify_peer_class_checked(PeerNode, Gen, ClassName, LocalEntry, Seq, Skew),
    {noreply, State};
handle_cast({reload_retry, PeerNode, Gen, Asks}, State) ->
    %% A reload round could not settle these classes (BT-5729): re-read
    %% them in a later round, while their retries last.
    {noreply, queue_retries(PeerNode, Gen, Asks, State)};
handle_cast({connect_shared, PeerNode, Gen, Stamp, Shared}, State) ->
    %% A connect-time check read both manifests (BT-5729): a tallied class
    %% that is not in both is no longer shared, so it cannot be skewed.
    %% Catches a removal whose event this monitor never saw.
    {noreply, clear_not_shared(PeerNode, Gen, Stamp, Shared, State)};
handle_cast({classes_unshared, PeerNode, Gen, Stamp, ClassNames, Notify}, State) ->
    %% A reload round found these classes unshared with `PeerNode` (BT-5729):
    %% gone from this node, or from the peer. Neither side can be skewed on
    %% a class one of them lacks, so any result the tally holds for one is
    %% replaced by `clear`.
    {noreply, clear_unshared(PeerNode, Gen, Stamp, ClassNames, Notify, State)};
handle_cast({hello, PeerNode, PeerGen, WantReply}, State) when
    is_atom(PeerNode), is_reference(PeerGen), is_boolean(WantReply)
->
    {noreply, handle_hello(PeerNode, PeerGen, WantReply, State)};
handle_cast({peer_class_checked, PeerNode, PeerGen, ClassName, PeerEntry, Seq}, State) when
    is_atom(PeerNode),
    is_reference(PeerGen),
    is_atom(ClassName),
    (is_map(PeerEntry) orelse PeerEntry =:= removed),
    is_integer(Seq)
->
    %% Only from the peer's monitor generation that said `hello` on this
    %% connection (BT-5265). A notification for an earlier connection that
    %% went out on this one arrives before the peer's new `hello`, so it
    %% never matches.
    case maps:find(PeerNode, State#state.skew) of
        {ok, #{peer_gen := PeerGen}} ->
            {noreply, dispatch_peer_reload(PeerNode, ClassName, PeerEntry, Seq, State)};
        _ ->
            {noreply, State}
    end;
handle_cast({peer_class_checked, PeerNode, ClassName, PeerEntry}, State) when
    is_atom(PeerNode), is_atom(ClassName), is_map(PeerEntry)
->
    %% The BT-5232 form, without a reload stamp, from a peer on an earlier
    %% nightly build: checked, but not ordered against other reloads of the
    %% class. Such a peer never says `hello`, and a peer that does never
    %% sends this form.
    {noreply, dispatch_peer_reload(PeerNode, ClassName, PeerEntry, unordered, State)};
handle_cast({peer_class_checked, PeerNode, ClassName, PeerEntry, Seq}, State) when
    is_atom(PeerNode), is_atom(ClassName), is_map(PeerEntry), is_integer(Seq)
->
    %% The BT-5240 form, without the sender's generation: same as above.
    {noreply, dispatch_peer_reload(PeerNode, ClassName, PeerEntry, Seq, State)};
handle_cast(_Msg, State) ->
    {noreply, State}.

-spec dispatch_peer_reload(node(), atom(), notified_entry(), integer() | unordered, #state{}) ->
    #state{}.
dispatch_peer_reload(PeerNode, ClassName, PeerEntry, Seq, #state{skew = Skew} = State) ->
    %% `PeerNode` reloaded `ClassName` (BT-5232): compare its new entry with
    %% this node's *current* one, re-read here rather than trusting the copy
    %% the peer saw (this side may have reloaded since). Spawned, like the
    %% other checks, so this gen_server never computes a shape entry inline.
    %% An older reload of the class that arrives after a newer one is
    %% dropped (BT-5240), as is one from a peer that is not connected.
    case maps:find(PeerNode, Skew) of
        {ok, #{gen := Gen, reload_seq := Seqs} = Entry} ->
            case maps:find(ClassName, Seqs) of
                {ok, Newer} when is_integer(Seq), Newer >= Seq ->
                    State;
                _ ->
                    Stamp = new_stamp(),
                    ok = start_check(
                        first, PeerNode, Gen, {peer_reload, Stamp, ClassName, PeerEntry}
                    ),
                    NewSeqs =
                        case Seq of
                            unordered -> Seqs;
                            _ -> Seqs#{ClassName => Seq}
                        end,
                    State#state{skew = Skew#{PeerNode := Entry#{reload_seq := NewSeqs}}}
            end;
        error ->
            State
    end.

-doc """
Tell `PeerNode`'s monitor about a reload check of `ClassName` (BT-5232):
`LocalEntry` is this node's entry for it, or `removed` (BT-5729). Sent only
while `Gen` is the connection's current generation (BT-5240), and only for
a check dispatched after the last `hello` this monitor sent with it
(`hello_at`, BT-5265). A `hello` can go out on a later connection than the
one its generation was made for, if the link flaps first; a check
dispatched after it read both sides after that connection was up. An
earlier check's notification is dropped: the peer's `hello` check reads
this node after the `hello`, which covers it.
""".
-spec notify_peer_class_checked(
    node(), reference(), atom(), notified_entry(), integer(), #{node() => peer_entry()}
) -> ok.
notify_peer_class_checked(PeerNode, Gen, ClassName, LocalEntry, Seq, Skew) ->
    case maps:find(PeerNode, Skew) of
        {ok, #{gen := Gen, hello_at := HelloAt}} when Seq > HelloAt ->
            send_to_peer(PeerNode, {peer_class_checked, node(), Gen, ClassName, LocalEntry, Seq});
        _ ->
            ok
    end.

-doc """
Clear each of `ClassNames` that `PeerNode`'s entry holds a result for, as
the result of a check stamped `Stamp` on the connection `Gen` (BT-5729).
A class the tally never checked (a stdlib class, or one only one side
has) gets no entry, so the tally does not grow with them.

With `Notify` (the class is confirmed gone from this node), the peer is
told the class was `removed` here, so its own tally clears too: for a
class this tally clears, and for one it holds no result for (the peer's
tally may count a class this one never did).

A confirmed-gone clear can be dropped because the tally holds a result
with a newer stamp. Stamps order checks by dispatch, not by when they read
this node, so that newer check (a peer's reload notification, say) may
have read the class before its teardown finished. Such a class is queued
for one more re-read as `removed` instead of being lost: if it is still
gone, that round's newer stamp clears it and tells the peer; if it was
defined again, the round compares it. The clear does not simply win over
the newer result, since that result is correct when the class came back
(BT-5729).
""".
-spec clear_unshared(node(), reference(), integer(), [atom()], boolean(), #state{}) -> #state{}.
clear_unshared(PeerNode, Gen, Stamp, ClassNames, Notify, State) ->
    case maps:find(PeerNode, State#state.skew) of
        {ok, #{gen := Gen, classes := Tallied}} ->
            {Cleared, Dropped} = lists:foldl(
                fun(ClassName, {Acc, DroppedAcc}) ->
                    {Report, Acc1, DroppedAcc1} =
                        case maps:is_key(ClassName, Tallied) of
                            true ->
                                case record_result(PeerNode, Gen, Stamp, ClassName, clear, Acc) of
                                    {kept, _Previous, _Baseline, Kept} ->
                                        {Notify, Kept, DroppedAcc};
                                    dropped ->
                                        {false, Acc, [ClassName | DroppedAcc]}
                                end;
                            false ->
                                {Notify, Acc, DroppedAcc}
                        end,
                    case Report of
                        true ->
                            notify_peer_class_checked(
                                PeerNode, Gen, ClassName, removed, Stamp, Acc1#state.skew
                            );
                        false ->
                            ok
                    end,
                    {Acc1, DroppedAcc1}
                end,
                {State, []},
                ClassNames
            ),
            case Notify of
                true ->
                    queue_retries(
                        PeerNode, Gen, [{ClassName, {1, removed}} || ClassName <- Dropped], Cleared
                    );
                false ->
                    Cleared
            end;
        _ ->
            State
    end.

-doc """
Queue the classes a reload round on the connection `Gen` could not settle
for a retry (BT-5729): each ask, with one retry fewer, is placed by the
first of these that applies.

1. The class is already `pending` (a newer change): the two asks merge
   there (`merge_ask/2`), keeping the newer change's fresh budget and a
   `removed` origin.
2. The class is already waiting in `retry`: the two asks merge there, and
   it waits until `?RELOAD_RETRY_MS` from now, unless this ask has no
   retries left (it then only adds its origin, and the wait is unchanged).
3. The ask has no retries left: it is dropped, and the tally keeps its
   result.
4. Otherwise it joins `PeerNode`'s `retry` set, due `?RELOAD_RETRY_MS`
   from now.

So an exhausted ask is dropped only when nothing for that class is
queued, and a `removed` origin is never lost. Each waiting class records
its own due time, and the retry timer moves it back into `pending` no
sooner than that (BT-5818), so a removal's teardown has
`?RELOAD_RETRY_MS` to finish whenever the class was queued.
""".
-spec queue_retries(node(), reference(), [{atom(), reload_ask()}], #state{}) -> #state{}.
queue_retries(PeerNode, Gen, Asks, #state{skew = Skew} = State) ->
    case maps:find(PeerNode, Skew) of
        {ok, #{gen := Gen, pending := Pending, retry := Retry} = Entry} ->
            Due = erlang:monotonic_time(millisecond) + ?RELOAD_RETRY_MS,
            {NewPending, NewRetry} = lists:foldl(
                fun({ClassName, {Left, Origin}}, {PendingAcc, RetryAcc}) ->
                    Ask = {max(Left - 1, 0), Origin},
                    case {PendingAcc, RetryAcc} of
                        {#{ClassName := PendingAsk}, _} ->
                            %% A newer change is pending: keep its budget,
                            %% and the removal if this ask carries it.
                            {PendingAcc#{ClassName := merge_ask(PendingAsk, Ask)}, RetryAcc};
                        {_, #{ClassName := {OldDue, RetryAsk}}} ->
                            %% An exhausted ask adds at most its `removed`
                            %% origin, not a round of its own: it does not
                            %% postpone the waiting one.
                            MergedDue =
                                case Left of
                                    0 -> OldDue;
                                    _ -> Due
                                end,
                            {PendingAcc, RetryAcc#{
                                ClassName := {MergedDue, merge_ask(RetryAsk, Ask)}
                            }};
                        _ when Left =:= 0 ->
                            {PendingAcc, RetryAcc};
                        _ ->
                            {PendingAcc, RetryAcc#{ClassName => {Due, Ask}}}
                    end
                end,
                {Pending, Retry},
                Asks
            ),
            State1 = State#state{
                skew = Skew#{PeerNode := Entry#{pending := NewPending, retry := NewRetry}}
            },
            case NewRetry =:= Retry of
                true -> State1;
                false -> arm_retry_timer(State1)
            end;
        _ ->
            State
    end.

-doc """
Two asks for one class merged into one (BT-5729): the larger retry budget,
and `removed` if either carries it. Every place two asks meet uses this,
so a removal mark is never dropped before a round reads the class gone.
""".
-spec merge_ask(reload_ask(), reload_ask()) -> reload_ask().
merge_ask({Left1, Origin1}, {Left2, Origin2}) ->
    Origin =
        case Origin1 =:= removed orelse Origin2 =:= removed of
            true -> removed;
            false -> loaded
        end,
    {max(Left1, Left2), Origin}.

%% Arm the retry timer, if it is not armed, for the earliest due time of any
%% waiting retry (BT-5818). An armed timer is left alone: it fires no later
%% than the earliest due time it was armed for, and `start_retries/1` re-arms
%% it for whatever is still waiting.
-spec arm_retry_timer(#state{}) -> #state{}.
arm_retry_timer(#state{retry_timer = undefined, skew = Skew} = State) ->
    case [Due || #{retry := Retry} <- maps:values(Skew), {Due, _Ask} <- maps:values(Retry)] of
        [] ->
            State;
        Dues ->
            Delay = max(lists:min(Dues) - erlang:monotonic_time(millisecond), 0),
            State#state{retry_timer = erlang:start_timer(Delay, self(), retry_reloads)}
    end;
arm_retry_timer(State) ->
    State.

-doc """
The retry timer fired (BT-5729): move each entry's due `retry` classes into
its `pending` set, merging with a pending ask for the same class
(`merge_ask/2`), and schedule a reload round. A class not yet due keeps
waiting, and the timer is re-armed for it (BT-5818).
""".
-spec start_retries(#state{}) -> #state{}.
start_retries(#state{skew = Skew} = State) ->
    Now = erlang:monotonic_time(millisecond),
    {NewSkew, Moved} = maps:fold(
        fun(Peer, #{pending := Pending, retry := Retry} = Entry, {SkewAcc, MovedAcc}) ->
            {DueRetry, Waiting} = maps:fold(
                fun
                    (ClassName, {Due, Ask}, {DueAcc, WaitingAcc}) when Due =< Now ->
                        {DueAcc#{ClassName => Ask}, WaitingAcc};
                    (ClassName, NotDue, {DueAcc, WaitingAcc}) ->
                        {DueAcc, WaitingAcc#{ClassName => NotDue}}
                end,
                {#{}, #{}},
                Retry
            ),
            %% `pending` and `retry` share no class (see `peer_entry()`);
            %% the merge only keeps a `removed` mark should that ever change.
            Merged = maps:merge_with(
                fun(_ClassName, RetryAsk, PendingAsk) -> merge_ask(PendingAsk, RetryAsk) end,
                DueRetry,
                Pending
            ),
            {
                SkewAcc#{Peer => Entry#{pending := Merged, retry := Waiting}},
                MovedAcc orelse map_size(DueRetry) > 0
            }
        end,
        {#{}, false},
        Skew
    ),
    State1 = arm_retry_timer(State#state{skew = NewSkew}),
    %% A firing that moved nothing (a waiting class's wait was extended since
    %% the timer was armed) leaves the reload timer alone.
    case Moved of
        true -> schedule_reload_round(State1);
        false -> State1
    end.

-doc """
A connect-time check on the connection `Gen`, stamped `Stamp`, found
`Shared` in both manifests (BT-5729): clear any result the tally holds for
a class outside it. A newer reload result is kept, as always. Nothing is
sent to the peer: its own connect-time check does the same there.
""".
-spec clear_not_shared(node(), reference(), integer(), [atom()], #state{}) -> #state{}.
clear_not_shared(PeerNode, Gen, Stamp, Shared, State) ->
    case maps:find(PeerNode, State#state.skew) of
        {ok, #{gen := Gen, classes := Tallied}} ->
            Gone = maps:keys(maps:without(Shared, Tallied)),
            clear_unshared(PeerNode, Gen, Stamp, Gone, false, State);
        _ ->
            State
    end.

-doc """
A peer's `hello` (BT-5265): its monitor's generation for the connection
this message came over. OTP delivers `nodeup` before any message over the
new connection, so the entry here is already this connection's. Store the
generation, so `peer_class_checked` from this monitor is accepted, and run
a connect-time shape check now: the peer has handled its `nodeup` for this
node, so anything it reloaded before that is already in place, and any
reload notification of its that this node dropped before the `hello` is
covered. Its results are announced as `should_announce/3` says, so the
`nodeup` check and this one never announce the same skew twice.

`WantReply` comes from a monitor that has just restarted and needs this
monitor's generation in return. The reply moves this entry's `hello_at`
on, so that only checks dispatched after the reply notify the peer (see
the `send_peer_class_checked` cast).
""".
-spec handle_hello(node(), reference(), boolean(), #state{}) -> #state{}.
handle_hello(PeerNode, PeerGen, WantReply, #state{skew = Skew} = State) ->
    case maps:find(PeerNode, Skew) of
        {ok, #{gen := Gen} = Entry} ->
            Stamp = new_stamp(),
            Entry1 =
                case WantReply of
                    true ->
                        send_hello(PeerNode, Gen, false),
                        Entry#{hello_at := Stamp};
                    false ->
                        Entry
                end,
            ok = start_check(first, PeerNode, Gen, {connect, Stamp}),
            State#state{skew = Skew#{PeerNode := Entry1#{peer_gen := PeerGen}}};
        error ->
            %% Not a visible, connected peer of this monitor.
            State
    end.

-doc """
Send this monitor's generation `Gen` for the connection to `PeerNode`'s
monitor (BT-5265). A peer too old to know the message ignores it.
""".
-spec send_hello(node(), reference(), boolean()) -> ok.
send_hello(PeerNode, Gen, WantReply) ->
    send_to_peer(PeerNode, {hello, node(), Gen, WantReply}).

-doc """
Cast `Msg` to `PeerNode`'s monitor (`gen_server:cast/2`'s message shape).
`noconnect`: a peer that has gone is not re-dialled; the message is
dropped instead.
""".
-spec send_to_peer(node(), term()) -> ok.
send_to_peer(PeerNode, Msg) ->
    _ = erlang:send({?MODULE, PeerNode}, {'$gen_cast', Msg}, [noconnect]),
    ok.

-doc """
Keep one check's result for `ClassName` in `Node`'s entry (BT-5240),
answering the result it replaces (`none` for the first) and the entry's
`baseline`. Dropped when `Node`
is not connected (BT-5232), when `Gen` is not its current connection's
generation, or when the entry already holds a result from a check with a
newer `Stamp`.
""".
-spec record_result(node(), reference(), integer(), atom(), check_result(), #state{}) ->
    {kept, check_result() | none, pending | done, #state{}} | dropped.
record_result(Node, Gen, Stamp, ClassName, Result, #state{skew = Skew} = State) ->
    case maps:find(Node, Skew) of
        {ok, #{gen := Gen, classes := Classes, baseline := Baseline} = Entry} ->
            case maps:find(ClassName, Classes) of
                {ok, {Newer, _}} when Newer > Stamp ->
                    dropped;
                Found ->
                    Previous =
                        case Found of
                            {ok, {_, Kept}} -> Kept;
                            error -> none
                        end,
                    NewEntry = Entry#{classes := Classes#{ClassName => {Stamp, Result}}},
                    {kept, Previous, Baseline, State#state{skew = Skew#{Node := NewEntry}}}
            end;
        _ ->
            dropped
    end.

-doc """
Whether a kept skewed `Result` is announced as `NodeShapeSkew` (BT-5265):
only when it differs from the result it replaced (the class has just
become skewed, or its versions moved). One skew can be found by several
checks — the `nodeup` and `hello` checks of a connection, or a `hello`
check and a peer's reload notification — and is announced once. A new
connection's tally starts empty, so a reconnect announces its skew again.

While the entry's `baseline` is `pending` (this monitor restarted while
the peer stayed connected, and no connect-time shape check has compared
the manifests yet), a class's first result is taken as the state the
connection was already in, from whichever check it comes, and is not
announced. A later change is. A reload in that window is not told apart
from skew that was already there, so its first result is not announced
either; it is still counted. If no connect check on the connection ever
reads the peer (a 0.6.0 peer, which never answers the `hello`, whose one
check failed, say), the baseline stays `pending` until the peer reconnects:
classes that first skew in that time are counted but not announced. That
is accepted: announcements are best-effort, and taking the baseline from
any other check would announce skew the connection already had.
""".
-spec should_announce(pending | done, check_result() | none, check_result()) -> boolean().
should_announce(pending, none, _Result) -> false;
should_announce(_Baseline, Previous, Result) -> Previous =/= Result.

-spec skew_count_of(peer_entry() | undefined) -> non_neg_integer().
skew_count_of(undefined) ->
    0;
skew_count_of(#{classes := Classes}) ->
    maps:fold(
        fun
            (_ClassName, {_Stamp, {skewed, _, _}}, N) -> N + 1;
            (_ClassName, {_Stamp, clear}, N) -> N
        end,
        0,
        Classes
    ).

-spec is_current_gen(node(), reference(), #{node() => peer_entry()}) -> boolean().
is_current_gen(Node, Gen, Skew) ->
    case maps:find(Node, Skew) of
        {ok, #{gen := Gen}} -> true;
        _ -> false
    end.

-doc """
An empty tally entry with generation `Gen`, for a connection that is `new`
or that was already up (`existing`) when this monitor started, whose
`hello` was sent at stamp `HelloAt`.
""".
-spec peer_entry(reference(), new | existing, integer()) -> peer_entry().
peer_entry(Gen, Connection, HelloAt) ->
    #{
        gen => Gen,
        baseline =>
            case Connection of
                new -> done;
                existing -> pending
            end,
        peer_gen => undefined,
        hello_at => HelloAt,
        classes => #{},
        reload_seq => #{},
        pending => #{},
        retry => #{},
        reload_worker => undefined
    }.

-ifdef(TEST).
-doc "An empty tally entry for a new connection with generation `Gen`.".
-spec peer_entry(reference()) -> peer_entry().
peer_entry(Gen) ->
    peer_entry(Gen, new).

-doc "As `peer_entry/1`, for a `new` or `existing` connection.".
-spec peer_entry(reference(), new | existing) -> peer_entry().
peer_entry(Gen, Connection) ->
    peer_entry(Gen, Connection, new_stamp()).

-doc "A fresh, empty monitor state, for tests that drive the callbacks directly.".
-spec initial_state() -> #state{}.
initial_state() ->
    #state{}.
-endif.

-doc """
Open a tally entry with a new generation for `Peer`, spawn its connect-time
checks, tagged with it (BT-5240), and say `hello` to the peer's monitor
with it (BT-5265). For a `new` connection both checks run and announce. For
an `existing` one (already connected when the monitor starts) only the
shape check runs, and the state it finds is not announced (`baseline`);
its `hello` asks for one back, since the peer's monitor said its own to the monitor that was here
before. Spawned, not inline: the checks' erpc round trips must never delay
this gen_server's delivery of another node's NodeUp/NodeDown. Two
processes, so a peer slow to answer one read never delays the other.

The shape check runs here as well as on the peer's `hello`: a peer too old
to say `hello` (0.6.0) still gets a connect-time check. It announces only a
changed result, like the `hello` check, so one skew is announced once.
""".
-spec open_peer_check(node(), new | existing) -> peer_entry().
open_peer_check(Peer, Connection) ->
    Gen = make_ref(),
    Stamp = new_stamp(),
    case Connection of
        new -> ok = start_check(first, Peer, Gen, version);
        existing -> ok
    end,
    ok = start_check(first, Peer, Gen, {connect, Stamp}),
    %% Reload checks dispatched from here on carry larger stamps than
    %% `Stamp`, so they may notify the peer (`hello_at`).
    send_hello(Peer, Gen, Connection =:= existing),
    peer_entry(Gen, Connection, Stamp).

-doc """
Run `Check` for the connection `Gen` to `PeerNode` in a process of its own. With
no room for one (BT-6917) the monitor gets `{start_check, ...}` later and tries
again, as long as the connection is still the current one.
""".
-spec start_check(beamtalk_late_spawn:turn(), node(), reference(), check()) -> ok.
start_check(Try, PeerNode, Gen, Check) ->
    _ = beamtalk_late_spawn:attempt_or_later(
        Try,
        fun() -> spawn(fun() -> run_check(PeerNode, Gen, Check) end) end,
        {start_check, PeerNode, Gen, Check}
    ),
    ok.

-spec run_check(node(), reference(), check()) -> ok.
run_check(PeerNode, Gen, {connect, Stamp}) ->
    check_shape_skew_on_connect(PeerNode, Gen, Stamp);
run_check(PeerNode, Gen, version) ->
    check_version_skew_on_connect(PeerNode, Gen);
run_check(PeerNode, Gen, {peer_reload, Stamp, ClassName, PeerEntry}) ->
    check_peer_reload(PeerNode, Gen, Stamp, ClassName, PeerEntry).

-doc """
A check's stamp: strictly increasing in dispatch order on this node, and
never reused while the VM runs, so a monitor restart cannot reset it.
""".
-spec new_stamp() -> integer().
new_stamp() ->
    erlang:unique_integer([monotonic]).

handle_info({nodeup, Node, _Info}, State) when Node =:= node() ->
    %% This VM just became distributed. Remember the name: by the time the
    %% matching `nodedown` arrives (`net_kernel:stop/0`), `node()` has
    %% already reverted to `nonode@nohost`. Only the current identity is
    %% tracked, not a history, so a later genuine peer that reuses an old
    %% self-name still announces normally.
    {noreply, State#state{own_name = Node}};
handle_info({nodeup, Node, _Info}, #state{skew = Skew} = State) ->
    announce('NodeUp', #{node => beamtalk_node:from_atom(Node)}),
    %% A new connection gets a new generation (BT-5240): checks still
    %% running for an earlier connection to `Node` can no longer touch it.
    %% The peer learns it from our `hello` (BT-5265).
    {noreply, State#state{skew = Skew#{Node => open_peer_check(Node, new)}}};
handle_info({nodedown, Node, _Info}, #state{own_name = Node} = State) ->
    %% Own pending self-nodedown — clear it, not a membership change.
    {noreply, State#state{own_name = undefined}};
handle_info({nodedown, Node, Info}, #state{skew = Skew} = State) ->
    Reason = normalize_reason(proplists:get_value(nodedown_reason, Info, unknown)),
    announce('NodeDown', #{node => beamtalk_node:from_atom(Node), reason => Reason}),
    %% A disconnected peer has no meaningful skew count — drop its entry so
    %% `skew_count/1` readers can't leak a
    %% stale count if the peer reconnects and is momentarily not yet
    %% re-checked, and so the tally map doesn't grow unboundedly across
    %% repeated connect/disconnect cycles.
    {noreply, State#state{skew = maps:remove(Node, Skew)}};
handle_info({'$beamtalk_class_loaded', ClassName}, State) ->
    {noreply, note_class_change(ClassName, loaded, State)};
handle_info({'$beamtalk_class_removed', ClassName}, State) ->
    %% "Re-check this class", never "it is gone": `ClassRemoved` and a
    %% following `ClassLoaded` come from separate announcement processes,
    %% so they can arrive in either order. The round reads the class's
    %% current state, and re-reads it until it reads as gone (BT-5729).
    {noreply, note_class_change(ClassName, removed, State)};
handle_info({timeout, TRef, retry_reloads}, #state{retry_timer = TRef} = State) ->
    {noreply, start_retries(State#state{retry_timer = undefined})};
handle_info({timeout, TRef, start_reload_rounds}, #state{reload_timer = {TRef, _}} = State) ->
    {noreply, start_reload_rounds(State#state{reload_timer = undefined})};
handle_info({'DOWN', _MRef, process, Pid, _Reason}, State) ->
    {noreply, reload_round_done(Pid, State)};
handle_info({start_check, PeerNode, Gen, Check}, #state{skew = Skew} = State) ->
    %% The node had no room for this check's process (BT-6917). The peer may
    %% have gone since: a check must not dial it again.
    case is_current_gen(PeerNode, Gen, Skew) of
        true -> start_check(again, PeerNode, Gen, Check);
        false -> ok
    end,
    {noreply, State};
handle_info({subscribe_class_change, EventClass}, #state{skew = Skew} = State) ->
    case subscribe_class_change(again, EventClass) of
        [] ->
            {noreply, State};
        Subs ->
            %% The events until now were missed: compare every peer afresh.
            maps:foreach(
                fun(Peer, #{gen := Gen}) ->
                    ok = start_check(first, Peer, Gen, {connect, new_stamp()})
                end,
                Skew
            ),
            {noreply, State#state{class_subs = Subs ++ State#state.class_subs}}
    end;
handle_info(_Msg, State) ->
    {noreply, State}.

terminate(_Reason, #state{class_subs = ClassSubs}) ->
    _ = net_kernel:monitor_nodes(false, [nodedown_reason]),
    lists:foreach(fun beamtalk_announcements:unsubscribe/1, ClassSubs),
    ok.

-doc """
Note that `ClassName` changed on this node (BT-5729): add it to the
`pending` set of every visible, currently-connected peer (the tally's
entries, matching the `NodeUp`/`NodeDown` hidden-node exclusion above,
that are still in `nodes()`: a peer whose `nodedown` is still queued behind
this message must not be re-dialled by a check's erpc), and schedule a
reload round. With no peer connected (the common case: every stdlib class
loads at boot before any peer connects) nothing is noted. The set records
that the class is to be re-checked, with a fresh retry budget; the round
re-reads every class, so events that arrive out of order cannot leave a
stale verdict. `Origin` only marks that a removal was seen (see
`reload_ask()`), and a `removed` mark, whether pending or waiting for a
retry, is kept (`merge_ask/2`). A waiting retry folded into the pending
ask leaves `retry` (BT-5823): the next round re-reads the class, so the
retry would only start one more, unneeded round. A retry timer armed for
it is left to fire: it then moves nothing and only re-arms for whatever
still waits.
""".
-spec note_class_change(atom(), loaded | removed, #state{}) -> #state{}.
note_class_change(ClassName, Origin, State) ->
    note_class_change(ClassName, Origin, nodes(), State).

-doc """
`note_class_change/3` with the connected peers given, so a test can note a
change for a peer without connecting one (BT-5823).
""".
-spec note_class_change(atom(), loaded | removed, [node()], #state{}) -> #state{}.
note_class_change(ClassName, Origin, Connected, #state{skew = Skew} = State) ->
    case [Peer || Peer := _ <- Skew, lists:member(Peer, Connected)] of
        [] ->
            State;
        Peers ->
            NewSkew = lists:foldl(
                fun(Peer, Acc) ->
                    #{Peer := #{pending := Pending, retry := Retry} = Entry} = Acc,
                    %% A removal already pending or waiting for a retry
                    %% keeps its mark (`merge_ask/2`).
                    Ask = lists:foldl(
                        fun merge_ask/2,
                        {?RELOAD_RETRIES, Origin},
                        [A || #{ClassName := A} <- [Pending]] ++
                            [A || #{ClassName := {_Due, A}} <- [Retry]]
                    ),
                    Acc#{
                        Peer := Entry#{
                            pending := Pending#{ClassName => Ask},
                            retry := maps:remove(ClassName, Retry)
                        }
                    }
                end,
                Skew,
                Peers
            ),
            schedule_reload_round(State#state{skew = NewSkew})
    end.

-doc """
(Re)arm the timer that starts the next reload rounds (BT-5729). Each call
pushes it back to `?RELOAD_COALESCE_MS` from now, but never past
`?RELOAD_COALESCE_MAX_MS` after the call that armed it, so a bulk load's
changes are checked together and a steady stream of changes is still
checked.
""".
-spec schedule_reload_round(#state{}) -> #state{}.
schedule_reload_round(#state{reload_timer = Timer} = State) ->
    Now = erlang:monotonic_time(millisecond),
    Deadline =
        case Timer of
            undefined ->
                Now + ?RELOAD_COALESCE_MAX_MS;
            {OldRef, OldDeadline} ->
                _ = erlang:cancel_timer(OldRef),
                OldDeadline
        end,
    Delay = max(0, min(?RELOAD_COALESCE_MS, Deadline - Now)),
    TRef = erlang:start_timer(Delay, self(), start_reload_rounds),
    State#state{reload_timer = {TRef, Deadline}}.

-doc """
Start a reload round for every peer with `pending` class changes and no
round already running (BT-5729): one spawned, monitored process per peer
checks the whole set, with the peer's current generation (BT-5240) and one
fresh stamp, taken now, after every change in the set. A peer whose round
is still running keeps its new changes pending; they get a round of their
own when it ends (`reload_round_done/2`). Pending changes for a peer that
has left `nodes()` are dropped: its `nodedown` is on the way, and a new
connection gets connect-time checks.

Spawned, not inline: a slow or partitioned peer's erpc must never delay
this gen_server's delivery of another node's NodeUp/NodeDown; and one per
peer, so a slow peer never delays another's round. The stamp doubles as
the reload stamp the peer receives in `peer_class_checked`.

A peer whose round cannot start because the node is at its process limit
(BT-6917) keeps its changes pending too, and the timer is armed again.
""".
-spec start_reload_rounds(#state{}) -> #state{}.
start_reload_rounds(#state{skew = Skew} = State) ->
    Connected = nodes(),
    NewSkew = maps:map(
        fun
            (_Peer, #{pending := Pending} = Entry) when map_size(Pending) =:= 0 ->
                Entry;
            (_Peer, #{reload_worker := Worker} = Entry) when is_pid(Worker) ->
                Entry;
            (Peer, #{gen := Gen, pending := Pending} = Entry) ->
                case lists:member(Peer, Connected) of
                    true ->
                        Stamp = new_stamp(),
                        Start = fun() ->
                            spawn_monitor(fun() ->
                                check_shape_skew_on_reload(Peer, Gen, Stamp, Pending)
                            end)
                        end,
                        case beamtalk_late_spawn:attempt(Start) of
                            {ok, {Worker, _MRef}} ->
                                Entry#{pending := #{}, reload_worker := Worker};
                            system_limit ->
                                Entry
                        end;
                    false ->
                        Entry#{pending := #{}}
                end
        end,
        Skew
    ),
    State1 = State#state{skew = NewSkew},
    NotStarted = [
        Peer
     || Peer := #{pending := Pending, reload_worker := undefined} <- NewSkew,
        map_size(Pending) > 0
    ],
    case NotStarted of
        [] -> State1;
        _ -> schedule_reload_round(State1)
    end.

-doc """
A reload round's process `Pid` has ended (BT-5729): free its peer for the
next round, and schedule one if changes came in meanwhile. A round for a
connection that has since gone (its entry removed or replaced) matches no
entry and is ignored, as is any other `'DOWN'`.
""".
-spec reload_round_done(pid(), #state{}) -> #state{}.
reload_round_done(Pid, #state{skew = Skew} = State) ->
    case [Peer || Peer := #{reload_worker := Worker} <- Skew, Worker =:= Pid] of
        [Peer] ->
            #{Peer := #{pending := Pending} = Entry} = Skew,
            State1 = State#state{skew = Skew#{Peer := Entry#{reload_worker := undefined}}},
            case map_size(Pending) of
                0 -> State1;
                _ -> schedule_reload_round(State1)
            end;
        [] ->
            State
    end.

%%% ============================================================================
%%% Internal
%%% ============================================================================

-doc """
Publish a membership event on the system bus. Best-effort and fault-isolated,
matching the other runtime emit points (`beamtalk_actor`'s lifecycle
announcements): a failing announce must never crash the monitor and lose the
`monitor_nodes` subscription.
""".
-spec announce(atom(), map()) -> ok.
announce(EventClass, Fields) ->
    try
        beamtalk_announcements:system_announce(EventClass, Fields)
    catch
        Class:Reason ->
            ?LOG_WARNING("Failed to announce cluster event", #{
                domain => [beamtalk, runtime],
                event => EventClass,
                class => Class,
                reason => Reason
            })
    end,
    ok.

%%% ============================================================================
%%% Shape-version skew (ADR 0126 §5.3, Phase 4) — see the moduledoc.
%%% ============================================================================

-doc """
Subscribe this process to `EventClass`, `ClassLoaded` or `ClassRemoved`
(BT-5729), on the system bus, forwarding each event to itself as
`{'\$beamtalk_class_loaded', ClassName}` or
`{'\$beamtalk_class_removed', ClassName}` (a plain `handle_info` message,
matching the `nodeup`/`nodedown` messages this gen_server already handles)
rather than a raw `{beamtalk_announcement, ...}` tuple —
`system_announce/2` runs a `fun/1` handler caller-side in its own transient
process (`beamtalk_announcements:dispatch_one_veneer/5`), so this extracts
just the field this module needs before handing off.

Returns the subscription ref for `terminate/2` to unsubscribe, or none (logged)
when the bus refused it (should not happen in normal supervised startup —
`beamtalk_runtime_sup` starts `beamtalk_announcements` before this module —
but a test harness that starts this gen_server bare must not crash
`init/1` over it). A bus that refused it because the node is at its process
limit is asked again later (BT-6917).
""".
-spec subscribe_class_change(beamtalk_late_spawn:turn(), 'ClassLoaded' | 'ClassRemoved') ->
    [reference()].
subscribe_class_change(Try, EventClass) ->
    Self = self(),
    Tag =
        case EventClass of
            'ClassLoaded' -> '$beamtalk_class_loaded';
            'ClassRemoved' -> '$beamtalk_class_removed'
        end,
    Handler = fun(#{className := ClassName}) -> Self ! {Tag, ClassName} end,
    case beamtalk_announcements:subscribe(EventClass, Self, Handler, false) of
        {ok, SubRef} ->
            [SubRef];
        {error, #beamtalk_error{kind = resource_error}} ->
            ok = beamtalk_late_spawn:later(Try, {subscribe_class_change, EventClass}),
            [];
        {error, Reason} ->
            ?LOG_WARNING("Could not subscribe to class lifecycle events", #{
                domain => [beamtalk, runtime],
                event => EventClass,
                reason => Reason
            }),
            []
    end.

-doc """
Connect-time shape-manifest comparison (ADR 0126 §5.3): fetch `PeerNode`'s
manifest via `erpc` (`beamtalk_node:remote_shape_manifest/1` — the same
helper `Node>>shapeManifest` uses, AGENTS.md's no-duplicate-implementations
rule) and compare every class shared with this node's own
`beamtalk_release:shape_manifest/0` (the BT-3575 projection, never
re-derived). Each shared class's result goes to the tally, and a skew is
announced as `should_announce/3` says; matching-version and non-shared
classes stay silent. A class the tally holds that is not in both
manifests is cleared (`connect_shared`, BT-5729): that catches a removal
on either side whose event the monitor never saw, for instance while it
was restarting. Once the comparison has run, it tells the monitor
(`connect_check_done`), which takes the connection's baseline as in place;
a check that could not read the peer does not.

A peer that does not answer within the remote-call timeout, or has no room
for a process to answer for that long (BT-6962), is asked again,
up to `?CONNECT_RETRIES` times while it stays connected (BT-6792): no later
event would re-check the classes, so one slow answer would hide a skew until
the peer reconnects. Both manifests are read afresh. The stamp stays the
check's own, so a result from any check dispatched since is still kept over
the retry's.

Best-effort and fault-isolated like `announce/2` above: an unreachable peer
(already gone by the time this runs, a `connect_policy` mismatch — should
not occur since `nodeup` implies an established connection — or any other
erpc failure) is logged and dropped rather than crashing the monitor or
blocking the `NodeUp` announcement this runs alongside.
""".
-spec check_shape_skew_on_connect(node(), reference(), integer()) -> ok.
check_shape_skew_on_connect(PeerNode, Gen, Stamp) ->
    check_shape_skew_on_connect(PeerNode, Gen, Stamp, ?CONNECT_RETRIES).

-spec check_shape_skew_on_connect(node(), reference(), integer(), non_neg_integer()) -> ok.
check_shape_skew_on_connect(PeerNode, Gen, Stamp, Retries) ->
    try
        LocalManifest = beamtalk_release:shape_manifest(),
        Fetch = fun() -> beamtalk_node:remote_shape_manifest(PeerNode) end,
        case beamtalk_call_failure:when_room(PeerNode, Fetch) of
            {ok, RemoteManifest} ->
                maps:foreach(
                    fun(ClassName, LocalEntry) ->
                        case maps:find(ClassName, RemoteManifest) of
                            {ok, RemoteEntry} ->
                                announce_if_skewed(
                                    PeerNode,
                                    Gen,
                                    Stamp,
                                    ClassName,
                                    LocalEntry,
                                    RemoteEntry
                                );
                            error ->
                                ok
                        end
                    end,
                    LocalManifest
                ),
                %% Both manifests were read: a tallied class not in both is
                %% no longer shared (BT-5729).
                Shared = maps:keys(maps:with(maps:keys(RemoteManifest), LocalManifest)),
                gen_server:cast(?MODULE, {connect_shared, PeerNode, Gen, Stamp, Shared}),
                %% After its results, from the same process, so they are
                %% in place first.
                gen_server:cast(?MODULE, {connect_check_done, PeerNode, Gen});
            {error, #beamtalk_error{kind = Kind} = FetchReason} when
                Retries > 0, (Kind =:= timeout orelse Kind =:= resource_error)
            ->
                ?LOG_WARNING("Peer did not answer the shape manifest fetch on connect in time", #{
                    domain => [beamtalk, runtime],
                    node => PeerNode,
                    reason => FetchReason,
                    retries_left => Retries
                }),
                %% Never re-dial a peer that has gone meanwhile.
                case lists:member(PeerNode, nodes()) of
                    true -> check_shape_skew_on_connect(PeerNode, Gen, Stamp, Retries - 1);
                    false -> ok
                end;
            {error, FetchReason} ->
                ?LOG_WARNING("Could not fetch peer shape manifest on connect", #{
                    domain => [beamtalk, runtime],
                    node => PeerNode,
                    reason => FetchReason
                })
        end
    catch
        Class:Reason:Stacktrace ->
            ?LOG_WARNING("Shape-skew check failed on connect", #{
                domain => [beamtalk, runtime],
                node => PeerNode,
                class => Class,
                reason => Reason,
                stacktrace => Stacktrace
            })
    end,
    ok.

-doc """
Reload-time re-check (ADR 0126 §5.3): re-runs the comparison against
`PeerNode` for exactly the classes in `Pending`, the ones this node loaded
or removed since the last round against it, tagging every result with the
connection's generation `Gen` and `Stamp` (BT-5240). The classes are read
from the peer in batches of up to `?RELOAD_BATCH_SIZE`, one `erpc` each
(BT-5729), so a bulk load costs one round trip per peer, not one per
class.

Each class is re-read here (`local_class_state/1`, on its own: one that
raises affects no other), whatever event put it in the set:

- `present`: compared with the peer's entry (`check_peer_classes/4`).
- `absent`, confirmed gone from this node: any result the tally holds for
  it is cleared, and the peer is told (`classes_unshared`).
- `not_project` (a stdlib class, ADR 0098 — not this feature's concern):
  left alone, with no `erpc`.
- `unsettled`, or reading it raised: retried in a later round.

A class a `ClassRemoved` put in the set that does not read as `absent` is
retried too (and compared, if `present`): `removeFromSystem` announces
before it drops the registry row and the process unregisters last, so a
round can find it `present` or `not_project` part-way through. So is
every class of a batch the peer did not answer in time, or had no room to
answer. Retries go back
to the monitor (`reload_retry`) and last `?RELOAD_RETRIES` rounds; then
the tally keeps its result.
""".
-spec check_shape_skew_on_reload(node(), reference(), integer(), #{atom() => reload_ask()}) ->
    ok.
check_shape_skew_on_reload(PeerNode, Gen, Stamp, Pending) ->
    try
        %% Just these classes' entries, not the whole manifest (BT-5232).
        {Present, Gone, Retry} = maps:fold(
            fun(ClassName, {_Left, Origin} = Ask, {PresentAcc, GoneAcc, RetryAcc}) ->
                case safe_local_class_state(ClassName) of
                    {present, LocalEntry} ->
                        RetryAcc1 =
                            case Origin of
                                removed -> [{ClassName, Ask} | RetryAcc];
                                loaded -> RetryAcc
                            end,
                        {[{ClassName, LocalEntry} | PresentAcc], GoneAcc, RetryAcc1};
                    absent ->
                        {PresentAcc, [ClassName | GoneAcc], RetryAcc};
                    not_project when Origin =:= loaded ->
                        {PresentAcc, GoneAcc, RetryAcc};
                    _UnsettledOrNotYetGone ->
                        {PresentAcc, GoneAcc, [{ClassName, Ask} | RetryAcc]}
                end
            end,
            {[], [], []},
            Pending
        ),
        case Gone of
            [] -> ok;
            _ -> gen_server:cast(?MODULE, {classes_unshared, PeerNode, Gen, Stamp, Gone, true})
        end,
        TimedOut = lists:append([
            check_peer_classes(PeerNode, Gen, Stamp, Batch)
         || Batch <- batches(Present, ?RELOAD_BATCH_SIZE)
        ]),
        RetryAll =
            Retry ++
                [
                    {ClassName, maps:get(ClassName, Pending)}
                 || ClassName <- TimedOut, not lists:keymember(ClassName, 1, Retry)
                ],
        case RetryAll of
            [] -> ok;
            _ -> gen_server:cast(?MODULE, {reload_retry, PeerNode, Gen, RetryAll})
        end
    catch
        Class:Reason:Stacktrace ->
            ?LOG_WARNING("Shape-skew check failed on reload", #{
                domain => [beamtalk, runtime],
                node => PeerNode,
                classNames => maps:keys(Pending),
                class => Class,
                reason => Reason,
                stacktrace => Stacktrace
            })
    end,
    ok.

-doc "`List` split into consecutive lists of at most `Size` elements.".
-spec batches([T], pos_integer()) -> [[T]].
batches([], _Size) ->
    [];
batches(List, Size) when length(List) =< Size ->
    [List];
batches(List, Size) ->
    {Batch, Rest} = lists:split(Size, List),
    [Batch | batches(Rest, Size)].

-doc """
`local_class_state/1`, answering `unsettled` (so the class is retried)
when reading the class raises: one class must never fail the rest of its
round (BT-5729).
""".
-spec safe_local_class_state(atom()) -> local_class_state().
safe_local_class_state(ClassName) ->
    try
        local_class_state(ClassName)
    catch
        Class:Reason ->
            ?LOG_WARNING("Could not read a class's shape entry on reload", #{
                domain => [beamtalk, runtime],
                className => ClassName,
                class => Class,
                reason => Reason
            }),
            unsettled
    end.

-doc """
What a reload round finds about `ClassName` on this node (BT-5729):

- `{present, Entry}` — a live project-scope class, with its shape entry.
- `not_project` — a live class that is not one (a stdlib class, ADR 0098).
- `absent` — confirmed gone: no process registered under the class's
  name, and no registry row (`beamtalk_class_metadata`) either. That is
  the state a removal (`removeFromSystem`) leaves.
- `unsettled` — no process registered, but the registry row is still
  there: the class's process is restarting. Not evidence the class is
  gone, so it is never cleared on this; a later round re-reads it.

None of these but `absent` is evidence a class is gone; a removal part-way
through its teardown can read as any of them (see
`check_shape_skew_on_reload/4`).
""".
-spec local_class_state(atom()) -> local_class_state().
local_class_state(ClassName) ->
    case beamtalk_release:project_class_shape_entry(ClassName) of
        LocalEntry when is_map(LocalEntry) -> {present, LocalEntry};
        undefined -> class_presence(ClassName)
    end.

-doc """
For a class with no shape entry to compare: `not_project` while its
process is registered, `absent` when neither its process nor its registry
row exists, and `unsettled` in between (see `local_class_state/1`).
""".
-spec class_presence(atom()) -> absent | not_project | unsettled.
class_presence(ClassName) ->
    case beamtalk_class_registry:whereis_class(ClassName) of
        Pid when is_pid(Pid) ->
            not_project;
        undefined ->
            case beamtalk_class_metadata:lookup_module(ClassName) of
                not_found -> absent;
                {ok, _Module} -> unsettled
            end
    end.

-doc """
Each of `ClassNames`' shape entries on this node, for a peer's reload
round (BT-5729), called via `erpc`: the entry
(`beamtalk_release_shapes:class_shape_entry/1`), `absent` when the class
is confirmed gone here (`class_presence/1`), or `unknown` when it has no
entry and is not confirmed gone, or reading it raised. One class that
cannot be read never fails the others.
""".
-spec class_shape_states([atom()]) -> [peer_class_state()].
class_shape_states(ClassNames) ->
    [class_shape_state(ClassName) || ClassName <- ClassNames].

-spec class_shape_state(atom()) -> peer_class_state().
class_shape_state(ClassName) ->
    try
        case beamtalk_release_shapes:class_shape_entry(ClassName) of
            Entry when is_map(Entry) ->
                Entry;
            _NoEntry ->
                case class_presence(ClassName) of
                    absent -> absent;
                    _ -> unknown
                end
        end
    catch
        _:_ -> unknown
    end.

-doc """
The receiving side of a peer's reload check (BT-5232): compare `PeerNode`'s
new `PeerEntry` for `ClassName` with this node's current entry, updating
this node's tally and bus for the connection `Gen`, as a check stamped
`Stamp`. When either side is confirmed no longer to have the class
(`PeerEntry` is `removed`, or the class is `absent` here, see
`local_class_state/1`), any result the tally holds for it is cleared
(BT-5729); no entry is added for a class the tally never checked. A class
that is `unsettled` or `not_project` here is left alone, as before.
Fault-isolated like the other checks.
""".
-spec check_peer_reload(node(), reference(), integer(), atom(), notified_entry()) -> ok.
check_peer_reload(PeerNode, Gen, Stamp, ClassName, PeerEntry) ->
    try
        Unshared = {classes_unshared, PeerNode, Gen, Stamp, [ClassName], false},
        case PeerEntry of
            removed ->
                %% The peer has confirmed the class gone (BT-5729).
                gen_server:cast(?MODULE, Unshared);
            _ ->
                case local_class_state(ClassName) of
                    {present, OwnEntry} ->
                        announce_if_skewed(PeerNode, Gen, Stamp, ClassName, OwnEntry, PeerEntry);
                    absent ->
                        gen_server:cast(?MODULE, Unshared);
                    _NotProjectOrUnsettled ->
                        ok
                end
        end
    catch
        Class:Reason:Stacktrace ->
            ?LOG_WARNING("Shape-skew check failed for a peer's reload", #{
                domain => [beamtalk, runtime],
                node => PeerNode,
                className => ClassName,
                class => Class,
                reason => Reason,
                stacktrace => Stacktrace
            })
    end,
    ok.

-doc """
Connect-time version comparison (ADR 0126 Amendment (BT-5193) D3): read
`PeerNode`'s `beamtalk_version:dist_versions/0` and announce one
`NodeVersionSkew` when it differs from this node's (see
`version_read_outcome/1` for how a failed read counts). Nothing is announced
unless `Gen` is still `PeerNode`'s current connection when the read
finishes (BT-5240): a peer that has disconnected has had its `NodeDown`, and
a peer that has reconnected since has its own check, so announcing here
would describe a connection that is gone, or announce it twice.
Fault-isolated like the shape check.
""".
-spec check_version_skew_on_connect(node(), reference()) -> ok.
check_version_skew_on_connect(PeerNode, Gen) ->
    try
        Read = beamtalk_call_failure:when_room(PeerNode, fun() ->
            beamtalk_call_failure:erpc(
                PeerNode, beamtalk_version, dist_versions, [], ?BT_REMOTE_CALL_TIMEOUT
            )
        end),
        case version_read_outcome(Read) of
            {remote, Remote} ->
                announce_version_skew(PeerNode, Gen, Remote);
            unknown ->
                log_failed_version_read(PeerNode, Read, true),
                announce_version_skew(PeerNode, Gen, unknown);
            skip ->
                log_failed_version_read(PeerNode, Read, false)
        end
    catch
        Class:Reason:Stacktrace ->
            ?LOG_WARNING("Version-skew check failed on connect", #{
                domain => [beamtalk, runtime],
                node => PeerNode,
                class => Class,
                reason => Reason,
                stacktrace => Stacktrace
            })
    end,
    ok.

-spec announce_version_skew(node(), reference(), {integer(), binary()} | unknown) -> ok.
announce_version_skew(PeerNode, Gen, Remote) ->
    case version_skew_fields(PeerNode, beamtalk_version:dist_versions(), Remote) of
        none ->
            ok;
        Fields ->
            %% The monitor announces it, only if `Gen` is still current.
            gen_server:cast(?MODULE, {version_skew, PeerNode, Gen, Fields})
    end.

-spec log_failed_version_read(node(), term(), boolean()) -> ok.
log_failed_version_read(PeerNode, Read, Announced) ->
    ?LOG_WARNING("Could not read peer versions on connect", #{
        domain => [beamtalk, runtime],
        node => PeerNode,
        reason => Read,
        announced => Announced
    }).

-doc """
How a connect-time `dist_versions` read counts for `NodeVersionSkew`
(ADR 0126 Amendment (BT-5193) D3, as amended by BT-5240 and BT-6962):

- `{remote, {Wire, Version}}` — the peer answered; compare.
- `unknown` — the peer answered with an error, or with something that is
  not a version pair: most likely too old to export the function. That is
  real skew, announced with `nil` remote fields.
- `skip` — the read timed out, the peer dropped during it, or the peer had no
  room for a process to answer (BT-6962). None is evidence of skew, so nothing
  is announced; the failure is only logged.
""".
-spec version_read_outcome({ok, term()} | {error, beamtalk_call_failure:erpc_error()}) ->
    {remote, {integer(), binary()}} | unknown | skip.
version_read_outcome({ok, #{wireVersion := W, beamtalkVersion := V}}) when
    is_integer(W), is_binary(V)
->
    {remote, {W, V}};
version_read_outcome({error, timeout}) ->
    skip;
version_read_outcome({error, {node_down, _}}) ->
    skip;
version_read_outcome({error, Failure}) ->
    case beamtalk_call_failure:no_room(Failure) of
        true -> skip;
        false -> unknown
    end;
version_read_outcome(_Other) ->
    unknown.

-doc """
The `NodeVersionSkew` fields for `PeerNode`, or `none` when the local and
remote `{wireVersion, beamtalkVersion}` pairs match. `unknown` (the peer
could not answer) always differs, with `nil` remote fields.
""".
-spec version_skew_fields(
    node(),
    #{wireVersion := pos_integer(), beamtalkVersion := binary()},
    {integer(), binary()} | unknown
) -> map() | none.
version_skew_fields(_PeerNode, #{wireVersion := W, beamtalkVersion := V}, {W, V}) ->
    none;
version_skew_fields(PeerNode, #{wireVersion := LocalW, beamtalkVersion := LocalV}, Remote) ->
    {RemoteW, RemoteV} =
        case Remote of
            {W, V} -> {W, beamtalk_primitive:string_from_binary(V)};
            unknown -> {nil, nil}
        end,
    #{
        node => beamtalk_node:from_atom(PeerNode),
        localWireVersion => LocalW,
        remoteWireVersion => RemoteW,
        localBeamtalkVersion => beamtalk_primitive:string_from_binary(LocalV),
        remoteBeamtalkVersion => RemoteV
    }.

-doc """
Re-query `PeerNode`'s entries for exactly the classes in `LocalEntries` in
one `erpc` to its `class_shape_states/1` (BT-5729), and compare each with
this node's. That function reads each class on its own, so one class the
peer cannot read (`unknown`) does not fail the others; such a class is
left alone. A class the peer confirms it no longer has (`absent`) is
unshared: any result the tally holds for it is cleared
(`classes_unshared`, without a notification: the peer has nothing to
clear). Each compared class's entry is also sent to the peer, so its tally
sees the reload too.

A peer too old to export `class_shape_states/1` answers the call with
`undef`; the classes are then read one `erpc` each, as before BT-5729,
and a class the peer has no entry for is left alone, since such a peer
cannot say whether it is gone. Any other failure is logged the same way
`check_shape_skew_on_connect/3` logs its own fetch failure, so a peer that
goes unreachable mid-reload-check doesn't look identical to "checked, no
skew found" when debugging a missed announcement.

Answers the classes to retry: every class of a call that timed out, or that the
peer had no room to answer (an unreachable peer is not retried: its `nodedown`
is on the way).
""".
-spec check_peer_classes(
    node(), reference(), integer(), [{atom(), beamtalk_release_shapes:shape_entry()}]
) -> [atom()].
check_peer_classes(PeerNode, Gen, Stamp, LocalEntries) ->
    ClassNames = [ClassName || {ClassName, _} <- LocalEntries],
    IsState = fun(State) -> State =:= absent orelse State =:= unknown orelse is_map(State) end,
    Read = fun() ->
        beamtalk_call_failure:erpc(
            PeerNode,
            ?MODULE,
            class_shape_states,
            [ClassNames],
            ?BT_REMOTE_CALL_TIMEOUT,
            fun(States) ->
                is_list(States) andalso length(States) =:= length(ClassNames) andalso
                    lists:all(IsState, States)
            end
        )
    end,
    case beamtalk_call_failure:when_room(PeerNode, Read) of
        {ok, RemoteStates} ->
            Absent = lists:filtermap(
                fun
                    ({{ClassName, _LocalEntry}, absent}) ->
                        {true, ClassName};
                    ({{_ClassName, _LocalEntry}, unknown}) ->
                        false;
                    ({{ClassName, LocalEntry}, RemoteEntry}) ->
                        compare_peer_class(
                            PeerNode, Gen, Stamp, ClassName, LocalEntry, RemoteEntry
                        ),
                        false
                end,
                lists:zip(LocalEntries, RemoteStates)
            ),
            case Absent of
                [] ->
                    ok;
                _ ->
                    gen_server:cast(
                        ?MODULE, {classes_unshared, PeerNode, Gen, Stamp, Absent, false}
                    )
            end,
            [];
        {error, {other, undef}} ->
            %% A peer without `class_shape_states/1`.
            lists:filtermap(
                fun({ClassName, LocalEntry}) ->
                    case check_one_peer_class(PeerNode, Gen, Stamp, ClassName, LocalEntry) of
                        retry -> {true, ClassName};
                        ok -> false
                    end
                end,
                LocalEntries
            );
        {error, Reason} ->
            log_peer_class_fetch_failure(PeerNode, ClassNames, Reason),
            case may_pass(Reason) of
                true -> ClassNames;
                false -> []
            end
    end.

%% Whether a later call to the same peer may answer. A peer that has gone may not: its
%% next connection has checks of its own.
-spec may_pass(beamtalk_call_failure:erpc_error()) -> boolean().
may_pass(timeout) -> true;
may_pass(Reason) -> beamtalk_call_failure:no_room(Reason).

-doc """
The per-class fallback of `check_peer_classes/4`, for a peer too old to
answer `class_shape_states/1`: read `PeerNode`'s entry for `ClassName`
alone and compare it. No entry (`undefined`) is left alone: such a peer
cannot confirm the class is gone. Answers `retry` when the call timed out, or the
peer had no room to answer.
""".
-spec check_one_peer_class(
    node(), reference(), integer(), atom(), beamtalk_release_shapes:shape_entry()
) -> ok | retry.
check_one_peer_class(PeerNode, Gen, Stamp, ClassName, LocalEntry) ->
    Read = fun() ->
        beamtalk_call_failure:erpc(
            PeerNode,
            beamtalk_release_shapes,
            class_shape_entry,
            [ClassName],
            ?BT_REMOTE_CALL_TIMEOUT,
            fun(Entry) -> Entry =:= undefined orelse is_map(Entry) end
        )
    end,
    case beamtalk_call_failure:when_room(PeerNode, Read) of
        {ok, RemoteEntry} when is_map(RemoteEntry) ->
            compare_peer_class(PeerNode, Gen, Stamp, ClassName, LocalEntry, RemoteEntry);
        {ok, undefined} ->
            ok;
        {error, Reason} ->
            log_peer_class_fetch_failure(PeerNode, [ClassName], Reason),
            case may_pass(Reason) of
                true -> retry;
                false -> ok
            end
    end.

-doc """
Compare one class's entries (`announce_if_skewed/6`) and tell the peer,
so its tally and bus see the reload too (BT-5232), with this reload's
stamp so it can order two reloads of one class (BT-5240). Sent by the
monitor, and only while `Gen` is current.
""".
-spec compare_peer_class(
    node(),
    reference(),
    integer(),
    atom(),
    beamtalk_release_shapes:shape_entry(),
    beamtalk_release_shapes:shape_entry()
) -> ok.
compare_peer_class(PeerNode, Gen, Stamp, ClassName, LocalEntry, RemoteEntry) ->
    announce_if_skewed(PeerNode, Gen, Stamp, ClassName, LocalEntry, RemoteEntry),
    gen_server:cast(
        ?MODULE, {send_peer_class_checked, PeerNode, Gen, ClassName, LocalEntry, Stamp}
    ).

-spec log_peer_class_fetch_failure(node(), [atom()], term()) -> ok.
log_peer_class_fetch_failure(PeerNode, ClassNames, Reason) ->
    ?LOG_WARNING("Could not fetch peer class shape entries on reload", #{
        domain => [beamtalk, runtime],
        node => PeerNode,
        classNames => ClassNames,
        reason => Reason
    }).

-doc """
Report whether `LocalEntry`/`RemoteEntry`'s `version` differ, so that the
monitor keeps its queryable skew tally (`skew_count/1`) in sync either way —
the `nodes` op's per-peer count is exactly "how many classes this function
has found skewed for that peer and not yet found matching again" (ADR 0126
§8, Phase 7 / BT-3605). Runs in a spawned, non-gen_server process (see
the moduledoc), so the result is a cast, not a direct state mutation. The
cast carries the check's generation and stamp (BT-5240); the monitor
announces `NodeShapeSkew` only if it keeps the result and
`should_announce/3` allows it.
""".
-spec announce_if_skewed(
    node(),
    reference(),
    integer(),
    atom(),
    beamtalk_release_shapes:shape_entry(),
    beamtalk_release_shapes:shape_entry()
) -> ok.
announce_if_skewed(
    PeerNode,
    Gen,
    Stamp,
    ClassName,
    #{version := LocalVersion},
    #{version := RemoteVersion}
) when
    LocalVersion =/= RemoteVersion
->
    gen_server:cast(
        ?MODULE,
        {skew_detected, PeerNode, Gen, Stamp, ClassName, {LocalVersion, RemoteVersion}}
    );
announce_if_skewed(PeerNode, Gen, Stamp, ClassName, _LocalEntry, _RemoteEntry) ->
    gen_server:cast(?MODULE, {skew_cleared, PeerNode, Gen, Stamp, ClassName}).
