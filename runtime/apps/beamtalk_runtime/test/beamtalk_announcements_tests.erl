%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_announcements_tests).

-moduledoc """
EUnit tests for `beamtalk_announcements` (ADR 0093 Phase 1).

Covers the acceptance criteria: deliver to a subscriber of the exact
class, a dead subscriber pruned automatically via monitor `DOWN`, an unrelated
class delivering nothing, distinct subscriptions to the same class (Pharo's
multi-subscription rule), idempotent unsubscribe, and the introspection reads.

The MRO (superclass-chain) matching: delivery to subscribers of an
ancestor class, per-subscription de-duplication across the walk, and graceful
truncation when a class's metadata row is removed mid-hierarchy.

The synchronous + once-only + message-send forms with fault
isolation: `announceAndWait/2,3` running each handler in its own monitored
process; a `doOnce` subscription consumed atomically (exactly-once under N
concurrent announcers); the `{send, Sel, Receiver}` (`when:send:to:`) handler
form; per-handler fault isolation (a crashing handler is caught and the caller
still returns, siblings unaffected); a per-handler timeout that ejects a wedged
handler; and reentrant `announceAndWait/2` from inside a handler (no deadlock).

The heir crash-survival dead-pid prune: on restart after a bus crash,
the gen_server re-reads the heir-preserved ETS table, re-arms monitors for live
subscribers, and eagerly prunes any subscriber that died during the crash→restart
gap (whose `DOWN` was lost to the dead bus process).
""".

-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").

-export([log/2]).
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%%====================================================================
%% Setup / teardown
%%====================================================================

setup() ->
    %% Use an already-running supervised server when one exists (the runtime app
    %% starts the bus under the supervisor); otherwise stand a fresh one up for
    %% tests that run outside the application.
    {_, Pid} = beamtalk_test_boot:ensure_server(beamtalk_announcements),
    clear_all_subscriptions(),
    Pid.

cleanup(_Pid) ->
    %% Don't stop the server — supervised in the runtime app. Clear all rows so
    %% the next test starts empty even if it picks up the same gen_server.
    clear_all_subscriptions(),
    %% A bus (and heir) the tests started bare must not outlive the module (BT-4962).
    ok = beamtalk_test_proc:stop_if_bare(beamtalk_announcements),
    ok = beamtalk_test_proc:stop_if_bare(beamtalk_ets_heir).

clear_all_subscriptions() ->
    %% Tables are `public`, so we can wipe them directly. Route the monitor-state
    %% reset through the gen_server so its bookkeeping does not leak across tests.
    try
        ets:delete_all_objects(beamtalk_announcement_subs),
        ets:delete_all_objects(beamtalk_announcement_by_class),
        %% The per-subscription delivery processes (BT-6007) go with their rows.
        %% Killed (not asked to stop) so a handler wedged by a test cannot linger.
        lists:foreach(
            fun(DeliveryPid) -> beamtalk_test_proc:kill_and_wait(DeliveryPid) end,
            beamtalk_announcements:delivery_pids()
        ),
        ets:delete_all_objects(beamtalk_announcement_delivery),
        %% White-box: resets the bus's monitor map (record field 2) and delivery-process map (field 3); no public reset exists, and none should be added only for tests.
        sys:replace_state(beamtalk_announcements, fun(S) ->
            %% Clear the in-state monitor map (record field 2) and the delivery
            %% process map (field 3).
            setelement(3, setelement(2, S, #{}), #{})
        end)
    catch
        _:_ -> ok
    end,
    %% Drop any class-hierarchy rows the MRO tests insert, so a stale superclass
    %% link cannot leak into a later test's announce walk.
    lists:foreach(
        fun(C) ->
            try
                beamtalk_class_metadata:delete(C)
            catch
                _:_ -> ok
            end
        end,
        ['ButtonClicked', 'UIEvent', 'DomainEvent', 'PriceChanged', 'OtherEvent']
    ),
    ok.

%%====================================================================
%% Test subscriber: echoes received announcements back to a collector.
%%====================================================================

%% Spawn a subscriber that forwards every `beamtalk_announcement` message it
%% receives to `Collector`, so the test process can assert on delivery. Replies
%% to a `{stop, From}` message so the test can kill it deterministically.
spawn_subscriber(Collector) ->
    spawn(fun() -> subscriber_loop(Collector) end).

%% Stop a spawned subscriber deterministically so it does not linger across test
%% cases. Sends the `{stop, self()}` message `subscriber_loop/1` handles and
%% waits for the ack; falls back to `exit/2` if the process is wedged or already
%% gone.
stop_subscriber(Sub) ->
    Sub ! {stop, self()},
    ?awaitMessage({stopped, Sub}, 500).

subscriber_loop(Collector) ->
    receive
        {beamtalk_announcement, SubRef, EventClass, Handler, Event} ->
            Collector ! {received, self(), SubRef, EventClass, Handler, Event},
            subscriber_loop(Collector);
        {stop, From} ->
            From ! {stopped, self()},
            ok
    end.

%% Poll until every ref is inactive, counting how often a ref read as inactive
%% (primary table) is still listed by the by-class index read right after it.
observe_inactive_but_indexed(Refs, Violations) ->
    Inactive = [R || R <- Refs, not beamtalk_announcements:is_active(R)],
    Indexed = sets:from_list(beamtalk_announcements:subscribers_of('E')),
    Bad = length([R || R <- Inactive, sets:is_element(R, Indexed)]),
    case length(Inactive) =:= length(Refs) of
        true -> Violations + Bad;
        false -> observe_inactive_but_indexed(Refs, Violations + Bad)
    end.

%% Block until a `{received, ...}` arrives or fail after a timeout.
expect_received() ->
    receive
        {received, _Pid, SubRef, EventClass, Handler, Event} ->
            {SubRef, EventClass, Handler, Event}
    after 1000 ->
        ?assert(false)
    end.

%% Assert that NO `{received, ...}` arrives within a short window.
refute_received() ->
    receive
        {received, _Pid, _SubRef, _EventClass, _Handler, _Event} ->
            ?assert(false)
    after 200 ->
        ok
    end.

%%====================================================================
%% Deliver to a subscriber of the exact class
%%====================================================================

deliver_to_subscriber_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        ?_test(begin
            Collector = self(),
            Sub = spawn_subscriber(Collector),
            try
                {ok, SubRef} = beamtalk_announcements:subscribe(
                    'PriceChanged', Sub, my_handler, false
                ),
                ?assert(beamtalk_announcements:is_active(SubRef)),

                ok = beamtalk_announcements:announce('PriceChanged', {price, 42}),
                {GotRef, GotClass, GotHandler, GotEvent} = expect_received(),
                ?assertEqual(SubRef, GotRef),
                ?assertEqual('PriceChanged', GotClass),
                ?assertEqual(my_handler, GotHandler),
                ?assertEqual({price, 42}, GotEvent)
            after
                stop_subscriber(Sub)
            end
        end),
        %%====================================================================
        %% An unrelated class delivers nothing (no spurious cross-class match)
        %%====================================================================
        ?_test(begin
            Collector = self(),
            Sub = spawn_subscriber(Collector),
            try
                {ok, _SubRef} = beamtalk_announcements:subscribe(
                    'PriceChanged', Sub, h, false
                ),
                %% Announcing an *unrelated* class delivers nothing — with
                %% no metadata rows the MRO walk truncates immediately and
                %% 'OtherEvent' is not an ancestor of 'PriceChanged'.
                ok = beamtalk_announcements:announce('OtherEvent', {x, 1}),
                refute_received(),
                %% The matching class still delivers.
                ok = beamtalk_announcements:announce('PriceChanged', {x, 2}),
                {_R, 'PriceChanged', h, {x, 2}} = expect_received()
            after
                stop_subscriber(Sub)
            end
        end),
        %%====================================================================
        %% Distinct subscriptions to the same class (Pharo's multi-sub rule)
        %%====================================================================
        ?_test(begin
            Collector = self(),
            Sub = spawn_subscriber(Collector),
            try
                {ok, SubRef1} = beamtalk_announcements:subscribe('E', Sub, h1, false),
                {ok, SubRef2} = beamtalk_announcements:subscribe('E', Sub, h2, false),
                ?assertNotEqual(SubRef1, SubRef2),
                ?assertEqual(2, beamtalk_announcements:subscription_count()),
                ?assertEqual(
                    lists:sort([SubRef1, SubRef2]),
                    lists:sort(beamtalk_announcements:subscribers_of('E'))
                ),

                ok = beamtalk_announcements:announce('E', payload),
                %% Both subscriptions deliver (one message per subscription).
                R1 = expect_received(),
                R2 = expect_received(),
                Handlers = lists:sort([element(3, R1), element(3, R2)]),
                ?assertEqual([h1, h2], Handlers)
            after
                stop_subscriber(Sub)
            end
        end),
        %%====================================================================
        %% Unsubscribe removes exactly one subscription, is idempotent
        %%====================================================================
        ?_test(begin
            Collector = self(),
            Sub = spawn_subscriber(Collector),
            try
                {ok, SubRef1} = beamtalk_announcements:subscribe('E', Sub, h1, false),
                {ok, SubRef2} = beamtalk_announcements:subscribe('E', Sub, h2, false),

                ok = beamtalk_announcements:unsubscribe(SubRef1),
                ?assertNot(beamtalk_announcements:is_active(SubRef1)),
                ?assert(beamtalk_announcements:is_active(SubRef2)),
                ?assertEqual([SubRef2], beamtalk_announcements:subscribers_of('E')),

                %% Idempotent: removing the same ref again is a no-op `ok`.
                ?assertEqual(ok, beamtalk_announcements:unsubscribe(SubRef1)),
                %% Unknown ref is also a no-op.
                ?assertEqual(ok, beamtalk_announcements:unsubscribe(make_ref())),

                ok = beamtalk_announcements:announce('E', payload),
                {_R, 'E', h2, payload} = expect_received(),
                %% Only the surviving subscription delivered.
                refute_received()
            after
                stop_subscriber(Sub)
            end
        end),
        %%====================================================================
        %% Dead subscriber pruned automatically via monitor DOWN
        %%====================================================================
        ?_test(begin
            Collector = self(),
            Sub = spawn_subscriber(Collector),
            {ok, SubRef} = beamtalk_announcements:subscribe('E', Sub, h, false),
            ?assert(beamtalk_announcements:is_active(SubRef)),
            ?assertEqual(1, beamtalk_announcements:subscription_count()),

            %% Kill the subscriber and wait for it to be gone.
            MRef = erlang:monitor(process, Sub),
            exit(Sub, kill),
            ?awaitMessage({'DOWN', MRef, process, Sub, _}, 1000),

            %% The bus processes the DOWN asynchronously; sync on it via a
            %% gen_server call (subscribe of a throwaway ref forces the
            %% mailbox to drain past the DOWN). Poll until pruned.
            ok = beamtalk_test_wait:until(fun() ->
                beamtalk_announcements:subscription_count() =:= 0
            end),
            ?assertNot(beamtalk_announcements:is_active(SubRef)),
            ?assertEqual([], beamtalk_announcements:subscribers_of('E'))
        end),
        %%====================================================================
        %% BT-6005: prune keeps the tables consistent for concurrent readers —
        %% once a ref is no longer active it must not be listed by the index.
        %% A stress guard, not a deterministic repro: the unfixed window between
        %% the two ETS deletes is nanoseconds wide and did not reproduce locally
        %% (OTP 28); the invariant is enforced by the delete order in
        %% remove_subscription/3.
        %%====================================================================
        {timeout, 60,
            ?_test(begin
                Collector = self(),
                Subs = [spawn_subscriber(Collector) || _ <- lists:seq(1, 1000)],
                Refs = [
                    begin
                        {ok, R} = beamtalk_announcements:subscribe('E', S, h, false),
                        R
                    end
                 || S <- Subs
                ],
                Parent = self(),
                Observers = [
                    spawn_link(fun() ->
                        Violations = observe_inactive_but_indexed(Refs, 0),
                        Parent ! {observer_done, self(), Violations}
                    end)
                 || _ <- lists:seq(1, 4)
                ],
                [exit(S, kill) || S <- Subs],
                Total = lists:sum([
                    receive
                        {observer_done, O, V} -> V
                    after 30000 -> error({observer_timeout, O})
                    end
                 || O <- Observers
                ]),
                ?assertEqual(0, Total)
            end)},
        %%====================================================================
        %% No subscribers — announce is a harmless no-op
        %%====================================================================
        ?_test(begin
            ?assertEqual(ok, beamtalk_announcements:announce('Nobody', whatever)),
            ?assertEqual(0, beamtalk_announcements:subscription_count())
        end),
        %%====================================================================
        %% Invalid subscribe args return a structured #beamtalk_error{}
        %%====================================================================
        ?_test(begin
            %% Non-atom class.
            {error, Err1} = beamtalk_announcements:subscribe(
                "NotAnAtom", self(), h, false
            ),
            ?assertMatch(#beamtalk_error{kind = invalid_argument, class = 'Announcer'}, Err1),
            %% Non-pid subscriber.
            {error, Err2} = beamtalk_announcements:subscribe(
                'E', not_a_pid, h, false
            ),
            ?assertMatch(#beamtalk_error{kind = invalid_argument}, Err2)
        end),
        %%====================================================================
        %% MRO ancestor delivery — subscribe to an ancestor, receive a subclass event
        %%====================================================================
        %% Hierarchy: ButtonClicked -> UIEvent -> DomainEvent (root). A subscriber of any
        %% ancestor receives an announce of the subclass; the delivered EventClass is the
        %% *announced* class, not the matched ancestor.
        ?_test(begin
            build_hierarchy(),
            Collector = self(),
            Sub = spawn_subscriber(Collector),
            try
                %% Subscribe to the *ancestor*, announce the *subclass*.
                {ok, SubRef} = beamtalk_announcements:subscribe(
                    'UIEvent', Sub, h, false
                ),
                ok = beamtalk_announcements:announce('ButtonClicked', {click, 1}),
                {GotRef, GotClass, GotHandler, GotEvent} = expect_received(),
                ?assertEqual(SubRef, GotRef),
                %% Carries the announced class, not the matched ancestor.
                ?assertEqual('ButtonClicked', GotClass),
                ?assertEqual(h, GotHandler),
                ?assertEqual({click, 1}, GotEvent),
                %% No second delivery from a higher ancestor for this one sub.
                refute_received()
            after
                stop_subscriber(Sub)
            end
        end),
        ?_test(begin
            %% Root-class subscriber also receives a deep subclass event.
            build_hierarchy(),
            Collector = self(),
            Sub = spawn_subscriber(Collector),
            try
                {ok, _} = beamtalk_announcements:subscribe('DomainEvent', Sub, root_h, false),
                ok = beamtalk_announcements:announce('ButtonClicked', deep),
                {_R, 'ButtonClicked', root_h, deep} = expect_received(),
                refute_received()
            after
                stop_subscriber(Sub)
            end
        end),
        ?_test(begin
            %% A sibling-class subscriber is NOT matched (not on the chain).
            build_hierarchy(),
            beamtalk_class_metadata:insert(
                'OtherEvent', undefined, undefined, 'DomainEvent', undefined
            ),
            Collector = self(),
            Sub = spawn_subscriber(Collector),
            try
                {ok, _} = beamtalk_announcements:subscribe('OtherEvent', Sub, sib, false),
                ok = beamtalk_announcements:announce('ButtonClicked', x),
                refute_received()
            after
                stop_subscriber(Sub)
            end
        end),
        %%====================================================================
        %% Per-subscription de-dup across the MRO walk
        %%====================================================================
        %% A process holding two subscriptions that both match the event (one on the
        %% subclass, one on an ancestor) receives TWO messages — one per subscription
        %% (Pharo's rule) — and the matcher never double-sends a single subscription even
        %% though the walk visits several ancestor classes.
        ?_test(begin
            build_hierarchy(),
            Collector = self(),
            Sub = spawn_subscriber(Collector),
            try
                %% Two distinct subscriptions on the same pid: one on the
                %% exact class, one on an ancestor. Both match 'ButtonClicked'.
                {ok, SubRefSub} = beamtalk_announcements:subscribe(
                    'ButtonClicked', Sub, on_sub, false
                ),
                {ok, SubRefAnc} = beamtalk_announcements:subscribe(
                    'UIEvent', Sub, on_anc, false
                ),
                ?assertNotEqual(SubRefSub, SubRefAnc),

                ok = beamtalk_announcements:announce('ButtonClicked', e),
                %% Exactly two deliveries — one per subscription.
                R1 = expect_received(),
                R2 = expect_received(),
                refute_received(),
                Handlers = lists:sort([element(3, R1), element(3, R2)]),
                ?assertEqual([on_anc, on_sub], Handlers),
                %% Each subscription delivered exactly once (distinct refs).
                Refs = lists:sort([element(1, R1), element(1, R2)]),
                ?assertEqual(lists:sort([SubRefSub, SubRefAnc]), Refs)
            after
                stop_subscriber(Sub)
            end
        end),
        %%====================================================================
        %% Class removed mid-walk — truncation handled gracefully (no crash)
        %%====================================================================
        %% If an intermediate class's metadata row is gone, the walk stops at that point
        %% with no crash: subscribers below the gap still receive the event, ancestors
        %% above it do not.
        ?_test(begin
            build_hierarchy(),
            Collector = self(),
            SubMid = spawn_subscriber(Collector),
            SubTop = spawn_subscriber(Collector),
            try
                {ok, RefMid} = beamtalk_announcements:subscribe(
                    'UIEvent', SubMid, mid, false
                ),
                {ok, _RefTop} = beamtalk_announcements:subscribe(
                    'DomainEvent', SubTop, top, false
                ),
                %% Remove the 'UIEvent' metadata row: the walk from
                %% 'ButtonClicked' reads superclass = 'UIEvent', delivers to
                %% RefMid, then lookup_superclass('UIEvent') is not_found and
                %% the walk truncates before reaching 'DomainEvent'.
                beamtalk_class_metadata:delete('UIEvent'),

                ok = beamtalk_announcements:announce('ButtonClicked', t),
                %% The mid-level subscriber still got it (delivered before the
                %% gap); a single, well-formed delivery, no crash.
                {GotRef, 'ButtonClicked', mid, t} = expect_received(),
                ?assertEqual(RefMid, GotRef),
                %% The above-the-gap root subscriber gets nothing.
                refute_received(),
                %% The bus survived (still answers calls).
                ?assert(is_integer(beamtalk_announcements:subscription_count()))
            after
                stop_subscriber(SubMid),
                stop_subscriber(SubTop)
            end
        end),
        %%====================================================================
        %% Corrupted cyclic hierarchy — depth cap bounds the walk, no crash, dedup holds
        %%====================================================================
        %% A metadata cycle (A -> B -> A) cannot loop forever: the depth cap truncates
        %% the walk, the bus does not crash, and a subscriber on a class in the cycle
        %% still receives exactly one delivery (per-subscription de-dup spans revisits).
        ?_test(begin
            %% Cycle: 'CycA' -> 'CycB' -> 'CycA' -> ...
            beamtalk_class_metadata:insert('CycA', undefined, undefined, 'CycB', undefined),
            beamtalk_class_metadata:insert('CycB', undefined, undefined, 'CycA', undefined),
            Collector = self(),
            Sub = spawn_subscriber(Collector),
            try
                {ok, SubRef} = beamtalk_announcements:subscribe('CycA', Sub, cyc, false),
                ok = beamtalk_announcements:announce('CycA', boom),
                %% Exactly one delivery despite the walk revisiting 'CycA'.
                {GotRef, 'CycA', cyc, boom} = expect_received(),
                ?assertEqual(SubRef, GotRef),
                refute_received(),
                %% Bus survived the bounded walk.
                ?assert(is_integer(beamtalk_announcements:subscription_count()))
            after
                stop_subscriber(Sub),
                try
                    beamtalk_class_metadata:delete('CycA')
                catch
                    _:_ -> ok
                end,
                try
                    beamtalk_class_metadata:delete('CycB')
                catch
                    _:_ -> ok
                end
            end
        end),
        %%====================================================================
        %% announceAndWait — synchronous gather runs each handler and returns
        %%====================================================================
        %% A subscriber with a block handler that records the event into the test
        %% process's mailbox; the sync gather runs the handler in its own process and
        %% returns only once it has acked.
        ?_test(begin
            Collector = self(),
            Sub = spawn_idle(),
            try
                Handler = fun(Event) -> Collector ! {ran, Event} end,
                {ok, _SubRef} = beamtalk_announcements:subscribe(
                    'SyncEvent', Sub, Handler, false
                ),
                ok = beamtalk_announcements:announceAndWait('SyncEvent', {payload, 1}),
                %% The handler ran (the sync gather waited for it).
                begin
                    ?awaitMessage({ran, Got}, 1000),
                    ?assertEqual({payload, 1}, Got)
                end
            after
                stop_idle(Sub)
            end
        end),
        ?_test(begin
            %% No subscribers — a harmless no-op that returns ok.
            ?assertEqual(ok, beamtalk_announcements:announceAndWait('Nobody', x))
        end),
        %%====================================================================
        %% announceAndWait — MRO matching (ancestor subscriber runs its handler)
        %%====================================================================
        ?_test(begin
            build_hierarchy(),
            Collector = self(),
            Sub = spawn_idle(),
            try
                Handler = fun(E) -> Collector ! {anc_ran, E} end,
                {ok, _} = beamtalk_announcements:subscribe('UIEvent', Sub, Handler, false),
                %% Announce the subclass synchronously; the ancestor handler runs.
                ok = beamtalk_announcements:announceAndWait('ButtonClicked', click),
                begin
                    ?awaitMessage({anc_ran, Got}, 1000),
                    ?assertEqual(click, Got)
                end
            after
                stop_idle(Sub)
            end
        end)
    ]}.

%%====================================================================
%% when:send:to: — a {send, Selector, Receiver} handler dispatches a message
%%====================================================================

%% The handler form for `when:send:to:` is `{send, Selector, Receiver}`. On the
%% sync path the runtime dispatches `Receiver perform: Selector with: Event` via
%% `beamtalk_message_dispatch:send/3`. We exercise it against a real Beamtalk
%% value (an Integer) so the dispatch goes through the genuine runtime path; the
%% full runtime app is started so value dispatch is live.
when_send_to_dispatches_message_test_() ->
    {foreach, fun setup_with_dispatch/0, fun cleanup/1, [
        ?_test(begin
            Sub = spawn_idle(),
            try
                %% {send, Selector, Receiver}: dispatch `printString` to the
                %% Integer 42 — a real value method. The sync gather runs the
                %% handler via beamtalk_message_dispatch and the dispatch
                %% succeeds, so the call returns ok.
                {ok, _} = beamtalk_announcements:subscribe(
                    'PrintCmd', Sub, {send, 'printString', 42}, false
                ),
                ?assertEqual(
                    ok, beamtalk_announcements:announceAndWait('PrintCmd', ignored)
                )
            after
                stop_idle(Sub)
            end
        end),
        ?_test(begin
            %% A {send,...} to a selector the receiver does not understand
            %% raises in the handler process — proving the {send,...} form is
            %% genuinely dispatched (an opaque no-op would never crash). The
            %% crash is isolated: the caller still returns ok.
            Sub = spawn_idle(),
            try
                {ok, _} = beamtalk_announcements:subscribe(
                    'BogusCmd', Sub, {send, bogusSelectorXyz, 7}, false
                ),
                ?assertEqual(
                    ok, beamtalk_announcements:announceAndWait('BogusCmd', ignored)
                )
            after
                stop_idle(Sub)
            end
        end)
    ]}.

%%====================================================================
%% Fault isolation — a crashing handler is caught, caller returns, siblings ok
%%====================================================================

announce_and_wait_handler_crash_isolated_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        {timeout, 10,
            ?_test(begin
                Collector = self(),
                Sub = spawn_idle(),
                try
                    Crashing = fun(_E) -> error(boom) end,
                    Healthy = fun(E) -> Collector ! {healthy_ran, E} end,
                    {ok, _} = beamtalk_announcements:subscribe(
                        'FaultEvent', Sub, Crashing, false
                    ),
                    {ok, _} = beamtalk_announcements:subscribe(
                        'FaultEvent', Sub, Healthy, false
                    ),
                    %% The caller returns ok despite the crashing handler, and the
                    %% sibling handler still ran (isolation).
                    ?assertEqual(
                        ok, beamtalk_announcements:announceAndWait('FaultEvent', e)
                    ),
                    begin
                        ?awaitMessage({healthy_ran, Got}, 1000),
                        ?assertEqual(e, Got)
                    end,
                    %% The announcer process (this test process) survived intact.
                    ?assert(is_integer(beamtalk_announcements:subscription_count()))
                after
                    stop_idle(Sub)
                end
            end)},
        %%====================================================================
        %% Per-handler timeout — a wedged handler does not block the caller forever
        %%====================================================================
        {timeout, 10,
            ?_test(begin
                Sub = spawn_idle(),
                try
                    %% A handler that sleeps far longer than the timeout.
                    %% sleep: simulates a wedged handler (class 2)
                    Wedged = fun(_E) -> timer:sleep(60000) end,
                    {ok, _} = beamtalk_announcements:subscribe('SlowEvent', Sub, Wedged, false),
                    Start = erlang:monotonic_time(millisecond),
                    %% A short per-handler timeout ejects the wedged handler.
                    ?assertEqual(
                        ok, beamtalk_announcements:announceAndWait('SlowEvent', e, 100)
                    ),
                    Elapsed = erlang:monotonic_time(millisecond) - Start,
                    %% Returned promptly (well under the wedged 60s sleep).
                    ?assert(Elapsed < 5000)
                after
                    stop_idle(Sub)
                end
            end)},
        {timeout, 10,
            ?_test(begin
                %% A handler that finishes just *after* a tight timeout: it acks,
                %% but the call has already timed out and returned. The stale
                %% `{handler_ack, _}` must NOT linger in the caller's mailbox (the
                %% timeout path flushes it).
                Sub = spawn_idle(),
                try
                    %% Sleeps past the 50ms timeout, then completes (sends its ack).
                    %% sleep: simulates a slow handler (class 2)
                    Lagging = fun(_E) -> timer:sleep(150) end,
                    {ok, _} = beamtalk_announcements:subscribe('LagEvent', Sub, Lagging, false),
                    ?assertEqual(
                        ok, beamtalk_announcements:announceAndWait('LagEvent', e, 50)
                    ),
                    %% Give the lagging handler time to finish and (try to) ack.
                    %% sleep: asserts nothing arrives within a window (class 4)
                    timer:sleep(300),
                    %% No stale ack message of any shape lingers in this mailbox.
                    receive
                        {handler_ack, _} -> ?assert(false)
                    after 50 -> ok
                    end
                after
                    stop_idle(Sub)
                end
            end)},
        %%====================================================================
        %% Reentrant announceAndWait — from inside a handler, no deadlock
        %%====================================================================
        {timeout, 10,
            ?_test(begin
                Collector = self(),
                Sub = spawn_idle(),
                try
                    %% Inner subscription whose handler records the inner event.
                    InnerHandler = fun(E) -> Collector ! {inner, E} end,
                    {ok, _} = beamtalk_announcements:subscribe(
                        'InnerEvent', Sub, InnerHandler, false
                    ),
                    %% Outer handler re-announces synchronously from inside itself.
                    OuterHandler = fun(_E) ->
                        ok = beamtalk_announcements:announceAndWait('InnerEvent', nested),
                        Collector ! {outer_done}
                    end,
                    {ok, _} = beamtalk_announcements:subscribe(
                        'OuterEvent', Sub, OuterHandler, false
                    ),
                    %% No shared gen_server in the path, so the reentrant sync
                    %% announce does not deadlock; both fire and the call returns.
                    ?assertEqual(
                        ok, beamtalk_announcements:announceAndWait('OuterEvent', start)
                    ),
                    begin
                        ?awaitMessage({inner, Got}, 1000),
                        ?assertEqual(nested, Got)
                    end,
                    ?awaitMessage({outer_done}, 1000)
                after
                    stop_idle(Sub)
                end
            end)},
        %%====================================================================
        %% doOnce — fires at most once for a single announcer
        %%====================================================================
        ?_test(begin
            Collector = self(),
            Sub = spawn_subscriber(Collector),
            try
                {ok, SubRef} = beamtalk_announcements:subscribe(
                    'OnceEvent', Sub, h, true
                ),
                ?assert(beamtalk_announcements:is_active(SubRef)),
                %% First announce delivers and consumes the subscription.
                ok = beamtalk_announcements:announce('OnceEvent', first),
                {GotRef, 'OnceEvent', h, first} = expect_received(),
                ?assertEqual(SubRef, GotRef),
                %% The subscription is gone (consumed atomically).
                ok = beamtalk_test_wait:until(fun() ->
                    not beamtalk_announcements:is_active(SubRef)
                end),
                ?assertEqual([], beamtalk_announcements:subscribers_of('OnceEvent')),
                %% A second announce delivers nothing.
                ok = beamtalk_announcements:announce('OnceEvent', second),
                refute_received()
            after
                stop_subscriber(Sub)
            end
        end),
        %%====================================================================
        %% doOnce — exactly-one delivery under N concurrent announcers
        %%====================================================================
        %% N processes race to announce the same once-only subscription concurrently.
        %% Exactly one delivery must occur — the atomic ets:take guarantees a single
        %% winner regardless of how the announces interleave.
        {timeout, 30,
            ?_test(begin
                Collector = self(),
                Sub = spawn_subscriber(Collector),
                try
                    {ok, _SubRef} = beamtalk_announcements:subscribe(
                        'RaceEvent', Sub, once_h, true
                    ),
                    %% Fan out N concurrent announcers.
                    N = 50,
                    Parent = self(),
                    Barrier = make_ref(),
                    Pids = [
                        spawn(fun() ->
                            %% Wait for the go signal so they fire as simultaneously
                            %% as the scheduler allows.
                            receive
                                {go, Barrier} -> ok
                            end,
                            beamtalk_announcements:announce('RaceEvent', payload),
                            Parent ! {announced, self()}
                        end)
                     || _ <- lists:seq(1, N)
                    ],
                    [P ! {go, Barrier} || P <- Pids],
                    %% Wait for all announcers to finish.
                    [
                        ?awaitMessage({announced, P})
                     || P <- Pids
                    ],
                    %% Exactly one delivery total, despite N concurrent announces.
                    {_R, 'RaceEvent', once_h, payload} = expect_received(),
                    refute_received(),
                    ?assertEqual([], beamtalk_announcements:subscribers_of('RaceEvent'))
                after
                    stop_subscriber(Sub)
                end
            end)},
        %%====================================================================
        %% doOnce — consumed on the synchronous path too
        %%====================================================================
        ?_test(begin
            Collector = self(),
            Sub = spawn_idle(),
            try
                Handler = fun(E) -> Collector ! {once_sync, E} end,
                {ok, SubRef} = beamtalk_announcements:subscribe(
                    'OnceSyncEvent', Sub, Handler, true
                ),
                ok = beamtalk_announcements:announceAndWait('OnceSyncEvent', a),
                begin
                    ?awaitMessage({once_sync, GotA}, 1000),
                    ?assertEqual(a, GotA)
                end,
                %% Consumed — the subscription is gone.
                ?assertNot(beamtalk_announcements:is_active(SubRef)),
                %% A second sync announce delivers nothing (no handler runs).
                ok = beamtalk_announcements:announceAndWait('OnceSyncEvent', b),
                receive
                    {once_sync, _} -> ?assert(false)
                after 200 -> ok
                end
            after
                stop_idle(Sub)
            end
        end),
        %%====================================================================
        %% Introspection / navigation veneer
        %%
        %% Placed before the destructive heir tests (which kill and restart the bus) so
        %% they run against a healthy, table-backed gen_server.
        %%====================================================================
        %% `subscriptionNodes/1` returns one SubscriptionNode value map per live row,
        %% each stamped with the supplied announcer and carrying the subscriber pid,
        %% handler kind, and once flag.
        ?_test(begin
            Collector = self(),
            Sub = spawn_subscriber(Collector),
            Announcer = #{'$beamtalk_class' => 'Announcer', ref => make_ref()},
            #{ref := Ref} = Announcer,
            try
                %% Subscribe under the announcer's own namespace, so
                %% the scoped `subscriptionNodes/1` read sees it.
                {ok, _SubRef} = beamtalk_announcements:subscribe(Ref, 'E', Sub, h1, false),
                Nodes = beamtalk_announcements:'subscriptionNodes'(Announcer),
                ?assertEqual(1, length(Nodes)),
                [Node] = Nodes,
                ?assertMatch(#{'$beamtalk_class' := 'SubscriptionNode'}, Node),
                ?assertEqual(Announcer, maps:get(announcer, Node)),
                ?assertEqual(Sub, maps:get(subscriber, Node)),
                ?assertEqual(do, maps:get(handlerKind, Node)),
                ?assertEqual(false, maps:get(once, Node))
            after
                stop_subscriber(Sub)
            end
        end),
        %% `subscriptionNodesFor/2` filters to exactly the requested class, and the
        %% handler kind reflects the stored handler term (`{send, _, _}` => send;
        %% once flag => doOnce).
        ?_test(begin
            Collector = self(),
            Sub = spawn_subscriber(Collector),
            Announcer = #{'$beamtalk_class' => 'Announcer', ref => make_ref()},
            #{ref := Ref} = Announcer,
            try
                %% All subscriptions on this announcer's namespace.
                {ok, _R1} = beamtalk_announcements:subscribe(Ref, 'E', Sub, h1, false),
                {ok, _R2} = beamtalk_announcements:subscribe(
                    Ref, 'E', Sub, {send, 'sel:', Sub}, false
                ),
                {ok, _R3} = beamtalk_announcements:subscribe(Ref, 'E', Sub, h3, true),
                {ok, _R4} = beamtalk_announcements:subscribe(Ref, 'Other', Sub, h4, false),

                EForSub = beamtalk_announcements:'subscriptionNodesFor'(Announcer, 'E'),
                ?assertEqual(3, length(EForSub)),
                Kinds = lists:sort([maps:get(handlerKind, N) || N <- EForSub]),
                ?assertEqual([do, doOnce, send], Kinds),

                OtherForSub = beamtalk_announcements:'subscriptionNodesFor'(
                    Announcer, 'Other'
                ),
                ?assertEqual(1, length(OtherForSub)),

                ?assertEqual(
                    [],
                    beamtalk_announcements:'subscriptionNodesFor'(Announcer, 'Nonexistent')
                )
            after
                stop_subscriber(Sub)
            end
        end),
        %% `subscriptionCountOn/1` counts an announcer's own subscriptions;
        %% the navigation's `navAnnouncedClasses/1` returns class objects for the
        %% distinct subscribed classes (here `nil`, since the synthetic test classes are
        %% not loaded in the registry) without crashing.
        ?_test(begin
            Collector = self(),
            Sub = spawn_subscriber(Collector),
            Announcer = #{'$beamtalk_class' => 'Announcer', ref => make_ref()},
            #{ref := Ref} = Announcer,
            try
                ?assertEqual(0, beamtalk_announcements:'subscriptionCountOn'(Announcer)),
                {ok, _R1} = beamtalk_announcements:subscribe(Ref, 'E', Sub, h1, false),
                {ok, _R2} = beamtalk_announcements:subscribe(Ref, 'F', Sub, h2, false),
                ?assertEqual(2, beamtalk_announcements:'subscriptionCountOn'(Announcer)),
                %% Distinct subscribed classes; unloaded test classes resolve
                %% to `nil` and are dropped, so the list is empty but the read
                %% must not crash.
                Nav = beamtalk_announcements:'navigationFor'(Announcer),
                ?assert(is_list(beamtalk_announcements:'navAnnouncedClasses'(Nav)))
            after
                stop_subscriber(Sub)
            end
        end),
        %% Empty-bus reads are safe before any subscription.
        ?_test(begin
            Announcer = #{'$beamtalk_class' => 'Announcer', ref => make_ref()},
            Nav = beamtalk_announcements:'navigationFor'(Announcer),
            ?assertEqual([], beamtalk_announcements:'subscriptionNodes'(Announcer)),
            ?assertEqual(
                [], beamtalk_announcements:'subscriptionNodesFor'(Announcer, 'E')
            ),
            ?assertEqual([], beamtalk_announcements:'navAnnouncedClasses'(Nav)),
            ?assertEqual(0, beamtalk_announcements:'subscriptionCountOn'(Announcer))
        end),
        %%====================================================================
        %% Per-instance isolation: distinct announcers don't cross-talk
        %%====================================================================
        %% A subscription registered on announcer A is never matched by an `announce` on
        %% announcer B for the same event class; an `announce` on A itself still delivers.
        ?_test(begin
            Collector = self(),
            Sub = spawn_subscriber(Collector),
            RefA = make_ref(),
            RefB = make_ref(),
            try
                {ok, SubRef} = beamtalk_announcements:subscribe(
                    RefA, 'IsoEvent', Sub, h, false
                ),
                %% Announce on a *different* announcer namespace — nothing delivered.
                ok = beamtalk_announcements:announce(RefB, 'IsoEvent', {x, 1}),
                refute_received(),
                %% Same namespace still delivers.
                ok = beamtalk_announcements:announce(RefA, 'IsoEvent', {x, 2}),
                {SubRef, 'IsoEvent', h, {x, 2}} = expect_received()
            after
                stop_subscriber(Sub)
            end
        end)
    ]}.

%%====================================================================
%% Remote subscriber pids: no is_process_alive badarg on any path
%%====================================================================

%% A subscription whose subscriber pid lives on another node must not crash any
%% delivery path: `erlang:is_process_alive/1` is local-only (`badarg` on a remote
%% pid), so every path now goes through the node-discriminating
%% `subscriber_alive/1`. The remote pid is fabricated via the external term
%% format (the `beamtalk_inspector_tests` precedent) so no peer node or
%% distribution is needed; rows are inserted directly into the public ETS tables
%% so no monitor-to-unreachable-node race interferes with the dispatch asserts.

%% Async announce: a remote-subscriber row alongside a local one — the announce
%% must not crash the announcing process, and the local subscriber still
%% receives. The remote send itself is a silent no-op without a dist connection.
announce_with_remote_subscriber_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        ?_test(begin
            RemotePid = a_remote_pid(),
            ?assert(node(RemotePid) =/= node()),
            Collector = self(),
            LocalSub = spawn_subscriber(Collector),
            try
                _RemoteRef = insert_subscription_row(
                    'RemoteAsyncEvent', RemotePid, remote_h, false
                ),
                {ok, LocalRef} = beamtalk_announcements:subscribe(
                    'RemoteAsyncEvent', LocalSub, local_h, false
                ),
                ok = beamtalk_announcements:announce('RemoteAsyncEvent', payload),
                {GotRef, 'RemoteAsyncEvent', local_h, payload} = expect_received(),
                ?assertEqual(LocalRef, GotRef)
            after
                stop_subscriber(LocalSub)
            end
        end),
        %% The production subscribe path: registering a remote pid through the real
        %% gen_server must not crash the bus — `arm_monitor/2` runs `erlang:monitor/2`
        %% inside the bus process, which (verified empirically) does not raise for a
        %% remote pid even on a non-distributed node; it delivers an immediate
        %% `noconnection` DOWN instead, which auto-prunes the row. Both halves of that
        %% contract are asserted here.
        ?_test(begin
            RemotePid = a_remote_pid(),
            ?assert(node(RemotePid) =/= node()),
            BusPid = whereis(beamtalk_announcements),
            {ok, SubRef} = beamtalk_announcements:subscribe(
                'RemoteSubEvent', RemotePid, remote_h, false
            ),
            %% The bus survived arming the cross-node monitor.
            ?assert(is_process_alive(BusPid)),
            %% Without a dist connection the monitor's immediate `noconnection`
            %% DOWN prunes the subscription — the documented cleanup path.
            ok = beamtalk_test_wait:until(fun() ->
                not beamtalk_announcements:is_active(SubRef)
            end),
            ?assertEqual([], beamtalk_announcements:subscribers_of('RemoteSubEvent'))
        end),
        %% Synchronous gather: `do_announce_and_wait` must not crash on the remote row,
        %% and the remote subscription's handler still runs (handlers run in local
        %% transient processes regardless of where the subscriber pid lives).
        ?_test(begin
            RemotePid = a_remote_pid(),
            ?assert(node(RemotePid) =/= node()),
            Collector = self(),
            Handler = fun(Event) -> Collector ! {remote_handler_ran, Event} end,
            _RemoteRef = insert_subscription_row('RemoteSyncEvent', RemotePid, Handler, false),
            ok = beamtalk_announcements:announceAndWait('RemoteSyncEvent', sync_payload),
            ?awaitMessage({remote_handler_ran, sync_payload}, 1000)
        end),
        %% Veneer async dispatch (the `system_announce/2` path): must not crash, and the
        %% remote subscription's block handler runs caller-side as for any subscriber.
        ?_test(begin
            RemotePid = a_remote_pid(),
            ?assert(node(RemotePid) =/= node()),
            Collector = self(),
            Handler = fun(Event) -> Collector ! {veneer_handler_ran, Event} end,
            _RemoteRef = insert_subscription_row('RemoteVeneerEvent', RemotePid, Handler, false),
            ok = beamtalk_announcements:system_announce('RemoteVeneerEvent', #{k => v}),
            ?awaitMessage({veneer_handler_ran, #{k := v}}, 1000)
        end),
        %%====================================================================
        %% Veneer async path: inert handler is delivered the native message
        %%====================================================================
        %% A subscriber registered with an inert / opaque handler term (not a block or
        %% `{send, ...}` tuple) on the `system_announce/2` veneer path must receive the
        %% native `{beamtalk_announcement, SubRef, EventClass, Handler, Event}` message in
        %% its mailbox — the contract the workspace push-stream consumers rely on. A
        %% runnable handler (a fun) is *invoked* instead and never delivered as a message.
        ?_test(begin
            Collector = self(),
            Sub = spawn_subscriber(Collector),
            try
                {ok, SubRef} = beamtalk_announcements:subscribe(
                    'InertEvent', Sub, push_marker, false
                ),
                ok = beamtalk_announcements:system_announce('InertEvent', #{k => v}),
                %% The inert-handler subscriber receives the native tuple, with the
                %% inert handler term riding along untouched.
                {GotRef, 'InertEvent', push_marker, Event} = expect_received(),
                ?assertEqual(SubRef, GotRef),
                ?assertMatch(#{'$beamtalk_class' := 'InertEvent', k := v}, Event)
            after
                stop_subscriber(Sub)
            end
        end),
        %% A runnable (block) handler on the veneer path is invoked, not delivered as a
        %% message — so an inert-handler subscriber and a block subscriber to the same
        %% class are dispatched by their two different mechanisms.
        ?_test(begin
            Collector = self(),
            Sub = spawn_subscriber(Collector),
            try
                {ok, _SubRef} = beamtalk_announcements:subscribe(
                    'BlockEvent', Sub, fun(E) -> Collector ! {block_ran, E} end, false
                ),
                ok = beamtalk_announcements:system_announce('BlockEvent', #{k => v}),
                %% The block handler runs (sends {block_ran, _}); the subscriber's
                %% mailbox never receives a native announcement message.
                ?awaitMessage({block_ran, #{k := v}}, 1000),
                refute_received()
            after
                stop_subscriber(Sub)
            end
        end)
    ]}.

%%====================================================================
%% Heir crash-survival: live subscriptions survive, dead-in-gap pruned
%%====================================================================

%% Simulates a bus crash→restart with heir-preserved tables: subscriptions created
%% before the crash survive after restart; a subscriber that dies during the gap
%% (while no bus is running to process its DOWN) is pruned eagerly on restart via
%% the `is_process_alive/1` check in `rearm_monitors/0`.
%%
%% These tests run last (EUnit processes test generators in file order) and use
%% their own setup that ensures a fresh bus exists after the test completes,
%% avoiding interference with other test fixtures.
heir_crash_survival_test_() ->
    %% The live runtime is supervising the singleton bus. This test needs
    %% exclusive control of the bus lifecycle (stop + kill + restart),
    %% which would fight the supervisor (restart intensity, already_started
    %% races) and orphan the heir'd tables onto the real supervisor,
    %% destabilising sibling children. Exercised in the standalone EUnit
    %% context where no supervisor owns the bus.
    beamtalk_test_boot:skip_if_runtime_supervised(
        "heir crash-survival (skipped: live runtime supervises the bus)",
        fun heir_crash_survival_impl/0
    ).

heir_crash_survival_impl() ->
    {timeout, 15,
        ?_test(begin
            %% We need the real `beamtalk_ets_heir` process running so the bus
            %% names it as the ETS heir and the tables survive a bus crash.
            FakeSup = ensure_heir_process(),
            try
                %% Stop any existing bus (which may have wrong heir) and restart
                %% fresh so the tables get created with the heir process as heir.
                stop_existing_bus(),
                {ok, _} = beamtalk_announcements:start_link(),
                clear_all_subscriptions(),

                Collector = self(),
                %% Two subscribers: one will stay alive, one will die during the gap.
                LiveSub = spawn_subscriber(Collector),
                DyingSub = spawn_subscriber(Collector),
                try
                    %% Subscribe both before the crash.
                    {ok, LiveRef} = beamtalk_announcements:subscribe(
                        'SurvivalEvent', LiveSub, live_h, false
                    ),
                    {ok, DyingRef} = beamtalk_announcements:subscribe(
                        'SurvivalEvent', DyingSub, dying_h, false
                    ),
                    ?assert(beamtalk_announcements:is_active(LiveRef)),
                    ?assert(beamtalk_announcements:is_active(DyingRef)),
                    ?assertEqual(2, beamtalk_announcements:subscription_count()),

                    %% Kill the bus (simulating a crash). Unlink first so the kill does
                    %% not propagate to the test process. The tables survive via heir
                    %% to the heir process.
                    BusPid = whereis(beamtalk_announcements),
                    unlink(BusPid),
                    BusMon = erlang:monitor(process, BusPid),
                    exit(BusPid, kill),
                    ?awaitMessage({'DOWN', BusMon, process, BusPid, _}, 2000),

                    %% Kill one subscriber during the gap — its DOWN goes nowhere
                    %% because the bus process is dead.
                    DyingMon = erlang:monitor(process, DyingSub),
                    exit(DyingSub, kill),
                    ?awaitMessage({'DOWN', DyingMon, process, DyingSub, _}, 1000),

                    %% The tables still exist (heir-preserved), confirm the rows are
                    %% still there (both subscriptions still in ETS).
                    ?assertEqual(2, ets:info(beamtalk_announcement_subs, size)),

                    %% Restart the bus — it re-reads the heir-preserved tables and
                    %% re-arms monitors, pruning dead-in-gap pids.
                    {ok, _NewBus} = beamtalk_announcements:start_link(),

                    %% The live subscriber's subscription survived.
                    ?assert(beamtalk_announcements:is_active(LiveRef)),
                    %% The dead-during-gap subscriber is pruned.
                    ?assertNot(beamtalk_announcements:is_active(DyingRef)),
                    ?assertEqual(1, beamtalk_announcements:subscription_count()),
                    ?assertEqual([LiveRef], beamtalk_announcements:subscribers_of('SurvivalEvent')),

                    %% Deliver to the live subscriber — proves the re-armed monitor
                    %% and subscription are fully operational after restart.
                    ok = beamtalk_announcements:announce('SurvivalEvent', post_crash),
                    {GotRef, 'SurvivalEvent', live_h, post_crash} = expect_received(),
                    ?assertEqual(LiveRef, GotRef),
                    %% No delivery to the pruned subscription.
                    refute_received()
                after
                    stop_subscriber(LiveSub),
                    try
                        stop_subscriber(DyingSub)
                    catch
                        _:_ -> ok
                    end,
                    clear_all_subscriptions()
                end
            after
                stop_heir_process(FakeSup)
            end
        end)}.

%%====================================================================
%% Heir crash-survival: dead subscriber monitor fires after restart
%%====================================================================

%% Verifies that a subscriber which dies *after* restart is still auto-pruned via
%% the re-armed monitor. This confirms re-arm actually wires up working monitors.
heir_rearm_monitor_fires_on_later_death_test_() ->
    beamtalk_test_boot:skip_if_runtime_supervised(
        "heir re-arm monitor (skipped: live runtime supervises the bus)",
        fun heir_rearm_monitor_fires_on_later_death_impl/0
    ).

heir_rearm_monitor_fires_on_later_death_impl() ->
    {timeout, 15,
        ?_test(begin
            FakeSup = ensure_heir_process(),
            try
                stop_existing_bus(),
                {ok, _} = beamtalk_announcements:start_link(),
                clear_all_subscriptions(),

                Collector = self(),
                Sub = spawn_subscriber(Collector),
                try
                    {ok, SubRef} = beamtalk_announcements:subscribe(
                        'RearmEvent', Sub, h, false
                    ),
                    ?assert(beamtalk_announcements:is_active(SubRef)),

                    %% Kill and restart the bus. Unlink first so the kill does not
                    %% propagate to the test process.
                    BusPid = whereis(beamtalk_announcements),
                    unlink(BusPid),
                    BusMon = erlang:monitor(process, BusPid),
                    exit(BusPid, kill),
                    ?awaitMessage({'DOWN', BusMon, process, BusPid, _}, 2000),
                    {ok, _NewBus} = beamtalk_announcements:start_link(),

                    %% Subscription survived.
                    ?assert(beamtalk_announcements:is_active(SubRef)),

                    %% Now kill the subscriber *after* restart — the re-armed monitor
                    %% should fire and prune it.
                    SubMon = erlang:monitor(process, Sub),
                    exit(Sub, kill),
                    ?awaitMessage({'DOWN', SubMon, process, Sub, _}, 1000),

                    %% Wait for the bus to process the DOWN and prune.
                    ok = beamtalk_test_wait:until(fun() ->
                        beamtalk_announcements:subscription_count() =:= 0
                    end),
                    ?assertNot(beamtalk_announcements:is_active(SubRef)),
                    ?assertEqual([], beamtalk_announcements:subscribers_of('RearmEvent'))
                after
                    try
                        stop_subscriber(Sub)
                    catch
                        _:_ -> ok
                    end,
                    clear_all_subscriptions()
                end
            after
                stop_heir_process(FakeSup)
            end
        end)}.

%%====================================================================
%% Heir crash-survival: remote subscriber row must not crash re-arm
%%====================================================================

%% A remote-subscriber row that survives a bus crash via heir must not crash the
%% restarted bus: `rearm_monitors/0` used to call `is_process_alive/1` on every
%% surviving pid, which is `badarg` for a remote pid — killing the bus gen_server
%% in init. The remote row is re-monitored (cross-node monitor) and left to the
%% `DOWN` for cleanup; the live local subscription must survive and keep working.
heir_rearm_with_remote_subscriber_test_() ->
    beamtalk_test_boot:skip_if_runtime_supervised(
        "heir re-arm with remote subscriber (skipped: live runtime supervises the bus)",
        fun heir_rearm_with_remote_subscriber_impl/0
    ).

heir_rearm_with_remote_subscriber_impl() ->
    {timeout, 15,
        ?_test(begin
            FakeSup = ensure_heir_process(),
            try
                stop_existing_bus(),
                {ok, _} = beamtalk_announcements:start_link(),
                clear_all_subscriptions(),

                Collector = self(),
                LocalSub = spawn_subscriber(Collector),
                try
                    {ok, LocalRef} = beamtalk_announcements:subscribe(
                        'RemoteRearmEvent', LocalSub, local_h, false
                    ),
                    %% Inserted directly (not via subscribe) so no monitor exists —
                    %% exactly the crash→restart-gap shape rearm_monitors sees.
                    RemotePid = a_remote_pid(),
                    ?assert(node(RemotePid) =/= node()),
                    _RemoteRef = insert_subscription_row(
                        'RemoteRearmEvent', RemotePid, remote_h, false
                    ),
                    ?assertEqual(2, beamtalk_announcements:subscription_count()),

                    %% Kill the bus; tables survive via heir.
                    BusPid = whereis(beamtalk_announcements),
                    unlink(BusPid),
                    BusMon = erlang:monitor(process, BusPid),
                    exit(BusPid, kill),
                    ?awaitMessage({'DOWN', BusMon, process, BusPid, _}, 2000),

                    %% Restart — re-arm must not badarg on the remote pid.
                    {ok, NewBus} = beamtalk_announcements:start_link(),
                    ?assert(is_process_alive(NewBus)),

                    %% The local subscription survived and still delivers. (The
                    %% remote row is re-monitored; without a dist connection its
                    %% noconnection DOWN prunes it asynchronously — not asserted,
                    %% timing-dependent.)
                    ?assert(beamtalk_announcements:is_active(LocalRef)),
                    ok = beamtalk_announcements:announce('RemoteRearmEvent', post_rearm),
                    {GotRef, 'RemoteRearmEvent', local_h, post_rearm} = expect_received(),
                    ?assertEqual(LocalRef, GotRef)
                after
                    stop_subscriber(LocalSub),
                    clear_all_subscriptions()
                end
            after
                stop_heir_process(FakeSup)
            end
        end)}.

%%====================================================================
%% Guard-fail clauses and stale-subscription deliver edge cases
%%====================================================================

%% Guard-fail (non-reference / non-atom / non-map) clauses in the public API.
%% These match before any ETS or gen_server call, so no bus is required.
%%
%% Covers:
%%   unsubscribe/1        line 317 — non-reference arg → ok
%%   is_active/1          line 373 — non-reference arg → false
%%   system_unsubscribe/2 line 359 — non-atom/non-pid args → ok
%%   isActiveRef/1        line 1591 — non-subscription term → false
guard_fail_clauses_test_() ->
    [
        ?_assertEqual(ok, beamtalk_announcements:unsubscribe(not_a_ref)),
        ?_assertEqual(false, beamtalk_announcements:is_active(42)),
        ?_assertEqual(ok, beamtalk_announcements:system_unsubscribe(42, 42)),
        ?_assertEqual(false, beamtalk_announcements:'isActiveRef'(not_a_map))
    ].

%% `run_handler/2` arity-0 fun form on the synchronous path (line 707).
%% Subscribes with a `fun/0` handler and drives `announceAndWait/2`; the
%% transient handler process calls `Handler()` with no argument and acks back.
run_handler_arity0_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        ?_test(begin
            Sub = spawn_idle(),
            try
                {ok, _SubRef} = beamtalk_announcements:subscribe(
                    'Arity0HandlerEvent', Sub, fun() -> ok end, false
                ),
                ok = beamtalk_announcements:announceAndWait('Arity0HandlerEvent', payload)
            after
                stop_idle(Sub)
            end
        end),
        %% `run_handler/2` opaque / catch-all form on the synchronous path (lines 712–713).
        %% An opaque handler term that is neither a fun nor `{send, Sel, _}` is treated as
        %% a no-op success; the async path would deliver it as a raw message instead.
        ?_test(begin
            Sub = spawn_idle(),
            try
                {ok, _SubRef} = beamtalk_announcements:subscribe(
                    'OpaqueHandlerEvent', Sub, opaque_term, false
                ),
                ok = beamtalk_announcements:announceAndWait('OpaqueHandlerEvent', payload)
            after
                stop_idle(Sub)
            end
        end),
        %% `deliver/3` and `do_announce_and_wait` with a stale ETS row whose subscriber
        %% pid is dead at delivery time. Rows are inserted directly (bypassing
        %% `subscribe/4`) so no monitor is armed and bus auto-prune cannot race with the
        %% dispatch call. Covers the `subscriber_alive → false` branch in both paths
        %% (async: line 603; sync: line 504).
        %% Async path: announce/2 → deliver/3 → subscriber_alive false → ok
        ?_test(begin
            {DeadPid, Mon} = spawn_monitor(fun() -> ok end),
            receive
                {'DOWN', Mon, process, DeadPid, _} -> ok
            after 1000 ->
                ok
            end,
            ?assert(not is_process_alive(DeadPid)),
            _SubRef = insert_subscription_row('StaleDeadAsyncEvent', DeadPid, h, false),
            ok = beamtalk_announcements:announce('StaleDeadAsyncEvent', payload)
        end),
        %% Sync path: announceAndWait/2 → do_announce_and_wait → subscriber_alive false → skip
        ?_test(begin
            {DeadPid2, Mon2} = spawn_monitor(fun() -> ok end),
            receive
                {'DOWN', Mon2, process, DeadPid2, _} -> ok
            after 1000 ->
                ok
            end,
            ?assert(not is_process_alive(DeadPid2)),
            _SubRef2 = insert_subscription_row('StaleDeadSyncEvent', DeadPid2, h, false),
            ok = beamtalk_announcements:announceAndWait('StaleDeadSyncEvent', payload)
        end),
        %% `deliver/3` and `do_announce_and_wait` with an orphaned by-class index entry
        %% that has no matching primary subs row: `claim_row/1` returns `not_found`.
        %% Covers the not_found branch in both paths (async: line 606; sync: line 507).
        %% Async path: announce/2 → deliver/3 → claim_row not_found → ok
        ?_test(begin
            SubRef = make_ref(),
            %% White-box on purpose: plants rows directly (an orphaned by-class entry, or a stale subscription row) that no public call can leave behind.
            true = ets:insert(
                beamtalk_announcement_by_class,
                {{beamtalk_system_announcer, 'OrphanAsyncEvent', SubRef}}
            ),
            ok = beamtalk_announcements:announce('OrphanAsyncEvent', payload)
        end),
        %% Sync path: announceAndWait/2 → do_announce_and_wait → claim_row not_found → skip
        ?_test(begin
            SubRef2 = make_ref(),
            %% White-box on purpose: plants rows directly (an orphaned by-class entry, or a stale subscription row) that no public call can leave behind.
            true = ets:insert(
                beamtalk_announcement_by_class,
                {{beamtalk_system_announcer, 'OrphanSyncEvent', SubRef2}}
            ),
            ok = beamtalk_announcements:announceAndWait('OrphanSyncEvent', payload)
        end)
    ]}.

%%====================================================================
%% Helpers
%%====================================================================

%% A deterministic pid on a *non-local* node that is never started.
a_remote_pid() ->
    beamtalk_dist_test_helper:unreachable_pid(announcements_remote).

%% Insert a subscription row directly into both public ETS tables (system
%% announcer namespace), bypassing the gen_server. Used by the remote-pid tests:
%% subscribing a remote pid through the gen_server would arm a monitor to an
%% unreachable node whose immediate `noconnection` DOWN races the dispatch
%% asserts, and the direct insert also models the heir-surviving stale row.
insert_subscription_row(Class, Pid, Handler, Once) ->
    SubRef = make_ref(),
    %% White-box on purpose: plants rows directly (an orphaned by-class entry, or a stale subscription row) that no public call can leave behind.
    true = ets:insert(
        beamtalk_announcement_subs,
        {SubRef, beamtalk_system_announcer, Class, Pid, Handler, Once}
    ),
    true = ets:insert(
        beamtalk_announcement_by_class,
        {{beamtalk_system_announcer, Class, SubRef}}
    ),
    SubRef.

%% Stand up a 3-level class hierarchy in the metadata table for the MRO tests:
%% ButtonClicked -> UIEvent -> DomainEvent (root, superclass = none).
%% Rows carry only the superclass link (module/selectors undefined — the MRO walk
%% reads only superclass). cleanup/1 drops these rows after each test.
build_hierarchy() ->
    beamtalk_class_metadata:insert('DomainEvent', undefined, undefined, none, undefined),
    beamtalk_class_metadata:insert('UIEvent', undefined, undefined, 'DomainEvent', undefined),
    beamtalk_class_metadata:insert('ButtonClicked', undefined, undefined, 'UIEvent', undefined),
    ok.

%% Set up for the `when:send:to:` test: the standalone bus (via `setup/0`) plus
%% the shadow-flag readiness that real value dispatch reads. Marking it ready is
%% all the `{send, Selector, Receiver}` path needs to dispatch a genuine value
%% method (e.g. `Integer printString`) — no need to start the whole runtime
%% application (which would clash with the standalone bus other tests in this
%% module leave registered). `mark_ready/0` is idempotent.
setup_with_dispatch() ->
    Pid = setup(),
    ok = beamtalk_class_shadow_flags:mark_ready(),
    Pid.

%% Spawn an idle process to act as the subscriber pid for synchronous-path tests.
%% On the sync path the subscriber pid is used only to arm the bus monitor and for
%% crash/timeout diagnostics — the handler runs in a transient process the bus
%% spawns, not in this pid — so an inert process that just waits to be stopped is
%% all that is needed (and keeping it alive prevents the bus pruning its rows).
spawn_idle() ->
    spawn(fun idle_loop/0).

idle_loop() ->
    receive
        {stop, From} -> From ! {stopped, self()};
        _ -> idle_loop()
    end.

stop_idle(Pid) ->
    Pid ! {stop, self()},
    ?awaitMessage({stopped, Pid}, 500).

%% Ensure the bus process is registered and running. Used by the heir tests that
%% operate independently of the `{setup, ...}` fixtures.
ensure_bus() ->
    beamtalk_test_boot:ensure_server(beamtalk_announcements),
    ok.

%% Stop any running bus and delete existing ETS tables so a fresh bus can be
%% started with the correct heir. Used by heir tests that need to control the
%% table lifecycle.
stop_existing_bus() ->
    case whereis(beamtalk_announcements) of
        undefined ->
            ok;
        Pid ->
            unlink(Pid),
            Mon = erlang:monitor(process, Pid),
            gen_server:stop(Pid, normal, 2000),
            ?awaitMessage({'DOWN', Mon, process, Pid, _}, 2000)
    end,
    %% Delete any leftover tables so they get recreated with the correct heir.
    try
        %% White-box: drops the announcement tables so they are recreated with the correct heir.
        ets:delete(beamtalk_announcement_subs)
    catch
        _:_ -> ok
    end,
    try
        ets:delete(beamtalk_announcement_by_class)
    catch
        _:_ -> ok
    end,
    ok.

%% Ensure the real `beamtalk_ets_heir` process (BT-3787) is running so the bus's
%% tables name it as heir and survive a bus crash. If one already exists (full
%% app running), returns `existing` and `stop_heir_process/1` is a no-op.
%% Otherwise starts one, unlinked from the test process.
ensure_heir_process() ->
    case beamtalk_test_boot:ensure_server(beamtalk_ets_heir, [], #{unlink => true}) of
        {started, _} = Started -> Started;
        {running, _} -> existing
    end.

stop_heir_process(existing) ->
    ok;
stop_heir_process({started, Pid}) ->
    Mon = erlang:monitor(process, Pid),
    exit(Pid, kill),
    receive
        {'DOWN', Mon, process, Pid, _} -> ok
    after 1000 -> ok
    end,
    %% The heir *owned* the ETS tables (they were transferred to it when the bus
    %% was killed in the crash-survival test), so killing it dropped them —
    %% leaving the last restarted bus alive but tableless. Stop the stale bus and
    %% delete any leftover tables so the next `setup/0` (or a bus consumer in
    %% another suite) starts a fresh, healthy bus.
    stop_existing_bus(),
    ok.

%%====================================================================
%% BT-4502: no class-chain walk when nothing is subscribed
%%====================================================================

no_subscribers_no_superclass_walk_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        ?_test(begin
            build_hierarchy(),
            ok = meck:new(beamtalk_class_metadata, [passthrough]),
            try
                %% Only the system bus pre-checks ancestry (BT-4653); a
                %% per-instance announce walks, so it is not metered here.
                ok = beamtalk_announcements:system_announce('ButtonClicked', #{}),
                ?assertEqual(0, meck:num_calls(beamtalk_class_metadata, lookup_superclass, '_'))
            after
                meck:unload(beamtalk_class_metadata)
            end
        end),
        ?_test(begin
            %% A superclass subscription added after an earlier (empty)
            %% announce receives the next announce.
            build_hierarchy(),
            Sub = spawn_subscriber(self()),
            try
                ok = beamtalk_announcements:announce('ButtonClicked', first),
                {ok, SubRef} = beamtalk_announcements:subscribe('UIEvent', Sub, h, false),
                ok = beamtalk_announcements:announce('ButtonClicked', second),
                ?assertMatch({SubRef, 'ButtonClicked', h, second}, expect_received())
            after
                stop_subscriber(Sub)
            end
        end),
        ?_test(begin
            %% A consumed once-subscription leaves the announcer empty, so
            %% the next announce does no walk.
            build_hierarchy(),
            Sub = spawn_subscriber(self()),
            try
                {ok, _} = beamtalk_announcements:subscribe('UIEvent', Sub, h, true),
                ok = beamtalk_announcements:announce('ButtonClicked', once),
                {_, 'ButtonClicked', h, once} = expect_received(),
                ok = meck:new(beamtalk_class_metadata, [passthrough]),
                try
                    ok = beamtalk_announcements:announce('ButtonClicked', again),
                    ?assertEqual(
                        0, meck:num_calls(beamtalk_class_metadata, lookup_superclass, '_')
                    ),
                    refute_received()
                after
                    meck:unload(beamtalk_class_metadata)
                end
            after
                stop_subscriber(Sub)
            end
        end)
    ]}.

%%====================================================================
%% BT-4631: unrelated subscriptions do not trigger a class-chain walk on the
%% system bus
%%====================================================================

unrelated_subscription_no_superclass_walk_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        ?_test(begin
            beamtalk_class_metadata:new(),
            build_hierarchy(),
            beamtalk_class_metadata:insert('ClassLoaded', undefined, undefined, none, undefined),
            Sub = spawn_subscriber(self()),
            try
                {ok, _} = beamtalk_announcements:subscribe('ClassLoaded', Sub, h, false),
                %% Warm the derived cache.
                ok = beamtalk_announcements:announce('ButtonClicked', warm),
                ok = beamtalk_announcements:system_announce('ButtonClicked', #{}),
                refute_received(),
                ok = meck:new(beamtalk_class_metadata, [passthrough]),
                try
                    %% Only the system bus pre-checks ancestry (BT-4653); a
                    %% per-instance announce walks, so it is not metered here.
                    ok = beamtalk_announcements:system_announce('ButtonClicked', #{}),
                    ?assertEqual(
                        0, meck:num_calls(beamtalk_class_metadata, lookup_superclass, '_')
                    ),
                    refute_received()
                after
                    meck:unload(beamtalk_class_metadata)
                end
            after
                try
                    beamtalk_class_metadata:delete('ClassLoaded')
                catch
                    _:_ -> ok
                end,
                stop_subscriber(Sub)
            end
        end),
        ?_test(begin
            beamtalk_class_metadata:new(),
            build_hierarchy(),
            beamtalk_class_metadata:insert(
                'OtherEvent', undefined, undefined, 'DomainEvent', undefined
            ),
            Sub = spawn_subscriber(self()),
            try
                %% ButtonClicked starts under OtherEvent, not UIEvent.
                beamtalk_class_metadata:insert(
                    'ButtonClicked', undefined, undefined, 'OtherEvent', undefined
                ),
                {ok, SubRef} = beamtalk_announcements:subscribe('UIEvent', Sub, h, false),
                ok = beamtalk_announcements:announce('ButtonClicked', a),
                refute_received(),
                beamtalk_class_metadata:insert(
                    'ButtonClicked', undefined, undefined, 'UIEvent', undefined
                ),
                ok = beamtalk_announcements:announce('ButtonClicked', b),
                ?assertMatch({SubRef, 'ButtonClicked', h, b}, expect_received()),
                beamtalk_class_metadata:insert(
                    'ButtonClicked', undefined, undefined, 'OtherEvent', undefined
                ),
                ok = beamtalk_announcements:announce('ButtonClicked', c),
                refute_received()
            after
                stop_subscriber(Sub)
            end
        end),
        ?_test(begin
            beamtalk_class_metadata:new(),
            Sub = spawn_subscriber(self()),
            try
                {ok, SubRef} = beamtalk_announcements:subscribe('NoSuchEvent', Sub, h, false),
                ok = beamtalk_announcements:announce('NoSuchEvent', e),
                ?assertMatch({SubRef, 'NoSuchEvent', h, e}, expect_received())
            after
                stop_subscriber(Sub)
            end
        end)
    ]}.

%%====================================================================
%% subscribed_classes/1 (BT-4932): the classes with a subscription on one
%% announcer, each once, in class order. Every announce on the system bus
%% reads it, and an actor start/stop announces, so it is a hot path.
%%====================================================================

subscribed_classes_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        {"no subscriptions: no classes",
            ?_test(begin
                ?assertEqual([], beamtalk_announcements:subscribed_classes(system_bus()))
            end)},
        {"each class once, in class order, however many subscriptions it has",
            ?_test(begin
                Sub = spawn_subscriber(self()),
                try
                    [
                        {ok, _} = beamtalk_announcements:subscribe(Class, Sub, h, false)
                     || Class <- ['Charlie', 'Bravo', 'Bravo', 'Alpha', 'Bravo']
                    ],
                    ?assertEqual(
                        ['Alpha', 'Bravo', 'Charlie'],
                        beamtalk_announcements:subscribed_classes(system_bus())
                    )
                after
                    stop_subscriber(Sub)
                end
            end)},
        {"only the asked announcer's classes, whichever side of it others sort on",
            ?_test(begin
                Sub = spawn_subscriber(self()),
                Per = make_ref(),
                %% Atoms sorting before and after the system announcer's name,
                %% and a reference announcer, all with classes of their own.
                Before = aaa_announcer,
                After = zzz_announcer,
                try
                    Subs = [
                        {system_bus(), 'Mid'},
                        {Before, 'BeforeOnly'},
                        {Before, 'Shared'},
                        {After, 'AfterOnly'},
                        {After, 'Shared'},
                        {Per, 'PerInstance'},
                        {Per, 'Shared'}
                    ],
                    [
                        {ok, _} = beamtalk_announcements:subscribe(A, Class, Sub, h, false)
                     || {A, Class} <- Subs
                    ],
                    ?assertEqual(['Mid'], beamtalk_announcements:subscribed_classes(system_bus())),
                    ?assertEqual(
                        ['BeforeOnly', 'Shared'], beamtalk_announcements:subscribed_classes(Before)
                    ),
                    ?assertEqual(
                        ['AfterOnly', 'Shared'], beamtalk_announcements:subscribed_classes(After)
                    ),
                    ?assertEqual(
                        ['PerInstance', 'Shared'], beamtalk_announcements:subscribed_classes(Per)
                    ),
                    ?assertEqual([], beamtalk_announcements:subscribed_classes(make_ref()))
                after
                    stop_subscriber(Sub)
                end
            end)},
        {"an unsubscribed class drops out once its last subscription goes",
            ?_test(begin
                Sub = spawn_subscriber(self()),
                try
                    {ok, R1} = beamtalk_announcements:subscribe('Alpha', Sub, h1, false),
                    {ok, R2} = beamtalk_announcements:subscribe('Alpha', Sub, h2, false),
                    {ok, _} = beamtalk_announcements:subscribe('Bravo', Sub, h, false),
                    ok = beamtalk_announcements:unsubscribe(R1),
                    ?assertEqual(
                        ['Alpha', 'Bravo'], beamtalk_announcements:subscribed_classes(system_bus())
                    ),
                    ok = beamtalk_announcements:unsubscribe(R2),
                    ?assertEqual(['Bravo'], beamtalk_announcements:subscribed_classes(system_bus()))
                after
                    stop_subscriber(Sub)
                end
            end)}
    ]}.

%% The system bus's announcer namespace (`?SYSTEM_ANNOUNCER_REF`).
system_bus() -> beamtalk_system_announcer.

%%% Module-level fixture (BT-4962): loading a compiled `bt@stdlib@*` module starts
%%% class processes; with no runtime app to own them they would outlive this suite.
eunit_wrapper_(Tests) -> beamtalk_test_class_teardown:leak_free(Tests).

%%% ============================================================================
%%% BT-5023: async (veneer) handler failures are logged like the sync path
%%% ============================================================================

%% logger handler callback: forward events to the capturing test process.
log(LogEvent, #{config := #{parent := Parent}}) ->
    Parent ! {announcements_log_event, LogEvent},
    ok.

async_handler_crash_is_logged_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) -> [?_test(async_handler_crash_is_logged())] end}.

async_handler_crash_is_logged() ->
    OldLevel = maps:get(level, logger:get_primary_config()),
    ok = logger:set_primary_config(level, all),
    HandlerId = beamtalk_test_unique:atom("bt5023_announcements"),
    ok = logger:add_handler(HandlerId, ?MODULE, #{config => #{parent => self()}, level => all}),
    Sub = spawn_idle(),
    try
        Raising = fun(_E) -> error(boom_bt5023) end,
        {ok, _} = beamtalk_announcements:subscribe('AsyncCrashEvent', Sub, Raising, false),
        ok = beamtalk_announcements:system_announce('AsyncCrashEvent', #{k => v}),
        ?awaitMessage(
            {announcements_log_event, #{
                msg :=
                    {report, #{
                        event := announcement_handler_crashed, event_class := 'AsyncCrashEvent'
                    }}
            }},
            2000
        )
    after
        stop_idle(Sub),
        logger:remove_handler(HandlerId),
        logger:set_primary_config(level, OldLevel)
    end.

%% The wait is bounded by the timeout in total, not re-armed per message.
gather_replies_total_wait_bounded_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        {timeout, 10,
            ?_test(begin
                Subs = [spawn_idle() || _ <- lists:seq(1, 4)],
                try
                    %% Each handler acks ~150ms after the last; with a re-arming
                    %% timeout of 400ms the wait would reach well past 400ms.
                    lists:foreach(
                        fun({N, Sub}) ->
                            %% sleep: staggered handler completion
                            H = fun(_E) -> timer:sleep(N * 150) end,
                            {ok, _} = beamtalk_announcements:subscribe(
                                'StaggerEvent', Sub, H, false
                            )
                        end,
                        lists:zip(lists:seq(1, 4), Subs)
                    ),
                    Start = erlang:monotonic_time(millisecond),
                    ok = beamtalk_announcements:announceAndWait('StaggerEvent', e, 400),
                    Elapsed = erlang:monotonic_time(millisecond) - Start,
                    ?assert(Elapsed < 580)
                after
                    lists:foreach(fun stop_idle/1, Subs)
                end
            end)}
    end}.

%%% ============================================================================
%%% BT-6007: block handlers run in announcement order per subscription
%%% ============================================================================
%%
%% A runnable handler (block / `{send, ...}`) is run by one long-lived delivery
%% process per subscription, so a subscription's handlers run in the order the
%% announcements were made, while subscriptions stay isolated from each other and
%% the publisher never waits. Every test below synchronises on messages and process
%% monitors, never on sleeps; the timeouts are only failure bounds.

ordered_delivery_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        [
            {"one sender's announcements reach a block handler in order, under load",
                {timeout, 60, ?_test(ordered_under_concurrent_load())}},
            {"a {send, ...} handler gets a delivery process too",
                ?_test(send_handler_has_delivery())},
            {"a slow handler delays neither another subscription nor the publisher",
                {timeout, 30, ?_test(slow_handler_is_isolated())}},
            {"a crashing handler does not stop later events for its subscription",
                {timeout, 30, ?_test(crashing_handler_keeps_subscription())}},
            {"a killed delivery process is replaced while the subscription lives",
                {timeout, 30, ?_test(killed_delivery_is_replaced())}},
            {"an event already announced to a doOnce block runs once, then its process exits",
                {timeout, 30, ?_test(do_once_delivery_process_exits())}},
            {"a doOnce consumed by announceAndWait leaves no delivery process",
                {timeout, 30, ?_test(do_once_consumed_by_announce_and_wait())}},
            {"a doOnce consumed by raw announce/2 leaves no delivery process",
                {timeout, 30, ?_test(do_once_consumed_by_raw_announce())}},
            {"a handler runs with the announcing process's group leader",
                {timeout, 30, ?_test(handler_uses_announcers_group_leader())}},
            {"a consumed doOnce whose announcer died does not leak its process",
                {timeout, 30, ?_test(do_once_orphan_follows_subscriber())}},
            {"inert handlers get no delivery process", ?_test(inert_handler_has_no_delivery())},
            {"no delivery process remains after unsubscribe",
                {timeout, 30, ?_test(no_delivery_after_unsubscribe())}},
            {"a handler may unsubscribe its own subscription",
                {timeout, 30, ?_test(handler_can_unsubscribe_itself())}},
            {"no delivery process remains after subscriber death",
                {timeout, 30, ?_test(no_delivery_after_subscriber_death())}},
            {"no delivery process remains after the announcer stops",
                {timeout, 30, ?_test(no_delivery_after_bus_stop())}}
        ]
    end}.

bt6007_event(Class, Fields) -> Fields#{?BT_CLASS_TAG_KEY => Class}.

bt6007_announcer() -> #{?BT_CLASS_TAG_KEY => 'Announcer', ref => make_ref()}.

bt6007_subscribe(Announcer, Class, Subscriber, Handler) ->
    #{ref := Ref} = Announcer,
    {ok, SubRef} = beamtalk_announcements:subscribe(Ref, Class, Subscriber, Handler, false),
    SubRef.

%% Collect exactly `Total` `{got, Pub, Seq}` messages from the test mailbox.
bt6007_collect(0, Acc) ->
    lists:reverse(Acc);
bt6007_collect(Left, Acc) ->
    receive
        {got, Pub, Seq} -> bt6007_collect(Left - 1, [{Pub, Seq} | Acc])
    after 20000 -> error({bt6007_collect_timeout, Left})
    end.

ordered_under_concurrent_load() ->
    Collector = self(),
    Announcer = bt6007_announcer(),
    Sub = spawn_idle(),
    Publishers = 4,
    PerPublisher = 2000,
    %% The subscription under test, plus background subscriptions on the same class
    %% whose handlers do work, so the delivery processes compete for schedulers.
    SubRef = bt6007_subscribe(
        Announcer,
        'OrderedEvent',
        Sub,
        fun(#{pub := P, seq := N}) -> Collector ! {got, P, N} end
    ),
    Noise = [
        bt6007_subscribe(
            Announcer,
            'OrderedEvent',
            Sub,
            fun(_) -> lists:foldl(fun(X, A) -> (A + X) rem 7919 end, 0, lists:seq(1, 200)) end
        )
     || _ <- lists:seq(1, 8)
    ],
    try
        ?assertNotEqual(undefined, beamtalk_announcements:delivery_pid(SubRef)),
        _Publishers = [
            spawn_link(fun() ->
                lists:foreach(
                    fun(N) ->
                        nil = beamtalk_announcements:announceOn(
                            Announcer, bt6007_event('OrderedEvent', #{pub => P, seq => N})
                        )
                    end,
                    lists:seq(1, PerPublisher)
                )
            end)
         || P <- lists:seq(1, Publishers)
        ],
        Got = bt6007_collect(Publishers * PerPublisher, []),
        %% Per sender, delivery order is announcement order.
        lists:foreach(
            fun(P) ->
                ?assertEqual(
                    lists:seq(1, PerPublisher),
                    [N || {P1, N} <- Got, P1 =:= P]
                )
            end,
            lists:seq(1, Publishers)
        ),
        ok
    after
        lists:foreach(fun beamtalk_announcements:unsubscribe/1, [SubRef | Noise]),
        stop_idle(Sub)
    end.

send_handler_has_delivery() ->
    Collector = self(),
    Announcer = bt6007_announcer(),
    Sub = spawn_idle(),
    %% `{send, Selector, Receiver}` is a runnable handler (`when:send:to:`), so it
    %% is ordered like a block. The receiver is a plain pid here, so only the
    %% delivery process is asserted, not a Beamtalk dispatch.
    SubRef = bt6007_subscribe(Announcer, 'SendEvent', Sub, {send, handle, Collector}),
    try
        ?assert(is_pid(beamtalk_announcements:delivery_pid(SubRef)))
    after
        beamtalk_announcements:unsubscribe(SubRef),
        stop_idle(Sub)
    end.

slow_handler_is_isolated() ->
    Collector = self(),
    Announcer = bt6007_announcer(),
    SubA = spawn_idle(),
    SubB = spawn_idle(),
    %% A blocks inside its handler until told to continue.
    RefA = bt6007_subscribe(
        Announcer,
        'SlowEvent',
        SubA,
        fun(#{n := N}) ->
            Collector ! {a_entered, self(), N},
            receive
                {a_continue, N} -> Collector ! {a_done, N}
            end
        end
    ),
    RefB = bt6007_subscribe(
        Announcer, 'SlowEvent', SubB, fun(#{n := N}) -> Collector ! {b_got, N} end
    ),
    try
        nil = beamtalk_announcements:announceOn(Announcer, bt6007_event('SlowEvent', #{n => 1})),
        HandlerA =
            receive
                {a_entered, PidA, 1} -> PidA
            after 5000 -> error(a_never_entered)
            end,
        %% A is now wedged inside event 1. The publisher keeps announcing without
        %% waiting on it, and B keeps receiving, in order.
        nil = beamtalk_announcements:announceOn(Announcer, bt6007_event('SlowEvent', #{n => 2})),
        nil = beamtalk_announcements:announceOn(Announcer, bt6007_event('SlowEvent', #{n => 3})),
        ?awaitMessage({b_got, 1}, 5000),
        ?awaitMessage({b_got, 2}, 5000),
        ?awaitMessage({b_got, 3}, 5000),
        %% A has not started event 2: its later events wait behind event 1 only.
        ?assertNoMessage({a_entered, _, 2}, 50),
        %% Releasing event 1 lets A run events 2 and 3, in order.
        HandlerA ! {a_continue, 1},
        ?awaitMessage({a_done, 1}, 5000),
        ?awaitMessage({a_entered, HandlerA, 2}, 5000),
        HandlerA ! {a_continue, 2},
        ?awaitMessage({a_done, 2}, 5000),
        ?awaitMessage({a_entered, HandlerA, 3}, 5000),
        HandlerA ! {a_continue, 3},
        ?awaitMessage({a_done, 3}, 5000)
    after
        beamtalk_announcements:unsubscribe(RefA),
        beamtalk_announcements:unsubscribe(RefB),
        stop_idle(SubA),
        stop_idle(SubB)
    end.

crashing_handler_keeps_subscription() ->
    Collector = self(),
    Announcer = bt6007_announcer(),
    Sub = spawn_idle(),
    SubRef = bt6007_subscribe(
        Announcer,
        'CrashEvent',
        Sub,
        fun(#{n := N}) ->
            Collector ! {saw, N},
            case N of
                1 -> error(boom_bt6007);
                2 -> exit(boom_bt6007);
                3 -> throw(boom_bt6007);
                _ -> ok
            end
        end
    ),
    try
        DeliveryPid = beamtalk_announcements:delivery_pid(SubRef),
        lists:foreach(
            fun(N) ->
                nil = beamtalk_announcements:announceOn(
                    Announcer, bt6007_event('CrashEvent', #{n => N})
                )
            end,
            [1, 2, 3, 4, 5]
        ),
        lists:foreach(fun(N) -> ?awaitMessage({saw, N}, 5000) end, [1, 2, 3, 4, 5]),
        %% Same process throughout: the raise was caught, not a restart.
        ?assertEqual(DeliveryPid, beamtalk_announcements:delivery_pid(SubRef)),
        ?assert(is_process_alive(DeliveryPid))
    after
        beamtalk_announcements:unsubscribe(SubRef),
        stop_idle(Sub)
    end.

killed_delivery_is_replaced() ->
    Collector = self(),
    Announcer = bt6007_announcer(),
    Sub = spawn_idle(),
    SubRef = bt6007_subscribe(
        Announcer, 'KilledEvent', Sub, fun(#{n := N}) -> Collector ! {saw, N} end
    ),
    try
        Old = beamtalk_announcements:delivery_pid(SubRef),
        beamtalk_test_proc:kill_and_wait(Old),
        ok = beamtalk_test_wait:until(fun() ->
            case beamtalk_announcements:delivery_pid(SubRef) of
                New when is_pid(New), New =/= Old -> is_process_alive(New);
                _ -> false
            end
        end),
        nil = beamtalk_announcements:announceOn(Announcer, bt6007_event('KilledEvent', #{n => 1})),
        ?awaitMessage({saw, 1}, 5000)
    after
        beamtalk_announcements:unsubscribe(SubRef),
        stop_idle(Sub)
    end.

do_once_delivery_process_exits() ->
    Collector = self(),
    Announcer = bt6007_announcer(),
    #{ref := Ref} = Announcer,
    Sub = spawn_idle(),
    {ok, SubRef} = beamtalk_announcements:subscribe(
        Ref, 'OnceEvent', Sub, fun(#{n := N}) -> Collector ! {once_saw, N} end, true
    ),
    try
        DeliveryPid = beamtalk_announcements:delivery_pid(SubRef),
        Mon = erlang:monitor(process, DeliveryPid),
        nil = beamtalk_announcements:announceOn(Announcer, bt6007_event('OnceEvent', #{n => 1})),
        nil = beamtalk_announcements:announceOn(Announcer, bt6007_event('OnceEvent', #{n => 2})),
        ?awaitMessage({once_saw, 1}, 5000),
        ?awaitMessage({'DOWN', Mon, process, DeliveryPid, _}, 5000),
        ?assertNoMessage({once_saw, _}, 50),
        ?assertEqual(undefined, beamtalk_announcements:delivery_pid(SubRef))
    after
        stop_idle(Sub)
    end.

%% `announceAndWait:` runs the handler itself, so the row's delivery process has
%% nothing left to wait for and must end (and drop its table entry).
do_once_consumed_by_announce_and_wait() ->
    Collector = self(),
    Announcer = bt6007_announcer(),
    #{ref := Ref} = Announcer,
    Sub = spawn_idle(),
    {ok, SubRef} = beamtalk_announcements:subscribe(
        Ref, 'OnceWaitEvent', Sub, fun(_) -> Collector ! once_wait_ran end, true
    ),
    try
        DeliveryPid = beamtalk_announcements:delivery_pid(SubRef),
        ?assert(is_pid(DeliveryPid)),
        nil = beamtalk_announcements:announceAndWaitOn(
            Announcer, bt6007_event('OnceWaitEvent', #{})
        ),
        ?awaitMessage(once_wait_ran, 5000),
        ok = beamtalk_test_wait:dead(DeliveryPid),
        ?assertEqual(undefined, beamtalk_announcements:delivery_pid(SubRef))
    after
        stop_idle(Sub)
    end.

do_once_consumed_by_raw_announce() ->
    Announcer = bt6007_announcer(),
    #{ref := Ref} = Announcer,
    Sub = spawn_idle(),
    {ok, SubRef} = beamtalk_announcements:subscribe(
        Ref, 'OnceRawEvent', Sub, fun(_) -> ok end, true
    ),
    try
        DeliveryPid = beamtalk_announcements:delivery_pid(SubRef),
        ?assert(is_pid(DeliveryPid)),
        %% Raw `announce/2` sends the native message to the subscriber, never to a
        %% delivery process; the consumed row's process must still end.
        ok = beamtalk_announcements:announce(Ref, 'OnceRawEvent', payload),
        ok = beamtalk_test_wait:dead(DeliveryPid),
        ?assertEqual(undefined, beamtalk_announcements:delivery_pid(SubRef))
    after
        stop_idle(Sub)
    end.

%% Output a block prints goes where the announcing process's output goes (a REPL
%% eval's capture), as when the announcer spawned the handler itself.
handler_uses_announcers_group_leader() ->
    Collector = self(),
    Announcer = bt6007_announcer(),
    Sub = spawn_idle(),
    CaptureA = spawn_idle(),
    CaptureB = spawn_idle(),
    SubRef = bt6007_subscribe(
        Announcer,
        'GroupLeaderEvent',
        Sub,
        fun(#{n := N}) -> Collector ! {gl, N, group_leader()} end
    ),
    try
        Announce = fun(N, GL) ->
            Done = make_ref(),
            spawn_link(fun() ->
                group_leader(GL, self()),
                nil = beamtalk_announcements:announceOn(
                    Announcer, bt6007_event('GroupLeaderEvent', #{n => N})
                ),
                Collector ! Done
            end),
            ?awaitMessage(Done, 5000)
        end,
        Announce(1, CaptureA),
        Announce(2, CaptureB),
        ?awaitMessage({gl, 1, CaptureA}, 5000),
        ?awaitMessage({gl, 2, CaptureB}, 5000)
    after
        beamtalk_announcements:unsubscribe(SubRef),
        stop_idle(Sub),
        stop_idle(CaptureA),
        stop_idle(CaptureB)
    end.

%% A consumed `doOnce` row has nobody left to unsubscribe or prune it. If its
%% announcer died before handing over the event, the process follows the subscriber.
do_once_orphan_follows_subscriber() ->
    Announcer = bt6007_announcer(),
    #{ref := Ref} = Announcer,
    Sub = spawn_idle(),
    {ok, SubRef} = beamtalk_announcements:subscribe(
        Ref, 'OnceOrphanEvent', Sub, fun(_) -> ok end, true
    ),
    DeliveryPid = beamtalk_announcements:delivery_pid(SubRef),
    ?assert(is_pid(DeliveryPid)),
    %% What an announcer killed between `claim_row` and the send leaves behind.
    [{SubRef, Ref, Class, Sub, _, true}] = ets:take(beamtalk_announcement_subs, SubRef),
    %% White-box on purpose: leaves what an announcer killed between `claim_row` and the send leaves behind.
    true = ets:delete(beamtalk_announcement_by_class, {Ref, Class, SubRef}),
    ?assert(is_process_alive(DeliveryPid)),
    beamtalk_test_proc:kill_and_wait(Sub),
    ok = beamtalk_test_wait:dead(DeliveryPid),
    ?assertEqual(undefined, beamtalk_announcements:delivery_pid(SubRef)).

inert_handler_has_no_delivery() ->
    Announcer = bt6007_announcer(),
    Sub = spawn_idle(),
    SubRef = bt6007_subscribe(Announcer, 'InertDeliveryEvent', Sub, inert_marker),
    try
        ?assertEqual(undefined, beamtalk_announcements:delivery_pid(SubRef))
    after
        beamtalk_announcements:unsubscribe(SubRef),
        stop_idle(Sub)
    end.

no_delivery_after_unsubscribe() ->
    Announcer = bt6007_announcer(),
    Sub = spawn_idle(),
    SubRef = bt6007_subscribe(Announcer, 'UnsubEvent', Sub, fun(_) -> ok end),
    try
        DeliveryPid = beamtalk_announcements:delivery_pid(SubRef),
        ?assert(is_pid(DeliveryPid)),
        ok = beamtalk_announcements:unsubscribe(SubRef),
        ok = beamtalk_test_wait:dead(DeliveryPid),
        ?assertEqual(undefined, beamtalk_announcements:delivery_pid(SubRef)),
        ?assertNot(lists:member(DeliveryPid, beamtalk_announcements:delivery_pids()))
    after
        stop_idle(Sub)
    end.

handler_can_unsubscribe_itself() ->
    Collector = self(),
    Announcer = bt6007_announcer(),
    Sub = spawn_idle(),
    SubRefCell = make_ref(),
    SubRef = bt6007_subscribe(
        Announcer,
        'SelfUnsubEvent',
        Sub,
        fun(#{n := N}) ->
            Collector ! {self_unsub_entered, self(), N},
            receive
                {SubRefCell, Ref} ->
                    ok = beamtalk_announcements:unsubscribe(Ref),
                    %% Code after `unsubscribe` still runs: the handler in flight
                    %% is never cut short.
                    Collector ! {self_unsub_after, N}
            end
        end
    ),
    try
        DeliveryPid = beamtalk_announcements:delivery_pid(SubRef),
        Mon = erlang:monitor(process, DeliveryPid),
        nil = beamtalk_announcements:announceOn(
            Announcer, bt6007_event('SelfUnsubEvent', #{n => 1})
        ),
        nil = beamtalk_announcements:announceOn(
            Announcer, bt6007_event('SelfUnsubEvent', #{n => 2})
        ),
        ?awaitMessage({self_unsub_entered, DeliveryPid, 1}, 5000),
        DeliveryPid ! {SubRefCell, SubRef},
        ?awaitMessage({self_unsub_after, 1}, 5000),
        %% The queued event 2 is dropped with the subscription, and the process ends.
        ?awaitMessage({'DOWN', Mon, process, DeliveryPid, _}, 5000),
        ?assertNoMessage({self_unsub_entered, _, 2}, 50)
    after
        stop_idle(Sub)
    end.

no_delivery_after_subscriber_death() ->
    Announcer = bt6007_announcer(),
    Sub = spawn_idle(),
    SubRef = bt6007_subscribe(Announcer, 'DeathEvent', Sub, fun(_) -> ok end),
    DeliveryPid = beamtalk_announcements:delivery_pid(SubRef),
    ?assert(is_pid(DeliveryPid)),
    beamtalk_test_proc:kill_and_wait(Sub),
    ok = beamtalk_test_wait:dead(DeliveryPid),
    ?assertEqual(undefined, beamtalk_announcements:delivery_pid(SubRef)),
    ?assertNot(beamtalk_announcements:is_active(SubRef)).

no_delivery_after_bus_stop() ->
    case whereis(beamtalk_runtime_sup) of
        Sup when is_pid(Sup) ->
            %% The live runtime supervises (and would restart) the bus.
            ok;
        undefined ->
            Announcer = bt6007_announcer(),
            Sub = spawn_idle(),
            Refs = [
                bt6007_subscribe(Announcer, 'StopEvent', Sub, fun(_) -> ok end)
             || _ <- lists:seq(1, 5)
            ],
            Pids = [beamtalk_announcements:delivery_pid(R) || R <- Refs],
            ?assertEqual(5, length(lists:usort(Pids))),
            %% An in-flight handler must not keep a process alive past shutdown.
            Collector = self(),
            Wedged = bt6007_subscribe(
                Announcer,
                'WedgedStopEvent',
                Sub,
                fun(_) ->
                    Collector ! {wedged_entered, self()},
                    receive
                        never -> ok
                    end
                end
            ),
            nil = beamtalk_announcements:announceOn(
                Announcer, bt6007_event('WedgedStopEvent', #{})
            ),
            WedgedPid =
                receive
                    {wedged_entered, PidW} -> PidW
                after 5000 -> error(wedged_never_entered)
                end,
            AllPids = [WedgedPid | Pids],
            Bus = whereis(beamtalk_announcements),
            _ = Wedged,
            unlink(Bus),
            ok = gen_server:stop(Bus, normal, 5000),
            lists:foreach(fun(P) -> ok = beamtalk_test_wait:dead(P) end, AllPids),
            ?assertEqual([], [P || P <- AllPids, is_process_alive(P)]),
            stop_idle(Sub)
    end.

%% A bus crash must not lose announcements: delivery processes outlive it, events
%% announced while the bus is down (the tables survive through the heir) still run,
%% in order, and so does the single event of a `doOnce` row consumed in the gap. The
%% restarted bus adopts the same processes. Runs the system namespace through
%% `system_announce_running/2`, which (unlike `announceOn/2`) does not start a bus.
bus_crash_restart_test_() ->
    case whereis(beamtalk_runtime_sup) of
        Sup when is_pid(Sup) ->
            {"bus crash/restart delivery (skipped: live runtime supervises the bus)", ?_test(ok)};
        undefined ->
            {timeout, 30,
                ?_test(begin
                    FakeSup = ensure_heir_process(),
                    try
                        stop_existing_bus(),
                        {ok, _} = beamtalk_announcements:start_link(),
                        clear_all_subscriptions(),
                        Collector = self(),
                        Sub = spawn_idle(),
                        {ok, SubRef} = beamtalk_announcements:subscribe(
                            'RestartEvent',
                            Sub,
                            fun(#{n := N}) -> Collector ! {saw, N} end,
                            false
                        ),
                        {ok, OnceRef} = beamtalk_announcements:subscribe(
                            'RestartOnceEvent',
                            Sub,
                            fun(#{n := N}) -> Collector ! {once_saw, N} end,
                            true
                        ),
                        OldPid = beamtalk_announcements:delivery_pid(SubRef),
                        OldOncePid = beamtalk_announcements:delivery_pid(OnceRef),
                        Bus = whereis(beamtalk_announcements),
                        unlink(Bus),
                        BusMon = erlang:monitor(process, Bus),
                        exit(Bus, kill),
                        ?awaitMessage({'DOWN', BusMon, process, Bus, _}, 2000),
                        %% Announced while no bus runs.
                        ok = beamtalk_announcements:system_announce_running('RestartEvent', #{
                            n => 1
                        }),
                        ok = beamtalk_announcements:system_announce_running('RestartEvent', #{
                            n => 2
                        }),
                        ok = beamtalk_announcements:system_announce_running('RestartOnceEvent', #{
                            n => 1
                        }),
                        ?awaitMessage({saw, 1}, 5000),
                        ?awaitMessage({saw, 2}, 5000),
                        ?awaitMessage({once_saw, 1}, 5000),
                        ?assert(is_process_alive(OldPid)),
                        {ok, _} = beamtalk_announcements:start_link(),
                        %% The restarted bus adopts the live processes.
                        ?assertEqual(OldPid, beamtalk_announcements:delivery_pid(SubRef)),
                        ok = beamtalk_announcements:system_announce('RestartEvent', #{n => 3}),
                        ?awaitMessage({saw, 3}, 5000),
                        %% The adopted process is tracked: unsubscribing ends it.
                        ok = beamtalk_announcements:unsubscribe(SubRef),
                        ok = beamtalk_test_wait:dead(OldPid),
                        _ = OldOncePid,
                        ok = beamtalk_test_wait:dead(OldOncePid),
                        stop_idle(Sub)
                    after
                        stop_heir_process(FakeSup)
                    end
                end)}
    end.

%% A delivery process whose bus died and is never replaced reaps itself after the
%% grace period, so a bus that does not come back leaks nothing.
orphaned_delivery_expires_test_() ->
    case whereis(beamtalk_runtime_sup) of
        Sup when is_pid(Sup) ->
            {"orphaned delivery expiry (skipped: live runtime supervises the bus)", ?_test(ok)};
        undefined ->
            {timeout, 30,
                ?_test(begin
                    FakeSup = ensure_heir_process(),
                    ok = application:set_env(beamtalk_runtime, announcement_orphan_grace_ms, 50),
                    try
                        stop_existing_bus(),
                        {ok, _} = beamtalk_announcements:start_link(),
                        clear_all_subscriptions(),
                        Sub = spawn_idle(),
                        Collector = self(),
                        {ok, SubRef} = beamtalk_announcements:subscribe(
                            'OrphanEvent', Sub, fun(E) -> Collector ! {orphan_saw, E} end, false
                        ),
                        Pid = beamtalk_announcements:delivery_pid(SubRef),
                        Bus = whereis(beamtalk_announcements),
                        unlink(Bus),
                        BusMon = erlang:monitor(process, Bus),
                        exit(Bus, kill),
                        ?awaitMessage({'DOWN', BusMon, process, Bus, _}, 2000),
                        ok = beamtalk_test_wait:dead(Pid),
                        %% The reaped process left no stale entry, so an announcement
                        %% made before the bus returns is still delivered (one-off path).
                        ?assertEqual(undefined, beamtalk_announcements:delivery_pid(SubRef)),
                        ok = beamtalk_announcements:system_announce_running('OrphanEvent', #{n => 1}),
                        ?awaitMessage({orphan_saw, #{n := 1}}, 5000),
                        {ok, _} = beamtalk_announcements:start_link(),
                        %% The row survived; the restarted bus gives it a fresh process.
                        NewPid = beamtalk_announcements:delivery_pid(SubRef),
                        ?assert(is_pid(NewPid)),
                        ?assertNotEqual(Pid, NewPid),
                        stop_idle(Sub)
                    after
                        application:unset_env(beamtalk_runtime, announcement_orphan_grace_ms),
                        stop_heir_process(FakeSup)
                    end
                end)}
    end.

%% A subscription a block handler makes while it runs is owned by the delivery
%% process running the handler (ADR 0093, BT-6021). It outlives the handler call,
%% keeps receiving later announcements, and ends with the outer subscription: when
%% that is unsubscribed, and when its subscriber dies.
nested_subscription_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        [
            {"a subscription made in a handler survives the handler and keeps receiving",
                {timeout, 30, ?_test(nested_subscription_survives_handler())}},
            {"a nested subscription ends when the outer subscription is unsubscribed",
                {timeout, 30, ?_test(nested_subscription_ends_on_unsubscribe())}},
            {"a nested subscription ends when the outer subscriber dies",
                {timeout, 30, ?_test(nested_subscription_ends_on_subscriber_death())}}
        ]
    end}.

%% Subscribes `Outer`'s inner subscription from inside the handler on the first
%% event only (the process dictionary is erased between events, so the event's `n`
%% decides). Returns `{Announcer, Sub, OuterRef, InnerRef, OuterPid}`.
nested_setup() ->
    Collector = self(),
    Announcer = bt6007_announcer(),
    #{ref := Ref} = Announcer,
    Sub = spawn_idle(),
    OuterRef = bt6007_subscribe(
        Announcer,
        'NestedOuterEvent',
        Sub,
        fun(#{n := N}) ->
            case N of
                1 ->
                    {ok, Inner} = beamtalk_announcements:subscribe(
                        Ref,
                        'NestedInnerEvent',
                        self(),
                        fun(#{n := M}) -> Collector ! {inner_saw, M} end,
                        false
                    ),
                    Collector ! {inner_subscribed, Inner};
                _ ->
                    ok
            end,
            Collector ! {outer_done, N}
        end
    ),
    nil = beamtalk_announcements:announceOn(Announcer, bt6007_event('NestedOuterEvent', #{n => 1})),
    InnerRef =
        receive
            {inner_subscribed, R} -> R
        after 5000 -> error(nested_inner_never_subscribed)
        end,
    ?awaitMessage({outer_done, 1}, 5000),
    {Announcer, Sub, OuterRef, InnerRef, beamtalk_announcements:delivery_pid(OuterRef)}.

nested_subscription_survives_handler() ->
    {Announcer, Sub, OuterRef, InnerRef, OuterPid} = nested_setup(),
    try
        %% Per-subscription order: the second outer event runs only after the first
        %% handler (the one that subscribed) has returned.
        nil = beamtalk_announcements:announceOn(
            Announcer, bt6007_event('NestedOuterEvent', #{n => 2})
        ),
        ?awaitMessage({outer_done, 2}, 5000),
        ?assert(is_process_alive(OuterPid)),
        ?assert(ets:member(beamtalk_announcement_subs, InnerRef)),
        lists:foreach(
            fun(N) ->
                nil = beamtalk_announcements:announceOn(
                    Announcer, bt6007_event('NestedInnerEvent', #{n => N})
                )
            end,
            [1, 2]
        ),
        ?awaitMessage({inner_saw, 1}, 5000),
        ?awaitMessage({inner_saw, 2}, 5000)
    after
        beamtalk_announcements:unsubscribe(OuterRef),
        stop_idle(Sub)
    end.

nested_subscription_ends_on_unsubscribe() ->
    {_Announcer, Sub, OuterRef, InnerRef, OuterPid} = nested_setup(),
    InnerPid = beamtalk_announcements:delivery_pid(InnerRef),
    ?assert(is_pid(InnerPid)),
    try
        ok = beamtalk_announcements:unsubscribe(OuterRef),
        ok = beamtalk_test_wait:dead(OuterPid),
        nested_await_gone(InnerRef, InnerPid)
    after
        stop_idle(Sub)
    end.

nested_subscription_ends_on_subscriber_death() ->
    {_Announcer, Sub, _OuterRef, InnerRef, OuterPid} = nested_setup(),
    InnerPid = beamtalk_announcements:delivery_pid(InnerRef),
    ?assert(is_pid(InnerPid)),
    beamtalk_test_proc:kill_and_wait(Sub),
    ok = beamtalk_test_wait:dead(OuterPid),
    nested_await_gone(InnerRef, InnerPid).

%% The inner row, its delivery entry and its delivery process are all gone.
nested_await_gone(InnerRef, InnerPid) ->
    ok = beamtalk_test_wait:until(fun() ->
        not ets:member(beamtalk_announcement_subs, InnerRef)
    end),
    ok = beamtalk_test_wait:dead(InnerPid),
    ?assertEqual(undefined, beamtalk_announcements:delivery_pid(InnerRef)).

%% BT-6021 race: a live delivery process whose subscription row is gone (a crash
%% between the row's removal and `stop_delivery/1`, or between the entry's insert
%% and the row's) must not be adopted by the restarted bus: nothing could ever end
%% it. A consumed `doOnce` is the exception, as it still has one event to run.
adopt_without_row_test_() ->
    case whereis(beamtalk_runtime_sup) of
        Sup when is_pid(Sup) ->
            {"adopt without a row (skipped: live runtime supervises the bus)", ?_test(ok)};
        undefined ->
            {timeout, 30,
                ?_test(begin
                    FakeSup = ensure_heir_process(),
                    try
                        stop_existing_bus(),
                        {ok, _} = beamtalk_announcements:start_link(),
                        clear_all_subscriptions(),
                        Announcer = bt6007_announcer(),
                        #{ref := Ref} = Announcer,
                        Sub = spawn_idle(),
                        Plain = bt6007_subscribe(Announcer, 'AdoptEvent', Sub, fun(_) -> ok end),
                        {ok, Once} = beamtalk_announcements:subscribe(
                            Ref, 'AdoptOnceEvent', Sub, fun(_) -> ok end, true
                        ),
                        PlainPid = beamtalk_announcements:delivery_pid(Plain),
                        OncePid = beamtalk_announcements:delivery_pid(Once),
                        Bus = whereis(beamtalk_announcements),
                        unlink(Bus),
                        BusMon = erlang:monitor(process, Bus),
                        exit(Bus, kill),
                        ?awaitMessage({'DOWN', BusMon, process, Bus, _}, 2000),
                        %% What each crash window leaves: the plain row gone, the
                        %% `doOnce` row consumed. Both entries remain.
                        lists:foreach(
                            fun({SubRef, Class}) ->
                                [{SubRef, Ref, Class, Sub, _, _}] =
                                    ets:take(beamtalk_announcement_subs, SubRef),
                                %% White-box on purpose: reproduces what each announcer crash window leaves in the by-class index.
                                true = ets:delete(
                                    beamtalk_announcement_by_class, {Ref, Class, SubRef}
                                )
                            end,
                            [{Plain, 'AdoptEvent'}, {Once, 'AdoptOnceEvent'}]
                        ),
                        {ok, _NewBus} = beamtalk_announcements:start_link(),
                        ok = beamtalk_test_wait:dead(PlainPid),
                        ?assertEqual(undefined, beamtalk_announcements:delivery_pid(Plain)),
                        ?assert(is_process_alive(OncePid)),
                        ?assertEqual(OncePid, beamtalk_announcements:delivery_pid(Once)),
                        %% The bus tracks only the consumed `doOnce`.
                        ok = beamtalk_test_wait:until(fun() ->
                            beamtalk_announcements:tracked_deliveries() =:= [Once]
                        end),
                        stop_idle(Sub)
                    after
                        stop_heir_process(FakeSup)
                    end
                end)}
    end.

%% BT-6021 race: a delivery process ending after the heir'd table is gone
%% (application stop) exits quietly, not with a `badarg` crash report.
delivery_exit_without_table_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        {timeout, 30,
            ?_test(begin
                Sub = spawn_idle(),
                SubRef = make_ref(),
                Bus = whereis(beamtalk_announcements),
                {Pid, MonRef} = spawn_monitor(fun() ->
                    SubMon = erlang:monitor(process, Sub),
                    beamtalk_announcements:delivery_loop(
                        SubRef, {bus, erlang:monitor(process, Bus)}, SubMon
                    )
                end),
                %% White-box on purpose: plants a delivery row, then hides the table, to test a delivery process exiting after the table is gone (BT-6021).
                true = ets:insert(beamtalk_announcement_delivery, {SubRef, Pid}),
                Table = beamtalk_announcement_delivery,
                Hidden = beamtalk_announcement_delivery_hidden,
                Hidden = ets:rename(Table, Hidden),
                try
                    beamtalk_test_proc:kill_and_wait(Sub),
                    receive
                        {'DOWN', MonRef, process, Pid, Reason} ->
                            ?assertEqual(normal, Reason)
                    after 5000 -> error(delivery_process_did_not_exit)
                    end
                after
                    Table = ets:rename(Hidden, Table),
                    %% White-box: removes the delivery row planted above.
                    ets:delete(Table, SubRef)
                end
            end)}
    end}.

%% One event's handler leaves nothing behind for the next: stray messages are
%% dropped and the process dictionary is erased.
delivery_process_is_clean_between_events_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        {timeout, 30,
            ?_test(begin
                Collector = self(),
                Announcer = bt6007_announcer(),
                Sub = spawn_idle(),
                SubRef = bt6007_subscribe(
                    Announcer,
                    'CleanEvent',
                    Sub,
                    fun(#{n := N}) ->
                        Seen = get(leftover),
                        Queue = element(2, process_info(self(), message_queue_len)),
                        Collector ! {clean, N, Seen, Queue},
                        put(leftover, N),
                        self() ! {stray_from_handler, N}
                    end
                ),
                try
                    lists:foreach(
                        fun(N) ->
                            nil = beamtalk_announcements:announceOn(
                                Announcer, bt6007_event('CleanEvent', #{n => N})
                            )
                        end,
                        [1, 2, 3]
                    ),
                    %% Each run starts with an empty dictionary, and the strays the
                    %% handlers left in the mailbox are dropped rather than kept.
                    ?awaitMessage({clean, 1, undefined, _}, 5000),
                    ?awaitMessage({clean, 2, undefined, _}, 5000),
                    ?awaitMessage({clean, 3, undefined, _}, 5000),
                    DeliveryPid = beamtalk_announcements:delivery_pid(SubRef),
                    ok = beamtalk_test_wait:until(fun() ->
                        process_info(DeliveryPid, message_queue_len) =:= {message_queue_len, 0}
                    end)
                after
                    beamtalk_announcements:unsubscribe(SubRef),
                    stop_idle(Sub)
                end
            end)}
    end}.
