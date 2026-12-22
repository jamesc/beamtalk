%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_dist_shape_skew_tests).

%%% **DDD Context:** Runtime Context

-moduledoc """
Two-node `NodeShapeSkew` suite (ADR 0126 §5.3, Phase 4, BT-3602).

Exercises `beamtalk_node_monitor`'s connect-time and reload-time
shape-manifest comparison over a real `peer` node (BT-3578 harness,
`beamtalk_dist_test_helper`).

A genuine *second compiled version* of a class is not available here: the
compiler ties a `.bt` file's name to its declared class name 1:1 (`shape_skew_cart.bt`
can only ever declare `ShapeSkewCart`), so two files cannot both declare the
same class under different `shapeVersion:`s. Instead, each "version skew"
scenario registers the real, compiled fixture at its implicit `shapeVersion:
1` on both nodes, then repoints the class's registered module — on
whichever side the scenario needs skewed — at a
`beamtalk_shape_migration_tests:build_delegate_proxy/3` stub (the same
technique `beamtalk_dist_wire_tests.erl`'s `install_meta_stub/2` uses for
wire-*decode* testing, reused rather than a second forms-and-compile copy —
AGENTS.md's no-duplicate-implementations rule) whose `'__beamtalk_meta'/0`
reports a different `shape_version`. Unlike that helper's own stub name
(`bt_..._meta_stub`, no `@`), every stub built here keeps the `bt@` prefix
`beamtalk_module_activation:is_user_class_module/1` requires — the stub
name feeds straight into `beamtalk_release:shape_manifest/0`'s
project-class filter via `beamtalk_class_registry:live_class_entries/0`,
and a `bt_...`-style name would silently drop the class from the manifest
instead of skewing its version. The metadata swap
(`beamtalk_test_class_row:merge_identity/5`) is a real change —
`beamtalk_release_shapes:class_shape_entry/1` genuinely reports the new
version afterward, exactly as it would for a real second module — so a
scenario needing a `ClassLoaded` announcement (the reload one) fires it
explicitly after the swap, the same direct `system_announce/2` technique
`beamtalk_system_announcements_tests.erl` already uses.

Three scenarios, each its own explicit disconnect/reconnect cycle
(`standard_io` peer connection, matching `beamtalk_node_tests.erl`'s
`node_down_then_reconnect` precedent) so each gets a fresh, deterministic
`nodeup` to observe — `start_peer/2`'s own implicit connect already fired
and consumed itself before any fixture is registered:

- `skew_announced_once_on_connect/1` — a shared class at different
  versions on each side announces exactly one `NodeShapeSkew` on connect.
- `no_skew_for_matching_or_non_shared/1` — a shared class at the *same*
  version, and a class registered on only one side, announce nothing.
- `reload_reannounces_skew/1` — matching versions on connect (no skew),
  then a local version swap + `ClassLoaded` re-announces.
- `peer_reload_updates_both_tallies/2` (BT-5232) — a reload on the *peer*
  announces `NodeShapeSkew` and moves `skew_count` on both nodes, and a
  reload back to a matching shape brings both counts to 0.

The suite also covers `NodeVersionSkew` (BT-5232, ADR 0126 Amendment D3):
the peer's `beamtalk_version:dist_versions/0` is faked with `meck` on the
peer, so the local connect-time check sees a mismatch or a failed read.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

-export([
    skew_map/0,
    load_fixture/2,
    load_fixture_settled/2,
    install_shape_version_stub/3,
    reload_with_shape_version/3,
    reload_to_real_module/2,
    forward_events/2,
    connect_checks_running/0,
    fake_dist_versions/1,
    unfake_dist_versions/0,
    local_gen/1,
    peer_gen_of/1,
    reload_seq_of/2,
    has_monitor_entry/1,
    suspend_monitor/0,
    resume_monitor/0,
    stop_monitor/0,
    start_monitor/0,
    restart_monitor/0,
    ensure_shape_version_stub/4,
    class_result_or_none/2,
    fake_class_shape_entry_raising/1,
    fake_class_shape_entry_slow_once/0,
    unfake_class_shape_entry/0,
    remove_class/1
]).

%%====================================================================
%% Shared fixture
%%====================================================================

-doc """
This suite's fixtures are real `Actor subclass:` classes, so the local side
needs the full `beamtalk_runtime` application up (bootstrap's core stdlib
classes, the announcements bus, the node monitor) — not just the two bare
gen_servers `beamtalk_node_tests.erl`'s own `setup/0` starts standalone,
which is enough for *that* suite's non-Beamtalk-class fixtures but not for
`register_class/0` against an `Actor` superclass that must already be
registered. `application:ensure_all_started/1` is idempotent — a no-op
when an earlier suite in the same `rebar3 eunit` run already started it —
so this passes standalone
(`rebar3 eunit --module=beamtalk_dist_shape_skew_tests`) and as part of the
full app run alike, without a partial-manual-start/full-app-start
conflict. Started applications are never stopped in `cleanup/1`: the app
is meant to keep running for the rest of the `rebar3 eunit` session, the
same as any other suite that is first to bring it up. The peer always gets
its own copy via `start_peer/2`'s identical call.
""".
setup() ->
    {ok, _Started} = beamtalk_test_boot:start_app(beamtalk_runtime),
    {ok, Peer, PeerNode} = beamtalk_dist_test_helper:start_peer(
        "bt3602_skew", #{connection => standard_io}
    ),
    %% BT-6792: only `reconnect/1` connects the two nodes again after
    %% `force_disconnect/1`, so each scenario's `nodeup` comes after it has
    %% subscribed.
    AutoConnect = beamtalk_dist_test_helper:forbid_auto_connect(Peer),
    {Peer, PeerNode, AutoConnect}.

cleanup({Peer, _PeerNode, AutoConnect}) ->
    ok = beamtalk_dist_test_helper:restore_auto_connect(AutoConnect),
    beamtalk_dist_test_helper:stop_peer(Peer).

-doc """
Load `Basename`'s compiled fixture module and register it under
`ClassName` if not already registered — idempotent, the same convention
`beamtalk_dist_wire_tests:ensure_fixture_loaded/2` documents its own copy
of (and calls out as shared across `beamtalk_shape_migration_tests.erl`/
`beamtalk_wire_tests.erl` too). Runs on whichever node calls it — used both
locally and via `erpc:call/5` on the peer.
""".
-spec load_fixture(atom(), atom()) -> ok.
load_fixture(Basename, ClassName) ->
    beamtalk_test_class:ensure_fixture_loaded(
        ClassName, list_to_atom("bt@" ++ atom_to_list(Basename))
    ).

-doc """
Repoint `ClassName`'s registered module (real, at this point — `load_fixture/2`
must already have registered it) at a fresh `build_delegate_proxy/3` stub
whose `'__beamtalk_meta'/0` reports `shape_version => ShapeVersion` instead
of the real module's own — see the moduledoc for why this stands in for a
second compiled `.bt` file. Runs on whichever node calls it (local or, via
`erpc:call/5`, the peer). Does **not** announce `ClassLoaded` — callers that
need the reload-time re-check to fire do that explicitly afterward (the
connect-time scenario doesn't: it re-reads the manifest fresh on `nodeup`
regardless of `ClassLoaded`).
""".
-spec install_shape_version_stub(atom(), atom(), pos_integer()) -> ok.
install_shape_version_stub(ClassName, StubBasename, ShapeVersion) ->
    {ok, RealMod, Selectors} = beamtalk_class_metadata:lookup_methods(ClassName),
    {ok, Superclass} = beamtalk_class_metadata:lookup_superclass(ClassName),
    {ok, IsAbstract} = beamtalk_class_metadata:lookup_is_abstract(ClassName),
    StubMod = list_to_atom("bt@" ++ atom_to_list(StubBasename)),
    OverrideSrc =
        "'__beamtalk_meta'() -> "
        "Real = apply('" ++ atom_to_list(RealMod) ++
            "', '__beamtalk_meta', []), "
            "Real#{shape_version => " ++ integer_to_list(ShapeVersion) ++ "}.",
    ok = beamtalk_shape_migration_tests:build_delegate_proxy(RealMod, StubMod, [
        {{'__beamtalk_meta', 0}, OverrideSrc}
    ]),
    ok = beamtalk_test_class_row:merge_identity(
        ClassName, StubMod, Selectors, Superclass, IsAbstract
    ),
    ok.

shape_skew_test_() ->
    {timeout, 120,
        {setup, fun setup/0, fun cleanup/1, fun({Peer, PeerNode, _AutoConnect}) ->
            [
                %% First: it asserts exact skew_count values, and the later
                %% scenarios leave other fixture classes skewed for good.
                {"a reload on the peer updates skew_count and announces on both nodes",
                    {timeout, 60, fun() -> peer_reload_updates_both_tallies(Peer, PeerNode) end}},
                {
                    "connecting two nodes with a class at different shapeVersions "
                    "announces exactly one NodeShapeSkew for it",
                    {timeout, 60, fun() -> skew_announced_once_on_connect(Peer, PeerNode) end}
                },
                {"nothing but the scenario's own reconnect brings a dropped link back",
                    {timeout, 60, fun() -> dropped_link_stays_down(Peer, PeerNode) end}},
                {"a connect-time check that times out against the peer is retried",
                    {timeout, 60, fun() -> timed_out_connect_check_retried(Peer, PeerNode) end}},
                {
                    "a shared class at matching versions, and a class not shared "
                    "with the peer at all, announce no skew",
                    {timeout, 60, fun() -> no_skew_for_matching_or_non_shared(Peer, PeerNode) end}
                },
                {"reloading a class on one side while connected re-announces skew",
                    {timeout, 60, fun() -> reload_reannounces_skew(Peer, PeerNode) end}},
                {"a reload notification for an earlier connection is dropped",
                    {timeout, 60, fun() ->
                        earlier_connection_notification_dropped(Peer, PeerNode)
                    end}},
                {"peer state is read safely before the peer has handled our nodeup",
                    {timeout, 60, fun() -> peer_reads_before_its_nodeup(Peer, PeerNode) end}},
                {"a peer reload made before the peer handled our nodeup is counted",
                    {timeout, 60, fun() ->
                        peer_reload_before_its_nodeup_counted(Peer, PeerNode)
                    end}},
                {"a restarted monitor still exchanges reload notifications",
                    {timeout, 60, fun() -> restarted_monitor_notified(Peer, PeerNode) end}},
                {"a peer that never says hello gets one connect-time announcement",
                    {timeout, 60, fun() -> peer_without_hello_announced_once(Peer, PeerNode) end}},
                {"matching versions announce no NodeVersionSkew",
                    {timeout, 60, fun() -> versions_match_no_announcement(PeerNode) end}},
                {"a wire-version mismatch announces exactly one NodeVersionSkew",
                    {timeout, 60, fun() ->
                        version_mismatch_announced_once(Peer, PeerNode, #{
                            wireVersion => 999, beamtalkVersion => local_beamtalk_version()
                        })
                    end}},
                {"a Beamtalk-version mismatch announces exactly one NodeVersionSkew",
                    {timeout, 60, fun() ->
                        version_mismatch_announced_once(Peer, PeerNode, #{
                            wireVersion => local_wire_version(), beamtalkVersion => <<"0.0.1-old">>
                        })
                    end}},
                {"a peer whose version read fails is announced with nil remote fields",
                    {timeout, 60, fun() -> version_read_failure_announced_nil(Peer, PeerNode) end}},
                {"a ClassRemoved that arrives after the class's ClassLoaded clears nothing",
                    {timeout, 60, fun() ->
                        removed_event_out_of_order_keeps_skew(Peer, PeerNode)
                    end}},
                {"a class whose process is briefly unregistered is not cleared",
                    {timeout, 60, fun() -> briefly_unregistered_class_kept(Peer, PeerNode) end}},
                {"a class the peer cannot read does not fail the rest of the round",
                    {timeout, 60, fun() -> peer_read_failure_isolated_per_class(Peer, PeerNode) end}},
                {"removing a skewed class on this node clears both tallies",
                    {timeout, 60, fun() -> class_removed_locally_clears_both(Peer, PeerNode) end}},
                {"removing a skewed class on the peer clears both tallies",
                    {timeout, 60, fun() -> class_removed_on_peer_clears_both(Peer, PeerNode) end}},
                {"a reload check that finds the peer no longer has the class clears it",
                    {timeout, 60, fun() -> reload_finds_class_gone_on_peer(Peer, PeerNode) end}},
                {"a class removed part-way through a reload round is still cleared",
                    {timeout, 60, fun() -> removal_seen_mid_teardown_cleared(Peer, PeerNode) end}},
                {"a class that cannot be read here does not fail the rest of the round",
                    {timeout, 60, fun() ->
                        local_read_failure_isolated_per_class(Peer, PeerNode)
                    end}},
                {"a reload round that times out against the peer is retried",
                    {timeout, 60, fun() -> timed_out_round_retried(Peer, PeerNode) end}},
                {"the connect check on a hello clears a class the peer no longer has",
                    {timeout, 60, fun() ->
                        hello_check_clears_class_gone_on_peer(Peer, PeerNode)
                    end}},
                {"a bulk load of classes costs one reload round per peer",
                    {timeout, 60, fun() -> bulk_load_reload_checks_coalesced(Peer, PeerNode) end}}
            ]
        end}}.

%%====================================================================
%% Connect-time: exactly one NodeShapeSkew per skewed shared class
%%====================================================================

skew_announced_once_on_connect(Peer, PeerNode) ->
    force_disconnect(PeerNode),
    ok = peer_call(Peer, load_fixture_settled, [shape_skew_cart, 'ShapeSkewCart']),
    %% Only the peer's copy is skewed to version 2 — the local side stays
    %% at the real module's implicit version 1.
    ok = peer_call(Peer, install_shape_version_stub, [
        'ShapeSkewCart', shape_skew_cart_v2_stub, 2
    ]),
    ok = load_fixture_settled(shape_skew_cart, 'ShapeSkewCart'),
    Sub = subscribe_self('NodeShapeSkew'),
    try
        reconnect(PeerNode),
        Event = expect_skew_event(PeerNode, 'ShapeSkewCart'),
        ?assertEqual(beamtalk_node:from_atom(PeerNode), maps:get(node, Event)),
        ?assertEqual(1, maps:get(localVersion, Event)),
        ?assertEqual(2, maps:get(remoteVersion, Event)),
        %% Exactly once: no second NodeShapeSkew for the same (peer, class)
        %% follows the first.
        expect_no_skew_event('ShapeSkewCart', 1000)
    after
        beamtalk_announcements:unsubscribe(Sub)
    end.

-doc """
BT-6792: after `force_disconnect/1` a message from either node must not
bring the link back. OTP's `global` sends several per connection, and one
sent just after the drop used to reconnect the nodes before the scenario had
subscribed: the skew was announced to nobody, and `reconnect/1` found the
link already up. A ping from each side stands in for that message.
""".
dropped_link_stays_down(Peer, PeerNode) ->
    Class = 'ShapeSkewCart',
    force_disconnect(PeerNode),
    ok = load_fixture_settled(shape_skew_cart, Class),
    ok = peer_call(Peer, ensure_shape_version_stub, [
        Class, shape_skew_cart, shape_skew_cart_v2_stub, 2
    ]),
    ?assertEqual(pang, net_adm:ping(PeerNode)),
    ?assertEqual(pang, peer:call(Peer, net_adm, ping, [node()])),
    ?assertNot(lists:member(PeerNode, nodes())),
    Sub = subscribe_self('NodeShapeSkew'),
    try
        reconnect(PeerNode),
        Event = expect_skew_event(PeerNode, Class),
        ?assertEqual(2, maps:get(remoteVersion, Event))
    after
        beamtalk_announcements:unsubscribe(Sub)
    end,
    await_connect_checks_done(Peer).

-doc """
BT-6792: a connect-time check whose `erpc` to the peer times out is run
again, so a peer that is slow just after it connects does not hide a skew
until the next reconnect. The peer's monitor is stopped, so no `hello` gives
this node a second check: only the retry can find the skew.
""".
timed_out_connect_check_retried(Peer, PeerNode) ->
    flush_events(),
    Class = 'ShapeSkewCart',
    force_disconnect(PeerNode),
    ok = peer_call(Peer, stop_monitor, []),
    ok = peer_call(Peer, ensure_shape_version_stub, [
        Class, shape_skew_cart, shape_skew_cart_v2_stub, 2
    ]),
    ok = load_fixture_settled(shape_skew_cart, Class),
    ok = peer_call(Peer, fake_class_shape_entry_slow_once, []),
    Sub = subscribe_self('NodeShapeSkew'),
    try
        beamtalk_test_boot:with_app_env(beamtalk_runtime, remote_call_timeout_ms, 1000, fun() ->
            reconnect(PeerNode),
            Event = expect_skew_event(PeerNode, Class),
            ?assertEqual(2, maps:get(remoteVersion, Event)),
            await_local_checks_done()
        end)
    after
        beamtalk_announcements:unsubscribe(Sub),
        ok = peer_call(Peer, unfake_class_shape_entry, []),
        ok = peer_call(Peer, start_monitor, [])
    end.

%%====================================================================
%% No skew for a matching-version shared class or a non-shared class
%%====================================================================

no_skew_for_matching_or_non_shared(Peer, PeerNode) ->
    %% Registered identically (the very same compiled module) on both sides.
    force_disconnect(PeerNode),
    ok = peer_call(Peer, load_fixture_settled, [shape_skew_match_cart, 'ShapeSkewMatchCart']),
    ok = load_fixture_settled(shape_skew_match_cart, 'ShapeSkewMatchCart'),
    %% Registered locally only — deliberately never touches the peer.
    ok = load_fixture_settled(shape_skew_local_only_cart, 'ShapeSkewLocalOnlyCart'),
    Sub = subscribe_self('NodeShapeSkew'),
    try
        reconnect(PeerNode),
        expect_no_skew_event('ShapeSkewMatchCart', 2000),
        expect_no_skew_event('ShapeSkewLocalOnlyCart', 100)
    after
        beamtalk_announcements:unsubscribe(Sub)
    end.

%%====================================================================
%% Reload-time: matching on connect, skewed after a local reload
%%====================================================================

reload_reannounces_skew(Peer, PeerNode) ->
    force_disconnect(PeerNode),
    ok = peer_call(Peer, load_fixture_settled, [shape_skew_reload_cart, 'ShapeSkewReloadCart']),
    ok = load_fixture_settled(shape_skew_reload_cart, 'ShapeSkewReloadCart'),
    Sub = subscribe_self('NodeShapeSkew'),
    try
        reconnect(PeerNode),
        %% Matching version 1 on both sides: no skew on connect.
        expect_no_skew_event('ShapeSkewReloadCart', 2000),
        %% Local-only version swap, still connected, then the real
        %% `ClassLoaded` trigger `beamtalk_node_monitor` subscribes to.
        ok = install_shape_version_stub('ShapeSkewReloadCart', shape_skew_reload_cart_v2_stub, 2),
        ok = beamtalk_announcements:system_announce('ClassLoaded', #{
            className => 'ShapeSkewReloadCart'
        }),
        Event = expect_skew_event(PeerNode, 'ShapeSkewReloadCart'),
        ?assertEqual(2, maps:get(localVersion, Event)),
        ?assertEqual(1, maps:get(remoteVersion, Event))
    after
        beamtalk_announcements:unsubscribe(Sub)
    end.

%%====================================================================
%% BT-5232: a reload on the peer updates both nodes
%%====================================================================

peer_reload_updates_both_tallies(Peer, PeerNode) ->
    Class = 'ShapeSkewPeerReloadCart',
    force_disconnect(PeerNode),
    ok = peer_call(Peer, load_fixture_settled, [shape_skew_peer_reload_cart, Class]),
    ok = load_fixture_settled(shape_skew_peer_reload_cart, Class),
    reconnect(PeerNode),
    %% Let both nodes' connect-time checks finish first: one that read the
    %% class before the reload could otherwise clear the count after it.
    await_connect_checks_done(Peer),
    await_skew_counts(PeerNode, 0),
    Sub = subscribe_self('NodeShapeSkew'),
    Forwarder = peer_call(Peer, forward_events, ['NodeShapeSkew', self()]),
    try
        %% The peer reloads to version 2. Before BT-5232 only the peer
        %% re-checked, so this node never announced and kept a 0 count.
        ok = peer_call(Peer, reload_with_shape_version, [
            Class, shape_skew_peer_reload_cart_v2_stub, 2
        ]),
        Local = expect_skew_event(PeerNode, Class),
        ?assertEqual(1, maps:get(localVersion, Local)),
        ?assertEqual(2, maps:get(remoteVersion, Local)),
        SelfValue = beamtalk_node:from_atom(node()),
        ?awaitMessage(
            {peer_got, 'NodeShapeSkew', #{node := SelfValue, className := Class}}, 10000
        ),
        await_skew_counts(PeerNode, 1),
        %% The peer reloads back to the real module (version 1): both
        %% counts go to 0.
        ok = peer_call(Peer, reload_to_real_module, [Class, shape_skew_peer_reload_cart]),
        await_skew_counts(PeerNode, 0)
    after
        Forwarder ! stop,
        beamtalk_announcements:unsubscribe(Sub)
    end.

-doc """
Wait until no connect-time check process is running on this node or the
peer. The monitor spawns them while handling `nodeup`, and again on the
other side's `hello` (BT-5265), so first wait until each side holds the
other's current generation: both `hello`s have then been handled and their
checks spawned. Afterwards a `sys:get_state/1` on each monitor flushes the
casts the checks sent.
""".
await_connect_checks_done(Peer) ->
    PeerNode = peer:call(Peer, erlang, node, []),
    beamtalk_test_wait:until(
        fun() -> gens_exchanged(Peer, PeerNode) end,
        10000
    ),
    beamtalk_test_wait:until(
        fun() ->
            not connect_checks_running() andalso
                not peer_call(Peer, connect_checks_running, [])
        end,
        10000
    ),
    ok = beamtalk_test_wait:sync(beamtalk_node_monitor),
    _ = peer:call(Peer, sys, get_state, [beamtalk_node_monitor]),
    ok.

%% Whether each side's monitor holds the other's current generation, both
%% sides having one: either side may have no entry yet (`undefined`), and
%% two `undefined`s must not count as a match.
gens_exchanged(Peer, PeerNode) ->
    LocalGen = local_gen(PeerNode),
    PeerLocalGen = peer_call(Peer, local_gen, [node()]),
    is_reference(LocalGen) andalso is_reference(PeerLocalGen) andalso
        peer_gen_of(PeerNode) =:= PeerLocalGen andalso
        peer_call(Peer, peer_gen_of, [node()]) =:= LocalGen.

-doc "Whether a monitor check (connect, reload or peer reload) is running on this node.".
-spec connect_checks_running() -> boolean().
connect_checks_running() ->
    Checks = [
        check_version_skew_on_connect,
        check_shape_skew_on_connect,
        check_shape_skew_on_reload,
        check_peer_reload
    ],
    lists:any(
        fun(Pid) ->
            case erlang:process_info(Pid, current_stacktrace) of
                {current_stacktrace, Frames} ->
                    lists:any(
                        fun({M, F, _, _}) ->
                            M =:= beamtalk_node_monitor andalso lists:member(F, Checks)
                        end,
                        Frames
                    );
                undefined ->
                    false
            end
        end,
        erlang:processes()
    ).

-doc "Wait until both this node's count for `PeerNode` and the peer's count for this node are `N`.".
await_skew_counts(PeerNode, N) ->
    beamtalk_test_wait:until(
        fun() ->
            beamtalk_node_monitor:skew_count(PeerNode) =:= N andalso
                erpc:call(PeerNode, beamtalk_node_monitor, skew_count, [node()]) =:= N
        end,
        10000
    ).

-doc """
Repoint `ClassName` at a stub reporting `ShapeVersion` and announce
`ClassLoaded`, as a real reload does. Runs on the peer via `peer_call/3`.
""".
-spec reload_with_shape_version(atom(), atom(), pos_integer()) -> ok.
reload_with_shape_version(ClassName, StubBasename, ShapeVersion) ->
    ok = install_shape_version_stub(ClassName, StubBasename, ShapeVersion),
    beamtalk_announcements:system_announce('ClassLoaded', #{className => ClassName}).

-doc """
Point `ClassName` back at its real compiled fixture module (`Basename`)
and announce `ClassLoaded`. Runs on the peer via `peer_call/3`.
""".
-spec reload_to_real_module(atom(), atom()) -> ok.
reload_to_real_module(ClassName, Basename) ->
    RealMod = list_to_atom("bt@" ++ atom_to_list(Basename)),
    {ok, _StubMod, Selectors} = beamtalk_class_metadata:lookup_methods(ClassName),
    {ok, Superclass} = beamtalk_class_metadata:lookup_superclass(ClassName),
    {ok, IsAbstract} = beamtalk_class_metadata:lookup_is_abstract(ClassName),
    ok = beamtalk_test_class_row:merge_identity(
        ClassName, RealMod, Selectors, Superclass, IsAbstract
    ),
    beamtalk_announcements:system_announce('ClassLoaded', #{className => ClassName}).

-doc """
Start a process on the calling node that forwards every `EventClass`
announcement to `Collector` as `{peer_got, EventClass, Event}`, and return
its pid; send it `stop` to end it (and its subscription).
""".
-spec forward_events(atom(), pid()) -> pid().
forward_events(EventClass, Collector) ->
    Parent = self(),
    Pid = spawn(fun() ->
        Handler = fun(Event) -> Collector ! {peer_got, EventClass, Event} end,
        {ok, _Ref} = beamtalk_announcements:subscribe(EventClass, self(), Handler, false),
        Parent ! {forwarding, self()},
        receive
            stop -> ok
        end
    end),
    receive
        {forwarding, Pid} -> Pid
    after 10000 -> error(forwarder_not_started)
    end.

%%====================================================================
%% BT-5265: hello, and the sender's generation on reload notifications
%%====================================================================

-doc """
The sender reconnect window. This node's monitor still holds a reload
notification request for the old connection when the link drops and comes
back: it is suspended, so it handles that request before the `nodedown`,
while the old generation still looks current, and sends it on the new
connection. Before BT-5265 the peer accepted it and counted a skew from a
version this node never has (99). Now it carries this node's old
generation, arrives before this node's new `hello`, and is dropped.

A second notification (a class the peer does not have) is sent after it
by the same monitor; the peer accepting that one shows it has handled the
first.
""".
earlier_connection_notification_dropped(Peer, PeerNode) ->
    flush_events(),
    Class = 'ShapeSkewMatchCart',
    force_disconnect(PeerNode),
    ok = peer_call(Peer, load_fixture_settled, [shape_skew_match_cart, Class]),
    ok = load_fixture_settled(shape_skew_match_cart, Class),
    reconnect(PeerNode),
    await_connect_checks_done(Peer),
    Before = peer_count(Peer),
    Real = beamtalk_release:project_class_shape_entry(Class),
    OldGen = local_gen(PeerNode),
    %% Stamps after each generation's `hello`, so the sender lets them out.
    StaleSeq = local_hello_at(PeerNode) + 1,
    Forwarder = peer_call(Peer, forward_events, ['NodeShapeSkew', self()]),
    try
        ok = sys:suspend(beamtalk_node_monitor),
        try
            gen_server:cast(
                beamtalk_node_monitor,
                {send_peer_class_checked, PeerNode, OldGen, Class, Real#{version => 99}, StaleSeq}
            ),
            force_disconnect(PeerNode),
            reconnect(PeerNode)
        after
            sys:resume(beamtalk_node_monitor)
        end,
        ok = beamtalk_test_wait:sync(beamtalk_node_monitor),
        NewGen = local_gen(PeerNode),
        ?assert(is_reference(NewGen)),
        ?assertNotEqual(OldGen, NewGen),
        MarkerSeq = local_hello_at(PeerNode) + 1,
        gen_server:cast(
            beamtalk_node_monitor,
            {send_peer_class_checked, PeerNode, NewGen, 'Bt5265Marker', Real, MarkerSeq}
        ),
        beamtalk_test_wait:until(
            fun() -> peer_call(Peer, reload_seq_of, [node(), 'Bt5265Marker']) =:= MarkerSeq end,
            10000
        ),
        await_connect_checks_done(Peer),
        ?assertEqual(Before, peer_count(Peer)),
        ?assert(peer_call(Peer, has_monitor_entry, [node()])),
        ?assertEqual(undefined, peer_call(Peer, reload_seq_of, [node(), Class])),
        %% sleep: proves no stale NodeShapeSkew is announced
        receive
            {peer_got, 'NodeShapeSkew', #{className := Class} = Event} ->
                erlang:error({stale_notification_announced, Event})
        after 500 -> ok
        end
    after
        Forwarder ! stop
    end.

-doc """
BT-5357. `peer_call/3` reads the peer monitor's state over `peer`'s
control channel, which is not ordered with distribution, so a read made
right after `reconnect/1` can reach the peer before its monitor has
handled the `nodeup` that opens its entry for this node. That state is
correct (an entry exists exactly while the monitor knows the peer is
connected); the reads polled in waits must take it as "not yet". The
peer's monitor is held with its `nodeup` queued, so the window stays open
while the reads, and the predicate the generation-exchange waits poll,
run in it; then it is released and the waits finish.
""".
peer_reads_before_its_nodeup(Peer, PeerNode) ->
    Me = node(),
    force_disconnect(PeerNode),
    beamtalk_test_wait:until(fun() -> not peer_call(Peer, has_monitor_entry, [Me]) end, 10000),
    ok = peer_call(Peer, suspend_monitor, []),
    try
        reconnect(PeerNode),
        ok = beamtalk_test_wait:sync(beamtalk_node_monitor),
        ?assertNot(peer_call(Peer, has_monitor_entry, [Me])),
        ?assertEqual(undefined, peer_call(Peer, reload_seq_of, [Me, 'Bt5357Class'])),
        ?assertEqual(undefined, peer_call(Peer, local_gen, [Me])),
        ?assertEqual(undefined, peer_call(Peer, peer_gen_of, [Me])),
        ?assertNot(gens_exchanged(Peer, PeerNode))
    after
        ok = peer_call(Peer, resume_monitor, [])
    end,
    await_connect_checks_done(Peer),
    ?assert(peer_call(Peer, has_monitor_entry, [Me])),
    ?assertEqual(local_gen(PeerNode), peer_call(Peer, peer_gen_of, [Me])).

-doc """
A peer reload that its monitor handles before its `nodeup` for this node
sends this node no notification (its reload check does not include this
node yet). The peer's monitor is suspended with `nodeup` queued, and the
class is swapped without `ClassLoaded`, so it never notifies; this node's
own `nodeup` check and reload check of the class have both read the
peer's old version 1 first. Only the check this node runs on the peer's
`hello` can find version 2, so before BT-5265 the tally stayed clear.
""".
peer_reload_before_its_nodeup_counted(Peer, PeerNode) ->
    flush_events(),
    Class = 'ShapeSkewPeerReloadCart',
    force_disconnect(PeerNode),
    ok = peer_call(Peer, load_fixture_settled, [shape_skew_peer_reload_cart, Class]),
    ok = load_fixture_settled(shape_skew_peer_reload_cart, Class),
    Sub = subscribe_self('NodeShapeSkew'),
    ok = peer_call(Peer, suspend_monitor, []),
    Base =
        try
            reconnect(PeerNode),
            ok = beamtalk_test_wait:sync(beamtalk_node_monitor),
            await_local_checks_done(),
            beamtalk_node_monitor ! {'$beamtalk_class_loaded', Class},
            ok = beamtalk_test_wait:sync(beamtalk_node_monitor),
            await_local_checks_done(),
            Count = beamtalk_node_monitor:skew_count(PeerNode),
            ok = peer_call(Peer, install_shape_version_stub, [
                Class, shape_skew_peer_reload_cart_v2_stub, 2
            ]),
            Count
        after
            ok = peer_call(Peer, resume_monitor, [])
        end,
    try
        Event = expect_skew_event(PeerNode, Class),
        ?assertEqual(2, maps:get(remoteVersion, Event)),
        await_connect_checks_done(Peer),
        ?assertEqual(Base + 1, beamtalk_node_monitor:skew_count(PeerNode)),
        expect_no_skew_event(Class, 1000)
    after
        beamtalk_announcements:unsubscribe(Sub),
        ok = peer_call(Peer, reload_to_real_module, [Class, shape_skew_peer_reload_cart])
    end,
    beamtalk_test_wait:until(
        fun() -> beamtalk_node_monitor:skew_count(PeerNode) =:= Base end, 10000
    ).

-doc """
The peer's monitor restarts while connected. Its new generation reaches
this node in its `hello`, and this node's comes back in reply, so reload
notifications are accepted both ways without a reconnect.
""".
restarted_monitor_notified(Peer, PeerNode) ->
    Class = 'ShapeSkewPeerReloadCart',
    ok = peer_call(Peer, load_fixture_settled, [shape_skew_peer_reload_cart, Class]),
    ok = load_fixture_settled(shape_skew_peer_reload_cart, Class),
    await_connect_checks_done(Peer),
    ok = peer_call(Peer, restart_monitor, []),
    %% Each side holds the other's current generation.
    beamtalk_test_wait:until(
        fun() -> gens_exchanged(Peer, PeerNode) end,
        10000
    ),
    await_connect_checks_done(Peer),
    LocalBase = beamtalk_node_monitor:skew_count(PeerNode),
    PeerBase = peer_count(Peer),
    try
        %% This node reloads to version 2: the restarted peer counts it.
        ok = reload_with_shape_version(Class, shape_skew_peer_reload_cart_v2_stub, 2),
        await_counts(Peer, PeerNode, LocalBase + 1, PeerBase + 1),
        %% The peer reloads to version 2 too: matching again on both.
        ok = peer_call(Peer, reload_with_shape_version, [
            Class, shape_skew_peer_reload_cart_v2_stub, 2
        ]),
        await_counts(Peer, PeerNode, LocalBase, PeerBase)
    after
        ok = reload_to_real_module(Class, shape_skew_peer_reload_cart),
        ok = peer_call(Peer, reload_to_real_module, [Class, shape_skew_peer_reload_cart])
    end,
    await_counts(Peer, PeerNode, LocalBase, PeerBase).

-doc """
Mixed versions: a peer that never says `hello`, like 0.6.0. The peer's
monitor is stopped, so nothing answers this node's `hello` and none comes
back. The `nodeup` check alone still finds the skewed class, announced
once.
""".
peer_without_hello_announced_once(Peer, PeerNode) ->
    flush_events(),
    %% Skewed: the real module (1) here, a version-2 stub on the peer.
    Class = 'ShapeSkewCart',
    force_disconnect(PeerNode),
    %% Stopped first: a `ClassLoaded` re-check on the peer could otherwise
    %% re-dial this node before the scenario's own reconnect.
    ok = peer_call(Peer, stop_monitor, []),
    ok = peer_call(Peer, ensure_shape_version_stub, [
        Class, shape_skew_cart, shape_skew_cart_v2_stub, 2
    ]),
    ok = load_fixture_settled(shape_skew_cart, Class),
    Sub = subscribe_self('NodeShapeSkew'),
    try
        reconnect(PeerNode),
        Event = expect_skew_event(PeerNode, Class),
        ?assertEqual(2, maps:get(remoteVersion, Event)),
        ok = beamtalk_test_wait:sync(beamtalk_node_monitor),
        await_local_checks_done(),
        expect_no_skew_event(Class, 1000),
        ?assertEqual({skewed, 1, 2}, class_result(PeerNode, Class)),
        ?assert(has_monitor_entry(PeerNode)),
        ?assertEqual(undefined, peer_gen_of(PeerNode))
    after
        beamtalk_announcements:unsubscribe(Sub),
        ok = peer_call(Peer, start_monitor, [])
    end.

%% This node's monitor entry for `Node`, or `undefined` while it has none:
%% before it has handled `Node`'s `nodeup`, or after its `nodedown`.
%% `local_gen/1`, `peer_gen_of/1` and `reload_seq_of/2` run on the peer via
%% `peer_call/3`, whose control channel is not ordered with distribution,
%% so a read right after `reconnect/1` can find no entry yet (BT-5357);
%% they return `undefined` then, and a wait polling them keeps waiting.
%% `local_hello_at/1` and `class_result/2` are only read on this node after
%% its monitor has handled the `nodeup`, and fail with
%% `{no_monitor_entry, Node}` without one.
monitor_entry(Node) ->
    maps:get(Node, skew_map(), undefined).

%% This node's monitor's per-peer tally entries. White-box: the tally is record
%% element 4 of the monitor's state; `skew_count/1` only counts skewed classes,
%% so entry presence and per-class results have no public reader.
skew_map() ->
    element(4, sys:get_state(beamtalk_node_monitor)).

%% Whether this node's monitor has an entry for `Node`.
has_monitor_entry(Node) ->
    monitor_entry(Node) =/= undefined.

%% This node's monitor generation for its connection to `Node`, or
%% `undefined` with no entry.
local_gen(Node) ->
    entry_field(Node, gen, undefined).

%% The stamp of this node's monitor's last `hello` to `Node`.
local_hello_at(Node) ->
    #{hello_at := HelloAt} = existing_entry(Node),
    HelloAt.

%% The generation `Node`'s monitor sent this node's monitor in its `hello`,
%% or `undefined` (no `hello` yet, or no entry).
peer_gen_of(Node) ->
    entry_field(Node, peer_gen, undefined).

%% The newest reload stamp of `ClassName` this node's monitor accepted from
%% `Node`, or `undefined` (none, or no entry).
reload_seq_of(Node, ClassName) ->
    maps:get(ClassName, entry_field(Node, reload_seq, #{}), undefined).

existing_entry(Node) ->
    case monitor_entry(Node) of
        undefined -> erlang:error({no_monitor_entry, Node});
        Entry -> Entry
    end.

entry_field(Node, Field, Default) ->
    case monitor_entry(Node) of
        undefined -> Default;
        Entry -> maps:get(Field, Entry)
    end.

%% Drop announcement events earlier scenarios' subscriptions delivered to
%% this (shared) test process after they ended.
flush_events() ->
    receive
        {got, _, _} -> flush_events();
        {peer_got, _, _} -> flush_events()
    after 0 -> ok
    end.

%% The result this node's tally holds for `ClassName` against `Node`, or
%% `none` when it holds none (no entry for `Node`, or the class unchecked).
%% Exported, so it can also be read on the peer via `peer_call/3`.
class_result_or_none(Node, ClassName) ->
    case monitor_entry(Node) of
        undefined ->
            none;
        #{classes := Classes} ->
            case maps:find(ClassName, Classes) of
                {ok, {_Stamp, Result}} -> Result;
                error -> none
            end
    end.

%% The result this node's tally holds for `ClassName` against `Node`.
class_result(Node, ClassName) ->
    _ = existing_entry(Node),
    case class_result_or_none(Node, ClassName) of
        none -> erlang:error({no_result, Node, ClassName});
        Result -> Result
    end.

peer_count(Peer) ->
    peer:call(Peer, beamtalk_node_monitor, skew_count, [node()]).

await_counts(Peer, PeerNode, Local, Remote) ->
    beamtalk_test_wait:until(
        fun() ->
            beamtalk_node_monitor:skew_count(PeerNode) =:= Local andalso
                peer_count(Peer) =:= Remote
        end,
        10000
    ).

await_local_checks_done() ->
    beamtalk_test_wait:until(
        fun() -> not reloads_pending() andalso not connect_checks_running() end, 10000
    ),
    ok = beamtalk_test_wait:sync(beamtalk_node_monitor),
    ok.

%% Whether this node's monitor holds class changes it has not yet checked,
%% or waiting for a retry, or is still running a reload round, for any peer
%% (BT-5729: changes are coalesced for a short window before a round
%% starts, and some are re-read in a later round).
reloads_pending() ->
    lists:any(
        fun(Entry) ->
            maps:get(pending, Entry, #{}) =/= #{} orelse
                maps:get(retry, Entry, #{}) =/= #{} orelse
                maps:get(reload_worker, Entry, undefined) =/= undefined
        end,
        maps:values(skew_map())
    ).

%% Whether no reload round is running or about to start against `Node`:
%% nothing pending and no worker (a class waiting for a retry may remain).
round_idle(Node) ->
    #{pending := Pending, reload_worker := Worker} = existing_entry(Node),
    Pending =:= #{} andalso Worker =:= undefined.

-doc """
Make `ClassName` run on the `StubBasename` stub reporting `ShapeVersion`:
register the `Basename` fixture first if the class is not registered, and
install the stub unless it is already in place. Registering the fixture
over an earlier stub, or a stub over itself, is never done. Runs on the
peer via `peer_call/3`.
""".
-spec ensure_shape_version_stub(atom(), atom(), atom(), pos_integer()) -> ok.
ensure_shape_version_stub(ClassName, Basename, StubBasename, ShapeVersion) ->
    StubMod = list_to_atom("bt@" ++ atom_to_list(StubBasename)),
    case beamtalk_class_metadata:lookup_methods(ClassName) of
        {ok, StubMod, _} ->
            ok;
        {ok, _RealMod, _} ->
            install_shape_version_stub(ClassName, StubBasename, ShapeVersion);
        _NotRegistered ->
            ok = load_fixture(Basename, ClassName),
            install_shape_version_stub(ClassName, StubBasename, ShapeVersion)
    end.

%% Run on the peer via `peer_call/3`.
suspend_monitor() -> sys:suspend(beamtalk_node_monitor).
resume_monitor() -> sys:resume(beamtalk_node_monitor).

stop_monitor() ->
    ok = supervisor:terminate_child(beamtalk_runtime_sup, beamtalk_node_monitor).

start_monitor() ->
    {ok, _} = supervisor:restart_child(beamtalk_runtime_sup, beamtalk_node_monitor),
    ok.

restart_monitor() ->
    ok = stop_monitor(),
    ok = start_monitor(),
    ok = beamtalk_test_wait:sync(beamtalk_node_monitor),
    ok.

%%====================================================================
%% BT-5232: NodeVersionSkew at connect (ADR 0126 Amendment D3)
%%====================================================================

versions_match_no_announcement(PeerNode) ->
    force_disconnect(PeerNode),
    Sub = subscribe_self('NodeVersionSkew'),
    try
        reconnect(PeerNode),
        expect_no_version_skew_event(PeerNode, 2000)
    after
        beamtalk_announcements:unsubscribe(Sub)
    end.

version_mismatch_announced_once(Peer, PeerNode, FakeVersions) ->
    force_disconnect(PeerNode),
    ok = peer_call(Peer, fake_dist_versions, [{reply, FakeVersions}]),
    Sub = subscribe_self('NodeVersionSkew'),
    try
        reconnect(PeerNode),
        Event = expect_version_skew_event(PeerNode),
        ?assertEqual(local_wire_version(), maps:get(localWireVersion, Event)),
        ?assertEqual(maps:get(wireVersion, FakeVersions), maps:get(remoteWireVersion, Event)),
        ?assertEqual(
            {beamtalk_string, local_beamtalk_version()}, maps:get(localBeamtalkVersion, Event)
        ),
        ?assertEqual(
            {beamtalk_string, maps:get(beamtalkVersion, FakeVersions)},
            maps:get(remoteBeamtalkVersion, Event)
        ),
        expect_no_version_skew_event(PeerNode, 1000),
        %% Announced, never refused.
        ?assert(lists:member(PeerNode, nodes()))
    after
        beamtalk_announcements:unsubscribe(Sub),
        ok = peer_call(Peer, unfake_dist_versions, [])
    end.

version_read_failure_announced_nil(Peer, PeerNode) ->
    force_disconnect(PeerNode),
    %% `undef` is what a peer too old to export dist_versions/0 raises.
    ok = peer_call(Peer, fake_dist_versions, [{raise, undef}]),
    Sub = subscribe_self('NodeVersionSkew'),
    try
        reconnect(PeerNode),
        Event = expect_version_skew_event(PeerNode),
        ?assertEqual(nil, maps:get(remoteWireVersion, Event)),
        ?assertEqual(nil, maps:get(remoteBeamtalkVersion, Event)),
        ?assertEqual(local_wire_version(), maps:get(localWireVersion, Event)),
        expect_no_version_skew_event(PeerNode, 1000),
        ?assert(lists:member(PeerNode, nodes()))
    after
        beamtalk_announcements:unsubscribe(Sub),
        ok = peer_call(Peer, unfake_dist_versions, [])
    end.

-doc """
Replace `beamtalk_version:dist_versions/0` on the calling node (the peer, via
`peer_call/3`): `{reply, Map}` answers `Map`, `{raise, Reason}` raises
`error:Reason`.
""".
-spec fake_dist_versions({reply, map()} | {raise, term()}) -> ok.
fake_dist_versions(Fake) ->
    ok = meck:new(beamtalk_version, [passthrough, no_link]),
    Fun =
        case Fake of
            {reply, Map} -> fun() -> Map end;
            {raise, Reason} -> fun() -> erlang:error(Reason) end
        end,
    ok = meck:expect(beamtalk_version, dist_versions, Fun).

-spec unfake_dist_versions() -> ok.
unfake_dist_versions() ->
    meck:unload(beamtalk_version).

local_wire_version() ->
    maps:get(wireVersion, beamtalk_version:dist_versions()).

local_beamtalk_version() ->
    maps:get(beamtalkVersion, beamtalk_version:dist_versions()).

expect_version_skew_event(PeerNode) ->
    PeerValue = beamtalk_node:from_atom(PeerNode),
    ?awaitMessage({got, 'NodeVersionSkew', #{node := PeerValue} = Event}, 10000),
    Event.

expect_no_version_skew_event(PeerNode, TimeoutMs) ->
    PeerValue = beamtalk_node:from_atom(PeerNode),
    %% sleep: proves no NodeVersionSkew arrives within the caller's window
    receive
        {got, 'NodeVersionSkew', #{node := PeerValue} = Event} ->
            erlang:error({unexpected_version_skew_event, Event})
    after TimeoutMs ->
        ok
    end.

%%====================================================================
%% BT-5729: class removal clears the tally; reload checks are coalesced
%%====================================================================

-doc """
Register `ClassName` on both nodes, at version 2 on the peer and 1 here,
reconnect, and wait until both tallies hold it as skewed.
""".
skewed_on_connect(Peer, PeerNode, Basename, ClassName, StubBasename) ->
    force_disconnect(PeerNode),
    ok = peer_call(Peer, load_fixture_settled, [Basename, ClassName]),
    ok = peer_call(Peer, ensure_shape_version_stub, [ClassName, Basename, StubBasename, 2]),
    ok = load_fixture_settled(Basename, ClassName),
    reconnect(PeerNode),
    await_connect_checks_done(Peer),
    ?assertEqual({skewed, 1, 2}, class_result(PeerNode, ClassName)),
    ?assertEqual({skewed, 2, 1}, peer_call(Peer, class_result_or_none, [node(), ClassName])),
    ok.

%% Wait until neither tally counts `ClassName` as skewed.
await_skew_cleared(Peer, PeerNode, ClassName) ->
    Me = node(),
    beamtalk_test_wait:until(
        fun() ->
            {
                class_result_or_none(PeerNode, ClassName),
                peer_call(Peer, class_result_or_none, [Me, ClassName])
            } =:= {clear, clear}
        end,
        10000
    ).

-doc "Remove `ClassName` from the system, as `removeFromSystem` does. Runs on either node.".
-spec remove_class(atom()) -> nil.
remove_class(ClassName) ->
    beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(ClassName).

-doc """
A skewed class removed on this node is no longer shared, so neither tally
counts it. Before BT-5729 the monitor did not follow `ClassRemoved`, and
both counts kept it until the next reconnect.
""".
class_removed_locally_clears_both(Peer, PeerNode) ->
    Class = 'ShapeSkewRemovedCart',
    skewed_on_connect(
        Peer, PeerNode, shape_skew_removed_cart, Class, shape_skew_removed_cart_v2_stub
    ),
    Counts = {beamtalk_node_monitor:skew_count(PeerNode), peer_count(Peer)},
    ?assertEqual(nil, remove_class(Class)),
    await_skew_cleared(Peer, PeerNode, Class),
    {Local, Remote} = Counts,
    await_counts(Peer, PeerNode, Local - 1, Remote - 1).

-doc "As above, for a skewed class removed on the peer.".
class_removed_on_peer_clears_both(Peer, PeerNode) ->
    Class = 'ShapeSkewPeerRemovedCart',
    skewed_on_connect(
        Peer, PeerNode, shape_skew_peer_removed_cart, Class, shape_skew_peer_removed_cart_v2_stub
    ),
    {Local, Remote} = {beamtalk_node_monitor:skew_count(PeerNode), peer_count(Peer)},
    ?assertEqual(nil, peer_call(Peer, remove_class, [Class])),
    await_skew_cleared(Peer, PeerNode, Class),
    await_counts(Peer, PeerNode, Local - 1, Remote - 1).

-doc """
A reload check here that finds the peer no longer has the class clears it
in this node's tally. The peer's monitor is down while the class is
removed there, so it tells this node nothing; only this node's own reload
check can see the class is gone. Before BT-5729 that check left the
skewed result in place.
""".
reload_finds_class_gone_on_peer(Peer, PeerNode) ->
    Class = 'ShapeSkewUnsharedCart',
    skewed_on_connect(
        Peer, PeerNode, shape_skew_unshared_cart, Class, shape_skew_unshared_cart_v2_stub
    ),
    ok = peer_call(Peer, stop_monitor, []),
    try
        ?assertEqual(nil, peer_call(Peer, remove_class, [Class])),
        beamtalk_node_monitor ! {'$beamtalk_class_loaded', Class},
        ok = beamtalk_test_wait:sync(beamtalk_node_monitor),
        await_local_checks_done(),
        ?assertEqual(clear, class_result(PeerNode, Class))
    after
        ok = peer_call(Peer, start_monitor, [])
    end,
    await_connect_checks_done(Peer).

-doc """
`ClassRemoved` and `ClassLoaded` reach the monitor from separate
announcement processes, so a class removed and defined again can be seen
in either order (BT-5729 review). Here the class is present, and skewed,
throughout, and its `ClassRemoved` arrives last: the round re-reads the
class and keeps the skew on both nodes.
""".
removed_event_out_of_order_keeps_skew(Peer, PeerNode) ->
    Class = 'ShapeSkewCart',
    skewed_on_connect(Peer, PeerNode, shape_skew_cart, Class, shape_skew_cart_v2_stub),
    ok = sys:suspend(beamtalk_node_monitor),
    beamtalk_node_monitor ! {'$beamtalk_class_loaded', Class},
    beamtalk_node_monitor ! {'$beamtalk_class_removed', Class},
    ok = sys:resume(beamtalk_node_monitor),
    await_local_checks_done(),
    await_connect_checks_done(Peer),
    ?assertEqual({skewed, 1, 2}, class_result(PeerNode, Class)),
    ?assertEqual({skewed, 2, 1}, peer_call(Peer, class_result_or_none, [node(), Class])).

-doc """
A class whose process is momentarily not registered (as while it
restarts) still has its registry row, so it is not taken as removed: the
skew stays on both nodes (BT-5729 review).
""".
briefly_unregistered_class_kept(Peer, PeerNode) ->
    Class = 'ShapeSkewCart',
    skewed_on_connect(Peer, PeerNode, shape_skew_cart, Class, shape_skew_cart_v2_stub),
    Name = beamtalk_class_registry:registry_name(Class),
    Pid = whereis(Name),
    true = unregister(Name),
    try
        beamtalk_node_monitor ! {'$beamtalk_class_loaded', Class},
        await_local_checks_done()
    after
        true = register(Name, Pid)
    end,
    await_connect_checks_done(Peer),
    ?assertEqual({skewed, 1, 2}, class_result(PeerNode, Class)),
    ?assertEqual({skewed, 2, 1}, peer_call(Peer, class_result_or_none, [node(), Class])).

-doc """
One class whose shape entry raises on the peer does not lose the other
classes of the same reload round (BT-5729 review): the reloaded class's
new skew is still found.
""".
peer_read_failure_isolated_per_class(Peer, PeerNode) ->
    Broken = 'ShapeSkewMatchCart',
    Class = 'ShapeSkewReloadCart',
    force_disconnect(PeerNode),
    ok = peer_call(Peer, load_fixture_settled, [shape_skew_match_cart, Broken]),
    ok = peer_call(Peer, load_fixture_settled, [shape_skew_reload_cart, Class]),
    ok = load_fixture_settled(shape_skew_match_cart, Broken),
    ok = load_fixture_settled(shape_skew_reload_cart, Class),
    reconnect(PeerNode),
    await_connect_checks_done(Peer),
    {Before, _} = shape_version_pair(PeerNode, Class),
    Next = Before + 1,
    ok = install_shape_version_stub(
        Class, list_to_atom("shape_skew_reload_cart_v" ++ integer_to_list(Next) ++ "_stub"), Next
    ),
    ok = peer_call(Peer, fake_class_shape_entry_raising, [Broken]),
    try
        ok = sys:suspend(beamtalk_node_monitor),
        beamtalk_node_monitor ! {'$beamtalk_class_loaded', Broken},
        beamtalk_node_monitor ! {'$beamtalk_class_loaded', Class},
        ok = sys:resume(beamtalk_node_monitor),
        await_local_checks_done(),
        ?assertEqual({skewed, Next, 1}, class_result(PeerNode, Class))
    after
        ok = peer_call(Peer, unfake_class_shape_entry, [])
    end.

%% This node's shape version of `ClassName` and the peer's, as the tally
%% holds them (`{V, V}` when it holds them as matching).
shape_version_pair(PeerNode, ClassName) ->
    case class_result_or_none(PeerNode, ClassName) of
        {skewed, Local, Remote} -> {Local, Remote};
        _ -> {maps:get(version, beamtalk_release:project_class_shape_entry(ClassName)), same}
    end.

-doc """
`removeFromSystem` announces `ClassRemoved` before it drops the class's
registry row, and the process unregisters last, so a round can read the
class in between: no registry row, process still registered (BT-5729
review). That round must not be the last word. The test holds the class
in that state for the first round, then completes the removal without a
second event; only a re-read of the removed class can clear it.
""".
removal_seen_mid_teardown_cleared(Peer, PeerNode) ->
    Class = 'ShapeSkewLateRemovedCart',
    skewed_on_connect(
        Peer, PeerNode, shape_skew_late_removed_cart, Class, shape_skew_late_removed_cart_v2_stub
    ),
    Name = beamtalk_class_registry:registry_name(Class),
    Pid = whereis(Name),
    ok = sys:suspend(beamtalk_node_monitor),
    beamtalk_node_monitor ! {'$beamtalk_class_removed', Class},
    ok = beamtalk_test_class_row:delete(Class),
    ok = sys:resume(beamtalk_node_monitor),
    ok = beamtalk_test_wait:sync(beamtalk_node_monitor),
    beamtalk_test_wait:until(fun() -> round_idle(PeerNode) end, 10000),
    %% The process goes last, with no further event, as at the end of a
    %% real teardown. Killed, not stopped: a stop would announce again.
    true = unregister(Name),
    exit(Pid, kill),
    await_local_checks_done(),
    await_skew_cleared(Peer, PeerNode, Class).

-doc """
One class whose local read raises does not lose the other classes of the
same reload round (BT-5729 review): the reloaded class's new skew is
still found.
""".
local_read_failure_isolated_per_class(Peer, PeerNode) ->
    Broken = 'ShapeSkewMatchCart',
    Class = 'ShapeSkewReloadCart',
    {Next, _} = bump_local_shape_version(Peer, PeerNode, Class, Broken),
    ok = meck:new(beamtalk_release, [passthrough, no_link]),
    try
        ok = meck:expect(beamtalk_release, project_class_shape_entry, fun
            (C) when C =:= Broken -> erlang:error(bt5729_unreadable);
            (C) -> meck:passthrough([C])
        end),
        ok = sys:suspend(beamtalk_node_monitor),
        beamtalk_node_monitor ! {'$beamtalk_class_loaded', Broken},
        beamtalk_node_monitor ! {'$beamtalk_class_loaded', Class},
        ok = sys:resume(beamtalk_node_monitor),
        await_local_checks_done(),
        ?assertEqual({skewed, Next, 1}, class_result(PeerNode, Class))
    after
        meck:unload(beamtalk_release)
    end.

-doc """
A reload round whose `erpc` to the peer times out is re-run (BT-5729
review): the peer answers the first read only after the remote-call
timeout, and the class's new skew is still found.
""".
timed_out_round_retried(Peer, PeerNode) ->
    Class = 'ShapeSkewReloadCart',
    {Next, _} = bump_local_shape_version(Peer, PeerNode, Class, 'ShapeSkewMatchCart'),
    ok = peer_call(Peer, fake_class_shape_entry_slow_once, []),
    try
        %% BT-6081: a short remote-call timeout on this node (the peer's first
        %% answer takes longer than it), set only for the round under test.
        beamtalk_test_boot:with_app_env(beamtalk_runtime, remote_call_timeout_ms, 1000, fun() ->
            beamtalk_node_monitor ! {'$beamtalk_class_loaded', Class},
            beamtalk_test_wait:until(
                fun() -> class_result_or_none(PeerNode, Class) =:= {skewed, Next, 1} end, 20000
            )
        end)
    after
        ok = peer_call(Peer, unfake_class_shape_entry, [])
    end.

%% Register `Class` and `Other` on both nodes, reconnect, then move this
%% node's copy of `Class` to a version one past the one the tally holds,
%% without announcing it. Answers the new version and the peer's.
bump_local_shape_version(Peer, PeerNode, Class, Other) ->
    force_disconnect(PeerNode),
    ok = peer_call(Peer, load_fixture_settled, [shape_skew_match_cart, Other]),
    ok = peer_call(Peer, load_fixture_settled, [shape_skew_reload_cart, Class]),
    ok = load_fixture_settled(shape_skew_match_cart, Other),
    ok = load_fixture_settled(shape_skew_reload_cart, Class),
    reconnect(PeerNode),
    await_connect_checks_done(Peer),
    {Before, Remote} = shape_version_pair(PeerNode, Class),
    Next = Before + 1,
    ok = install_shape_version_stub(
        Class, list_to_atom("shape_skew_reload_cart_v" ++ integer_to_list(Next) ++ "_stub"), Next
    ),
    {Next, Remote}.

-doc """
A class removed on the peer while its monitor is down (so it tells this
node nothing) is cleared here by the connect-time check this node runs on
the peer's next `hello`, which finds it in only one manifest (BT-5729
review).
""".
hello_check_clears_class_gone_on_peer(Peer, PeerNode) ->
    Class = 'ShapeSkewHelloGoneCart',
    skewed_on_connect(
        Peer, PeerNode, shape_skew_hello_gone_cart, Class, shape_skew_hello_gone_cart_v2_stub
    ),
    ok = peer_call(Peer, stop_monitor, []),
    try
        ?assertEqual(nil, peer_call(Peer, remove_class, [Class]))
    after
        ok = peer_call(Peer, start_monitor, [])
    end,
    await_connect_checks_done(Peer),
    await_local_checks_done(),
    ?assertEqual(clear, class_result(PeerNode, Class)).

-doc """
Make the next `beamtalk_release_shapes:class_shape_entry/1` call on the
calling node (the peer, via `peer_call/3`) answer only after the
(shortened) remote-call timeout, and every later one at once.
""".
-spec fake_class_shape_entry_slow_once() -> ok.
fake_class_shape_entry_slow_once() ->
    Slow = atomics:new(1, []),
    ok = meck:new(beamtalk_release_shapes, [passthrough, no_link]),
    ok = meck:expect(beamtalk_release_shapes, class_shape_entry, fun(C) ->
        case atomics:compare_exchange(Slow, 1, 0, 1) of
            ok ->
                %% sleep: outlast the caller's shortened (1 s) remote-call timeout once.
                timer:sleep(2500);
            _Already ->
                ok
        end,
        meck:passthrough([C])
    end).

-doc """
Make `beamtalk_release_shapes:class_shape_entry/1` raise for `ClassName`
on the calling node (the peer, via `peer_call/3`), and answer as before for
every other class.
""".
-spec fake_class_shape_entry_raising(atom()) -> ok.
fake_class_shape_entry_raising(ClassName) ->
    ok = meck:new(beamtalk_release_shapes, [passthrough, no_link]),
    ok = meck:expect(beamtalk_release_shapes, class_shape_entry, fun
        (C) when C =:= ClassName -> erlang:error(bt5729_unreadable);
        (C) -> meck:passthrough([C])
    end).

-spec unfake_class_shape_entry() -> ok.
unfake_class_shape_entry() ->
    meck:unload(beamtalk_release_shapes).

-doc """
Several classes loaded together are re-checked against a peer in one
`erpc` round, not one per class (BT-5729). The changes reach the monitor
while it is suspended, as a bulk load's do when they arrive faster than it
handles them.
""".
bulk_load_reload_checks_coalesced(Peer, PeerNode) ->
    Classes = [
        {shape_skew_cart, 'ShapeSkewCart'},
        {shape_skew_match_cart, 'ShapeSkewMatchCart'},
        {shape_skew_local_only_cart, 'ShapeSkewLocalOnlyCart'},
        {shape_skew_peer_reload_cart, 'ShapeSkewPeerReloadCart'}
    ],
    force_disconnect(PeerNode),
    lists:foreach(
        fun({Basename, Class}) -> ok = load_fixture_settled(Basename, Class) end, Classes
    ),
    reconnect(PeerNode),
    await_connect_checks_done(Peer),
    Rounds = count_erpcs_to(PeerNode, fun() ->
        ok = sys:suspend(beamtalk_node_monitor),
        lists:foreach(
            fun({_Basename, Class}) ->
                beamtalk_node_monitor ! {'$beamtalk_class_loaded', Class}
            end,
            Classes
        ),
        ok = sys:resume(beamtalk_node_monitor),
        await_local_checks_done()
    end),
    ?assertEqual(1, Rounds).

-doc """
Run `Fun` and count the `beamtalk_call_failure:erpc` calls to `PeerNode`
made by processes spawned on this node meanwhile (every monitor check runs
in one), in a trace session of its own.
""".
count_erpcs_to(PeerNode, Fun) ->
    Counter = spawn(fun() -> erpc_counter(PeerNode, 0) end),
    Session = trace:session_create(bt5729_erpc_count, Counter, []),
    try
        _ = trace:function(Session, {beamtalk_call_failure, erpc, '_'}, true, [global]),
        _ = trace:process(Session, new_processes, true, [call]),
        Fun(),
        Ref = erlang:trace_delivered(all),
        receive
            {trace_delivered, all, Ref} -> ok
        end,
        Counter ! {count, self()},
        receive
            {erpc_count, Counter, N} -> N
        after 10000 -> error(erpc_counter_did_not_answer)
        end
    after
        trace:session_destroy(Session),
        Counter ! stop
    end.

erpc_counter(PeerNode, N) ->
    receive
        {trace, _Pid, call, {beamtalk_call_failure, erpc, [PeerNode | _]}} ->
            erpc_counter(PeerNode, N + 1);
        {trace, _Pid, call, _Other} ->
            erpc_counter(PeerNode, N);
        {count, From} ->
            From ! {erpc_count, self(), N},
            erpc_counter(PeerNode, N);
        stop ->
            ok
    end.

%%====================================================================
%% Helpers
%%====================================================================

-doc """
Load a fixture locally while disconnected from the peer and wait until
`beamtalk_node_monitor` has finished reacting to the resulting `ClassLoaded`.

BT-4999: registering a class fires `ClassLoaded`; the monitor reacts by
spawning a reload-time skew re-check against `nodes()` (a *second*, legitimate
trigger besides `nodeup`). That chain (dispatch process -> monitor mailbox ->
spawned check) is asynchronous, so under CPU load it could land *after* the
scenario's reconnect, see the peer, and announce a duplicate `NodeShapeSkew`
inside the "exactly once" window. Production announces once per trigger; the
race was the test's. BT-5232: the same holds on the peer, whose reload check now
also reports to this node, so the peer loads its fixtures this way too
(via `peer_call/3`). Loading while disconnected makes that re-check a no-op
(`nodes()` is empty), and draining the chain before reconnecting keeps it so.
""".
-spec load_fixture_settled(atom(), atom()) -> ok.
load_fixture_settled(Basename, ClassName) ->
    Self = self(),
    Handler = fun(#{className := C}) -> Self ! {class_loaded_seen, C} end,
    {ok, Sub} = beamtalk_announcements:subscribe('ClassLoaded', Self, Handler, false),
    try
        %% `ensure_fixture_loaded` is idempotent: only a first registration
        %% announces `ClassLoaded`, so only then is there an event to wait for.
        Fresh = beamtalk_class_registry:whereis_class(ClassName) =:= undefined,
        ok = load_fixture(Basename, ClassName),
        case Fresh of
            true ->
                ?awaitMessage({class_loaded_seen, ClassName}, 5000);
            false ->
                ok
        end
    after
        beamtalk_announcements:unsubscribe(Sub)
    end,
    %% BT-6144: the handler also fires for classes the fixture drags in, and
    %% only `ClassName`'s event is received above; drop the rest so they do
    %% not outlive this call in the test process's mailbox.
    ok = flush_class_loaded_seen(),
    %% The monitor has now been handed (or is about to drain) its own copy of
    %% the event; a synchronous call flushes it, and the spawned re-check it
    %% starts sees `nodes() =:= []` and exits at once.
    ok = beamtalk_test_wait:sync(beamtalk_node_monitor),
    ok = beamtalk_test_wait:sync(beamtalk_node_monitor),
    ok.

-spec flush_class_loaded_seen() -> ok.
flush_class_loaded_seen() ->
    receive
        {class_loaded_seen, _} -> flush_class_loaded_seen()
    after 0 -> ok
    end.

-doc """
Disconnect from `PeerNode` and wait until `nodes()` no longer lists it, so
the following `reconnect/1` produces a fresh, unambiguous `nodeup` for the
scenario under test rather than racing a disconnect already in flight.
Nothing else reconnects the nodes meanwhile (`forbid_auto_connect/1` in
`setup/0`, BT-6792).
`standard_io` peer connection (see `setup/0`) means disconnecting from our
side never halts the peer.
""".
-spec force_disconnect(node()) -> ok.
force_disconnect(PeerNode) ->
    _ = erlang:disconnect_node(PeerNode),
    beamtalk_test_wait:until(fun() -> not lists:member(PeerNode, nodes()) end, 5000).

-doc """
Call `?MODULE:Fun(Args)` on the peer over `peer`'s own control channel, which
is independent of Erlang distribution. BT-4999: while the nodes are
disconnected, an `erpc` would silently re-dial the peer and produce a
`nodeup` (hence a `NodeShapeSkew`) *before* the scenario subscribes, so the
scenario's own `reconnect/1` would then be a no-op and its event lost.
""".
-spec peer_call(peer:server_ref(), atom(), [term()]) -> term().
peer_call(Peer, Fun, Args) ->
    peer:call(Peer, ?MODULE, Fun, Args, 60000).

-doc "Reconnect to `PeerNode`, asserting the connection actually came up.".
-spec reconnect(node()) -> ok.
reconnect(PeerNode) ->
    ?assertEqual(true, net_kernel:connect_node(PeerNode)).

%% Subscribe `self()` to a system event class with a fun handler that
%% forwards each payload back to this process (mirrors
%% beamtalk_node_tests.erl's subscribe_self/1).
subscribe_self(EventClass) ->
    Collector = self(),
    Handler = fun(Event) -> Collector ! {got, EventClass, Event} end,
    {ok, SubRef} = beamtalk_announcements:subscribe(EventClass, self(), Handler, false),
    SubRef.

%% Wait for the 'NodeShapeSkew' event about `PeerNode`/`ClassName`
%% specifically — other suites' peers/classes may come and go on the shared
%% system bus concurrently.
expect_skew_event(PeerNode, ClassName) ->
    PeerValue = beamtalk_node:from_atom(PeerNode),
    ?awaitMessage(
        {got, 'NodeShapeSkew', #{node := PeerValue, className := ClassName} = Event}, 10000
    ),
    Event.

%% Confirm no 'NodeShapeSkew' for exactly `ClassName` arrives within
%% `TimeoutMs` — used both for "no skew at all" scenarios and, after
%% `expect_skew_event/2` has consumed the one expected event, to prove it
%% was not followed by a duplicate.
expect_no_skew_event(ClassName, TimeoutMs) ->
    %% sleep: proves no NodeShapeSkew arrives within the caller's window
    receive
        {got, 'NodeShapeSkew', #{className := ClassName} = Event} ->
            erlang:error({unexpected_skew_event, ClassName, Event})
    after TimeoutMs ->
        ok
    end.
