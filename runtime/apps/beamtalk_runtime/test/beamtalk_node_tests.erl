%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_node_tests).

%%% **DDD Context:** Runtime Context

-moduledoc """
EUnit tests for `beamtalk_node` (the `Node` value class backing) and
`beamtalk_node_monitor` (`NodeUp`/`NodeDown` cluster events), ADR 0126
Phase 1 / BT-3598.

Single-node tests pin `Node named:` validation, the §9 item 2
`insecure_distribution` connect policy and `nodedown_reason`
normalisation. The policy is tested through `connect_policy/2` and through
`connect/1`/`ping/1` against a TEST-NET-1 IP-literal host (`192.0.2.1`,
RFC 5737 — resolves without DNS and is never a local address), with TLS
distribution toggled as a parameter: standing up real `inet_tls`
distribution in CI (certificates, `ssl_dist` config) is out of proportion
to what the guard decides, which is purely "is this host local, and is
TLS on".

Two-node tests use the BT-3578 `peer` harness
(`beamtalk_dist_test_helper`): `Node connected` after a peer connects,
`NodeUp`/`NodeDown` firing on connect/disconnect (hidden nodes silent),
and `isRemote`/`node` on an actor spawned on the peer.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include("beamtalk.hrl").

%% supervisor callback for with_bare_workspace_sup/1 (a childless workspace_sup stand-in).
-behaviour(supervisor).
-export([init/1]).

%% RFC 5737 TEST-NET-1: an IP literal that is never a local address.
-define(OFF_HOST_NODE, 'worker@192.0.2.1').

%%====================================================================
%% Node named:
%%====================================================================

named_valid_test() ->
    Result = beamtalk_node:named('worker@localhost'),
    ?assertMatch(#{'$beamtalk_class' := 'Result', isOk := true}, Result),
    ?assertEqual(
        #{'$beamtalk_class' => 'Node', name => 'worker@localhost'},
        maps:get(okValue, Result)
    ).

named_malformed_test_() ->
    [
        ?_assertEqual(invalid_node_name, named_error_kind(Name))
     || Name <- [nohost, '@host', 'name@', 'a@b@c', 'bad name@host', 'name@ho st', '']
    ].

named_malformed_carries_hint_test() ->
    #{errReason := #{error := Error}} = beamtalk_node:named(nohost),
    ?assertEqual({beamtalk_string, <<"expected name@host">>}, Error#beamtalk_error.hint),
    ?assertEqual(#{name => nohost}, Error#beamtalk_error.details).

named_non_symbol_raises_type_error_test() ->
    ?assertBtError(type_error, beamtalk_node:named(<<"a@b">>)).

named_error_kind(Name) ->
    #{isOk := false, errReason := #{error := #beamtalk_error{kind = Kind}}} =
        beamtalk_node:named(Name),
    Kind.

%%====================================================================
%% Value semantics
%%====================================================================

value_equality_is_name_equality_test() ->
    ?assertEqual(beamtalk_node:from_atom('a@h'), beamtalk_node:from_atom('a@h')),
    ?assertNotEqual(beamtalk_node:from_atom('a@h'), beamtalk_node:from_atom('b@h')).

current_and_pid_node_test() ->
    Current = beamtalk_node:current(),
    ?assertEqual(node(), beamtalk_node:name(Current)),
    ?assert(beamtalk_node:isCurrent(Current)),
    ?assertEqual(Current, beamtalk_node:ofPid(self())).

current_node_is_trivially_reachable_test() ->
    Current = beamtalk_node:current(),
    ?assert(beamtalk_node:ping(Current)),
    ?assert(beamtalk_node:isConnected(Current)),
    ?assertNot(beamtalk_node:disconnect(Current)),
    ?assertEqual(
        #{'$beamtalk_class' => 'Result', isOk => true, okValue => Current, errReason => nil},
        beamtalk_node:connect(Current)
    ).

bounded_sync_returns_within_bound_when_sync_hangs_test() ->
    {Micros, ok} = timer:tc(fun() ->
        beamtalk_node:bounded_sync(
            fun() ->
                receive
                    never -> ok
                end
            end,
            200
        )
    end),
    ?assert(Micros >= 150000),
    ?assert(Micros < 2000000).

bounded_sync_returns_promptly_when_sync_completes_test() ->
    {Micros, ok} = timer:tc(fun() -> beamtalk_node:bounded_sync(fun() -> ok end, 5000) end),
    ?assert(Micros < 2000000).

bounded_sync_survives_a_crashing_sync_test() ->
    ?assertEqual(ok, beamtalk_node:bounded_sync(fun() -> error(boom) end, 5000)).

print_string_test() ->
    ?assertEqual(
        {beamtalk_string, <<"Node(worker@localhost)">>},
        beamtalk_node:printString(beamtalk_node:from_atom('worker@localhost'))
    ).

%%====================================================================
%% §9 item 2: insecure_distribution connect policy
%%====================================================================

policy_allows_loopback_hosts_without_tls_test_() ->
    [
        ?_assertEqual(ok, beamtalk_node:connect_policy(Node, false))
     || Node <- ['w@localhost', 'w@LOCALHOST', 'w@127.0.0.1', 'w@127.1.2.3', 'w@::1']
    ].

policy_allows_this_hosts_own_name_without_tls_test() ->
    {ok, Host} = inet:gethostname(),
    ?assertEqual(ok, beamtalk_node:connect_policy(list_to_atom("w@" ++ Host), false)).

policy_refuses_off_host_without_tls_test() ->
    {error, Error} = beamtalk_node:connect_policy(?OFF_HOST_NODE, false),
    ?assertEqual(insecure_distribution, Error#beamtalk_error.kind),
    ?assertEqual(
        {beamtalk_string,
            <<"configure TLS distribution with peer verification (ADR 0126 §9) or use a tunnel"/utf8>>},
        Error#beamtalk_error.hint
    ),
    ?assertEqual(?OFF_HOST_NODE, maps:get(node, Error#beamtalk_error.details)),
    %% BT-4229: the host part is recorded as a String, not a charlist.
    ?assertEqual(
        {beamtalk_string, <<"192.0.2.1">>}, maps:get(host, Error#beamtalk_error.details)
    ).

policy_allows_off_host_under_tls_test() ->
    ?assertEqual(ok, beamtalk_node:connect_policy(?OFF_HOST_NODE, true)).

%% `.invalid` is reserved (RFC 2606 / RFC 6761 §6.4) and never resolves, so
%% the host cannot be proven local. The policy must decide it *without* a DNS
%% lookup: a real lookup of such a name could block in
%% `inet_gethost_native:wait_reply` past EUnit's 5s default on a CI runner,
%% cancelling this test (BT-3829). `assert_no_dns_lookup/1` traces
%% `inet:getaddrs/2` so a regression to a real lookup fails deterministically
%% instead of intermittently timing out.
policy_refuses_unresolvable_host_without_tls_test_() ->
    [
        ?_assertMatch(
            {error, #beamtalk_error{kind = insecure_distribution}},
            assert_no_dns_lookup(fun() -> beamtalk_node:connect_policy(Node, false) end)
        )
     || Node <- [
            'w@no-such-host.invalid',
            'w@NO-SUCH-HOST.INVALID',
            'w@no-such-host.invalid.',
            'w@invalid'
        ]
    ].

%% IP literals are their own address: no resolver involved either way.
policy_decides_ip_literals_without_dns_test_() ->
    [
        ?_assertEqual(
            ok,
            assert_no_dns_lookup(fun() -> beamtalk_node:connect_policy('w@127.0.0.1', false) end)
        ),
        ?_assertEqual(
            ok, assert_no_dns_lookup(fun() -> beamtalk_node:connect_policy('w@::1', false) end)
        ),
        ?_assertMatch(
            {error, #beamtalk_error{kind = insecure_distribution}},
            assert_no_dns_lookup(fun() -> beamtalk_node:connect_policy(?OFF_HOST_NODE, false) end)
        )
    ].

%% The tracer really sees a lookup (an IP literal, so no network either).
assert_no_dns_lookup_detects_a_lookup_test() ->
    ?assertError(
        {unexpected_dns_lookup, ["127.0.0.1", inet]},
        assert_no_dns_lookup(fun() -> inet:getaddrs("127.0.0.1", inet) end)
    ).

%% Run `Fun` with call tracing on `inet:getaddrs/2` for this process and fail
%% if it was called; returns `Fun`'s result. The tracer is a separate
%% collector process (a process tracing itself gets no call trace messages);
%% `erlang:trace_delivered/1` makes sure every trace message has reached it
%% before it is asked what it saw.
assert_no_dns_lookup(Fun) ->
    MFA = {inet, getaddrs, 2},
    Collector = spawn_link(fun() -> collect_traces([]) end),
    erlang:trace_pattern(MFA, true, [global]),
    erlang:trace(self(), true, [call, {tracer, Collector}]),
    Result =
        try
            Fun()
        after
            erlang:trace(self(), false, [call]),
            erlang:trace_pattern(MFA, false, [global])
        end,
    Ref = erlang:trace_delivered(self()),
    receive
        {trace_delivered, _, Ref} -> ok
    end,
    Collector ! {report, self()},
    receive
        {traces, []} -> Result;
        {traces, [Args | _]} -> erlang:error({unexpected_dns_lookup, Args})
    end.

collect_traces(Acc) ->
    receive
        {trace, _Pid, call, {inet, getaddrs, Args}} -> collect_traces([Args | Acc]);
        {report, From} -> From ! {traces, lists:reverse(Acc)}
    end.

%% This VM is not started with `-proto_dist inet_tls`, so the public
%% selectors take the non-TLS branch of the policy — and refuse *before*
%% touching the network.
tls_distribution_is_off_in_tests_test() ->
    ?assertNot(beamtalk_node:tls_distribution()).

%% BT-5233 (ADR 0126 amendment D2): `-proto_dist inet_tls` alone is not TLS
%% distribution; the TLS options must also make both sides verify their peer
%% and the server refuse a client with no certificate. Each case boots a
%% fresh, non-distributed VM with those flags (init arguments are fixed at
%% boot) and asks it. Distribution never starts, so no certificates are
%% needed: the check reads the option file itself.
tls_distribution_needs_peer_verification_test_() ->
    {setup, fun() -> beamtalk_test_fs:tmp_dir("bt5233_node_tls") end, fun beamtalk_test_fs:rm_rf/1,
        fun(Dir) ->
            Opt = fun(Name, Content) ->
                Path = filename:join(Dir, Name),
                ok = file:write_file(Path, Content),
                ["-ssl_dist_optfile", Path]
            end,
            Full = Opt(
                "full.conf",
                "[{server, [{cacertfile, \"ca.pem\"}, {verify, verify_peer},"
                " {fail_if_no_peer_cert, true}]},"
                " {client, [{cacertfile, \"ca.pem\"}, {verify, verify_peer}]}]."
            ),
            NoFail = Opt(
                "nofail.conf",
                "[{server, [{verify, verify_peer}]}, {client, [{verify, verify_peer}]}]."
            ),
            NoVerify = Opt("noverify.conf", "[{server, [{fail_if_no_peer_cert, true}]}]."),
            Tls = ["-proto_dist", "inet_tls"],
            [
                {timeout, 60, ?_assertNot(tls_distribution_in_fresh_vm(Tls))},
                {timeout, 60, ?_assertNot(tls_distribution_in_fresh_vm(Tls ++ NoFail))},
                {timeout, 60, ?_assertNot(tls_distribution_in_fresh_vm(Tls ++ NoVerify))},
                {timeout, 60, ?_assertNot(tls_distribution_in_fresh_vm(Full))},
                {timeout, 60, ?_assert(tls_distribution_in_fresh_vm(Tls ++ Full))}
            ]
        end}.

tls_distribution_in_fresh_vm(Args) ->
    {ok, Peer, nonode@nohost} = peer:start_link(#{
        connection => standard_io,
        args => lists:append([["-pa", P] || P <- code:get_path()]) ++ Args,
        wait_boot => 60000
    }),
    try
        peer:call(Peer, beamtalk_node, tls_distribution, [])
    after
        peer:stop(Peer)
    end.

connect_off_host_without_tls_is_insecure_distribution_test() ->
    Result = beamtalk_node:connect(beamtalk_node:from_atom(?OFF_HOST_NODE)),
    ?assertBtResultObjError(insecure_distribution, Result).

ping_off_host_without_tls_is_false_test() ->
    ?assertNot(beamtalk_node:ping(beamtalk_node:from_atom(?OFF_HOST_NODE))).

%%====================================================================
%% shapeManifest / shapeSkew
%%====================================================================

%% Covers the `Name =:= node()` true branch in shapeManifest (lines 220, 222).
%% beamtalk_class_registry:live_class_entries/0 returns [] gracefully when
%% pg is not running, so no beamtalk_runtime app start is needed.
shape_manifest_current_node_returns_ok_test() ->
    Result = beamtalk_node:shapeManifest(beamtalk_node:current()),
    ?assertMatch(#{'$beamtalk_class' := 'Result', isOk := true}, Result),
    ?assert(is_map(maps:get(okValue, Result))).

%% Covers the connect_policy error branch in shapeManifest (line 224):
%% off-host without TLS → insecure_distribution, selector stamped as shapeManifest.
shape_manifest_off_host_without_tls_is_insecure_distribution_test() ->
    Result = beamtalk_node:shapeManifest(beamtalk_node:from_atom(?OFF_HOST_NODE)),
    ?assertBtResultObjError(insecure_distribution, Result),
    #{errReason := #{error := Error}} = Result,
    ?assertEqual(shapeManifest, Error#beamtalk_error.selector).

%% Covers the `Name =:= node()` true branch in shapeSkew (line 268).
shape_skew_current_node_is_zero_test() ->
    Result = beamtalk_node:shapeSkew(beamtalk_node:current()),
    ?assertMatch(#{'$beamtalk_class' := 'Result', isOk := true, okValue := 0}, Result).

%% Covers the `not member` false branch in shapeSkew (line 272):
%% an off-host node we are not connected to answers node_down.
shape_skew_disconnected_node_is_node_down_test() ->
    Result = beamtalk_node:shapeSkew(beamtalk_node:from_atom(?OFF_HOST_NODE)),
    ?assertBtResultObjError(node_down, Result).

%%====================================================================
%% introspect: off-host insecure_distribution (actors / supervisors)
%%====================================================================

%% Covers the `Name =/= node()` false branch in introspect (lines 341-344):
%% actors/1 on an off-host node without TLS refuses before touching the network.
actors_off_host_without_tls_is_insecure_distribution_test() ->
    Result = beamtalk_node:actors(beamtalk_node:from_atom(?OFF_HOST_NODE)),
    ?assertBtResultObjError(insecure_distribution, Result),
    #{errReason := #{error := Error}} = Result,
    ?assertEqual(actors, Error#beamtalk_error.selector).

%% Same introspect path for supervisors/1.
supervisors_off_host_without_tls_is_insecure_distribution_test() ->
    Result = beamtalk_node:supervisors(beamtalk_node:from_atom(?OFF_HOST_NODE)),
    ?assertBtResultObjError(insecure_distribution, Result),
    #{errReason := #{error := Error}} = Result,
    ?assertEqual(supervisors, Error#beamtalk_error.selector).

%%====================================================================
%% beamtalk_node_monitor: nodedown_reason normalisation
%%====================================================================

normalize_reason_test_() ->
    [
        ?_assertEqual(disconnect, beamtalk_node_monitor:normalize_reason(disconnect)),
        ?_assertEqual(
            net_tick_timeout, beamtalk_node_monitor:normalize_reason(net_tick_timeout)
        ),
        ?_assertEqual(unknown, beamtalk_node_monitor:normalize_reason(undefined)),
        ?_assertEqual(unknown, beamtalk_node_monitor:normalize_reason({weird, term}))
    ].

%%====================================================================
%% Two-node: Node connected, NodeUp / NodeDown, remote actors
%%====================================================================

%% The full `beamtalk_runtime` application, not just the announcements bus
%% and node monitor: `remote_actor_node_and_is_remote/0` gets a `Node` value
%% back from the peer, and decoding that wire reply needs the `Node` class
%% registered on *this* node too (`beamtalk_shape_migration:unpack_strict/1`
%% otherwise refuses it with `class_not_found ... (while resolving
%% 'migrate')`, `direction => reply`). With only the two bare gen_servers
%% that passed only when an earlier suite in the same `rebar3 eunit` run
%% happened to have started the app. Same idempotent, never-stopped start as
%% `beamtalk_dist_shape_skew_tests:setup/0` (see its doc).
setup() ->
    beamtalk_dist_test_helper:ensure_distribution(),
    {ok, _Started} = beamtalk_test_boot:start_app(beamtalk_runtime),
    %% The peer-node tests resolve `Node` on this node too (BT-4934).
    ok = beamtalk_test_boot:boot_real_stdlib('Node'),
    ok.

cleanup(ok) ->
    ok.

%% Every two-node case boots its own peer *inside the test body* (unlike the
%% `beamtalk_dist_*_tests` suites, which boot theirs in an untimed `setup`),
%% so each one carries its own per-test `{timeout, ...}` (two_node_case/2).
%% An outer `{timeout, N, {setup, ...}}` only bounds the *group*: the tests
%% inside it still get EUnit's 5-second per-test default. That default was
%% the whole of BT-3609 — booting a peer plus `beamtalk_runtime` on it takes
%% well under 5s locally but longer on a shared CI runner, so EUnit killed
%% `node_up_and_connected/0` at exactly 5s while it was still waiting in
%% `peer:start_it/2` (reported as a *cancelled* test,
%% `{timeout, #{stacktrace => [{peer, start_it, 2, _} | _]}}`, whose
%% stacktrace is merely where the test process was parked when killed; the
%% helper's own `wait_boot` never got the chance to expire). With that cap
%% lifted, CI then exposed the second half: node names used the runner's
%% hostname, which resolves off-loopback while the harness's epmd listens on
%% 127.0.0.1 only, so every boot ran out the full `wait_boot` — fixed in
%% beamtalk_dist_test_helper by naming every node `@localhost`.
%%
%% The budget must exceed the helper's own nested worst case so a slow but
%% succeeding boot is never cancelled: `start_peer/2` alone may take up to
%% 60s (`wait_boot`) + 30s (`ensure_all_started` rpc), and the body then
%% waits up to 10s per `expect_event/2` (twice in the reconnect case) —
%% 110s, so 150s leaves real headroom.
-define(TWO_NODE_TEST_TIMEOUT, 150).

two_node_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        [
            two_node_case(
                "NodeUp fires and Node connected lists the peer once it connects",
                fun node_up_and_connected/0
            ),
            two_node_case(
                "NodeDown fires on disconnect; connect re-establishes (NodeUp again)",
                fun node_down_then_reconnect/0
            ),
            two_node_case(
                "a hidden peer never announces and is not in Node connected",
                fun hidden_peer_is_silent/0
            ),
            two_node_case(
                "isRemote/node on an actor spawned on the peer",
                fun remote_actor_node_and_is_remote/0
            )
        ]
    end}.

%% `{timeout, T, Fun}` wrapping a single test fun sets *that test's* timeout
%% (the form beamtalk_dist_actor_tests:node_down_on_killed_peer_test_/0 uses).
two_node_case(Desc, Fun) ->
    {Desc, {timeout, ?TWO_NODE_TEST_TIMEOUT, Fun}}.

node_up_and_connected() ->
    Up = subscribe_self('NodeUp'),
    {ok, Peer, PeerNode} = beamtalk_dist_test_helper:start_peer("bt3598_up"),
    try
        Event = expect_event('NodeUp', PeerNode),
        ?assertEqual(beamtalk_node:from_atom(PeerNode), maps:get(node, Event)),
        PeerValue = beamtalk_node:from_atom(PeerNode),
        ?assert(lists:member(PeerValue, beamtalk_node:connected())),
        ?assertNot(lists:member(beamtalk_node:current(), beamtalk_node:connected())),
        ?assert(beamtalk_node:isConnected(PeerValue)),
        ?assertNot(beamtalk_node:isCurrent(PeerValue)),
        ?assert(beamtalk_node:ping(PeerValue))
    after
        beamtalk_announcements:unsubscribe(Up),
        beamtalk_dist_test_helper:stop_peer(Peer)
    end.

node_down_then_reconnect() ->
    %% standard_io control channel: the default distribution-based one would
    %% halt the peer the moment we disconnect from it.
    {ok, Peer, PeerNode} = beamtalk_dist_test_helper:start_peer(
        "bt3598_down", #{connection => standard_io}
    ),
    Up = subscribe_self('NodeUp'),
    Down = subscribe_self('NodeDown'),
    try
        PeerValue = beamtalk_node:from_atom(PeerNode),
        ?assert(beamtalk_node:disconnect(PeerValue)),
        DownEvent = expect_event('NodeDown', PeerNode),
        ?assertEqual(PeerValue, maps:get(node, DownEvent)),
        ?assertEqual(disconnect, maps:get(reason, DownEvent)),
        ?assertNot(lists:member(PeerValue, beamtalk_node:connected())),
        %% Same host as this node, so the §9 policy lets it through without TLS.
        ?assertMatch(#{isOk := true, okValue := PeerValue}, beamtalk_node:connect(PeerValue)),
        _ = expect_event('NodeUp', PeerNode),
        ?assert(lists:member(PeerValue, beamtalk_node:connected()))
    after
        beamtalk_announcements:unsubscribe(Up),
        beamtalk_announcements:unsubscribe(Down),
        beamtalk_dist_test_helper:stop_peer(Peer)
    end.

hidden_peer_is_silent() ->
    Up = subscribe_self('NodeUp'),
    {ok, Peer, PeerNode} = beamtalk_dist_test_helper:start_peer(
        "bt3598_hidden", #{extra_args => ["-hidden"]}
    ),
    try
        ?assert(lists:member(PeerNode, nodes(hidden))),
        ?assertNot(lists:member(beamtalk_node:from_atom(PeerNode), beamtalk_node:connected())),
        receive
            {got, 'NodeUp', #{node := #{name := PeerNode}}} -> ?assert(false)
        after 500 -> ok
        end
    after
        beamtalk_announcements:unsubscribe(Up),
        beamtalk_dist_test_helper:stop_peer(Peer)
    end.

remote_actor_node_and_is_remote() ->
    {ok, Peer, PeerNode} = beamtalk_dist_test_helper:start_peer("bt3598_actor"),
    {ok, LocalPid} = test_counter:start(0),
    try
        {ok, RemotePid} = rpc:call(PeerNode, test_counter, start, [0]),
        %% A `Node` Value crossing the wire comes back decoded with the
        %% codec's `'__shape_version__'` stamp (as every `Value` does — see
        %% beamtalk_dist_wire_tests), so match the class and name rather
        %% than exact-compare against a freshly built, unstamped one.
        ?assertMatch(
            #{'$beamtalk_class' := 'Node', name := PeerNode},
            beamtalk_actor:sync_send(RemotePid, node, [])
        ),
        %% isRemote is answered in the caller's process, not the actor's —
        %% the actor itself would always see its own node.
        ?assert(beamtalk_actor:sync_send(RemotePid, isRemote, [])),
        ?assert(beamtalk_actor:sync_send(RemotePid, isRemote, [], 5000)),
        ?assertNot(beamtalk_actor:sync_send(LocalPid, isRemote, [])),
        %% An actor with no `node` method (DNU) falls back to the pid's node
        %% rather than crashing isRemote.
        {ok, NoNodePid} = rpc:call(PeerNode, test_wirecheck_actor, start, [0]),
        ?assert(beamtalk_actor:sync_send(NoNodePid, isRemote, [])),
        ?assertEqual(
            beamtalk_node:from_atom(PeerNode), beamtalk_node:ofPid(RemotePid)
        )
    after
        gen_server:stop(LocalPid),
        beamtalk_dist_test_helper:stop_peer(Peer)
    end.

%%====================================================================
%% Helpers
%%====================================================================

%% Subscribe `self()` to a system event class with a fun handler that
%% forwards each payload back to this process (mirrors
%% beamtalk_system_announcements_tests:subscribe_self/1).
subscribe_self(EventClass) ->
    Collector = self(),
    Handler = fun(Event) -> Collector ! {got, EventClass, Event} end,
    {ok, SubRef} = beamtalk_announcements:subscribe(EventClass, self(), Handler, false),
    SubRef.

%% Wait for the `EventClass` event about `PeerNode` specifically — other
%% suites' peers may come and go on the shared system bus concurrently.
expect_event(EventClass, PeerNode) ->
    ?awaitMessage({got, EventClass, #{node := #{name := PeerNode}} = Event}, 10000),
    Event.

%%====================================================================
%% Local introspection targets (moved from Workspace, BT-3633)
%%====================================================================

%% local_actors/0 and local_actor_at/1 read the process scan (ADR 0150); their
%% tests are in beamtalk_actor_scan_readers_tests.

%% local_supervisors/0 reads the (possibly empty) root supervisor plus the user
%% supervisors attached under beamtalk_workspace_sup. A childless supervisor
%% registered under that name makes the which_children scan run for real.
local_supervisors_lists_root_with_empty_user_tree_test() ->
    with_bare_workspace_sup(fun() ->
        clear_root_supervisor(),
        RootTuple = {beamtalk_supervisor, 'AppRoot', 'bt@app@root', self()},
        beamtalk_supervisor:register_root(RootTuple),
        try
            ?assertEqual([RootTuple], beamtalk_node:local_supervisors())
        after
            clear_root_supervisor()
        end
    end).

local_supervisors_empty_without_root_test() ->
    with_bare_workspace_sup(fun() ->
        clear_root_supervisor(),
        ?assertEqual([], beamtalk_node:local_supervisors())
    end).

local_supervisors_without_workspace_sup_lists_only_root_test() ->
    case whereis(beamtalk_workspace_sup) of
        undefined ->
            clear_root_supervisor(),
            ?assertEqual([], beamtalk_node:local_supervisors());
        _ ->
            %% A real workspace_sup is running (integration suite ordering).
            ?assert(is_list(beamtalk_node:local_supervisors()))
    end.

clear_root_supervisor() ->
    (try
        ets:delete(beamtalk_root_supervisor)
    catch
        _:_ -> ok
    end),
    ok.

%% Run Fun with a minimal childless supervisor registered as
%% beamtalk_workspace_sup; skips (runs Fun anyway) if a real one is running.
with_bare_workspace_sup(Fun) ->
    case whereis(beamtalk_workspace_sup) of
        undefined ->
            Old = process_flag(trap_exit, true),
            {ok, Sup} = supervisor:start_link({local, beamtalk_workspace_sup}, ?MODULE, bare_sup),
            try
                Fun()
            after
                unlink(Sup),
                exit(Sup, shutdown),
                receive
                    {'EXIT', Sup, _} -> ok
                after 1000 -> ok
                end,
                process_flag(trap_exit, Old)
            end;
        _ ->
            ok
    end.

%% supervisor callback used only by with_bare_workspace_sup/1.
init(bare_sup) ->
    {ok, {#{strategy => one_for_one, intensity => 1, period => 5}, []}}.
