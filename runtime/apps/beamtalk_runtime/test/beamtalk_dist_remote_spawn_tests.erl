%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_dist_remote_spawn_tests).

%%% **DDD Context:** Runtime Context

-moduledoc """
Two-node EUnit tests for argument-free remote spawn and lookup (ADR 0126
§3, Phase 2, BT-3599): `beamtalk_actor_remote:remote_spawn/4`, `remote_named/3`,
`remote_all_registered/1`, and the `{registered, Name, Node}` node-qualified
proxy shape those introduce.

Reuses `beamtalk_dist_test_helper` (BT-3578) for the peer node — no second
harness — and the existing `test_counter` actor fixture (already forwarded
to the peer's code path) as the spawn target, registered under class name
`'Counter'` in the peer's own `beamtalk_class_metadata` (a fresh ETS table
per peer boot, so this never collides with any `'Counter'` registration on
the origin test node or another peer).

Exercises `beamtalk_actor`'s public entry points directly (mirroring
`beamtalk_dist_wirecheck_tests`' own level) rather than through the
`actor.bt` FFI shims (`doSpawnOn/2` etc.) — those shims are thin argument
plumbing (`class_self_to_name_and_module/1` + `node_arg_to_atom/1`) around
exactly these functions, and `just build`'s stdlib compile already proves
the `.bt` selectors parse and wire up to the right arity.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include("beamtalk.hrl").

%%====================================================================
%% Shared fixture
%%====================================================================

setup() ->
    {ok, Peer, PeerNode} = beamtalk_dist_test_helper:start_peer("bt3599_remote_spawn"),
    {Peer, PeerNode}.

cleanup({Peer, _PeerNode}) ->
    beamtalk_dist_test_helper:stop_peer(Peer).

-doc """
Register `'Counter'` -> `test_counter` in the target node's class metadata
(ADR 0126 §3: "the class is resolved by name on the target node"), matching
`test_counter:init/1`'s hardcoded `'$beamtalk_class' => 'Counter'` marker —
`pid_class_name/1` (used by `named:on:`'s class check) reads that marker
back, so the registered name and the marker must agree.
""".
register_counter_class(Node) ->
    ok = rpc:call(Node, beamtalk_test_class_row, insert, [
        'Counter', test_counter, undefined, none, false
    ]).

remote_spawn_test_() ->
    {timeout, 60,
        {setup, fun setup/0, fun cleanup/1, fun({_Peer, PeerNode}) ->
            [
                {"spawnOn:-shaped anonymous remote spawn lands on the target node", fun() ->
                    anonymous_spawn_lands_on_target(PeerNode)
                end},
                {"spawnAs:on: + named:on: round-trip, survives the erpc worker's exit", fun() ->
                    named_spawn_and_lookup_round_trip(PeerNode)
                end},
                %% Own timeout: the group's `{timeout, 60, ...}` doesn't
                %% lift EUnit's 5s per-test default, and four connect
                %% attempts to a ghost node exceed 5s on Windows (BT-3980).
                {"node_down on an unreachable node",
                    {timeout, 30, fun() -> node_down_on_unreachable_node() end}},
                {"class_not_found for a class not loaded on the peer", fun() ->
                    class_not_found_for_unregistered_class(PeerNode)
                end},
                {
                    "a node-qualified {registered, Name, Node} ref resolves against its "
                    "origin node, not a same-named local process",
                    fun() -> registered_ref_is_node_qualified(PeerNode) end
                },
                {"the origin's session author reaches the target's spawn (BT-5861)", fun() ->
                    origin_author_reaches_target(PeerNode)
                end},
                {"a peer from before the waiting processes gets the author (BT-7442)", fun() ->
                    author_arity_peer_is_retried(PeerNode)
                end},
                {"initialize on the target can't call the origin back (BT-7442)", fun() ->
                    initialize_cannot_call_the_origin_back(PeerNode)
                end},
                {"a peer without the author arity is retried at the old arity (BT-5861)", fun() ->
                    old_arity_peer_is_retried(PeerNode)
                end},
                {"an undef inside a peer that has /3 is not retried (BT-5863)", fun() ->
                    new_peer_undef_is_not_retried(PeerNode)
                end},
                {"spawnOn: of a native: actor starts its backing module (BT-6753)", fun() ->
                    native_spawn_lands_on_target(PeerNode, undefined)
                end},
                {"spawnAs:on: of a native: actor starts its backing module (BT-6753)", fun() ->
                    native_spawn_lands_on_target(
                        PeerNode, beamtalk_test_unique:atom("bt6753_named")
                    )
                end},
                {"a native: actor's failing init answers as a local spawn's (BT-6753)", fun() ->
                    native_failing_init_answers_an_error(PeerNode)
                end},
                {"the reason of a failed remote spawn is the original error (BT-6835)", fun() ->
                    failed_spawn_keeps_the_original_error(PeerNode)
                end},
                {"allRegisteredOn: lists the target node's registered actors, node-qualified",
                    fun() -> all_registered_on_lists_target_node(PeerNode) end}
            ]
        end}}.

%% BT-5861: the origin appends its `session_author()` to the target's arguments. The peer's target is replaced by one that records it.
%% White-box: plants the `beamtalk_session_meta` process-dictionary entry that `session_author()` reads, to check the origin's author reaches the target.
origin_author_reaches_target(PeerNode) ->
    register_counter_class(PeerNode),
    Key = bt5861_author,
    ok = rpc:call(PeerNode, meck, new, [beamtalk_actor, [passthrough, no_link]]),
    try
        ok = rpc:call(PeerNode, meck, expect, [
            beamtalk_actor,
            remote_spawn_target,
            fun(_C, _N, Author, _Waiting) ->
                persistent_term:put(Key, Author),
                {error, bt5861_recorded}
            end
        ]),
        Meta = erlang:get(beamtalk_session_meta),
        erlang:put(beamtalk_session_meta, #{author => <<"liveview:alice">>}),
        try
            _ = beamtalk_actor_remote:remote_spawn(PeerNode, 'Counter', undefined, 'spawnOn:')
        after
            case Meta of
                undefined -> erlang:erase(beamtalk_session_meta);
                _ -> erlang:put(beamtalk_session_meta, Meta)
            end
        end,
        ?assertEqual(<<"liveview:alice">>, rpc:call(PeerNode, persistent_term, get, [Key]))
    after
        rpc:call(PeerNode, persistent_term, erase, [Key]),
        rpc:call(PeerNode, meck, unload, [beamtalk_actor])
    end.

%% BT-7442: a peer that predates the last argument has no /4, so the origin calls /3.
author_arity_peer_is_retried(PeerNode) ->
    register_counter_class(PeerNode),
    ok = rpc:call(PeerNode, meck, new, [beamtalk_actor, [no_link]]),
    try
        ok = rpc:call(PeerNode, meck, expect, [
            beamtalk_actor, remote_spawn_target, fun(_C, _N, _Author) -> {ok, self()} end
        ]),
        {ok, Pid} = beamtalk_actor_remote:remote_spawn(PeerNode, 'Counter', undefined, 'spawnOn:'),
        ?assertEqual(PeerNode, node(Pid))
    after
        rpc:call(PeerNode, meck, unload, [beamtalk_actor])
    end.

%% BT-7442: this process waits for the start, so the send to it raises at once.
initialize_cannot_call_the_origin_back(PeerNode) ->
    ok = rpc:call(PeerNode, beamtalk_test_class_row, insert, [
        'Bt7442Caller', test_init_ack_actor, undefined, none, false
    ]),
    [
        begin
            {error, Error} = beamtalk_actor_remote:remote_spawn_with(
                PeerNode, 'Bt7442Caller', Name, #{mode => {call, self()}}, 'spawnWith:on:'
            ),
            ?assertMatch(
                #beamtalk_error{kind = deadlock_detected},
                beamtalk_error:extract_beamtalk_error(
                    maps:get(start_cause, Error#beamtalk_error.details), 3
                )
            )
        end
     || Name <- [undefined, beamtalk_test_unique:atom("bt7442_caller")]
    ].

%% A peer that predates the author argument has no /3 (only /2): it answers
%% `undef` and the origin retries at /2, so the spawn still lands.
old_arity_peer_is_retried(PeerNode) ->
    register_counter_class(PeerNode),
    ok = rpc:call(PeerNode, meck, new, [beamtalk_actor, [no_link]]),
    try
        ok = rpc:call(PeerNode, meck, expect, [
            beamtalk_actor, remote_spawn_target, fun(_C, _N) -> {ok, self()} end
        ]),
        {ok, Pid} = beamtalk_actor_remote:remote_spawn(PeerNode, 'Counter', undefined, 'spawnOn:'),
        ?assertEqual(PeerNode, node(Pid))
    after
        rpc:call(PeerNode, meck, unload, [beamtalk_actor])
    end.

%% BT-5863: an `undef` raised INSIDE a peer that does have /3 must not trigger
%% a second spawn at the old arity (remote spawn is not idempotent).
new_peer_undef_is_not_retried(PeerNode) ->
    register_counter_class(PeerNode),
    Key = bt5863_old_arity_calls,
    rpc:call(PeerNode, persistent_term, put, [Key, 0]),
    ok = rpc:call(PeerNode, meck, new, [beamtalk_actor, [no_link]]),
    try
        ok = rpc:call(PeerNode, meck, expect, [
            beamtalk_actor, remote_spawn_target, fun(_C, _N, _A) -> erlang:error(undef) end
        ]),
        ok = rpc:call(PeerNode, meck, expect, [
            beamtalk_actor,
            remote_spawn_target,
            fun(_C, _N) ->
                persistent_term:put(bt5863_old_arity_calls, 1),
                {ok, self()}
            end
        ]),
        ?assertMatch(
            {error, _},
            beamtalk_actor_remote:remote_spawn(PeerNode, 'Counter', undefined, 'spawnOn:')
        ),
        ?assertEqual(0, rpc:call(PeerNode, persistent_term, get, [Key]))
    after
        rpc:call(PeerNode, persistent_term, erase, [Key]),
        rpc:call(PeerNode, meck, unload, [beamtalk_actor])
    end.

%%====================================================================
%% Anonymous remote spawn (spawnOn:)
%%====================================================================

anonymous_spawn_lands_on_target(PeerNode) ->
    register_counter_class(PeerNode),
    {ok, Pid} = beamtalk_actor_remote:remote_spawn(PeerNode, 'Counter', undefined, 'spawnOn:'),
    ?assert(is_pid(Pid)),
    ?assertEqual(PeerNode, node(Pid)),
    try
        %% Genuinely responsive, not just alive — round-trips through the
        %% actor's own message loop on the target node.
        ?assertEqual(ok, beamtalk_actor:sync_send(Pid, 'setValue:', [7])),
        ?assertEqual(7, beamtalk_actor:sync_send(Pid, getValue, []))
    after
        rpc:call(PeerNode, gen_server, stop, [Pid])
    end.

%%====================================================================
%% `native:` actors (BT-6753)
%%====================================================================

%% `beamtalk_test_native_counter_facade` has no `init/1`, like the facade the
%% compiler emits; its backing gen_server is `beamtalk_test_native_counter`.
register_native_class(Node) ->
    ok = rpc:call(Node, beamtalk_test_class_row, insert, [
        'Bt6753Native', beamtalk_test_native_counter_facade, undefined, none, false
    ]).

%% Both `spawnOn:`/`spawnAs:on:` (no args) and their `spawnWith:` forms.
native_spawn_lands_on_target(PeerNode, Name) ->
    register_native_class(PeerNode),
    {ok, Pid} = beamtalk_actor_remote:remote_spawn(PeerNode, 'Bt6753Native', Name, 'spawnOn:'),
    native_actor_answers(PeerNode, Pid, 0),
    {ok, WithPid} = beamtalk_actor_remote:remote_spawn_with(
        PeerNode, 'Bt6753Native', suffixed(Name), #{initial => 3}, 'spawnWith:on:'
    ),
    native_actor_answers(PeerNode, WithPid, 3).

suffixed(undefined) -> undefined;
suffixed(Name) -> beamtalk_test_unique:atom(atom_to_list(Name)).

%% The actor outlived the erpc worker that started it, unlinked from it.
native_actor_answers(PeerNode, Pid, Expected) ->
    ?assertEqual(PeerNode, node(Pid)),
    try
        ?assertEqual({ok, Expected}, gen_server:call(Pid, {getValue, []})),
        ?assertEqual({links, []}, rpc:call(PeerNode, erlang, process_info, [Pid, links]))
    after
        rpc:call(PeerNode, gen_server, stop, [Pid])
    end.

native_failing_init_answers_an_error(PeerNode) ->
    register_native_class(PeerNode),
    [
        begin
            {error, Error} = beamtalk_actor_remote:remote_spawn_with(
                PeerNode, 'Bt6753Native', Name, #{initFailure => Failure}, 'spawnWith:on:'
            ),
            ?assertMatch(
                #beamtalk_error{class = 'Bt6753Native', selector = 'spawnWith:on:'}, Error
            ),
            ?assertEqual(Kind, Error#beamtalk_error.kind),
            %% BT-6835: a wrapped failure keeps the original one.
            ?assertEqual(
                Kind =:= instantiation_error, is_map_key(start_cause, Error#beamtalk_error.details)
            )
        end
     || Name <- [undefined, beamtalk_test_unique:atom("bt6753_failing")],
        {Failure, Kind} <- [
            %% Only what the backing marks as a rejection of the caller's options comes
            %% through as itself (BT-6933, BT-6936).
            {rejectOptions, argument_error},
            {stop, instantiation_error},
            {crash, instantiation_error},
            {ignore, instantiation_error}
        ]
    ].

%%====================================================================
%% The original error of a failed `initialize` (BT-6835)
%%====================================================================

failed_spawn_keeps_the_original_error(PeerNode) ->
    ok = rpc:call(PeerNode, beamtalk_test_class_row, insert, [
        'Bt6835Failing', test_init_ack_actor, undefined, none, false
    ]),
    Subclass = beamtalk_error:with_details(
        beamtalk_error:new(user_error, 'Bt6835StartError'), #{signal_reason => eaddrinuse}
    ),
    Plain = beamtalk_error:new(user_error, 'Bt6835Failing', 'error:'),
    [
        begin
            Mode = {raise, error, Raised},
            {error, Error} = beamtalk_actor_remote:remote_spawn_with(
                PeerNode, 'Bt6835Failing', Name, #{mode => Mode}, 'spawnWith:on:'
            ),
            ?assertMatch(#beamtalk_error{kind = instantiation_error}, Error),
            Reason = beamtalk_exception_handler:dispatch(
                reason, [], beamtalk_exception_handler:wrap(Error)
            ),
            ?assertEqual(Expected, without_stacktrace(Reason))
        end
     || Name <- [undefined, beamtalk_test_unique:atom("bt6835_failing")],
        {Expected, Raised} <- [
            {badarith, badarith}
            | [{E, E} || E <- [beamtalk_exception_handler:wrap(R) || R <- [Subclass, Plain]]]
        ]
    ].

without_stacktrace(#{raw_stacktrace := [_ | _]} = Exception) ->
    maps:remove(raw_stacktrace, Exception);
without_stacktrace(Term) ->
    Term.

%%====================================================================
%% Named remote spawn (spawnAs:on:) + named:on: round-trip
%%====================================================================

named_spawn_and_lookup_round_trip(PeerNode) ->
    register_counter_class(PeerNode),
    Name = beamtalk_test_unique:atom("bt3599_named"),
    {ok, Pid} = beamtalk_actor_remote:remote_spawn(PeerNode, 'Counter', Name, 'spawnAs:on:'),
    ?assert(is_pid(Pid)),
    ?assertEqual(PeerNode, node(Pid)),
    try
        %% ADR 0126 §3 / BT-3579 (a): the actor must survive the erpc
        %% worker's own (non-normal) exit — this is the unlink-after-start
        %% this ADR requires `remote_spawn_target/3` to perform.
        ?assert(rpc:call(PeerNode, erlang, is_process_alive, [Pid])),
        ?assertEqual(Pid, rpc:call(PeerNode, erlang, whereis, [Name])),

        %% named:on: finds it and returns a node-qualified proxy.
        {ok, Obj} = beamtalk_actor_remote:remote_named(PeerNode, 'Counter', Name),
        ?assertMatch(#beamtalk_object{class = 'Counter', pid = {registered, Name, PeerNode}}, Obj),

        %% The proxy actually addresses the spawned actor.
        Ref = Obj#beamtalk_object.pid,
        ?assertEqual(ok, beamtalk_actor:sync_send(Ref, 'setValue:', [11])),
        ?assertEqual(11, beamtalk_actor:sync_send(Ref, getValue, [])),

        %% A retry after the name is taken fails with name_registered, not
        %% a crash — the documented non-idempotency recovery path.
        ?assertMatch(
            {error, #beamtalk_error{kind = name_registered}},
            beamtalk_actor_remote:remote_spawn(PeerNode, 'Counter', Name, 'spawnAs:on:')
        ),

        %% BT-4701: unregister on a node-qualified proxy `erpc`s to a live
        %% peer through the wire module (`beamtalk_actor`'s delegate); the
        %% name must actually be gone on the peer afterwards.
        ?assertEqual(ok, beamtalk_actor_ffi:unregister(Obj)),
        ?assertEqual(undefined, rpc:call(PeerNode, erlang, whereis, [Name]))
    after
        rpc:call(PeerNode, gen_server, stop, [Pid])
    end.

%%====================================================================
%% node_down
%%====================================================================

node_down_on_unreachable_node() ->
    %% Never booted — same host as this node (so the §9 connect policy lets
    %% the attempt through without TLS) but nothing is listening under this
    %% name, so `erpc:call/5` fails with `{erpc, noconnection}`.
    {ok, Host} = inet:gethostname(),
    GhostNode = list_to_atom(
        "bt3599_ghost_" ++ beamtalk_test_unique:id() ++ "@" ++ Host
    ),
    ?assertMatch(
        {error, #beamtalk_error{kind = node_down}},
        beamtalk_actor_remote:remote_spawn(GhostNode, 'Counter', undefined, 'spawnOn:')
    ),
    ?assertMatch(
        {error, #beamtalk_error{kind = node_down}},
        beamtalk_actor_remote:remote_named(GhostNode, 'Counter', someName)
    ),
    ?assertMatch(
        {error, #beamtalk_error{kind = node_down}},
        beamtalk_actor_remote:remote_all_registered(GhostNode)
    ),
    %% unregister on a node-qualified proxy must raise node_down rather than
    %% silently reporting success — the name may still be registered on the
    %% (actually unreachable) far side.
    GhostProxy = #beamtalk_object{
        class = 'Counter', class_mod = test_counter, pid = {registered, someName, GhostNode}
    },
    ?assertBtError(node_down, beamtalk_actor_ffi:unregister(GhostProxy)).

%%====================================================================
%% class_not_found
%%====================================================================

class_not_found_for_unregistered_class(PeerNode) ->
    %% Deliberately never registered via register_counter_class/1 (or under
    %% any other name) on the peer.
    UnknownClass = beamtalk_test_unique:atom("BT3599NoSuchClass"),
    ?assertMatch(
        {error, #beamtalk_error{kind = class_not_found, class = UnknownClass}},
        beamtalk_actor_remote:remote_spawn(PeerNode, UnknownClass, undefined, 'spawnOn:')
    ).

%%====================================================================
%% Registered-ref node-qualification
%%====================================================================

-doc """
Proves the qualification actually routes by node, not just by name: two
actors registered under the *same* name on two *different* nodes, holding
distinguishable state. A node-qualified ref must reach the peer's actor
even though a same-named process also exists locally.
""".
registered_ref_is_node_qualified(PeerNode) ->
    Name = beamtalk_test_unique:atom("bt3599_qualified"),
    {ok, LocalPid} = test_counter:start(-999),
    {ok, RemotePid} = rpc:call(PeerNode, test_counter, start, [42]),
    true = erlang:register(Name, LocalPid),
    true = rpc:call(PeerNode, erlang, register, [Name, RemotePid]),
    try
        %% A local (unqualified) two-tuple ref resolves against *this*
        %% node's registry.
        ?assertEqual(-999, beamtalk_actor:sync_send({registered, Name}, getValue, [])),
        %% The node-qualified three-tuple ref resolves against the peer's
        %% registry instead, even though the name is also locally bound.
        ?assertEqual(42, beamtalk_actor:sync_send({registered, Name, PeerNode}, getValue, [])),
        %% isRegistered/registeredName answer from the identity slot alone
        %% (no network hop) for both shapes.
        ?assertEqual(
            true, beamtalk_actor:sync_send({registered, Name, PeerNode}, isRegistered, [])
        ),
        ?assertEqual(
            Name, beamtalk_actor:sync_send({registered, Name, PeerNode}, registeredName, [])
        ),
        %% isAlive on the qualified ref genuinely checks the peer.
        ?assertEqual(true, beamtalk_actor:sync_send({registered, Name, PeerNode}, isAlive, []))
    after
        rpc:call(PeerNode, gen_server, stop, [RemotePid]),
        gen_server:stop(LocalPid)
    end.

%%====================================================================
%% allRegisteredOn:
%%====================================================================

all_registered_on_lists_target_node(PeerNode) ->
    register_counter_class(PeerNode),
    Name = beamtalk_test_unique:atom("bt3599_allreg"),
    {ok, Pid} = beamtalk_actor_remote:remote_spawn(PeerNode, 'Counter', Name, 'spawnAs:on:'),
    try
        {ok, List} = beamtalk_actor_remote:remote_all_registered(PeerNode),
        ?assert(is_list(List)),
        ?assertMatch(
            [_ | _],
            [
                Obj
             || #beamtalk_object{pid = {registered, N, Node}} = Obj <- List,
                N =:= Name,
                Node =:= PeerNode
            ]
        )
    after
        rpc:call(PeerNode, gen_server, stop, [Pid])
    end.
