%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_process_limit_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
What a node at its process limit still does (BT-6884, BT-6917).

The tests run on a peer with a low `+P`. Each takes every free process slot
(`at_limit/3`), so `spawn` really raises `system_limit`, does one thing, and then frees
the slots to check that the node has recovered.

The peer is a hidden node, so `beamtalk_node_monitor` opens no connection entry for it and
spawns no reload checks for the classes these tests define: the full process table then
holds only what a test puts there. The tests of the node monitor itself run on a second,
visible peer (`connected/1`), with this node as the other end of its connection.
""".

-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%% Called on the peer.
-export([
    promotion/0,
    caches_resume/0,
    class_on_load/0,
    class_process/0,
    constructor_owner/0,
    child_start/0,
    named_spawn/0,
    native_observer/0,
    bounded_print/0,
    memo_generation/0,
    test_run/0,
    subscription/0,
    delivery_restart/0,
    announce_and_wait/0,
    async_send/0,
    future_callback/0,
    name_conflict/0,
    owned_handles/0,
    hot_reload/0,
    class_load/1,
    connect_checks/1,
    peer_reload/1,
    monitor_restart/1,
    off_sender/1,
    remote_actor/0,
    keep_full/0,
    class_version_1/0,
    init/1,
    start_worker/0
]).

process_limit_test_() ->
    {timeout, 60,
        {setup,
            fun() ->
                {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
                Args = beamtalk_test_process_limit:peer_args(),
                {ok, Hidden, HiddenNode} = beamtalk_dist_test_helper:start_peer(
                    "bt6884_limit", #{extra_args => ["-hidden" | Args]}
                ),
                {ok, Visible, VisibleNode} = beamtalk_dist_test_helper:start_peer(
                    "bt6917_limit", #{extra_args => Args}
                ),
                {[Hidden, Visible], HiddenNode, VisibleNode}
            end,
            fun({Peers, _, _}) ->
                lists:foreach(fun beamtalk_dist_test_helper:stop_peer/1, Peers)
            end,
            fun({_Peers, HiddenNode, VisibleNode}) ->
                [
                    {Title, fun() ->
                        ?assertEqual(ok, rpc:call(HiddenNode, ?MODULE, Test, [], 4000))
                    end}
                 || {Title, Test} <- alone()
                ] ++
                    [
                        {Title, fun() ->
                            ?assertEqual(
                                ok, rpc:call(VisibleNode, ?MODULE, Test, [node()], 4500)
                            )
                        end}
                     || {Title, Test} <- connected()
                    ] ++
                    [
                        {"a check of a full peer is made when the peer has room", fun() ->
                            full_peer_on_connect(VisibleNode)
                        end},
                        {"a reload's check of a full peer is made when it has room", fun() ->
                            full_peer_on_reload(VisibleNode)
                        end}
                    ] ++
                    [
                        {"asking a full peer for " ++ Title, fun() ->
                            full_peer_answer(VisibleNode, Ask, Kind)
                        end}
                     || {Title, Kind, Ask} <- requests()
                    ]
            end}}.

%% On the hidden peer.
alone() ->
    [
        {"a cache hit answers, and keys are promoted again afterwards", promotion},
        {"a pause of the caches ends", caches_resume},
        {"a class that is loaded is refused, and can be loaded later", class_on_load},
        {"a class process that needs a helper answers an error and lives on", class_process},
        {"a constructor whose owner cannot start says that it did not run", constructor_owner},
        {"child_start_failed names the limit in its details", child_start},
        {"a named spawn names the limit in its details", named_spawn},
        {"a native actor that has started stays started", native_observer},
        {"a bounded print answers error at once", bounded_print},
        {"a class write still moves the memo generation on", memo_generation},
        {"a class process asked to run tests answers an error and lives on", test_run},
        {"a subscription is refused and the bus lives on", subscription},
        {"a subscription's process is started again when there is room", delivery_restart},
        {"announceAndWait goes on without a handler that cannot start", announce_and_wait},
        {"an async send that cannot be watched is not sent", async_send},
        {"a settled future runs a late callback when there is room", future_callback},
        {"the loser of a global name conflict is stopped", name_conflict},
        {"a dead owner's file handles are closed when there is room", owned_handles},
        {"a reload without room for its workers leaves no actor suspended", hot_reload}
    ].

%% On the visible peer. In this order: each starts from the skew the one before it left.
connected() ->
    [
        {"a class load's reload check is made up for", class_load},
        {"a new connection's checks are made up for", connect_checks},
        {"the check of a peer's reload is made up for", peer_reload},
        {"a monitor that restarts subscribes when there is room", monitor_restart},
        {"a remote stop that cannot be waited for settles its future", off_sender}
    ].

promotion() ->
    Fetch = fun(Key) -> beamtalk_class_derived_cache:fetch(Key, fun() -> {cache, value} end) end,
    Setup = fun() ->
        %% Two in a row, so no quiet window holds the next one back: within a second of a
        %% promotion, another starts only once the window after the last class load is over.
        ok = await_promoted(key(), Fetch),
        ok = await_promoted(key(), Fetch),
        Key = key(),
        value = Fetch(Key),
        Key
    end,
    %% Many hits: the first may find the promotion made in `Setup` not quite over.
    Hits = fun(Key) -> lists:usort([Fetch(Key) || _ <- lists:seq(1, 100)]) end,
    {Key, Values} = at_limit(0, Setup, Hits),
    ?assertEqual([value], Values),
    await_promoted(Key, Fetch).

key() ->
    {process_limit_test, make_ref()}.

await_promoted(Key, Fetch) ->
    beamtalk_test_wait:until(fun() ->
        value = Fetch(Key),
        persistent_term:get({beamtalk_class_derived_cache, warm, Key}, undefined) =/= undefined
    end).

%% A class load pauses the caches, and nobody would end the pause later (BT-6956).
caches_resume() ->
    Resume = fun(ok) -> outcome(fun(ok) -> beamtalk_class_derived_cache:resume() end, ok) end,
    {ok, Outcome} = at_limit(0, fun beamtalk_class_derived_cache:pause/0, Resume),
    ?assertEqual(ok, Outcome()),
    ?assertNot(beamtalk_class_derived_cache:is_paused()),
    ?assert(is_integer(beamtalk_class_derived_cache:generation())),
    ok.

%% There is room for the process that runs the `-on_load`, and not for the one that watches it.
class_on_load() ->
    Setup = fun() ->
        Name = beamtalk_test_unique:atom("Bt6956Limit"),
        Mod = beamtalk_test_unique:atom("bt6956_limit"),
        {Mod, Beam} = beamtalk_test_module:compile(
            io_lib:format(
                "-module(~p).\n"
                "-on_load(register_class/0).\n"
                "-export([register_class/0]).\n"
                "register_class() ->\n"
                "    Answer = beamtalk_class_builder:register(#{className => ~p,\n"
                "        superclassRef => none, moduleName => ~p,\n"
                "        fieldSpecs => #{}, methodSpecs => #{}}),\n"
                "    ~p ! {~p, Answer},\n"
                "    ok.\n",
                [Mod, Name, Mod, ?MODULE, Name]
            )
        ),
        {Name, Mod, Beam}
    end,
    Load = fun({Name, Mod, Beam}) ->
        {module, Mod} = code:load_binary(Mod, "", Beam),
        receive
            {Name, Answer} -> Answer
        after 1000 -> error(not_registered)
        end
    end,
    true = register(?MODULE, self()),
    {{Name, Mod, _} = Class, Refused} = at_limit(1, Setup, Load),
    ?assertMatch(
        {error, #beamtalk_error{
            kind = resource_error, class = Name, details = #{reason := system_limit}
        }},
        Refused
    ),
    ?assertEqual(undefined, beamtalk_class_registry:whereis_class(Name)),
    ?assertNot(beamtalk_class_derived_cache:is_paused()),
    true = code:delete(Mod),
    ?assertMatch({ok, _}, Load(Class)),
    ok.

class_process() ->
    %% A class whose module is not loaded: each request waits for the load in a helper.
    Setup = fun() ->
        class("Bt6884Lazy", #{module => bt6884_no_such_module}, #{
            foo => #{block => fun(_Self) -> foo end, arity => 0}
        })
    end,
    Send = fun({_Name, Class}) ->
        beamtalk_class_dispatch:class_method_call(Class, foo, [], 2000)
    end,
    {{Name, Class} = Receiver, Outcome} = at_limit(0, Setup, fun(C) -> outcome(Send, C) end),
    ?assertBtErrorMatch(
        #beamtalk_error{kind = resource_error, details = #{reason := system_limit}}, Outcome()
    ),
    ?assertEqual(Class, beamtalk_class_registry:whereis_class(Name)),
    ?assertNot(beamtalk_object_class:is_waiting_for_code(Class)),
    ?assertEqual(foo, Send(Receiver)),
    ok.

constructor_owner() ->
    Setup = fun() ->
        class("Bt6884Built", #{}, #{
            'new:' => #{block => fun(_Self, Arg) -> Arg end, arity => 1}
        })
    end,
    Send = fun({_Name, Class}) -> beamtalk_object_class:class_send(Class, 'new:', [built]) end,
    {Receiver, Outcome} = at_limit(0, Setup, fun(C) -> outcome(Send, C) end),
    ?assertBtErrorMatch(
        #beamtalk_error{
            kind = class_unavailable,
            details = #{reason := {constructor_owner_not_started, system_limit}}
        },
        Outcome()
    ),
    ?assertEqual(built, Send(Receiver)),
    ok.

child_start() ->
    {ok, Sup} = supervisor:start_link(?MODULE, pool),
    {Sup, {error, Reason}} = at_limit(
        0, fun() -> Sup end, fun(Pool) -> supervisor:start_child(Pool, []) end
    ),
    Error = beamtalk_supervisor_errors:start_failed_error(
        child_start_failed, 'Pool', startChild, Reason
    ),
    ?assertMatch(
        #beamtalk_error{kind = child_start_failed, details = #{reason := system_limit}}, Error
    ),
    ?assertMatch({ok, _}, supervisor:start_child(Sup, [])),
    ok = gen_server:stop(Sup).

named_spawn() ->
    Spawn = fun(Name) ->
        beamtalk_class_instantiation:named_spawn_result(
            'Counter',
            'spawnAs:',
            beamtalk_class_instantiation:handle_named_spawn([Name], 'Counter', test_counter, false)
        )
    end,
    Setup = fun() -> beamtalk_test_unique:atom("bt6884_named") end,
    {Name, Outcome} = at_limit(0, Setup, fun(N) -> outcome(Spawn, N) end),
    ?assertBtErrorMatch(
        #beamtalk_error{kind = resource_error, details = #{reason := system_limit}}, Outcome()
    ),
    ?assertEqual(undefined, whereis(Name)),
    ok.

native_observer() ->
    ?assert(is_pid(whereis(beamtalk_announcements))),
    {_, Started} = at_limit(
        0, fun erlang:self/0, fun(Pid) -> beamtalk_actor_start:native_started(Pid) end
    ),
    ?assertEqual(ok, Started),
    ok.

bounded_print() ->
    %% The call is cut off long before the print's own timeout.
    Print = fun(Text) -> beamtalk_value_print:run_bounded(fun() -> Text end, 60000) end,
    Setup = fun() -> text end,
    ?assertEqual({text, error}, at_limit(0, Setup, Print)),
    %% Room for the watchdog, none for its worker.
    ?assertEqual({text, error}, at_limit(1, Setup, Print)),
    ?assertEqual({ok, text}, Print(text)),
    ok.

memo_generation() ->
    {Before, After} = at_limit(0, fun beamtalk_class_derived_cache:generation/0, fun(_) ->
        ok = beamtalk_class_derived_cache:invalidate(),
        beamtalk_class_derived_cache:generation()
    end),
    ?assert(is_integer(After)),
    ?assertNotEqual(Before, After),
    ok.

test_run() ->
    Class = beamtalk_class_registry:whereis_class('TestCase'),
    ?assert(is_pid(Class)),
    Run = fun(Pid) -> beamtalk_class_dispatch:class_method_call(Pid, runAll, [], 2000) end,
    {Class, Outcome} = at_limit(0, fun() -> Class end, fun(Pid) -> outcome(Run, Pid) end),
    ?assertBtErrorMatch(
        #beamtalk_error{kind = resource_error, details = #{reason := system_limit}}, Outcome()
    ),
    ?assertEqual(Class, beamtalk_class_registry:whereis_class('TestCase')),
    ok.

subscription() ->
    Bus = whereis(beamtalk_announcements),
    Subscribe = fun(Event) ->
        beamtalk_announcements:subscribe(Event, self(), forward(), false)
    end,
    {Event, Refused} = at_limit(0, fun() -> event() end, Subscribe),
    ?assertMatch(
        {error, #beamtalk_error{kind = resource_error, details = #{reason := system_limit}}},
        Refused
    ),
    ?assertEqual(Bus, whereis(beamtalk_announcements)),
    ?assertEqual([], beamtalk_announcements:subscribers_of(Event)),
    {ok, _} = Subscribe(Event),
    ok = beamtalk_announcements:system_announce(Event, #{value => now_subscribed}),
    ?awaitMessage({event, now_subscribed}),
    ok.

%% The delivery process of a live subscription dies: neither the subscription nor an
%% event announced before its new process has started is lost.
delivery_restart() ->
    Bus = whereis(beamtalk_announcements),
    Setup = fun() ->
        Event = event(),
        {ok, SubRef} = beamtalk_announcements:subscribe(Event, self(), forward(), false),
        {Event, SubRef, delivery_pid(SubRef)}
    end,
    Kill = fun({Event, SubRef, Delivery}) ->
        %% White-box: the bus must not see the 'DOWN' before the freed slot is taken.
        ok = sys:suspend(Bus),
        ok = beamtalk_test_process_limit:free([Delivery]),
        Taken = beamtalk_test_process_limit:take_all(),
        ok = sys:resume(Bus),
        ok = beamtalk_test_wait:sync(Bus),
        ok = beamtalk_announcements:system_announce(Event, #{value => {SubRef, first}}),
        ok = beamtalk_test_wait:sync(Bus),
        Taken
    end,
    {{Event, SubRef, _}, Taken} = at_limit(0, Setup, Kill),
    ok = beamtalk_test_process_limit:free(Taken),
    ?awaitMessage({event, {SubRef, first}}),
    ?assertEqual(Bus, whereis(beamtalk_announcements)),
    beamtalk_test_wait:until(fun() -> is_pid(delivery_pid(SubRef)) end),
    ok = beamtalk_announcements:system_announce(Event, #{value => {SubRef, second}}),
    ?awaitMessage({event, {SubRef, second}}),
    receive
        {event, {SubRef, _} = Again} -> error({delivered_twice, Again})
    after 0 -> ok
    end.

delivery_pid(SubRef) ->
    %% White-box: which process delivers has no public reader.
    case ets:lookup(beamtalk_announcement_delivery, SubRef) of
        [{SubRef, Pid}] -> Pid;
        [] -> undefined
    end.

announce_and_wait() ->
    Setup = fun() ->
        Event = event(),
        {ok, _} = beamtalk_announcements:subscribe(Event, self(), forward(), false),
        Event
    end,
    Announce = fun(Event) ->
        beamtalk_announcements:announceAndWait(Event, #{value => late}, 60000)
    end,
    {Event, _} = at_limit(0, Setup, Announce),
    _ = beamtalk_announcements:announceAndWait(Event, #{value => in_time}),
    receive
        {event, Got} -> ?assertEqual(in_time, Got)
    after 0 -> error(not_waited_for)
    end.

%% The future is told that nothing was sent, and that is true.
async_send() ->
    {ok, Actor} = test_counter:start(0),
    Send = fun(Future) -> beamtalk_actor:async_send(Actor, increment, [], Future) end,
    {Future, ok} = at_limit(0, fun beamtalk_future:new/0, Send),
    ?assertThrow(
        {future_rejected, #beamtalk_error{
            kind = resource_error, selector = increment, details = #{reason := system_limit}
        }},
        beamtalk_future:await(Future)
    ),
    ?assertEqual(0, beamtalk_actor:sync_send(Actor, getValue, [])),
    Next = beamtalk_future:new(),
    ok = Send(Next),
    _ = beamtalk_future:await(Next),
    ?assertEqual(1, beamtalk_actor:sync_send(Actor, getValue, [])),
    ok = gen_server:stop(Actor).

future_callback() ->
    Self = self(),
    Setup = fun() ->
        [Resolved, Rejected] = Futures = [beamtalk_future:new(), beamtalk_future:new()],
        ok = beamtalk_future:resolve(Resolved, value),
        ok = beamtalk_future:reject(Rejected, reason),
        Futures
    end,
    Add = fun([Resolved, Rejected]) ->
        _ = beamtalk_future:when_resolved(Resolved, fun(V) -> Self ! {resolved, Resolved, V} end),
        _ = beamtalk_future:when_rejected(Rejected, fun(R) -> Self ! {rejected, Rejected, R} end),
        %% The future has handled the callback once it answers this.
        value = beamtalk_future:await(Resolved)
    end,
    {[Resolved, Rejected], value} = at_limit(0, Setup, Add),
    ?awaitMessage({resolved, Resolved, value}),
    ?awaitMessage({rejected, Rejected, reason}),
    ok.

name_conflict() ->
    Setup = fun() ->
        {ok, A} = test_counter:start(0),
        {ok, B} = test_counter:start(0),
        {A, B}
    end,
    {{A, B}, {Winner, Taken}} = at_limit(0, Setup, fun({A, B}) ->
        Winner = beamtalk_actor_registry:resolve_global_conflict(name, A, B),
        %% The stopped actor has left a slot.
        {Winner, beamtalk_test_process_limit:take_all()}
    end),
    ok = beamtalk_test_process_limit:free(Taken),
    [Loser] = [A, B] -- [Winner],
    ?assert(is_process_alive(Winner)),
    ?assertNot(is_process_alive(Loser)),
    ok = gen_server:stop(Winner).

owned_handles() ->
    Registry = whereis(beamtalk_file_handle_registry),
    ?assert(is_pid(Registry)),
    Setup = fun() ->
        {ok, Fd} = file:open(code:which(?MODULE), [read, raw]),
        Handle = beamtalk_file_handle:new(Fd, read, <<"limit">>),
        Owner = spawn(fun hold/0),
        ok = beamtalk_file_handle_registry:register(Handle, Owner),
        {Handle, Owner}
    end,
    Kill = fun({_Handle, Owner}) ->
        %% White-box: the registry must not see the 'DOWN' before the freed slot is taken.
        ok = sys:suspend(Registry),
        ok = beamtalk_test_process_limit:free([Owner]),
        Taken = beamtalk_test_process_limit:take_all(),
        ok = sys:resume(Registry),
        ok = beamtalk_test_wait:sync(Registry),
        Taken
    end,
    {{Handle, _Owner}, Taken} = at_limit(0, Setup, Kill),
    ok = beamtalk_test_process_limit:free(Taken),
    beamtalk_test_wait:until(fun() -> not beamtalk_file_handle:isOpen(Handle) end),
    ?assertEqual(Registry, whereis(beamtalk_file_handle_registry)),
    ok.

%%% On the visible peer. `Other` is the node that runs the tests. It keeps
%%% `ShapeSkewPeerReloadCart` at version 1; this node moves between 1 and 2.

-define(CART, 'ShapeSkewPeerReloadCart').

%% The class load of the issue: the runtime's supervisor and the monitor live on, and both
%% nodes come to know the skew that the load made.
class_load(Other) ->
    Setup = fun() ->
        ok = erpc:call(Other, beamtalk_dist_shape_skew_tests, load_fixture_settled, [
            shape_skew_peer_reload_cart, ?CART
        ]),
        ok = beamtalk_dist_shape_skew_tests:load_fixture_settled(
            shape_skew_peer_reload_cart, ?CART
        ),
        ok = cart_version(2),
        {whereis(beamtalk_runtime_sup), whereis(beamtalk_node_monitor)}
    end,
    Load = fun({_Sup, Monitor}) ->
        beamtalk_announcements:system_announce('ClassLoaded', #{className => ?CART}),
        %% White-box: the round's timer is in the monitor's state only. A round that finds no
        %% room arms a new one.
        beamtalk_test_wait:until(fun() -> reload_timer(Monitor) =/= undefined end),
        Timer = reload_timer(Monitor),
        beamtalk_test_wait:until(fun() -> reload_timer(Monitor) =/= Timer end),
        ok = beamtalk_test_wait:sync(Monitor)
    end,
    {Pids, ok} = at_limit(0, Setup, Load),
    ?assertEqual(Pids, {whereis(beamtalk_runtime_sup), whereis(beamtalk_node_monitor)}),
    ok = await_skew(Other, 1),
    beamtalk_test_wait:until(fun() ->
        erpc:call(Other, beamtalk_node_monitor, skew_count, [node()]) =:= 1
    end).

reload_timer(Monitor) ->
    %% White-box: see `class_load/1`.
    element(5, sys:get_state(Monitor)).

connect_checks(Other) ->
    Setup = fun() -> whereis(beamtalk_node_monitor) end,
    {Monitor, 0} = at_limit(0, Setup, fun(Monitor) ->
        Monitor ! {nodeup, Other, []},
        %% A new connection's entry holds no result yet.
        beamtalk_node_monitor:skew_count(Other)
    end),
    ok = await_skew(Other, 1),
    ?assertEqual(Monitor, whereis(beamtalk_node_monitor)),
    ok.

peer_reload(Other) ->
    Entry = erpc:call(Other, beamtalk_release_shapes, class_shape_entry, [?CART]),
    Setup = fun() ->
        %% Not announced, so only the check of `Other`'s reload can find it.
        ok = cart_version(1),
        whereis(beamtalk_node_monitor)
    end,
    {Monitor, 1} = at_limit(0, Setup, fun(Monitor) ->
        ok = gen_server:cast(Monitor, {peer_class_checked, Other, ?CART, Entry}),
        beamtalk_node_monitor:skew_count(Other)
    end),
    ok = await_skew(Other, 0),
    ?assertEqual(Monitor, whereis(beamtalk_node_monitor)),
    ok.

%% Room for the monitor itself only: no process for its subscriptions or its checks.
monitor_restart(Other) ->
    Subscribers = fun() ->
        [length(beamtalk_announcements:subscribers_of(E)) || E <- ['ClassLoaded', 'ClassRemoved']]
    end,
    Setup = fun() ->
        case whereis(beamtalk_node_monitor) of
            undefined -> ok;
            _ -> beamtalk_dist_shape_skew_tests:stop_monitor()
        end,
        %% The monitor is the only subscriber; the bus drops it on its 'DOWN'.
        beamtalk_test_wait:until(fun() -> Subscribers() =:= [0, 0] end)
    end,
    {ok, Refused} = at_limit(1, Setup, fun(_) ->
        ok = beamtalk_dist_shape_skew_tests:start_monitor(),
        Subscribers()
    end),
    ?assertEqual([0, 0], Refused),
    beamtalk_test_wait:until(fun() -> Subscribers() =:= [1, 1] end),
    ok = cart_version(2),
    beamtalk_announcements:system_announce('ClassLoaded', #{className => ?CART}),
    await_skew(Other, 1).

off_sender(Other) ->
    Actor = erpc:call(Other, ?MODULE, remote_actor, []),
    Setup = fun beamtalk_future:new/0,
    {Future, _} = at_limit(0, Setup, fun(Future) ->
        beamtalk_actor:async_send(Actor, stop, [], Future)
    end),
    ?assertThrow(
        {future_rejected, #beamtalk_error{
            kind = resource_error, details = #{reason := system_limit}
        }},
        beamtalk_future:await(Future)
    ),
    true = exit(Actor, kill),
    ok.

%% BT-6962. These run on this node, and it is the peer that is full. The tests above leave
%% the peer with version 2 of the cart; this node has version 1.
full_peer_on_connect(Peer) ->
    Test = self(),
    {ok, Sub} = beamtalk_announcements:subscribe(
        'NodeVersionSkew', Test, fun(Event) -> Test ! {version_skew, Event} end, false
    ),
    try
        %% The shape check and the version check.
        while_full(Peer, 2, fun() ->
            beamtalk_node_monitor ! {nodeup, Peer, []},
            %% A new connection's entry holds no result yet.
            ?assertEqual(0, beamtalk_node_monitor:skew_count(Peer))
        end),
        ok = await_skew(Peer, 1),
        %% Full is not old: both nodes run the same version.
        receive
            {version_skew, Event} -> error({unexpected, Event})
        after 0 -> ok
        end
    after
        beamtalk_announcements:unsubscribe(Sub)
    end.

full_peer_on_reload(Peer) ->
    ok = await_skew(Peer, 1),
    %% Not announced, so only the check of this node's reload can find it.
    ok = erpc:call(Peer, ?MODULE, class_version_1, []),
    while_full(Peer, 1, fun() ->
        beamtalk_announcements:system_announce('ClassLoaded', #{className => ?CART})
    end),
    await_skew(Peer, 0).

%% BT-6969: every request that needs a process on the peer: `{Title, Kind, Ask}`.
requests() ->
    Node = fun(Peer) -> #{?BT_CLASS_TAG_KEY => 'Node', name => Peer} end,
    Ref = fun(Peer) -> {registered, bt6969_no_such_name, Peer} end,
    Raised = fun(Fun) -> result(beamtalk_result:tryDo(Fun)) end,
    Supervisor = fun(Pid) -> {beamtalk_supervisor, 'Supervisor', supervisor, Pid} end,
    [
        {"its shape manifest", resource_error, fun(Peer, _) ->
            result(beamtalk_node:shapeManifest(Node(Peer)))
        end},
        {"its actors", resource_error, fun(Peer, _) ->
            result(beamtalk_node:actors(Node(Peer)))
        end},
        {"its supervision tree", resource_error, fun(Peer, _) ->
            beamtalk_process_navigation:on(Node(Peer))
        end},
        {"a named actor", resource_error, fun(Peer, _) ->
            beamtalk_actor_remote:remote_named(Peer, 'Actor', bt6969_no_such_name)
        end},
        {"its named actors", resource_error, fun(Peer, _) ->
            beamtalk_actor_remote:remote_all_registered(Peer)
        end},
        {"the actor behind a name", resource_error, fun(Peer, _) ->
            beamtalk_actor_send:resolve_proxy_or_error(Ref(Peer), increment)
        end},
        {"an unregistration", resource_error, fun(Peer, _) ->
            Raised(fun() ->
                beamtalk_actor_ffi:unregister(#beamtalk_object{
                    class = 'Actor', class_mod = beamtalk_actor, pid = Ref(Peer)
                })
            end)
        end},
        {"the liveness of a pid", resource_error, fun(_, Pid) ->
            beamtalk_pid:ask_alive(Pid, 'Pid', isAlive)
        end},
        {"the liveness of a supervisor", resource_error, fun(_, Pid) ->
            Raised(fun() -> beamtalk_supervisor:isAlive(Supervisor(Pid)) end)
        end},
        {"a supervisor's args", resource_error, fun(_, Pid) ->
            beamtalk_supervisor:args(Supervisor(Pid))
        end},
        %% The kind of any failed spawn.
        {"a new actor", instantiation_error, fun(Peer, _) ->
            beamtalk_actor_remote:remote_spawn(Peer, 'Bt6969NoSuchClass', undefined, 'spawnOn:')
        end}
    ].

result(#{isOk := false, errReason := #{error := Error}}) -> {error, Error};
result(#{isOk := true}) -> {ok, answered}.

full_peer_answer(Peer, Ask, Kind) ->
    Pid = erpc:call(Peer, erlang, whereis, [init]),
    Error = while_kept_full(Peer, fun() -> refusal(fun() -> Ask(Peer, Pid) end) end),
    ?assertMatch(#beamtalk_error{kind = Kind, details = #{reason := system_limit}}, Error),
    _ = Kind =:= resource_error andalso ?assertMatch(#{node := Peer}, Error#beamtalk_error.details),
    ok.

%% The peer has room for a moment when one of its processes ends, and answers: there is no
%% such name or class. Ask again then.
refusal(Ask) ->
    Answer = Ask(),
    case Answer of
        {error, #beamtalk_error{kind = Kind} = Error} ->
            case lists:member(Kind, [class_not_found, name_not_registered, no_such_process]) of
                true -> refusal(Ask);
                false -> Error
            end;
        {ok, _} ->
            refusal(Ask)
    end.

class_version_1() ->
    cart_version(1).

%% Run `Fun` while `Peer` has no free process slot, until the peer has refused `Checks` of
%% the processes that `Fun` makes this node start.
while_full(Peer, Checks, Fun) ->
    while_kept_full(Peer, fun() ->
        _ = erlang:trace_pattern({erpc, call, 5}, [{'_', [], [{exception_trace}]}], []),
        _ = erlang:trace(new_processes, true, [call]),
        try
            Fun(),
            await_refused(Checks, [])
        after
            _ = erlang:trace(all, false, [call]),
            _ = erlang:trace_pattern({erpc, call, 5}, false, [])
        end
    end).

while_kept_full(Peer, Fun) ->
    Keeper = erpc:call(Peer, ?MODULE, keep_full, []),
    beamtalk_test_wait:until(fun() ->
        beamtalk_call_failure:no_room(
            case beamtalk_call_failure:erpc(Peer, erlang, node, [], 1000) of
                {ok, _} -> none;
                {error, Error} -> Error
            end
        )
    end),
    try
        Fun()
    after
        Ref = monitor(process, Keeper),
        Keeper ! free,
        ?awaitMessage({'DOWN', Ref, process, _, _})
    end.

await_refused(0, _Seen) ->
    ok;
await_refused(Checks, Seen) ->
    receive
        {trace, Pid, exception_from, {erpc, call, 5}, {error, {erpc, system_limit}}} ->
            case lists:member(Pid, Seen) of
                true -> await_refused(Checks, Seen);
                false -> await_refused(Checks - 1, [Pid | Seen])
            end
    after 3000 -> error({not_refused, Checks})
    end.

%% Called on the peer: a process that takes each slot that comes free, until told to stop.
keep_full() ->
    spawn(fun() -> keep_full([]) end).

keep_full(Held) ->
    Taken = beamtalk_test_process_limit:take_all() ++ Held,
    receive
        free -> beamtalk_test_process_limit:free(Taken)
    after 10 -> keep_full(Taken)
    end.

remote_actor() ->
    {ok, Actor} = test_counter:start(0),
    Actor.

%% Make `Version` the registered version of the cart on this node, without announcing it.
cart_version(2) ->
    beamtalk_dist_shape_skew_tests:ensure_shape_version_stub(
        ?CART, shape_skew_peer_reload_cart, shape_skew_peer_reload_cart_v2_stub, 2
    );
cart_version(1) ->
    {ok, _, Selectors} = beamtalk_class_metadata:lookup_methods(?CART),
    {ok, Superclass} = beamtalk_class_metadata:lookup_superclass(?CART),
    {ok, IsAbstract} = beamtalk_class_metadata:lookup_is_abstract(?CART),
    _ = beamtalk_test_class_row:merge_identity(
        ?CART, bt@shape_skew_peer_reload_cart, Selectors, Superclass, IsAbstract
    ),
    ok.

await_skew(Other, N) ->
    beamtalk_test_wait:until(fun() -> beamtalk_node_monitor:skew_count(Other) =:= N end, 3000).

%%% Helpers

event() ->
    beamtalk_test_unique:atom("Bt6917Event").

forward() ->
    Self = self(),
    fun(#{value := Value}) -> Self ! {event, Value} end.

%% Room for two of the four workers (BT-6961).
hot_reload() ->
    Actors = beamtalk_hot_reload_tests,
    Reload = fun(Pids) ->
        beamtalk_hot_reload:trigger_code_change(Actors, Pids, {mark, new})
    end,
    Migrated = fun(Pids) ->
        [
            try
                gen_server:call(Pid, migrated, 300)
            catch
                exit:{timeout, _} -> suspended
            end
         || Pid <- Pids
        ]
    end,
    Setup = fun() ->
        [
            begin
                {ok, Pid} = gen_server:start(Actors, #{}, []),
                Pid
            end
         || _ <- lists:seq(1, 4)
        ]
    end,
    {Pids, {Answer, OldStates}} = at_limit(2, Setup, fun(Pids) ->
        Result =
            try
                Reload(Pids)
            catch
                Class:Reason -> {raised, Class, Reason}
            end,
        {Result, Migrated(Pids)}
    end),
    ?assertEqual([undefined, undefined, undefined, undefined], OldStates),
    {ok, 0, Failures} = Answer,
    ?assertEqual(Pids, [Pid || {Pid, _} <- beamtalk_hot_reload:failures_not_upgraded(Failures)]),
    [
        ?assertMatch(
            #beamtalk_error{kind = resource_error, details = #{reason := system_limit}}, Error
        )
     || {_, {not_upgraded, Error}} <- Failures
    ],
    ?assertEqual({ok, 4, []}, Reload(Pids)),
    ?assertEqual([new, new, new, new], Migrated(Pids)),
    lists:foreach(fun gen_server:stop/1, Pids),
    ok.

init(pool) ->
    {ok,
        {#{strategy => simple_one_for_one}, [
            #{id => worker, start => {?MODULE, start_worker, []}}
        ]}}.

start_worker() ->
    {ok, proc_lib:spawn_link(fun hold/0)}.

class(Prefix, Info, ClassMethods) ->
    Name = beamtalk_test_unique:atom(Prefix),
    {ok, Class} = beamtalk_class_registrar:register(Name, Info#{
        superclass => none, instance_methods => #{}, class_methods => ClassMethods
    }),
    {Name, Class}.

%% What `Fun(Arg)` did, as a fun that does it again, for an assertion after `at_limit/3`.
%% An error is wrapped as `on:do:` hands it to a Beamtalk handler.
outcome(Fun, Arg) ->
    try Fun(Arg) of
        Answer -> fun() -> Answer end
    catch
        error:Reason ->
            Wrapped = beamtalk_exception_handler:ensure_wrapped(Reason),
            fun() -> error(Wrapped) end
    end.

at_limit(Free, Setup, Fun) ->
    beamtalk_test_process_limit:at_limit(Free, Setup, Fun).

hold() ->
    receive
        never -> ok
    end.
