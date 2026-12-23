%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_dist_class_ref_entry_tests).

%%% **DDD Context:** Runtime Context

-moduledoc """
Two-node EUnit tests for class objects that reach a node **without** crossing
the wire codec (BT-5274, ADR 0126 §5.1/§5.5).

`beamtalk_wire:decode/1` resolves a class object from another node to the
receiving node's class of the same name. A raw FFI result, an `rpc`/`erpc`
result or a raw message skips that walk. A class object is its name (ADR 0167 §2), so it
is this node's class of that name wherever it came from. A peer that runs an earlier
release still sends the older `{Tag, Name, Pid}` shape, with its own class pid: every peer
object here is of that shape (`older_class_object/2`), so the tests cover both.

1. **FFI:** an Erlang function that hands back a class object it got from the
   peer in a raw message answers, through the FFI boundary
   (`beamtalk_erlang_proxy`), this node's class.
2. **rpc:** `rpc:call/4` and `erpc:call/4` into the peer, through the same
   boundary, answer this node's class.
3. An `{ok, ClassObj}` answer becomes a `Result` holding this node's class.
4. For a class that is not registered here, either answers the name-only object, and a send
   to it raises `class_not_found`.
5. **Send:** a peer class object that was not normalised (nested in an FFI
   result) is resolved by name when it is sent a message, so the send runs
   against this node's class and never calls the peer's class process. A bare
   peer class pid handed to `class_send` is refused. Re-encoding such an object
   for the wire, and using it as a supervisor child, do not call the peer
   either.

6. **Metaclass (BT-5939, ADR 0158 D2):** a metaclass object from the peer, by the
   wire, a raw FFI result, an `rpc`/`erpc` result or a send, is this node's
   metaclass of the same class, and a send to it never calls the peer.

Every send test first suspends the peer's class process (`sys:suspend/1`): a
`gen_server:call` into it would block and time out, so a pass cannot come from
the peer answering, and the peer's empty message queue afterwards proves that
nothing was sent to it.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include("beamtalk.hrl").

-export([
    peer_class_by_raw_message/2,
    send_class_object/2,
    ok_class_object/1,
    older_class_object/2,
    peer_metaclass_by_raw_message/2,
    send_metaclass_object/2,
    ok_metaclass_object/1
]).

-define(HELPER, beamtalk_class_dispatch_test_helper).

%% A send that wrongly goes to the suspended peer class process fails with a
%% timeout after this long instead of hanging for the default 60 s.
-define(SEND_TIMEOUT_MS, 2000).

setup() ->
    {ok, Peer, PeerNode} = beamtalk_dist_test_helper:start_peer("bt5274_class_ref"),
    {ok, _Started} = beamtalk_test_boot:start_app(beamtalk_runtime),
    ok = beamtalk_test_boot:boot_real_stdlib('Integer'),
    {Peer, PeerNode}.

cleanup({Peer, _PeerNode}) ->
    beamtalk_dist_test_helper:stop_peer(Peer).

class_ref_entry_test_() ->
    {timeout, 120,
        {setup, fun setup/0, fun cleanup/1, fun({_Peer, PeerNode}) ->
            [
                {"FFI: a peer class object from a raw message is this node's class", fun() ->
                    with_classes(PeerNode, fun ffi_raw_message_is_local/3)
                end},
                {"rpc: rpc:call into the peer answers this node's class", fun() ->
                    with_classes(PeerNode, fun rpc_call_is_local/3)
                end},
                {"rpc: erpc:call into the peer answers this node's class", fun() ->
                    with_classes(PeerNode, fun erpc_call_is_local/3)
                end},
                {"rpc: an {ok, ClassObj} answer is a Result of this node's class", fun() ->
                    with_classes(PeerNode, fun erpc_ok_result_is_local/3)
                end},
                {"FFI and rpc: a class not registered here is class_not_found", fun() ->
                    peer_only_class_is_class_not_found(PeerNode)
                end},
                {"send: a nested peer class object runs on this node's class", fun() ->
                    with_classes(PeerNode, fun nested_peer_ref_send_is_local/3)
                end},
                {"send: a peer-only class object is class_not_found, not a remote call", fun() ->
                    peer_only_class_send_is_class_not_found(PeerNode)
                end},
                {"send: a bare peer class pid is refused, not called", fun() ->
                    with_classes(PeerNode, fun bare_peer_pid_is_refused/3)
                end},
                {"wire: re-encoding a peer class object does not call the peer", fun() ->
                    with_classes(PeerNode, fun reencode_peer_ref_is_by_tag/3)
                end},
                {"supervisor: a peer child class is this node's class", fun() ->
                    with_classes(PeerNode, fun supervisor_child_peer_ref_is_local/3)
                end},
                {"metaclass wire: the peer encodes it by name, this node decodes its own", fun() ->
                    with_classes(PeerNode, fun metaclass_wire_is_local/3)
                end},
                {"metaclass FFI: a peer metaclass from a raw message is this node's", fun() ->
                    with_classes(PeerNode, fun metaclass_ffi_raw_message_is_local/3)
                end},
                {"metaclass rpc: erpc:call into the peer answers this node's metaclass", fun() ->
                    with_classes(PeerNode, fun metaclass_erpc_is_local/3)
                end},
                {"metaclass wire: a class the receiver lacks is class_not_found", fun() ->
                    peer_only_metaclass_is_class_not_found(PeerNode)
                end},
                {"metaclass send: a nested peer metaclass runs on this node's class", fun() ->
                    with_classes(PeerNode, fun nested_peer_metaclass_send_is_local/3)
                end}
            ]
        end}}.

%%====================================================================
%% Fixture
%%====================================================================

class_info() ->
    #{
        superclass => none,
        module => ?HELPER,
        class_methods => #{testClassSelf => #{arity => 0}},
        meta => #{process_bound_class_selectors => [new, spawn]}
    }.

%% The same class registered on this node and on the peer, each with its own
%% class process.
with_classes(PeerNode, Test) ->
    Name = beamtalk_test_unique:atom("BT5274Class"),
    LocalPid = beamtalk_test_class:start(Name, class_info()),
    {ok, PeerPid} = rpc:call(PeerNode, beamtalk_object_class, start, [Name, class_info()]),
    try
        ?assertEqual(PeerNode, node(PeerPid)),
        Test(Name, LocalPid, PeerPid)
    after
        beamtalk_test_class:stop(LocalPid),
        rpc:call(PeerNode, gen_server, stop, [PeerPid])
    end.

%% A class registered on the peer only.
with_peer_only_class(PeerNode, Test) ->
    Name = beamtalk_test_unique:atom("BT5274PeerOnly"),
    {ok, PeerPid} = rpc:call(PeerNode, beamtalk_object_class, start, [Name, class_info()]),
    try
        ?assertEqual(undefined, beamtalk_class_registry:whereis_class(Name)),
        Test(Name, PeerPid)
    after
        rpc:call(PeerNode, gen_server, stop, [PeerPid])
    end.

peer_class_object(Name, PeerPid) ->
    {?BT_CLASS_OBJECT_TAG, Name, PeerPid}.

peer_metaclass_object(Name, PeerPid) ->
    {?BT_METACLASS_OBJECT_TAG, Name, PeerPid}.

-doc "Runs on the peer: the class object an earlier release built there for `Name`.".
-spec older_class_object(atom(), atom()) -> tuple().
older_class_object(Tag, Name) ->
    {Tag, Name, beamtalk_class_registry:whereis_class(Name)}.

%% Run `Fun` with the peer's class process suspended, then check that nothing
%% was sent to it.
with_peer_suspended(PeerPid, Fun) ->
    PeerNode = node(PeerPid),
    ok = rpc:call(PeerNode, sys, suspend, [PeerPid]),
    try
        Fun(),
        ?assertEqual(
            {message_queue_len, 0},
            rpc:call(PeerNode, erlang, process_info, [PeerPid, message_queue_len])
        )
    after
        ok = rpc:call(PeerNode, sys, resume, [PeerPid])
    end.

-doc """
The raw-FFI shape: an Erlang function that receives a class object from the
peer in a plain message (no wire codec) and returns it.
""".
-spec peer_class_by_raw_message(node(), atom()) -> term().
peer_class_by_raw_message(PeerNode, Name) ->
    Pid = spawn(PeerNode, ?MODULE, send_class_object, [self(), Name]),
    receive
        {class_object, Pid, Obj} -> Obj
    after 10000 -> erlang:error(peer_class_object_timeout)
    end.

-doc "Runs on the peer: send that node's class object for `Name` to `To`.".
-spec send_class_object(pid(), atom()) -> term().
send_class_object(To, Name) ->
    To ! {class_object, self(), older_class_object(?BT_CLASS_OBJECT_TAG, Name)}.

-doc "Runs on the peer: `{ok, ClassObj}` for that node's class `Name`.".
-spec ok_class_object(atom()) -> {ok, term()}.
ok_class_object(Name) ->
    {ok, older_class_object(?BT_CLASS_OBJECT_TAG, Name)}.

%% What an inline `(Erlang Module) fn: …` FFI send runs (stock-mode module).
ffi(Module, Fun, Args) ->
    beamtalk_erlang_proxy:direct_call(Module, Fun, Args, stock).

assert_local_class(Name, LocalPid, Obj) ->
    ?assertEqual({?BT_CLASS_OBJECT_TAG, Name}, Obj),
    ?assertEqual(LocalPid, beamtalk_class_registry:whereis_class(Name)),
    ?assertEqual(beamtalk_class_registry:resolve_class_object(Name), Obj).

%% `Obj` is this node's metaclass of `Name` (BT-5939).
assert_local_metaclass(Name, LocalPid, Obj) ->
    ?assertEqual({?BT_METACLASS_OBJECT_TAG, Name}, Obj),
    ?assertEqual(LocalPid, beamtalk_class_registry:whereis_class(Name)).

%%====================================================================
%% 1-3. FFI and rpc results
%%====================================================================

ffi_raw_message_is_local(Name, LocalPid, PeerPid) ->
    %% The raw message really carries the peer's pid.
    Raw = peer_class_by_raw_message(node(PeerPid), Name),
    ?assertEqual(PeerPid, element(3, Raw)),
    assert_local_class(
        Name, LocalPid, ffi(?MODULE, peer_class_by_raw_message, [node(PeerPid), Name])
    ).

rpc_call_is_local(Name, LocalPid, PeerPid) ->
    Args = [node(PeerPid), ?MODULE, older_class_object, [?BT_CLASS_OBJECT_TAG, Name]],
    ?assertEqual(PeerPid, element(3, apply(rpc, call, Args))),
    assert_local_class(Name, LocalPid, ffi(rpc, call, Args)).

erpc_call_is_local(Name, LocalPid, PeerPid) ->
    Args = [node(PeerPid), ?MODULE, older_class_object, [?BT_CLASS_OBJECT_TAG, Name]],
    ?assertEqual(PeerPid, element(3, apply(erpc, call, Args))),
    assert_local_class(Name, LocalPid, ffi(erpc, call, Args)).

erpc_ok_result_is_local(Name, LocalPid, PeerPid) ->
    Args = [node(PeerPid), ?MODULE, ok_class_object, [Name]],
    {ok, Raw} = apply(erpc, call, Args),
    ?assertEqual(PeerPid, element(3, Raw)),
    Result = ffi(erpc, call, Args),
    ?assertMatch(#{'isOk' := true}, Result),
    assert_local_class(Name, LocalPid, maps:get('okValue', Result)).

peer_only_class_is_class_not_found(PeerNode) ->
    with_peer_only_class(PeerNode, fun(Name, PeerPid) ->
        lists:foreach(
            fun(Obj) ->
                ?assertEqual({?BT_CLASS_OBJECT_TAG, Name}, Obj),
                ?assertBtError(
                    class_not_found,
                    Name,
                    testClassSelf,
                    beamtalk_message_dispatch:send(Obj, testClassSelf, [])
                )
            end,
            [
                ffi(?MODULE, peer_class_by_raw_message, [PeerNode, Name]),
                ffi(erpc, call, [
                    PeerNode, ?MODULE, older_class_object, [?BT_CLASS_OBJECT_TAG, Name]
                ])
            ]
        ),
        %% A supervisor child: the error names the `supervisionSpec` send.
        ?assertBtError(
            class_not_found,
            Name,
            supervisionSpec,
            beamtalk_supervisor_spec:build_child_spec(peer_class_object(Name, PeerPid), static)
        ),
        ?assertBtError(
            class_not_found,
            Name,
            beamtalk_supervisor_spec:spec_to_otp(
                supervision_spec(peer_class_object(Name, PeerPid)), static
            )
        ),
        %% A DynamicSupervisor `childClass` keeps its init-config contract: an
        %% exit with the structured error, which `supervisor_start_failed` reports.
        ?assertExit(
            #beamtalk_error{kind = class_not_found, class = Name},
            beamtalk_supervisor_init_config:child_class_entry(
                sup, peer_class_object(Name, PeerPid)
            )
        )
    end).

%%====================================================================
%% 4. Sends never call a peer's class process
%%====================================================================

nested_peer_ref_send_is_local(Name, LocalPid, PeerPid) ->
    %% Nested in a returned list, the FFI boundary (shallow) leaves the peer's
    %% pid in place; the send resolves it.
    [PeerRef] = ffi(lists, reverse, [[peer_class_object(Name, PeerPid)]]),
    ?assertEqual(PeerPid, element(3, PeerRef)),
    with_peer_suspended(PeerPid, fun() ->
        %% `testClassSelf` answers the receiver the class method ran with.
        assert_local_class(
            Name,
            LocalPid,
            beamtalk_message_dispatch:send(PeerRef, testClassSelf, [], ?SEND_TIMEOUT_MS)
        ),
        assert_local_class(
            Name, LocalPid, beamtalk_message_dispatch:send(PeerRef, testClassSelf, [])
        )
    end).

peer_only_class_send_is_class_not_found(PeerNode) ->
    with_peer_only_class(PeerNode, fun(Name, PeerPid) ->
        PeerRef = peer_class_object(Name, PeerPid),
        with_peer_suspended(PeerPid, fun() ->
            ?assertBtError(
                class_not_found,
                Name,
                testClassSelf,
                beamtalk_message_dispatch:send(PeerRef, testClassSelf, [], ?SEND_TIMEOUT_MS)
            )
        end)
    end).

bare_peer_pid_is_refused(_Name, _LocalPid, PeerPid) ->
    with_peer_suspended(PeerPid, fun() ->
        ?assertBtError(
            class_not_found,
            unknown,
            testClassSelf,
            beamtalk_class_dispatch:class_send(PeerPid, testClassSelf, [], ?SEND_TIMEOUT_MS)
        )
    end).

reencode_peer_ref_is_by_tag(Name, _LocalPid, PeerPid) ->
    %% Nested in a list, so the FFI boundary leaves the peer's pid in place.
    [PeerRef] = ffi(lists, reverse, [[peer_class_object(Name, PeerPid)]]),
    with_peer_suspended(PeerPid, fun() ->
        ?assertEqual({ok, {?BT_CLASS_REF_TAG, Name}}, beamtalk_wire:encode(PeerRef))
    end).

supervisor_child_peer_ref_is_local(Name, LocalPid, PeerPid) ->
    PeerRef = peer_class_object(Name, PeerPid),
    with_peer_suspended(PeerPid, fun() ->
        %% The child's module and class are this node's.
        ?assertEqual(
            {Name, ?HELPER}, beamtalk_supervisor_init_config:child_class_entry(sup, PeerRef)
        ),
        %% The `supervisionSpec` send reaches this node's class, which does
        %% not define it, rather than the (suspended) peer's.
        ?assertBtError(
            does_not_understand,
            Name,
            supervisionSpec,
            beamtalk_supervisor_spec:build_child_spec(PeerRef, static)
        ),
        ?assert(is_process_alive(LocalPid)),
        %% A `SupervisionSpec` whose `start` names the peer's class: the child
        %% spec is built against this node's class, never asking the peer.
        ?assertMatch(
            #{id := 1}, beamtalk_supervisor_spec:spec_to_otp(supervision_spec(PeerRef), static)
        )
    end).

%% The Erlang shape of a `SupervisionSpec` whose `start` is
%% `#[ChildClass, #spawn, #()]`.
supervision_spec(ChildClass) ->
    #{
        id => 1,
        start => #{
            ?BT_CLASS_TAG_KEY => 'Array',
            data => #{0 => ChildClass, 1 => spawn, 2 => []}
        },
        restart => permanent,
        shutdown => 5000,
        type => worker
    }.

%%====================================================================
%% 6. Metaclass objects (BT-5939)
%%====================================================================

%% Runs on the peer: this node's metaclass object for the class `Name`.
-spec peer_metaclass_by_raw_message(node(), atom()) -> term().
peer_metaclass_by_raw_message(PeerNode, Name) ->
    Pid = spawn(PeerNode, ?MODULE, send_metaclass_object, [self(), Name]),
    receive
        {metaclass_object, Pid, Obj} -> Obj
    after 10000 -> erlang:error(peer_metaclass_object_timeout)
    end.

-spec send_metaclass_object(pid(), atom()) -> term().
send_metaclass_object(To, Name) ->
    To !
        {metaclass_object, self(), older_class_object(?BT_METACLASS_OBJECT_TAG, Name)}.

-spec ok_metaclass_object(atom()) -> {ok, term()}.
ok_metaclass_object(Name) ->
    {ok, older_class_object(?BT_METACLASS_OBJECT_TAG, Name)}.

metaclass_wire_is_local(Name, LocalPid, PeerPid) ->
    PeerNode = node(PeerPid),
    %% The peer's metaclass object carries the peer's pid ...
    PeerMeta = rpc:call(PeerNode, ?MODULE, ok_metaclass_object, [Name]),
    ?assertMatch({ok, {?BT_METACLASS_OBJECT_TAG, Name, PeerPid}}, PeerMeta),
    %% ... and crosses the wire by name, never by pid.
    {ok, Meta} = PeerMeta,
    ?assertEqual(
        {ok, {?BT_METACLASS_REF_TAG, Name}}, rpc:call(PeerNode, beamtalk_wire, encode, [Meta])
    ),
    {ok, Wire} = beamtalk_wire:encode(Meta),
    ?assertEqual({?BT_METACLASS_REF_TAG, Name}, Wire),
    %% The receiver resolves it to its own metaclass.
    {ok, Decoded} = beamtalk_wire:decode(Wire),
    assert_local_metaclass(Name, LocalPid, Decoded),
    %% Nested in a container, decode resolves it too.
    {ok, [Nested]} = beamtalk_wire:decode([Wire]),
    assert_local_metaclass(Name, LocalPid, Nested).

metaclass_ffi_raw_message_is_local(Name, LocalPid, PeerPid) ->
    Raw = peer_metaclass_by_raw_message(node(PeerPid), Name),
    ?assertEqual(PeerPid, element(3, Raw)),
    assert_local_metaclass(
        Name, LocalPid, ffi(?MODULE, peer_metaclass_by_raw_message, [node(PeerPid), Name])
    ).

metaclass_erpc_is_local(Name, LocalPid, PeerPid) ->
    Args = [node(PeerPid), ?MODULE, ok_metaclass_object, [Name]],
    {ok, Raw} = apply(erpc, call, Args),
    ?assertEqual(PeerPid, element(3, Raw)),
    Result = ffi(erpc, call, Args),
    ?assertMatch(#{'isOk' := true}, Result),
    assert_local_metaclass(Name, LocalPid, maps:get('okValue', Result)).

peer_only_metaclass_is_class_not_found(PeerNode) ->
    with_peer_only_class(PeerNode, fun(Name, PeerPid) ->
        ?assertEqual(
            {error, class_not_found},
            case beamtalk_wire:decode({?BT_METACLASS_REF_TAG, Name}) of
                {error, #beamtalk_error{kind = Kind, class = Name}} -> {error, Kind};
                Other -> Other
            end
        ),
        Meta = ffi(?MODULE, peer_metaclass_by_raw_message, [PeerNode, Name]),
        ?assertEqual({?BT_METACLASS_OBJECT_TAG, Name}, Meta),
        ?assertBtError(
            class_not_found, Name, name, beamtalk_message_dispatch:send(Meta, name, [])
        ),
        _ = PeerPid,
        ok
    end).

nested_peer_metaclass_send_is_local(Name, _LocalPid, PeerPid) ->
    %% Nested in a returned list the FFI boundary (shallow) leaves the peer's pid
    %% in place; the send resolves the metaclass by name first.
    [PeerRef] = ffi(lists, reverse, [[peer_metaclass_object(Name, PeerPid)]]),
    ?assertEqual(PeerPid, element(3, PeerRef)),
    with_peer_suspended(PeerPid, fun() ->
        %% `name` of a metaclass is the class-side name (`'Foo class'`).
        ?assertEqual(
            beamtalk_class_registry:class_object_tag(Name),
            beamtalk_message_dispatch:send(PeerRef, name, [])
        ),
        %% The answer is what this node's own metaclass answers, so the send
        %% never reached the (suspended) peer.
        LocalMeta = beamtalk_class_object:new_meta(Name),
        ?assertEqual(
            beamtalk_message_dispatch:send(LocalMeta, class, []),
            beamtalk_message_dispatch:send(PeerRef, class, [])
        ),
        ?assertEqual(
            beamtalk_message_dispatch:send(LocalMeta, class, []),
            beamtalk_message_dispatch:send(PeerRef, class, [])
        )
    end).
