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
release still answers the older `{Tag, Name, Pid}` shape, with a pid of its own, which the FFI
boundary rewrites: the FFI and rpc tests use a peer of that kind (`older_class_object/2`).

1. **FFI:** an Erlang function that hands back a class object it got from the
   peer in a raw message answers, through the FFI boundary
   (`beamtalk_erlang_proxy`), this node's class.
2. **rpc:** `rpc:call/4` and `erpc:call/4` into the peer, through the same
   boundary, answer this node's class.
3. An `{ok, ClassObj}` answer becomes a `Result` holding this node's class.
4. For a class that is not registered here, either answers the name-only object, and a send
   to it raises `class_not_found`.
5. **Send:** a peer class object nested in an FFI result is resolved by name when it is
   sent a message, so the send runs against this node's class. So does using it as a
   supervisor child.

6. **Metaclass (BT-5939, ADR 0158 D2):** a metaclass object from the peer, by the
   wire, a raw FFI result, an `rpc`/`erpc` result or a send, is this node's
   metaclass of the same class.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include("beamtalk.hrl").

-export([
    peer_class_by_raw_message/2,
    send_class_object/2,
    ok_class_object/1,
    older_class_object/2,
    nested_object/2,
    peer_metaclass_by_raw_message/2,
    send_metaclass_object/2,
    ok_metaclass_object/1
]).

-define(HELPER, beamtalk_class_dispatch_test_helper).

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
                    with_classes(PeerNode, fun ffi_raw_message_is_local/2)
                end},
                {"rpc: rpc:call into the peer answers this node's class", fun() ->
                    with_classes(PeerNode, fun rpc_call_is_local/2)
                end},
                {"rpc: erpc:call into the peer answers this node's class", fun() ->
                    with_classes(PeerNode, fun erpc_call_is_local/2)
                end},
                {"rpc: an {ok, ClassObj} answer is a Result of this node's class", fun() ->
                    with_classes(PeerNode, fun erpc_ok_result_is_local/2)
                end},
                {"FFI and rpc: a class not registered here is class_not_found", fun() ->
                    peer_only_class_is_class_not_found(PeerNode)
                end},
                {"send: a nested peer class object runs on this node's class", fun() ->
                    with_classes(PeerNode, fun nested_peer_ref_send_is_local/2)
                end},
                {"send: a peer-only class object is class_not_found, not a remote call", fun() ->
                    peer_only_class_send_is_class_not_found(PeerNode)
                end},
                {"wire: a peer class object is encoded by its name", fun() ->
                    with_classes(PeerNode, fun reencode_peer_ref_is_by_tag/2)
                end},
                {"supervisor: a peer child class is this node's class", fun() ->
                    with_classes(PeerNode, fun supervisor_child_peer_ref_is_local/2)
                end},
                {"metaclass wire: the peer encodes it by name, this node decodes its own", fun() ->
                    with_classes(PeerNode, fun metaclass_wire_is_local/2)
                end},
                {"metaclass FFI: a peer metaclass from a raw message is this node's", fun() ->
                    with_classes(PeerNode, fun metaclass_ffi_raw_message_is_local/2)
                end},
                {"metaclass rpc: erpc:call into the peer answers this node's metaclass", fun() ->
                    with_classes(PeerNode, fun metaclass_erpc_is_local/2)
                end},
                {"metaclass wire: a class the receiver lacks is class_not_found", fun() ->
                    peer_only_metaclass_is_class_not_found(PeerNode)
                end},
                {"metaclass send: a nested peer metaclass runs on this node's class", fun() ->
                    with_classes(PeerNode, fun nested_peer_metaclass_send_is_local/2)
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

%% The same class on this node and on the peer.
with_classes(PeerNode, Test) ->
    Name = beamtalk_test_unique:atom("BT5274Class"),
    Name = beamtalk_test_class:start(Name, class_info()),
    {ok, Name} = rpc:call(PeerNode, beamtalk_object_class, start, [Name, class_info()]),
    try
        Test(Name, PeerNode)
    after
        beamtalk_test_class:stop(Name),
        rpc:call(PeerNode, beamtalk_class_registrar, remove, [Name])
    end.

%% A class registered on the peer only.
with_peer_only_class(PeerNode, Test) ->
    Name = beamtalk_test_unique:atom("BT5274PeerOnly"),
    {ok, Name} = rpc:call(PeerNode, beamtalk_object_class, start, [Name, class_info()]),
    try
        ?assertNot(beamtalk_class_registry:class_exists(Name)),
        Test(Name)
    after
        rpc:call(PeerNode, beamtalk_class_registrar, remove, [Name])
    end.

-doc "Runs on the peer: `[ClassObj]`, that node's class object for `Name`, nested.".
-spec nested_object(fun((atom()) -> tuple()), atom()) -> [tuple()].
nested_object(New, Name) ->
    [New(Name)].

%% The peer's own object for `Name`, nested in a list, as an FFI result brings it here.
peer_object(PeerNode, New, Name) ->
    [Obj] = ffi(erpc, call, [PeerNode, ?MODULE, nested_object, [New, Name]]),
    Obj.

peer_class_object(Name, PeerNode) ->
    peer_object(PeerNode, fun beamtalk_class_object:new/1, Name).

peer_metaclass_object(Name, PeerNode) ->
    peer_object(PeerNode, fun beamtalk_class_object:new_meta/1, Name).

-doc "Runs on the peer: the class object an earlier release built there for `Name`.".
-spec older_class_object(atom(), atom()) -> tuple().
older_class_object(Tag, Name) ->
    {Tag, Name, whereis(init)}.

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

assert_local_class(Name, Obj) ->
    ?assertEqual({?BT_CLASS_OBJECT_TAG, Name}, Obj),
    ?assertEqual(beamtalk_class_registry:resolve_class_object(Name), Obj).

%% `Obj` is this node's metaclass of `Name` (BT-5939).
assert_local_metaclass(Name, Obj) ->
    ?assertEqual({?BT_METACLASS_OBJECT_TAG, Name}, Obj).

%%====================================================================
%% 1-3. FFI and rpc results
%%====================================================================

ffi_raw_message_is_local(Name, PeerNode) ->
    %% The raw message really carries a pid of the peer.
    Raw = peer_class_by_raw_message(PeerNode, Name),
    ?assertEqual(PeerNode, node(element(3, Raw))),
    assert_local_class(
        Name, ffi(?MODULE, peer_class_by_raw_message, [PeerNode, Name])
    ).

rpc_call_is_local(Name, PeerNode) ->
    Args = [PeerNode, ?MODULE, older_class_object, [?BT_CLASS_OBJECT_TAG, Name]],
    ?assertEqual(PeerNode, node(element(3, apply(rpc, call, Args)))),
    assert_local_class(Name, ffi(rpc, call, Args)).

erpc_call_is_local(Name, PeerNode) ->
    Args = [PeerNode, ?MODULE, older_class_object, [?BT_CLASS_OBJECT_TAG, Name]],
    ?assertEqual(PeerNode, node(element(3, apply(erpc, call, Args)))),
    assert_local_class(Name, ffi(erpc, call, Args)).

erpc_ok_result_is_local(Name, PeerNode) ->
    Args = [PeerNode, ?MODULE, ok_class_object, [Name]],
    {ok, Raw} = apply(erpc, call, Args),
    ?assertEqual(PeerNode, node(element(3, Raw))),
    Result = ffi(erpc, call, Args),
    ?assertMatch(#{'isOk' := true}, Result),
    assert_local_class(Name, maps:get('okValue', Result)).

peer_only_class_is_class_not_found(PeerNode) ->
    with_peer_only_class(PeerNode, fun(Name) ->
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
            beamtalk_supervisor_spec:build_child_spec(peer_class_object(Name, PeerNode), static)
        ),
        ?assertBtError(
            class_not_found,
            Name,
            beamtalk_supervisor_spec:spec_to_otp(
                supervision_spec(peer_class_object(Name, PeerNode)), static
            )
        ),
        %% A DynamicSupervisor `childClass` keeps its init-config contract: an
        %% exit with the structured error, which `supervisor_start_failed` reports.
        ?assertExit(
            #beamtalk_error{kind = class_not_found, class = Name},
            beamtalk_supervisor_init_config:child_class_entry(
                sup, peer_class_object(Name, PeerNode)
            )
        )
    end).

%%====================================================================
%% 4. Sends never call a peer's class process
%%====================================================================

nested_peer_ref_send_is_local(Name, PeerNode) ->
    PeerRef = peer_class_object(Name, PeerNode),
    %% `testClassSelf` answers the receiver the class method ran with.
    assert_local_class(
        Name,
        beamtalk_message_dispatch:send(PeerRef, testClassSelf, [])
    ),
    assert_local_class(
        Name, beamtalk_message_dispatch:send(PeerRef, testClassSelf, [])
    ).

peer_only_class_send_is_class_not_found(PeerNode) ->
    with_peer_only_class(PeerNode, fun(Name) ->
        PeerRef = peer_class_object(Name, PeerNode),
        ?assertBtError(
            class_not_found,
            Name,
            testClassSelf,
            beamtalk_message_dispatch:send(PeerRef, testClassSelf, [])
        )
    end).

reencode_peer_ref_is_by_tag(Name, PeerNode) ->
    PeerRef = peer_class_object(Name, PeerNode),
    ?assertEqual({ok, {?BT_CLASS_REF_TAG, Name}}, beamtalk_wire:encode(PeerRef)).

supervisor_child_peer_ref_is_local(Name, PeerNode) ->
    PeerRef = peer_class_object(Name, PeerNode),
    %% The child's module and class are this node's.
    ?assertEqual(
        {Name, ?HELPER}, beamtalk_supervisor_init_config:child_class_entry(sup, PeerRef)
    ),
    %% The `supervisionSpec` send reaches this node's class, which does
    %% not define it, rather than the peer's.
    ?assertBtError(
        does_not_understand,
        Name,
        supervisionSpec,
        beamtalk_supervisor_spec:build_child_spec(PeerRef, static)
    ),
    %% A `SupervisionSpec` whose `start` names the peer's class: the child
    %% spec is built against this node's class.
    ?assertMatch(
        #{id := 1}, beamtalk_supervisor_spec:spec_to_otp(supervision_spec(PeerRef), static)
    ).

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

metaclass_wire_is_local(Name, PeerNode) ->
    %% The peer's metaclass object crosses the wire by name, never by pid.
    Meta = peer_metaclass_object(Name, PeerNode),
    ?assertEqual(
        {ok, {?BT_METACLASS_REF_TAG, Name}}, rpc:call(PeerNode, beamtalk_wire, encode, [Meta])
    ),
    {ok, Wire} = beamtalk_wire:encode(Meta),
    ?assertEqual({?BT_METACLASS_REF_TAG, Name}, Wire),
    %% The receiver resolves it to its own metaclass.
    {ok, Decoded} = beamtalk_wire:decode(Wire),
    assert_local_metaclass(Name, Decoded),
    %% Nested in a container, decode resolves it too.
    {ok, [Nested]} = beamtalk_wire:decode([Wire]),
    assert_local_metaclass(Name, Nested).

metaclass_ffi_raw_message_is_local(Name, PeerNode) ->
    Raw = peer_metaclass_by_raw_message(PeerNode, Name),
    ?assertEqual(PeerNode, node(element(3, Raw))),
    assert_local_metaclass(
        Name, ffi(?MODULE, peer_metaclass_by_raw_message, [PeerNode, Name])
    ).

metaclass_erpc_is_local(Name, PeerNode) ->
    Args = [PeerNode, ?MODULE, ok_metaclass_object, [Name]],
    {ok, Raw} = apply(erpc, call, Args),
    ?assertEqual(PeerNode, node(element(3, Raw))),
    Result = ffi(erpc, call, Args),
    ?assertMatch(#{'isOk' := true}, Result),
    assert_local_metaclass(Name, maps:get('okValue', Result)).

peer_only_metaclass_is_class_not_found(PeerNode) ->
    with_peer_only_class(PeerNode, fun(Name) ->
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
        )
    end).

nested_peer_metaclass_send_is_local(Name, PeerNode) ->
    PeerRef = peer_metaclass_object(Name, PeerNode),
    %% `name` of a metaclass is the class-side name (`'Foo class'`).
    ?assertEqual(
        beamtalk_class_registry:class_object_tag(Name),
        beamtalk_message_dispatch:send(PeerRef, name, [])
    ),
    %% The answer is what this node's own metaclass answers, so the send
    %% never reached the peer.
    LocalMeta = beamtalk_class_object:new_meta(Name),
    ?assertEqual(
        beamtalk_message_dispatch:send(LocalMeta, class, []),
        beamtalk_message_dispatch:send(PeerRef, class, [])
    ),
    ?assertEqual(
        beamtalk_message_dispatch:send(LocalMeta, class, []),
        beamtalk_message_dispatch:send(PeerRef, class, [])
    ).
