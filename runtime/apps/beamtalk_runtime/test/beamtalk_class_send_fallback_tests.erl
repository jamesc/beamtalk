%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%% **DDD Context:** Object System Context

-module(beamtalk_class_send_fallback_tests).

-moduledoc """
A class method whose owner the memo does not know runs in the caller too (BT-6714).

The compiler publishes with a class the list of selectors that may need another process.
Without that list, or before the runtime is ready, the send used to be a call to the class's
process. Each test suspends that process, so a send that asked it would time out.

The sends to a class that is still loading are in `beamtalk_class_load_window_tests`, those
to one whose process was killed in `beamtalk_class_recovery_resolver_tests`.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include("beamtalk.hrl").

-define(HELPER, beamtalk_class_dispatch_test_helper).
-define(READY_KEY, beamtalk_class_shadow_ready).
%% Long enough to run a method, and shorter than EUnit's limit: a send that waits for the
%% suspended class fails by its own error.
-define(LIMIT, 1000).

setup() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    ok = beamtalk_test_boot:boot_real_stdlib('Integer'),
    ok.

fallback_test_() ->
    {setup, fun setup/0, fun(_) -> ok end, [
        {"without the published list a method runs in the caller", fun no_list/0},
        {"an inherited method without the published list runs in the caller", fun inherited/0},
        {"before the runtime is ready a method runs in the caller", fun not_ready/0},
        {"a method that takes longer than the send's timeout answers, on every route",
            fun no_timeout/0},
        {"a selector nobody defines is not understood", fun unknown_selector/0},
        {"a reload takes effect between two sends", fun reload/0},
        {"a removed class raises class_not_found, and runs nothing", fun removed_class/0}
    ]}.

no_list() ->
    with_class('BtFallbackPlain', none, methods(), fun(Name, Pid) ->
        ?assertEqual(unknown, beamtalk_class_dispatch:process_bound_selectors(Name)),
        suspended([Pid], fun() -> runs_in_caller(Name, Pid) end)
    end).

inherited() ->
    with_class('BtFallbackRoot', none, methods(), fun(Root, RootPid) ->
        with_class('BtFallbackLeaf', Root, #{}, fun(Leaf, LeafPid) ->
            suspended([RootPid, LeafPid], fun() -> runs_in_caller(Leaf, LeafPid) end)
        end)
    end).

not_ready() ->
    with_class('BtFallbackEarly', none, methods(), fun(Name, Pid) ->
        suspended([Pid], fun() ->
            true = beamtalk_class_shadow_flags:is_ready(),
            true = persistent_term:erase(?READY_KEY),
            try
                runs_in_caller(Name, Pid)
            after
                ok = beamtalk_class_shadow_flags:mark_ready()
            end
        end)
    end).

%% The timeout is for what a send waits for, never for the method. Each route is tried with
%% a memoised owner and without; the class answers nothing meanwhile.
no_timeout() ->
    Slow = #{'testSleep:' => #{arity => 1}},
    Listed = (info(none, Slow))#{meta => #{process_bound_class_selectors => [new, 'new:']}},
    [
        with_class(Name, Info, fun(_, Pid) ->
            suspended([Pid], fun() ->
                [
                    ?assertEqual({Route, self()}, {Route, Send()})
                 || {Route, Send} <- slow_sends(Name)
                ]
            end)
        end)
     || {Name, Info} <- [{'BtFallbackSlow', info(none, Slow)}, {'BtFallbackSlowListed', Listed}]
    ].

slow_sends(Name) ->
    Class = beamtalk_class_object:new(Name),
    Pid = beamtalk_class_registry:whereis_class(Name),
    Args = [50],
    [
        {class_literal, fun() ->
            beamtalk_class_dispatch:class_send(Name, 'testSleep:', Args, 10)
        end},
        {class_pid, fun() -> beamtalk_class_dispatch:class_send(Pid, 'testSleep:', Args, 10) end},
        %% `cls perform: #sel withArguments: args timeout: 10` compiles to this.
        {perform, fun() -> beamtalk_message_dispatch:send(Class, 'testSleep:', Args, 10) end},
        {perform_on_metaclass, fun() ->
            beamtalk_message_dispatch:send(
                beamtalk_class_object:new_meta(Name), 'testSleep:', Args, 10
            )
        end}
    ].

%% A send made by another node: it runs in the process that serves the call here.
no_timeout_from_another_node_test_() ->
    {timeout, 60,
        {setup,
            fun() ->
                ok = setup(),
                beamtalk_dist_test_helper:start_peer("bt6714_slow")
            end,
            fun({ok, Peer, _}) -> beamtalk_dist_test_helper:stop_peer(Peer) end, fun({ok, _, Node}) ->
                fun() -> sent_from(Node) end
            end}}.

sent_from(Node) ->
    with_class('BtFallbackFar', none, #{'testSleep:' => #{arity => 1}}, fun(Name, Pid) ->
        suspended([Pid], fun() ->
            Send = [beamtalk_class_object:new(Name), 'testSleep:', [50], 10],
            Ran = rpc:call(Node, erpc, call, [node(), beamtalk_message_dispatch, send, Send]),
            ?assert(is_pid(Ran)),
            ?assertEqual(node(), node(Ran)),
            ?assertNotEqual(Pid, Ran)
        end)
    end).

unknown_selector() ->
    with_class('BtFallbackUnknown', none, methods(), fun(Name, Pid) ->
        suspended([Pid], fun() ->
            ?assertBtError(does_not_understand, Name, zzNope, send(Pid, zzNope))
        end)
    end).

reload() ->
    Name = 'BtFallbackReload',
    Fun = fun(Version) -> fun(_Self) -> {Version, self()} end end,
    with_class(Name, none, #{}, fun(_, Pid) ->
        [
            begin
                ok = beamtalk_test_class_row:shadow_class_method(Name, version, Fun(V)),
                suspended([Pid], fun() ->
                    ?assertEqual({V, self()}, send(Pid, version)),
                    ?assertEqual({V, self()}, send(Name, version))
                end)
            end
         || V <- [v1, v2]
        ]
    end).

removed_class() ->
    Name = 'BtFallbackRemoved',
    Test = self(),
    Class = beamtalk_test_class:start(Name, info(none, #{})),
    ok = beamtalk_test_class_row:shadow_class_method(Name, tell, fun(_Self) -> Test ! ran end),
    ?assertEqual(ran, send(Class, tell)),
    ?awaitMessage(ran),
    %% A deliberate stop removes the class.
    beamtalk_test_class:stop_graceful(Class),
    ?assertBtError(class_not_found, send(Class, tell)),
    ?assertBtError(class_not_found, send(Name, tell)),
    receive
        ran -> ?assert(false)
    after 0 -> ok
    end.

%%% ----------------------------------------------------------------------------

runs_in_caller(Name, Pid) ->
    [
        begin
            ?assertEqual(self(), send(Class, testSelf)),
            ?assertEqual({?BT_CLASS_OBJECT_TAG, Name}, send(Class, testClassSelf))
        end
     || Class <- [Pid, Name]
    ].

send(Class, Selector) ->
    beamtalk_class_dispatch:class_send(Class, Selector, [], ?LIMIT).

methods() ->
    #{testSelf => #{arity => 0}, testClassSelf => #{arity => 0}}.

%% No `meta`, so no published list.
info(Superclass, Methods) ->
    #{superclass => Superclass, module => ?HELPER, class_methods => Methods}.

with_class(Name, Superclass, Methods, Fun) ->
    with_class(Name, info(Superclass, Methods), Fun).

with_class(Name, Info, Fun) ->
    Name = beamtalk_test_class:start(Name, Info),
    try
        Fun(Name, beamtalk_class_registry:whereis_class(Name))
    after
        beamtalk_test_class:stop(Name)
    end.

suspended(Pids, Fun) ->
    [ok = sys:suspend(P) || P <- Pids],
    try
        Fun()
    after
        [ok = sys:resume(P) || P <- Pids]
    end.
