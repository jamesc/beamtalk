%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%% **DDD Context:** Object System Context

-module(beamtalk_class_send_fallback_tests).

-moduledoc """
A class method whose owner the memo does not know runs in the caller too (BT-6714).

The compiler publishes with a class the list of selectors that may need another process.
Without that list, or before the runtime is ready, the send works all the same.

The sends to a class that is still loading are in `beamtalk_class_load_window_tests`.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include("beamtalk.hrl").

-define(HELPER, beamtalk_class_dispatch_test_helper).
-define(READY_KEY, beamtalk_class_shadow_ready).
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
    with_class('BtFallbackPlain', none, methods(), fun(Name) ->
        ?assertEqual(unknown, beamtalk_class_dispatch:process_bound_selectors(Name)),
        runs_in_caller(Name)
    end).

inherited() ->
    with_class('BtFallbackRoot', none, methods(), fun(Root) ->
        with_class('BtFallbackLeaf', Root, #{}, fun runs_in_caller/1)
    end).

not_ready() ->
    with_class('BtFallbackEarly', none, methods(), fun(Name) ->
        true = beamtalk_class_shadow_flags:is_ready(),
        true = persistent_term:erase(?READY_KEY),
        try
            runs_in_caller(Name)
        after
            ok = beamtalk_class_shadow_flags:mark_ready()
        end
    end).

%% The timeout is for what a send waits for, never for the method. Each route is tried with
%% a memoised owner and without.
no_timeout() ->
    Slow = #{'testSleep:' => #{arity => 1}},
    Listed = (info(none, Slow))#{meta => #{process_bound_class_selectors => [new, 'new:']}},
    [
        with_class(Name, Info, fun(_) ->
            [
                ?assertEqual({Route, self()}, {Route, Send()})
             || {Route, Send} <- slow_sends(Name)
            ]
        end)
     || {Name, Info} <- [{'BtFallbackSlow', info(none, Slow)}, {'BtFallbackSlowListed', Listed}]
    ].

slow_sends(Name) ->
    Class = beamtalk_class_object:new(Name),
    Args = [50],
    [
        {class_literal, fun() ->
            beamtalk_class_dispatch:class_send(Name, 'testSleep:', Args, 10)
        end},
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
    with_class('BtFallbackFar', none, #{'testSleep:' => #{arity => 1}}, fun(Name) ->
        Send = [beamtalk_class_object:new(Name), 'testSleep:', [50], 10],
        Ran = rpc:call(Node, erpc, call, [node(), beamtalk_message_dispatch, send, Send]),
        ?assert(is_pid(Ran)),
        ?assertEqual(node(), node(Ran))
    end).

unknown_selector() ->
    with_class('BtFallbackUnknown', none, methods(), fun(Name) ->
        ?assertBtError(does_not_understand, Name, zzNope, send(Name, zzNope))
    end).

reload() ->
    Name = 'BtFallbackReload',
    Fun = fun(Version) -> fun(_Self) -> {Version, self()} end end,
    with_class(Name, none, #{}, fun(_) ->
        [
            begin
                ok = beamtalk_test_class_row:shadow_class_method(Name, version, Fun(V)),
                ?assertEqual({V, self()}, send(Name, version))
            end
         || V <- [v1, v2]
        ]
    end).

removed_class() ->
    Name = 'BtFallbackRemoved',
    Test = self(),
    Name = beamtalk_test_class:start(Name, info(none, #{})),
    ok = beamtalk_test_class_row:shadow_class_method(Name, tell, fun(_Self) -> Test ! ran end),
    ?assertEqual(ran, send(Name, tell)),
    ?awaitMessage(ran),
    beamtalk_test_class:stop(Name),
    ?assertBtError(class_not_found, send(Name, tell)),
    receive
        ran -> ?assert(false)
    after 0 -> ok
    end.

%%% ----------------------------------------------------------------------------

runs_in_caller(Name) ->
    ?assertEqual(self(), send(Name, testSelf)),
    ?assertEqual({?BT_CLASS_OBJECT_TAG, Name}, send(Name, testClassSelf)).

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
        Fun(Name)
    after
        beamtalk_test_class:stop(Name)
    end.
