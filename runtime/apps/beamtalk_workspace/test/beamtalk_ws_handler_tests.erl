%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_ws_handler_tests).

-moduledoc """
Tests for beamtalk_ws_handler WebSocket push behaviour.

Drives the Cowboy WebSocket callbacks (`init/2`, `websocket_init/1`,
`websocket_handle/2`, `websocket_info/2`, `terminate/3`) directly.
These live in this module, the `_tests` companion of `beamtalk_ws_handler`.
""".
-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include("beamtalk_ws_state.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%%% ===========================================================================
%%% methods op: list_class_methods_for_ws/1
%%% ===========================================================================

methods_op_unknown_class_returns_empty_list_test() ->
    %% An atom that has never been registered returns []
    Result = beamtalk_repl_ops_dev:list_class_methods_for_ws(<<"NonExistentClass12345">>),
    ?assertEqual([], Result).

methods_op_empty_class_name_returns_empty_list_test() ->
    Result = beamtalk_repl_ops_dev:list_class_methods_for_ws(<<"">>),
    ?assertEqual([], Result).

methods_op_known_class_returns_instance_and_class_methods_test() ->
    beamtalk_test_boot:registry(),
    ClassName = 'BT1026TestClass',
    RegName = beamtalk_class_registry:registry_name(ClassName),
    %% Clean up any leftover registration from a previous test run
    beamtalk_test_proc:stop_registered(RegName),
    InstanceFun = fun(_Self) -> ok end,
    ClassFun = fun(_Self) -> ok end,
    ClassInfo = #{
        name => ClassName,
        module => bt_test_module,
        superclass => none,
        instance_methods => #{
            increment => #{block => InstanceFun, arity => 1},
            value => #{block => InstanceFun, arity => 1}
        },
        class_methods => #{
            new => #{block => ClassFun, arity => 1}
        }
    },
    Class = beamtalk_test_class:start(ClassName, ClassInfo),
    try
        Result = beamtalk_repl_ops_dev:list_class_methods_for_ws(<<"BT1026TestClass">>),
        %% Check total count: 2 instance + 1 class
        ?assertEqual(3, length(Result)),
        %% Check all entries have required keys
        lists:foreach(
            fun(Entry) ->
                ?assert(maps:is_key(<<"name">>, Entry)),
                ?assert(maps:is_key(<<"selector">>, Entry)),
                ?assert(maps:is_key(<<"side">>, Entry)),
                Side = maps:get(<<"side">>, Entry),
                ?assert(Side =:= <<"instance">> orelse Side =:= <<"class">>)
            end,
            Result
        ),
        %% Check instance methods are present
        InstanceEntries = [E || E <- Result, maps:get(<<"side">>, E) =:= <<"instance">>],
        ?assertEqual(2, length(InstanceEntries)),
        InstanceSelectors = [maps:get(<<"selector">>, E) || E <- InstanceEntries],
        ?assert(lists:member(<<"increment">>, InstanceSelectors)),
        ?assert(lists:member(<<"value">>, InstanceSelectors)),
        %% Check class-side method is present
        ClassEntries = [E || E <- Result, maps:get(<<"side">>, E) =:= <<"class">>],
        ?assertEqual(1, length(ClassEntries)),
        ?assertEqual(<<"new">>, maps:get(<<"selector">>, hd(ClassEntries)))
    after
        beamtalk_test_class:stop_graceful(Class)
    end.

methods_op_protocol_json_shape_test() ->
    %% Exercise the full "methods" op handler and assert on JSON response shape.
    beamtalk_test_boot:registry(),
    ClassName = 'BT1026ProtoTestClass',
    RegName = beamtalk_class_registry:registry_name(ClassName),
    beamtalk_test_proc:stop_registered(RegName),
    Fun = fun(_Self) -> ok end,
    ClassInfo = #{
        name => ClassName,
        module => bt_test_module_proto,
        superclass => none,
        instance_methods => #{
            value => #{block => Fun, arity => 1}
        },
        class_methods => #{
            new => #{block => Fun, arity => 1}
        }
    },
    Class = beamtalk_test_class:start(ClassName, ClassInfo),
    try
        %% Build a protocol message via decode, then call handle/4
        Json = iolist_to_binary(
            json:encode(#{
                <<"op">> => <<"methods">>,
                <<"id">> => <<"test-1">>,
                <<"class">> => <<"BT1026ProtoTestClass">>
            })
        ),
        {ok, Msg} = beamtalk_repl_protocol:decode(Json),
        Params = beamtalk_repl_protocol:get_params(Msg),
        %% SessionPid unused for methods op, pass self()
        Reply = beamtalk_repl_ops_dev:handle(<<"methods">>, Params, Msg, self()),
        Decoded = json:decode(Reply),
        %% Must have status, methods, and id fields
        ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)),
        ?assert(maps:is_key(<<"methods">>, Decoded)),
        ?assertEqual(<<"test-1">>, maps:get(<<"id">>, Decoded)),
        %% 1 instance + 1 class method
        Methods = maps:get(<<"methods">>, Decoded),
        ?assertEqual(2, length(Methods))
    after
        beamtalk_test_class:stop_graceful(Class)
    end.

methods_op_name_equals_selector_test() ->
    beamtalk_test_boot:registry(),
    ClassName = 'BT1026NameSelectorClass',
    RegName = beamtalk_class_registry:registry_name(ClassName),
    beamtalk_test_proc:stop_registered(RegName),
    Fun = fun(_Self) -> ok end,
    ClassInfo = #{
        name => ClassName,
        module => bt_test_module2,
        superclass => none,
        instance_methods => #{
            'printString' => #{block => Fun, arity => 1}
        },
        class_methods => #{}
    },
    Class = beamtalk_test_class:start(ClassName, ClassInfo),
    try
        [Entry] = beamtalk_repl_ops_dev:list_class_methods_for_ws(<<"BT1026NameSelectorClass">>),
        ?assertEqual(maps:get(<<"name">>, Entry), maps:get(<<"selector">>, Entry)),
        ?assertEqual(<<"printString">>, maps:get(<<"selector">>, Entry))
    after
        beamtalk_test_class:stop_graceful(Class)
    end.

%%% ===========================================================================
%%% Push Message Format: classes channel
%%% ===========================================================================

class_loaded_push_json_format_test() ->
    %% Verify the expected push message JSON format for the classes channel.
    %% This mirrors what beamtalk_ws_handler:websocket_info/2 produces.
    ClassName = 'Counter',
    Push = iolist_to_binary(
        json:encode(#{
            <<"type">> => <<"push">>,
            <<"channel">> => <<"classes">>,
            <<"event">> => <<"loaded">>,
            <<"data">> => #{<<"class">> => atom_to_binary(ClassName, utf8)}
        })
    ),
    Decoded = json:decode(Push),
    ?assertEqual(<<"push">>, maps:get(<<"type">>, Decoded)),
    ?assertEqual(<<"classes">>, maps:get(<<"channel">>, Decoded)),
    ?assertEqual(<<"loaded">>, maps:get(<<"event">>, Decoded)),
    Data = maps:get(<<"data">>, Decoded),
    ?assertEqual(<<"Counter">>, maps:get(<<"class">>, Data)).

%%% ===========================================================================
%%% WebSocket handler callbacks — direct coverage
%%% ===========================================================================

%%% ===========================================================================
%%% Helpers
%%% ===========================================================================

%% A fresh, unauthenticated state as produced by init/2.
unauth_state() ->
    #ws_state{
        authenticated = false,
        peer = {{127, 0, 0, 1}, 54321},
        pending_eval = undefined,
        io_capture_pid = undefined,
        stdin_ref = undefined,
        log_subscribed = false
    }.

%% An authenticated state with no eval in flight. Uses self() as the session
%% pid so is_process_alive/1 checks see a live process.
authed_state() ->
    #ws_state{
        authenticated = true,
        session_id = <<"sess-1">>,
        session_pid = self(),
        session_mon = make_ref(),
        peer = {{127, 0, 0, 1}, 54321},
        pending_eval = undefined,
        io_capture_pid = undefined,
        stdin_ref = undefined,
        log_subscribed = false
    }.

%% Decode a valid protocol message for use as a pending_eval correlation token.
make_msg(Op) ->
    Json = iolist_to_binary(
        json:encode(#{
            <<"op">> => Op,
            <<"id">> => <<"msg-1">>,
            <<"params">> => #{<<"code">> => <<"1 + 1">>}
        })
    ),
    {ok, Msg} = beamtalk_repl_protocol:decode(Json),
    Msg.

%% Build a raw protocol JSON frame for handle_protocol/websocket_handle.
%% Protocol params are the top-level message keys (alongside op/id), not a
%% nested "params" object.
op_json(Op, Params) ->
    Base = #{<<"op">> => Op, <<"id">> => <<"req-1">>},
    iolist_to_binary(json:encode(maps:merge(Base, Params))).

%% Decode the text frame out of a {[{text, Bin}], State} reply.
first_text([{text, Bin} | _]) -> json:decode(Bin).

%%% ===========================================================================
%%% init/2 + websocket_init/1
%%% ===========================================================================

init_returns_cowboy_websocket_with_unauth_state_test() ->
    Req = #{peer => {{127, 0, 0, 1}, 12345}, headers => #{}},
    {cowboy_websocket, Req, State, Opts} = beamtalk_ws_handler:init(Req, []),
    ?assertEqual(false, State#ws_state.authenticated),
    ?assertEqual({{127, 0, 0, 1}, 12345}, State#ws_state.peer),
    %% BT-5066: pre-auth deadline and a small pre-auth frame cap.
    ?assert(is_integer(maps:get(idle_timeout, Opts))),
    ?assert(maps:get(idle_timeout, Opts) =< 10000),
    ?assert(maps:get(max_frame_size, Opts) =< 4096).

%%% BT-5066: Origin / Host upgrade checks
upgrade_allows_clients_without_origin_test() ->
    L = {127, 0, 0, 1},
    ?assertEqual(ok, beamtalk_ws_handler:check_upgrade_headers(undefined, <<"127.0.0.1:9000">>, L)),
    ?assertEqual(ok, beamtalk_ws_handler:check_upgrade_headers(undefined, <<"localhost:9000">>, L)),
    ?assertEqual(ok, beamtalk_ws_handler:check_upgrade_headers(undefined, <<"[::1]:9000">>, L)).

upgrade_allows_loopback_origin_test() ->
    L = {127, 0, 0, 1},
    ?assertEqual(
        ok,
        beamtalk_ws_handler:check_upgrade_headers(
            <<"http://localhost:3000">>, <<"127.0.0.1:9000">>, L
        )
    ).

%% BT-5127: operator-listed names pass Host and Origin (reverse proxy,
%% Tailscale MagicDNS); unlisted names still fail.
upgrade_allowlist_accepts_listed_names_test() ->
    L = {127, 0, 0, 1},
    os:putenv("BEAMTALK_WS_ALLOWED_HOSTS", "Repl.Example.com, box.tail1234.ts.net"),
    try
        ?assertEqual(
            ok,
            beamtalk_ws_handler:check_upgrade_headers(
                <<"https://repl.example.com">>, <<"repl.example.com">>, L
            )
        ),
        ?assertEqual(
            ok,
            beamtalk_ws_handler:check_upgrade_headers(undefined, <<"box.tail1234.ts.net:9000">>, L)
        ),
        ?assertEqual(
            {error, bad_host},
            beamtalk_ws_handler:check_upgrade_headers(undefined, <<"evil.example">>, L)
        )
    after
        os:unsetenv("BEAMTALK_WS_ALLOWED_HOSTS")
    end,
    ?assertEqual(
        {error, bad_host},
        beamtalk_ws_handler:check_upgrade_headers(undefined, <<"repl.example.com">>, L)
    ).

%% BT-5185: a name with a character outside Latin-1 no longer crashes every
%% upgrade into a 500 (`list_to_binary/1` raised on it); it is a valid Unicode
%% name, so it is kept (it can never equal an ASCII `Host`). An entry that is
%% not a string or not valid Unicode is skipped. The other listed names still
%% work. The non-Latin-1 name goes through the app env: on a Latin-1 node
%% `os:putenv/2` itself refuses one, while a Unicode node's `os:getenv/1` hands
%% the same codepoints to the parser.
upgrade_allowlist_skips_unusable_entries_test() ->
    L = {127, 0, 0, 1},
    Prev = application:get_env(beamtalk_workspace, ws_allowed_hosts),
    PrevVar = os:getenv("BEAMTALK_WS_ALLOWED_HOSTS"),
    os:putenv("BEAMTALK_WS_ALLOWED_HOSTS", "ok.example"),
    application:set_env(
        beamtalk_workspace,
        ws_allowed_hosts,
        [[16#17C | "olw.local"], 42, "app.example", <<255>>]
    ),
    try
        ?assertEqual(
            ok, beamtalk_ws_handler:check_upgrade_headers(undefined, <<"ok.example">>, L)
        ),
        ?assertEqual(
            ok, beamtalk_ws_handler:check_upgrade_headers(undefined, <<"app.example">>, L)
        ),
        ?assertEqual(
            {error, bad_host},
            beamtalk_ws_handler:check_upgrade_headers(undefined, <<"evil.example">>, L)
        )
    after
        case PrevVar of
            false -> os:unsetenv("BEAMTALK_WS_ALLOWED_HOSTS");
            Var -> os:putenv("BEAMTALK_WS_ALLOWED_HOSTS", Var)
        end,
        case Prev of
            {ok, V} -> application:set_env(beamtalk_workspace, ws_allowed_hosts, V);
            undefined -> application:unset_env(beamtalk_workspace, ws_allowed_hosts)
        end
    end.

%% Run Fun with a fresh conn-cap table and the given limits.
with_conn_cap(Limits, Fun) ->
    Created = ets:whereis(beamtalk_ws_conn_cap) =:= undefined,
    ?assert(Created),
    ok = beamtalk_ws_conn_cap:new(),
    Keys = [ws_max_connections, ws_max_preauth_connections],
    Prev = [{K, application:get_env(beamtalk_workspace, K)} || K <- Keys],
    [application:set_env(beamtalk_workspace, K, V) || {K, V} <- Limits],
    try
        Fun()
    after
        [
            case P of
                {ok, V} -> application:set_env(beamtalk_workspace, K, V);
                undefined -> application:unset_env(beamtalk_workspace, K)
            end
         || {K, P} <- Prev
        ],
        %% White-box on purpose: drops the connection-cap table the test populated, so the next test starts from a fresh one.
        ets:delete(beamtalk_ws_conn_cap)
    end.

%% A process that takes a pre-auth slot, optionally promotes, reports, then
%% holds the slot until told to stop (and forwards anything else it gets).
holder(Parent, Promote) ->
    spawn_link(fun() ->
        A = beamtalk_ws_conn_cap:acquire(),
        P =
            case {A, Promote} of
                {ok, true} -> beamtalk_ws_conn_cap:promote();
                _ -> skipped
            end,
        Parent ! {self(), {A, P}},
        holder_loop(Parent)
    end).

holder_loop(Parent) ->
    receive
        stop ->
            beamtalk_ws_conn_cap:release();
        Other ->
            Parent ! {self(), Other},
            holder_loop(Parent)
    end.

held(Pid) ->
    receive
        {Pid, R} -> R
    after 2000 -> error(timeout)
    end.

ws_conn_cap_acquire_release_test() ->
    with_conn_cap([{ws_max_connections, 1}, {ws_max_preauth_connections, 1}], fun() ->
        ?assertEqual(ok, beamtalk_ws_conn_cap:acquire()),
        ?assertEqual(ok, beamtalk_ws_conn_cap:promote()),
        ?assertEqual(1, beamtalk_ws_conn_cap:count(authenticated)),
        ?assertEqual(0, beamtalk_ws_conn_cap:count(pre_auth)),
        %% The authenticated budget is full: a second socket may connect (its
        %% own budget) but not authenticate.
        H = holder(self(), true),
        ?assertEqual({ok, {error, at_capacity}}, held(H)),
        H ! stop,
        ok = beamtalk_ws_conn_cap:release(),
        ok = beamtalk_test_wait:until(fun() -> beamtalk_ws_conn_cap:count() =:= 0 end),
        %% `H` exits after its own `release/0`, before the table is deleted.
        ok = beamtalk_test_wait:dead([H])
    end).

%% BT-5185: idle unauthenticated sockets cannot lock a client out. With the
%% pre-auth budget full, a new socket evicts the oldest unauthenticated one;
%% authenticated sockets are never evicted and do not use the pre-auth budget.
ws_conn_cap_preauth_full_evicts_the_oldest_test() ->
    with_conn_cap([{ws_max_connections, 8}, {ws_max_preauth_connections, 2}], fun() ->
        Old = holder(self(), false),
        ?assertEqual({ok, skipped}, held(Old)),
        Mid = holder(self(), false),
        ?assertEqual({ok, skipped}, held(Mid)),
        New = holder(self(), false),
        ?assertEqual({ok, skipped}, held(New)),
        ?assertEqual({beamtalk_ws_conn_cap, evicted}, held(Old)),
        ?assertEqual(2, beamtalk_ws_conn_cap:count(pre_auth)),
        %% A fourth socket evicts the next oldest unauthenticated one, never
        %% the authenticated one.
        Old ! stop,
        Auth = holder(self(), true),
        ?assertEqual({ok, ok}, held(Auth)),
        ?assertEqual({beamtalk_ws_conn_cap, evicted}, held(Mid)),
        ?assertEqual(1, beamtalk_ws_conn_cap:count(authenticated)),
        [P ! stop || P <- [Mid, New, Auth]],
        %% Every holder has released and exited before `with_conn_cap/2`
        %% deletes the table: a linked holder still in `release/0` would
        %% otherwise crash on the deleted table and take the test with it.
        ok = beamtalk_test_wait:dead([Old, Mid, New, Auth])
    end).

%% BT-5869: eviction follows acquisition order, whatever the clock and pid
%% order. Rows were stamped with `erlang:monotonic_time/0`, which on a Windows
%% runner gave back-to-back acquisitions the same value; the `{Stamp, Pid}`
%% sort then fell back to pid order, which is not age order (pids are reused
%% on a long-running node), and a newer socket was evicted instead of the
%% oldest (Nightly 47713285202). Here pid order is the reverse of age: the
%% holders are spawned first and acquire in reverse spawn order. With a budget
%% of 2, the Nth to acquire (N > 2) must evict exactly the (N-2)th. The old
%% stamps tie only on a coarse clock, so before the fix this fails on Windows
%% and passes on Linux; with the old stamp rounded to a 16 ms tick it fails
%% on Linux too.
ws_conn_cap_eviction_follows_acquisition_not_pid_order_test() ->
    with_conn_cap([{ws_max_connections, 8}, {ws_max_preauth_connections, 2}], fun() ->
        Spawned = [deferred_holder(self()) || _ <- lists:seq(1, 40)],
        Acquired = lists:foldl(
            fun(H, Acc) ->
                H ! acquire,
                ?assertEqual({ok, skipped}, held(H)),
                case Acc of
                    [_, Oldest | _] ->
                        ?assertEqual({beamtalk_ws_conn_cap, evicted}, held(Oldest));
                    _ ->
                        ok
                end,
                [H | Acc]
            end,
            [],
            lists:reverse(Spawned)
        ),
        ?assertEqual(2, beamtalk_ws_conn_cap:count(pre_auth)),
        [P ! stop || P <- Acquired],
        %% Every holder (evicted ones too) has exited before `with_conn_cap/2`
        %% deletes the table: a linked holder still in `release/0` would
        %% crash on the deleted table and take the test with it.
        ok = beamtalk_test_wait:dead(Acquired)
    end).

%% `holder/2` that takes its slot only when sent `acquire`, so the test
%% chooses the acquisition order independently of spawn (pid) order.
deferred_holder(Parent) ->
    spawn_link(fun() ->
        receive
            acquire -> ok
        end,
        Parent ! {self(), {beamtalk_ws_conn_cap:acquire(), skipped}},
        holder_loop(Parent)
    end).

%% BT-5744: a socket whose pre-auth slot is evicted while its auth is in
%% flight (the frame is already being handled) is still admitted: eviction
%% never refuses a correct auth. Before the fix `promote/0` returned
%% `{error, evicted}` here and the handler closed the socket with 1013.
ws_conn_cap_promote_after_eviction_admits_test() ->
    with_conn_cap([{ws_max_connections, 8}, {ws_max_preauth_connections, 2}], fun() ->
        Client = pending_auth(self()),
        Flood = [holder(self(), false) || _ <- [1, 2]],
        [?assertEqual({ok, skipped}, held(F)) || F <- Flood],
        %% The client's slot has gone to the flood...
        ?assertEqual(2, beamtalk_ws_conn_cap:count(pre_auth)),
        %% ...but its auth, already received, still gets in.
        Client ! promote,
        ?assertEqual(ok, held(Client)),
        ?assertEqual(1, beamtalk_ws_conn_cap:count(authenticated)),
        ?assertEqual(2, beamtalk_ws_conn_cap:count(pre_auth)),
        %% A repeat promote is a no-op, not a second authenticated count.
        Client ! promote,
        ?assertEqual(ok, held(Client)),
        ?assertEqual(1, beamtalk_ws_conn_cap:count(authenticated)),
        %% Every count is given back: nothing leaked or double-counted.
        [P ! stop || P <- [Client | Flood]],
        %% Every holder (evicted ones too) has exited before `with_conn_cap/2`
        %% deletes the table: a linked holder still in `release/0` would
        %% crash on the deleted table and take the test with it.
        ok = beamtalk_test_wait:dead([Client | Flood])
    end).

%% BT-5744: under a flood several times the pre-auth budget arriving during
%% one client's round trip, the client still completes once its auth frame
%% is handled (bounded: 4x the budget, all of it after the client connected).
ws_conn_cap_flood_does_not_refuse_an_authenticating_client_test() ->
    Budget = 4,
    with_conn_cap([{ws_max_connections, 8}, {ws_max_preauth_connections, Budget}], fun() ->
        Client = pending_auth(self()),
        Flood = [holder(self(), false) || _ <- lists:seq(1, 4 * Budget)],
        [?assertEqual({ok, skipped}, held(F)) || F <- Flood],
        ?assertEqual(Budget, beamtalk_ws_conn_cap:count(pre_auth)),
        Client ! promote,
        ?assertEqual(ok, held(Client)),
        ?assertEqual(1, beamtalk_ws_conn_cap:count(authenticated)),
        [P ! stop || P <- [Client | Flood]],
        %% Every holder (evicted ones too) has exited before `with_conn_cap/2`
        %% deletes the table: a linked holder still in `release/0` would
        %% crash on the deleted table and take the test with it.
        ok = beamtalk_test_wait:dead([Client | Flood])
    end).

%% A process that takes a pre-auth slot, then promotes when told to (its auth
%% frame arriving) and reports the result; `stop` releases.
%% BT-6133: a flood of new sockets never gets one refused while an
%% unauthenticated holder exists to evict. `evict_oldest_preauth/0` used to
%% walk one snapshot of the victims: when the evictors all raced for the same
%% few rows, the losers ran off the end of that stale list and got
%% `{error, at_capacity}` although the winners had just inserted fresh rows.
%% All evictors are released at once (`go`) so they overlap; many rounds make
%% the overlap certain. Before the fix this fails within a few rounds.
ws_conn_cap_concurrent_flood_never_refuses_test() ->
    with_conn_cap([{ws_max_connections, 8}, {ws_max_preauth_connections, 2}], fun() ->
        Seed = holder(self(), false),
        ?assertEqual({ok, skipped}, held(Seed)),
        [flood_round(32) || _ <- lists:seq(1, 50)],
        %% Every holder has released: no count leaked, none double-given-back.
        ?assertEqual(0, beamtalk_ws_conn_cap:count()),
        Seed ! stop,
        ok = beamtalk_test_wait:dead([Seed])
    end).

%% Release `N` fresh acquirers together, require every one admitted, then let
%% them all go before the next round.
flood_round(N) ->
    Parent = self(),
    Gate = make_ref(),
    Pids = [
        spawn_link(fun() ->
            receive
                {Gate, go} -> ok
            end,
            Parent ! {Gate, self(), beamtalk_ws_conn_cap:acquire()},
            holder_loop(Parent)
        end)
     || _ <- lists:seq(1, N)
    ],
    [P ! {Gate, go} || P <- Pids],
    [
        receive
            {Gate, P, R} -> ?assertEqual(ok, R)
        after 2000 -> error(timeout)
        end
     || P <- Pids
    ],
    [P ! stop || P <- Pids],
    ok = beamtalk_test_wait:dead(Pids),
    flush_evicted_notices().

%% Drop the `{Pid, {beamtalk_ws_conn_cap, evicted}}` notices `holder_loop/1`
%% forwards, so one round's evictions never reach the next.
flush_evicted_notices() ->
    receive
        {_, {beamtalk_ws_conn_cap, evicted}} -> flush_evicted_notices()
    after 0 -> ok
    end.

pending_auth(Parent) ->
    Pid = spawn_link(fun() ->
        ok = beamtalk_ws_conn_cap:acquire(),
        Parent ! {self(), acquired},
        pending_auth_loop(Parent)
    end),
    ?assertEqual(acquired, held(Pid)),
    Pid.

pending_auth_loop(Parent) ->
    receive
        promote ->
            Parent ! {self(), beamtalk_ws_conn_cap:promote()},
            pending_auth_loop(Parent);
        stop ->
            beamtalk_ws_conn_cap:release();
        _Evicted ->
            pending_auth_loop(Parent)
    end.

%% BT-5185: two sockets racing for the last authenticated slot: exactly one
%% wins, every time (the old insert-then-size check could fail both).
ws_conn_cap_race_for_the_last_slot_has_one_winner_test() ->
    with_conn_cap([{ws_max_connections, 1}, {ws_max_preauth_connections, 4}], fun() ->
        lists:foreach(
            fun(_) ->
                Self = self(),
                Go = make_ref(),
                Racers = [
                    spawn_link(fun() ->
                        ok = beamtalk_ws_conn_cap:acquire(),
                        Self ! {ready, self()},
                        receive
                            Go -> ok
                        end,
                        Self ! {self(), beamtalk_ws_conn_cap:promote()},
                        receive
                            stop -> beamtalk_ws_conn_cap:release()
                        end
                    end)
                 || _ <- [1, 2]
                ],
                [
                    receive
                        {ready, R} -> ok
                    end
                 || R <- Racers
                ],
                [R ! Go || R <- Racers],
                Results = [held(R) || R <- Racers],
                ?assertEqual([ok], [X || X <- Results, X =:= ok]),
                ?assertEqual(1, beamtalk_ws_conn_cap:count(authenticated)),
                [R ! stop || R <- Racers],
                %% A racer releases, then exits: waiting on its 'DOWN' is
                %% exact, where polling `count/0` slept 5 ms a round, and 200
                %% such sleeps on a macOS runner ran past EUnit's 5 s
                %% (Nightly 47724974801).
                ok = beamtalk_test_wait:dead(Racers, 1000),
                ?assertEqual(0, beamtalk_ws_conn_cap:count())
            end,
            lists:seq(1, 200)
        )
    end).

%% BT-5185: a handler watches the table's owner; when it goes (the REPL server
%% restarts and recreates the table empty) the handler is told.
ws_conn_cap_owner_is_monitored_test() ->
    ?assertEqual(undefined, beamtalk_ws_conn_cap:monitor_owner()),
    Self = self(),
    Owner = spawn(fun() ->
        ok = beamtalk_ws_conn_cap:new(),
        Self ! created,
        receive
            stop -> ok
        end
    end),
    receive
        created -> ok
    after 2000 -> error(timeout)
    end,
    Ref = beamtalk_ws_conn_cap:monitor_owner(),
    ?assert(is_reference(Ref)),
    Owner ! stop,
    receive
        {'DOWN', Ref, process, Owner, _} -> ok
    after 2000 -> error(timeout)
    end,
    ok = beamtalk_test_wait:until(fun() -> ets:whereis(beamtalk_ws_conn_cap) =:= undefined end).

upgrade_rejects_foreign_origin_test() ->
    L = {127, 0, 0, 1},
    ?assertEqual(
        {error, bad_origin},
        beamtalk_ws_handler:check_upgrade_headers(
            <<"https://evil.example">>, <<"127.0.0.1:9000">>, L
        )
    ),
    ?assertEqual(
        {error, bad_origin},
        beamtalk_ws_handler:check_upgrade_headers(<<"null">>, <<"127.0.0.1:9000">>, L)
    ),
    ?assertEqual(
        {error, bad_origin},
        beamtalk_ws_handler:check_upgrade_headers(
            <<"http://localhost.evil.example">>, <<"127.0.0.1:9000">>, L
        )
    ).

upgrade_rejects_rebound_host_test() ->
    L = {127, 0, 0, 1},
    ?assertEqual(
        {error, bad_host},
        beamtalk_ws_handler:check_upgrade_headers(undefined, <<"rebind.evil.example:9000">>, L)
    ).

upgrade_allows_bound_address_host_test() ->
    Lan = {192, 168, 1, 5},
    ?assertEqual(
        ok, beamtalk_ws_handler:check_upgrade_headers(undefined, <<"192.168.1.5:9000">>, Lan)
    ),
    ?assertEqual(
        {error, bad_host},
        beamtalk_ws_handler:check_upgrade_headers(undefined, <<"192.168.1.6:9000">>, Lan)
    ),
    %% wildcard bind: any IP literal, still no names
    Any = {0, 0, 0, 0},
    ?assertEqual(
        ok, beamtalk_ws_handler:check_upgrade_headers(undefined, <<"10.0.0.7:9000">>, Any)
    ),
    ?assertEqual(
        {error, bad_host},
        beamtalk_ws_handler:check_upgrade_headers(undefined, <<"evil.example">>, Any)
    ).

init_rejects_foreign_origin_with_403_test() ->
    Req = #{
        peer => {{127, 0, 0, 1}, 1},
        headers => #{<<"origin">> => <<"https://evil.example">>, <<"host">> => <<"127.0.0.1:9">>},
        ref => x,
        pid => self(),
        streamid => 1,
        method => <<"GET">>,
        version => 'HTTP/1.1'
    },
    {ok, Reply, []} = beamtalk_ws_handler:init(Req, #{bind_addr => {127, 0, 0, 1}}),
    ?assertMatch(#{has_sent_resp := true}, Reply),
    receive
        {{_, 1}, {response, 403, _, _}} -> ok
    after 1000 -> ?assert(false)
    end.

auth_deadline_closes_unauthenticated_connection_test() ->
    ?assertMatch(
        {[{close, 1008, _}], _},
        beamtalk_ws_handler:websocket_info(auth_deadline, unauth_state())
    ).

auth_deadline_is_ignored_once_authenticated_test() ->
    State = (unauth_state())#ws_state{authenticated = true},
    ?assertMatch({ok, _}, beamtalk_ws_handler:websocket_info(auth_deadline, State)).

%%% BT-5066: `nocookie` is never a valid cookie
nocookie_is_refused_when_enforced_test() ->
    application:set_env(beamtalk_workspace, allow_nocookie, false),
    try
        ?assertEqual(false, beamtalk_ws_cookie:valid(<<"nocookie">>)),
        ?assertEqual(false, beamtalk_ws_cookie:valid(not_a_binary))
    after
        application:unset_env(beamtalk_workspace, allow_nocookie)
    end.

websocket_init_sends_auth_required_test() ->
    {[{text, Bin}], _State} = beamtalk_ws_handler:websocket_init(unauth_state()),
    ?assertEqual(<<"auth-required">>, maps:get(<<"op">>, json:decode(Bin))).

%%% ===========================================================================
%%% websocket_handle/2 — authentication (unauthenticated state)
%%% ===========================================================================

auth_malformed_json_closes_test() ->
    {Frames, State} = beamtalk_ws_handler:websocket_handle({text, <<"{not json">>}, unauth_state()),
    ?assertEqual(false, State#ws_state.authenticated),
    Decoded = first_text(Frames),
    ?assertEqual(<<"auth_error">>, maps:get(<<"type">>, Decoded)),
    ?assert(lists:keymember(close, 1, Frames)).

%% BT-5018: OTP 28 `json:decode/1` raises `{unexpected_sequence, _}` for an
%% unpaired surrogate escape, which the auth handler did not catch, so an
%% unauthenticated peer could crash the handler. Every malformed frame must get
%% the same generic `auth_error` and a close, revealing nothing about the parse.
auth_malformed_frames_get_generic_auth_error_test_() ->
    Frames = [
        <<"{\"type\":\"auth\",\"cookie\":\"\\ud800\"}">>,
        <<"{\"type\":\"auth\",\"cookie\":\"\\udc00\"}">>,
        <<"{\"type\":\"auth\",\"cookie\":\"\\ud800\\u0041\"}">>,
        <<"{\"cookie\":\"a\\ud800">>,
        <<"{\"a\":", 255, "}">>,
        <<"{\"a\":\"", 195, "\"}">>,
        <<"[1,2">>,
        <<>>
    ],
    [
        {iolist_to_binary(io_lib:format("~p", [F])), fun() ->
            {Out, State} = beamtalk_ws_handler:websocket_handle({text, F}, unauth_state()),
            ?assertEqual(false, State#ws_state.authenticated),
            [{text, Reply}, {close, 1008, <<"Authentication required">>}] = Out,
            ?assertEqual(
                #{
                    <<"type">> => <<"auth_error">>,
                    <<"message">> => <<"Malformed auth message">>
                },
                json:decode(Reply)
            )
        end}
     || F <- Frames
    ].

auth_non_auth_message_rejected_test() ->
    Json = iolist_to_binary(json:encode(#{<<"type">> => <<"eval">>})),
    {Frames, _State} = beamtalk_ws_handler:websocket_handle({text, Json}, unauth_state()),
    Decoded = first_text(Frames),
    ?assertEqual(<<"auth_error">>, maps:get(<<"type">>, Decoded)),
    ?assertEqual(<<"First message must be auth">>, maps:get(<<"message">>, Decoded)),
    ?assert(lists:keymember(close, 1, Frames)).

auth_invalid_cookie_rejected_test() ->
    %% A cookie whose byte size differs from the node cookie short-circuits to
    %% false (the byte_size guard before crypto:hash_equals).
    WrongCookie = <<"definitely-not-the-node-cookie-xyzzy">>,
    Json = iolist_to_binary(
        json:encode(#{<<"type">> => <<"auth">>, <<"cookie">> => WrongCookie})
    ),
    {Frames, State} = beamtalk_ws_handler:websocket_handle({text, Json}, unauth_state()),
    ?assertEqual(false, State#ws_state.authenticated),
    Decoded = first_text(Frames),
    ?assertEqual(<<"auth_error">>, maps:get(<<"type">>, Decoded)),
    ?assertEqual(<<"Invalid cookie">>, maps:get(<<"message">>, Decoded)),
    ?assert(lists:keymember(close, 1, Frames)).

auth_beamtalk_version_mismatch_rejected_test() ->
    %% Correct cookie, stale client build: rejected before any session exists,
    %% with a message naming both sides plus the rebuild hint.
    Json = auth_json(#{<<"beamtalk_version">> => <<"0.0.0-stale">>}),
    {Frames, State} = beamtalk_ws_handler:websocket_handle({text, Json}, unauth_state()),
    ?assertEqual(false, State#ws_state.authenticated),
    Decoded = first_text(Frames),
    ?assertEqual(<<"auth_error">>, maps:get(<<"type">>, Decoded)),
    Message = maps:get(<<"message">>, Decoded),
    ?assertNotEqual(nomatch, binary:match(Message, <<"Version mismatch">>)),
    ?assertNotEqual(nomatch, binary:match(Message, <<"0.0.0-stale">>)),
    ?assertNotEqual(nomatch, binary:match(Message, <<"beamtalk workspace stop">>)),
    ?assert(lists:keymember(close, 1, Frames)).

%% BT-4382: `just build` is suggested only when a side is a `-dev` build.
auth_dev_version_mismatch_suggests_just_build_test() ->
    Json = auth_json(#{<<"beamtalk_version">> => <<"0.0.0-dev+abc1234">>}),
    {Frames, _State} = beamtalk_ws_handler:websocket_handle({text, Json}, unauth_state()),
    Message = maps:get(<<"message">>, first_text(Frames)),
    ?assertNotEqual(nomatch, binary:match(Message, <<"just build">>)).

auth_protocol_version_mismatch_rejected_test() ->
    %% Correct cookie, wrong wire protocol: same rejection path.
    Json = auth_json(#{<<"protocol_version">> => <<"0.0">>}),
    {Frames, State} = beamtalk_ws_handler:websocket_handle({text, Json}, unauth_state()),
    ?assertEqual(false, State#ws_state.authenticated),
    Decoded = first_text(Frames),
    ?assertEqual(<<"auth_error">>, maps:get(<<"type">>, Decoded)),
    ?assertNotEqual(
        nomatch, binary:match(maps:get(<<"message">>, Decoded), <<"Version mismatch">>)
    ),
    ?assert(lists:keymember(close, 1, Frames)).

auth_missing_versions_rejected_test() ->
    %% Correct cookie but no version keys at all: a client predating the
    %% version handshake (BT-4327). Missing counts as mismatch, and the
    %% message marks the absent fields.
    {Frames, State} = beamtalk_ws_handler:websocket_handle(
        {text, auth_json_no_versions()}, unauth_state()
    ),
    ?assertEqual(false, State#ws_state.authenticated),
    Decoded = first_text(Frames),
    ?assertEqual(<<"auth_error">>, maps:get(<<"type">>, Decoded)),
    ?assertNotEqual(
        nomatch, binary:match(maps:get(<<"message">>, Decoded), <<"<missing>">>)
    ),
    ?assert(lists:keymember(close, 1, Frames)).

%% The `vscode` surface (BT-4373) is gated on protocol only, but that gate
%% is still a gate: a wrong or missing `protocol_version` is rejected with a
%% message that names the extension, not the `just build` rebuild hint.
auth_vscode_protocol_mismatch_rejected_test() ->
    Json = auth_json(#{
        <<"client">> => <<"vscode">>,
        <<"protocol_version">> => <<"0.0">>
    }),
    {Frames, State} = beamtalk_ws_handler:websocket_handle({text, Json}, unauth_state()),
    ?assertEqual(false, State#ws_state.authenticated),
    Decoded = first_text(Frames),
    ?assertEqual(<<"auth_error">>, maps:get(<<"type">>, Decoded)),
    Message = maps:get(<<"message">>, Decoded),
    ?assertNotEqual(nomatch, binary:match(Message, <<"Protocol mismatch">>)),
    ?assertNotEqual(nomatch, binary:match(Message, <<"VS Code extension">>)),
    ?assertEqual(nomatch, binary:match(Message, <<"just build">>)),
    ?assert(lists:keymember(close, 1, Frames)).

auth_vscode_missing_protocol_rejected_test() ->
    Json = iolist_to_binary(
        json:encode(#{
            <<"type">> => <<"auth">>,
            <<"cookie">> => node_cookie(),
            <<"client">> => <<"vscode">>
        })
    ),
    {Frames, State} = beamtalk_ws_handler:websocket_handle({text, Json}, unauth_state()),
    ?assertEqual(false, State#ws_state.authenticated),
    Decoded = first_text(Frames),
    ?assertEqual(<<"auth_error">>, maps:get(<<"type">>, Decoded)),
    ?assertNotEqual(
        nomatch, binary:match(maps:get(<<"message">>, Decoded), <<"<missing>">>)
    ).

%% The protocol-only relaxation is scoped to `vscode`: any other surface
%% sending a stale toolchain version with the right protocol is still
%% rejected by the full lock.
auth_non_vscode_surface_keeps_full_lock_test() ->
    Json = auth_json(#{
        <<"client">> => <<"lsp">>,
        <<"beamtalk_version">> => <<"0.0.0-stale">>
    }),
    {Frames, State} = beamtalk_ws_handler:websocket_handle({text, Json}, unauth_state()),
    ?assertEqual(false, State#ws_state.authenticated),
    ?assertNotEqual(
        nomatch,
        binary:match(maps:get(<<"message">>, first_text(Frames)), <<"Version mismatch">>)
    ).

%% The accept path (matching versions → session created) is covered by
%% `handshake_success_matches_shared_wire_corpus/0` in the session
%% fixture below, which needs the live session supervisor.

%%% ===========================================================================
%%% Shared wire-corpus conformance (auth handshake)
%%% ===========================================================================
%%%
%%% This module's *production* code — `websocket_init/1` and
%%% `websocket_handle/2`'s auth branches, not a transcription of them — is
%%% checked here against the same JSON fixture the Rust side reads in
%%% `beamtalk-repl-protocol/src/handshake.rs: matches_shared_wire_corpus`.
%%% Neither side hand-derives the other's expected literal values; both read
%%% `ws_auth_handshake_wire_corpus.json`. See that Rust module's doc comment
%%% and `docs/development/architecture-principles.md` §6. The success-path
%%% case (`auth_ok` + `session-started`) lives in `auth_session_test_/0`
%%% below — it needs the same live session supervisor the other post-auth
%%% success tests do.

%% Load the shared auth-handshake wire-string conformance corpus from the
%% repo tree (`beamtalk_test_corpus` walks up from the test CWD to
%% the project root, then reads the fixture both surfaces share).
load_ws_auth_handshake_wire_corpus() ->
    beamtalk_test_corpus:load_json_fixture([
        "runtime",
        "apps",
        "beamtalk_workspace",
        "test",
        "fixtures",
        "ws_auth_handshake_wire_corpus.json"
    ]).

%% Pull the one case with `id` = Id out of the corpus.
wire_corpus_case(Id, Cases) ->
    case [C || C <- Cases, maps:get(<<"id">>, C) =:= Id] of
        [Case] -> Case;
        _ -> error({wire_corpus_case_not_found, Id})
    end.

%% Assert every field in a corpus case's `frame` that is NOT listed in its
%% `dynamic_fields` is present in `Actual` with an identical value. Dynamic
%% fields (cookies, session ids) legitimately vary per connection, so their
%% presence — not their exact value — is the contract; skip them here.
assert_fixed_fields(Case, Actual) ->
    Frame = maps:get(<<"frame">>, Case),
    Dynamic = maps:get(<<"dynamic_fields">>, Case),
    maps:foreach(
        fun(K, V) ->
            case lists:member(K, Dynamic) of
                true -> ?assert(maps:is_key(K, Actual));
                false -> ?assertEqual(V, maps:get(K, Actual, undefined))
            end
        end,
        Frame
    ).

handshake_pre_auth_frame_matches_shared_wire_corpus_test() ->
    Cases = load_ws_auth_handshake_wire_corpus(),
    AuthRequired = wire_corpus_case(<<"auth_required">>, Cases),
    {[{text, Bin}], _State} = beamtalk_ws_handler:websocket_init(unauth_state()),
    assert_fixed_fields(AuthRequired, json:decode(Bin)).

handshake_auth_error_matches_shared_wire_corpus_test() ->
    %% Same invalid-cookie scenario as auth_invalid_cookie_rejected_test/0,
    %% checked against the shared corpus's auth_error case instead of a
    %% hand-written expectation.
    Cases = load_ws_auth_handshake_wire_corpus(),
    AuthError = wire_corpus_case(<<"auth_error">>, Cases),
    WrongCookie = <<"definitely-not-the-node-cookie-xyzzy">>,
    Json = iolist_to_binary(
        json:encode(#{<<"type">> => <<"auth">>, <<"cookie">> => WrongCookie})
    ),
    {Frames, _State} = beamtalk_ws_handler:websocket_handle({text, Json}, unauth_state()),
    assert_fixed_fields(AuthError, first_text(Frames)).

%% BT-5188: the identity proof agrees with the vector the Rust side checks.
identity_proof_matches_shared_wire_corpus_test() ->
    Cases = load_ws_auth_handshake_wire_corpus(),
    Reply = wire_corpus_case(<<"identity_reply">>, Cases),
    #{<<"nonce">> := Nonce, <<"challenge">> := Challenge} = maps:get(<<"vector">>, Reply),
    #{<<"proof">> := Proof} = maps:get(<<"frame">>, Reply),
    ?assertEqual(Proof, beamtalk_ws_handler:identity_proof(Nonce, Challenge)).

%% Runs `Fun` with `beamtalk_repl_server:get_nonce/0` answering `Nonce`,
%% whether or not a real server is registered.
with_fake_repl_server(Nonce, Fun) ->
    ok = meck:new(beamtalk_repl_server, [passthrough, no_link]),
    try
        meck:expect(beamtalk_repl_server, get_nonce, fun() -> {ok, Nonce} end),
        Fun()
    after
        meck:unload(beamtalk_repl_server)
    end.

%% BT-5188: `identify` is answered with the proof, and the connection stays
%% unauthenticated and open for the `auth` that follows.
identify_replies_with_proof_and_stays_unauthenticated_test() ->
    Cases = load_ws_auth_handshake_wire_corpus(),
    Reply = wire_corpus_case(<<"identity_reply">>, Cases),
    #{<<"nonce">> := Nonce, <<"challenge">> := Challenge} = maps:get(<<"vector">>, Reply),
    Request = maps:get(<<"frame">>, wire_corpus_case(<<"identify_request">>, Cases)),
    ?assertEqual(Challenge, maps:get(<<"challenge">>, Request)),
    Json = iolist_to_binary(json:encode(Request)),
    {Frames, State} = with_fake_repl_server(Nonce, fun() ->
        beamtalk_ws_handler:websocket_handle({text, Json}, unauth_state())
    end),
    ?assertEqual([{text, iolist_to_binary(json:encode(maps:get(<<"frame">>, Reply)))}], Frames),
    ?assertNot(State#ws_state.authenticated).

%% BT-5188: a challenge outside 16-256 bytes is not an identify request.
identify_with_short_challenge_is_rejected_test() ->
    Json = iolist_to_binary(
        json:encode(#{<<"type">> => <<"identify">>, <<"challenge">> => <<"short">>})
    ),
    {Frames, _} = beamtalk_ws_handler:websocket_handle({text, Json}, unauth_state()),
    ?assertMatch([{text, _}, {close, 1008, _}], Frames).

%%% ===========================================================================
%%% Access grant (BT-5727): the `auth` message may narrow the classes a
%%% connection may use, and every op is checked against them.
%%% ===========================================================================

%% A malformed `access` list is refused at auth, never widened to full access.
auth_invalid_access_grant_rejected_test_() ->
    [
        ?_test(begin
            {Frames, State} = beamtalk_ws_handler:websocket_handle(
                {text, auth_json(#{<<"access">> => Access})}, unauth_state()
            ),
            ?assertEqual(false, State#ws_state.authenticated),
            ?assertEqual(<<"auth_error">>, maps:get(<<"type">>, first_text(Frames))),
            ?assert(lists:keymember(close, 1, Frames))
        end)
     || Access <- [[], [<<"root">>], <<"read">>, [<<"read">>, 1], null]
    ].

%% A read-only connection is refused every change, save and admin op, those the
%% handler serves itself (eval, stdin, run-entry) and those it routes, with a
%% structured error; the connection stays open.
read_only_connection_refuses_every_other_op_test_() ->
    State = (authed_state())#ws_state{grant = [read]},
    [
        ?_test(begin
            Json = op_json(Op, Params),
            {Frames, State1} = beamtalk_ws_handler:websocket_handle({text, Json}, State),
            ?assertEqual(undefined, State1#ws_state.pending_eval),
            ?assertNot(lists:keymember(close, 1, Frames)),
            Text = iolist_to_binary(json:encode(first_text(Frames))),
            ?assertNotEqual(nomatch, binary:match(Text, <<"access">>)),
            ?assertNotEqual(nomatch, binary:match(Text, Op))
        end)
     || {Op, Params} <- [
            {<<"eval">>, #{<<"code">> => <<"1 + 1">>}},
            {<<"stdin">>, #{<<"value">> => <<"x">>}},
            {<<"run-entry">>, #{<<"class">> => <<"C">>, <<"selector">> => <<"run">>}},
            {<<"git-commit">>, #{<<"message">> => <<"m">>}},
            {<<"git-revert-file">>, #{<<"path">> => <<"a.bt">>}},
            {<<"save-class">>, #{<<"source">> => <<"x">>, <<"path">> => <<"a.bt">>}},
            {<<"kill">>, #{<<"pid">> => <<"<0.1.0>">>}}
        ]
    ].

%% A connection that may only read can still end its own session and stop its own
%% running request, and nobody else's.
read_only_connection_may_leave_and_stop_its_own_request_test_() ->
    Job = make_msg(<<"browse-classes">>),
    JobId = beamtalk_repl_protocol:get_id(Job),
    State = (authed_state())#ws_state{
        grant = [read],
        session_pid = beamtalk_test_proc:dead_pid(),
        jobs = #{beamtalk_test_proc:dead_pid() => {make_ref(), Job}}
    },
    Refused = fun(Op, Params) ->
        {Frames, _} = beamtalk_ws_handler:websocket_handle({text, op_json(Op, Params)}, State),
        Text = iolist_to_binary(json:encode(first_text(Frames))),
        binary:match(Text, <<"access, which this connection does not hold">>) =/= nomatch
    end,
    [
        ?_assertNot(Refused(<<"close">>, #{})),
        ?_assertNot(Refused(<<"interrupt">>, #{<<"target">> => JobId})),
        ?_assert(Refused(<<"close">>, #{<<"session">> => <<"sess-2">>})),
        ?_assert(Refused(<<"interrupt">>, #{})),
        ?_assert(Refused(<<"interrupt">>, #{<<"target">> => <<"another">>})),
        ?_assert(
            Refused(<<"interrupt">>, #{<<"session">> => <<"sess-2">>, <<"target">> => JobId})
        )
    ].

%% A connection with `change` and not `save` may edit the running system and is
%% refused what writes files, the index or history (ADR 0169 Decision 3).
change_without_save_refuses_ops_that_write_to_disk_test_() ->
    Grant = [read, change],
    [
        ?_test(
            ?assertMatch(
                {error, #beamtalk_error{kind = permission_denied}},
                beamtalk_repl_ops:check_access(Op, Grant)
            )
        )
     || Op <- [<<"flush">>, <<"save-native-source">>, <<"git-commit">>, <<"kill">>]
    ] ++
        [
            ?_assertEqual(ok, beamtalk_repl_ops:check_access(Op, Grant))
         || Op <- [<<"eval">>, <<"save-method">>, <<"revert-method">>, <<"browse-classes">>]
        ].

%% A decoded frame's `op` can be any JSON value: a non-String op is an unknown
%% op with a structured reply, never a crash of the connection process.
non_string_op_is_unknown_not_a_crash_test_() ->
    [
        ?_test(begin
            Json = iolist_to_binary(json:encode(#{<<"op">> => Op, <<"id">> => <<"1">>})),
            {Frames, State} = beamtalk_ws_handler:websocket_handle({text, Json}, authed_state()),
            ?assert(State#ws_state.authenticated),
            ?assertNot(lists:keymember(close, 1, Frames)),
            Text = iolist_to_binary(json:encode(first_text(Frames))),
            ?assertNotEqual(nomatch, binary:match(Text, <<"Unknown operation">>))
        end)
     || Op <- [null, true, 3.5, 1000, #{<<"a">> => 1}, [1, 2]]
    ].

%% The default grant (no `access` in the auth message) is every class, so an
%% authenticated connection keeps full access.
default_grant_is_full_access_test() ->
    ?assertEqual([read, change, save, admin], (authed_state())#ws_state.grant),
    ?assertEqual(
        {ok, [admin, change, read]},
        beamtalk_repl_ops:parse_grant(
            [<<"read">>, <<"change">>, <<"admin">>]
        )
    ),
    %% One class until ADR 0169: an older client's grant means what it did.
    ?assertEqual(
        {ok, [admin, change, read, save]},
        beamtalk_repl_ops:parse_grant([<<"read">>, <<"execute">>, <<"admin">>])
    ),
    ?assertEqual({ok, [read, change, save, admin]}, beamtalk_repl_ops:parse_grant(undefined)).

%%% ===========================================================================
%%% websocket_handle/2 — non-text frames + post-auth dispatch
%%% ===========================================================================

non_text_frame_ignored_test() ->
    State = authed_state(),
    ?assertEqual({ok, State}, beamtalk_ws_handler:websocket_handle({binary, <<1, 2, 3>>}, State)).

protocol_decode_error_returns_error_frame_test() ->
    %% Valid JSON that is not an object decodes to {error, _}, exercising the
    %% decode-error branch of handle_protocol (a non-JSON frame would instead
    %% be treated as a legacy raw-eval expression).
    {Frames, State} = beamtalk_ws_handler:websocket_handle({text, <<"[1,2,3]">>}, authed_state()),
    ?assert(State#ws_state.authenticated),
    ?assertMatch([{text, _} | _], Frames),
    %% BT-6274: a structured error with `status`; no `id` (none could be read)
    %% and no legacy `"type":"error"`.
    Decoded = first_text(Frames),
    ?assert(lists:member(<<"error">>, maps:get(<<"status">>, Decoded))),
    ?assert(is_binary(maps:get(<<"error">>, Decoded))),
    ?assertNot(maps:is_key(<<"id">>, Decoded)),
    ?assertNot(maps:is_key(<<"type">>, Decoded)).

eval_empty_code_returns_error_test() ->
    Json = op_json(<<"eval">>, #{<<"code">> => <<>>}),
    {Frames, _State} = beamtalk_ws_handler:websocket_handle({text, Json}, authed_state()),
    Decoded = first_text(Frames),
    ?assert(maps:is_key(<<"error">>, Decoded) orelse maps:is_key(<<"status">>, Decoded)).

eval_non_binary_code_returns_error_test() ->
    Json = op_json(<<"eval">>, #{<<"code">> => 42}),
    {Frames, _State} = beamtalk_ws_handler:websocket_handle({text, Json}, authed_state()),
    ?assertMatch([{text, _} | _], Frames),
    ?assertNotEqual(
        nomatch, binary:match(maps:get(<<"error">>, first_text(Frames)), <<"Invalid code type">>)
    ).

eval_with_dead_session_returns_session_down_test() ->
    Json = op_json(<<"eval">>, #{<<"code">> => <<"1 + 1">>}),
    State = (authed_state())#ws_state{session_pid = beamtalk_test_proc:dead_pid()},
    {Frames, _State} = beamtalk_ws_handler:websocket_handle({text, Json}, State),
    ?assertMatch([{text, _} | _], Frames).

eval_with_live_session_sets_pending_test() ->
    Json = op_json(<<"eval">>, #{<<"code">> => <<"1 + 1">>}),
    %% session_pid = self() is alive; eval_async is a cast to our own mailbox.
    {ok, State1} = beamtalk_ws_handler:websocket_handle({text, Json}, authed_state()),
    ?assertNotEqual(undefined, State1#ws_state.pending_eval),
    %% The cast we sent ourselves: a plain (non-trace) streaming eval.
    ?awaitMessage({'$gen_cast', {eval_async, "1 + 1", _, #{trace := false}}}, 0).

%% BT-5728: `trace` reaches the streaming eval, and a non-String `code` is the
%% same structured `invalid_code` error the synchronous path returns.
eval_with_trace_requests_trace_mode_test() ->
    Json = op_json(<<"eval">>, #{<<"code">> => <<"1 + 1">>, <<"trace">> => true}),
    {ok, State1} = beamtalk_ws_handler:websocket_handle({text, Json}, authed_state()),
    ?assertNotEqual(undefined, State1#ws_state.pending_eval),
    ?awaitMessage({'$gen_cast', {eval_async, "1 + 1", _, #{trace := true}}}, 0).

eval_trace_done_sends_steps_and_clears_pending_test() ->
    State = (authed_state())#ws_state{pending_eval = make_msg(<<"eval">>)},
    {Frames, State1} = beamtalk_ws_handler:websocket_info(
        {eval_trace_done, [{<<"1 + 1">>, 2}], <<>>, []}, State
    ),
    ?assertEqual(undefined, State1#ws_state.pending_eval),
    ?assertMatch(
        #{<<"steps">> := [#{<<"src">> := <<"1 + 1">>, <<"value">> := 2}]}, first_text(Frames)
    ).

late_eval_trace_done_dropped_test() ->
    State = authed_state(),
    ?assertEqual(
        {ok, State}, beamtalk_ws_handler:websocket_info({eval_trace_done, [], <<>>, []}, State)
    ).

eval_when_already_pending_returns_busy_test() ->
    Json = op_json(<<"eval">>, #{<<"code">> => <<"2 + 2">>}),
    State = (authed_state())#ws_state{pending_eval = make_msg(<<"eval">>)},
    {Frames, _State} = beamtalk_ws_handler:websocket_handle({text, Json}, State),
    ?assertMatch([{text, _} | _], Frames).

%%% ===========================================================================
%%% websocket_handle/2 — run-entry op (selector shape validation)
%%% ===========================================================================

run_entry_multi_keyword_selector_rejected_test() ->
    %% A direct WebSocket client sending a multi-keyword selector
    %% must get a clear rejection, not a bare badarg/DNU from class_send/3.
    Json = op_json(<<"run-entry">>, #{
        <<"class">> => <<"Greeter">>,
        <<"selector">> => <<"run:with:">>,
        <<"args">> => []
    }),
    {Frames, State} = beamtalk_ws_handler:websocket_handle({text, Json}, authed_state()),
    ?assertEqual(undefined, State#ws_state.pending_eval),
    Decoded = first_text(Frames),
    ?assert(maps:is_key(<<"error">>, Decoded)),
    ?assertNotEqual(
        nomatch, binary:match(maps:get(<<"error">>, Decoded), <<"arity-1 keyword">>)
    ).

run_entry_interior_colon_selector_rejected_test() ->
    %% A single colon that isn't trailing (`at:put`) is not a valid keyword
    %% selector shape either.
    Json = op_json(<<"run-entry">>, #{
        <<"class">> => <<"Greeter">>,
        <<"selector">> => <<"at:put">>,
        <<"args">> => []
    }),
    {Frames, State} = beamtalk_ws_handler:websocket_handle({text, Json}, authed_state()),
    ?assertEqual(undefined, State#ws_state.pending_eval),
    Decoded = first_text(Frames),
    ?assertNotEqual(
        nomatch, binary:match(maps:get(<<"error">>, Decoded), <<"arity-1 keyword">>)
    ).

run_entry_unary_selector_accepted_test() ->
    Json = op_json(<<"run-entry">>, #{
        <<"class">> => <<"Greeter">>,
        <<"selector">> => <<"run">>,
        <<"args">> => []
    }),
    {ok, State1} = beamtalk_ws_handler:websocket_handle({text, Json}, authed_state()),
    ?assertNotEqual(undefined, State1#ws_state.pending_eval),
    ?awaitMessage({'$gen_cast', {dispatch_async, <<"Greeter">>, <<"run">>, [], _, _}}, 0).

run_entry_single_keyword_selector_accepted_test() ->
    Json = op_json(<<"run-entry">>, #{
        <<"class">> => <<"Greeter">>,
        <<"selector">> => <<"main:">>,
        <<"args">> => [<<"a">>, <<"b">>]
    }),
    {ok, State1} = beamtalk_ws_handler:websocket_handle({text, Json}, authed_state()),
    ?assertNotEqual(undefined, State1#ws_state.pending_eval),
    ?awaitMessage(
        {'$gen_cast', {dispatch_async, <<"Greeter">>, <<"main:">>, [<<"a">>, <<"b">>], _, _}}, 0
    ).

stdin_without_pending_input_errors_test() ->
    Json = op_json(<<"stdin">>, #{<<"value">> => <<"hello\n">>}),
    {Frames, _State} = beamtalk_ws_handler:websocket_handle({text, Json}, authed_state()),
    ?assertMatch([{text, _} | _], Frames).

stdin_with_pending_routes_value_test() ->
    Ref = make_ref(),
    State = (authed_state())#ws_state{io_capture_pid = self(), stdin_ref = Ref},
    Json = op_json(<<"stdin">>, #{<<"value">> => <<"line\n">>}),
    {ok, State1} = beamtalk_ws_handler:websocket_handle({text, Json}, State),
    ?assertEqual(undefined, State1#ws_state.io_capture_pid),
    ?assertEqual(undefined, State1#ws_state.stdin_ref),
    ?awaitMessage({stdin_input, Ref, <<"line\n">>}, 500).

stdin_with_pending_routes_eof_test() ->
    Ref = make_ref(),
    State = (authed_state())#ws_state{io_capture_pid = self(), stdin_ref = Ref},
    Json = op_json(<<"stdin">>, #{<<"value">> => <<"eof">>}),
    {ok, _State1} = beamtalk_ws_handler:websocket_handle({text, Json}, State),
    ?awaitMessage({stdin_input, Ref, eof}, 500).

stdin_with_pending_invalid_value_errors_test() ->
    Ref = make_ref(),
    State = (authed_state())#ws_state{io_capture_pid = self(), stdin_ref = Ref},
    Json = op_json(<<"stdin">>, #{<<"value">> => 99}),
    {Frames, State1} = beamtalk_ws_handler:websocket_handle({text, Json}, State),
    %% Invalid value keeps the capture pid so the client can retry.
    ?assertEqual(self(), State1#ws_state.io_capture_pid),
    ?assertMatch([{text, _} | _], Frames).

subscribe_logs_sets_subscribed_test() ->
    Json = op_json(<<"subscribe-logs">>, #{<<"level">> => <<"warning">>}),
    {Frames, State1} = beamtalk_ws_handler:websocket_handle({text, Json}, authed_state()),
    ?assert(State1#ws_state.log_subscribed),
    ?assertMatch([{text, _} | _], Frames),
    %% Re-subscribe path (already subscribed -> unsubscribe then subscribe).
    Json2 = op_json(<<"subscribe-logs">>, #{<<"level">> => <<"error">>}),
    {_, State2} = beamtalk_ws_handler:websocket_handle({text, Json2}, State1),
    ?assert(State2#ws_state.log_subscribed),
    %% Clean up subscription.
    beamtalk_ws_log_handler:unsubscribe().

unsubscribe_logs_clears_subscribed_test() ->
    State = (authed_state())#ws_state{log_subscribed = true},
    Json = op_json(<<"unsubscribe-logs">>, #{}),
    {Frames, State1} = beamtalk_ws_handler:websocket_handle({text, Json}, State),
    ?assertEqual(false, State1#ws_state.log_subscribed),
    ?assertMatch([{text, _} | _], Frames).

%% BT-6274: a refused `shutdown` is the ops layer's structured error: `status`
%% carries `error`, `error` holds the message, and the request's `id` is
%% echoed. It is never the id-less legacy `{"type":"error"}` frame, which
%% `workspace stop` read as an accepted shutdown.
assert_shutdown_refused(Params) ->
    Json = op_json(<<"shutdown">>, Params),
    {Frames, _State} = beamtalk_ws_handler:websocket_handle({text, Json}, authed_state()),
    ?assertMatch([{text, _}], Frames),
    Decoded = first_text(Frames),
    ?assertEqual(<<"req-1">>, maps:get(<<"id">>, Decoded)),
    ?assert(lists:member(<<"error">>, maps:get(<<"status">>, Decoded))),
    ?assert(is_binary(maps:get(<<"error">>, Decoded))),
    ?assertEqual(<<"auth_error">>, maps:get(<<"error_kind">>, Decoded)),
    ?assertNot(maps:is_key(<<"type">>, Decoded)).

shutdown_missing_cookie_denied_test() ->
    %% A missing cookie is an auth refusal, not `missing_parameter` (BT-6243).
    assert_shutdown_refused(#{}).

shutdown_invalid_cookie_denied_test() ->
    assert_shutdown_refused(#{<<"cookie">> => <<"wrong-cookie-value-here">>}).

%% NB: the valid-cookie shutdown success path is deliberately NOT tested here.
%% On a valid cookie the handler arms `send_after(100, beamtalk_repl_server,
%% shutdown_requested)`, and `beamtalk_repl_server` handles that message by
%% calling `init:stop()` — halting the whole node. Firing it from an in-node
%% EUnit suite (where other tests start a real `beamtalk_repl_server`) would be
%% an order/timing-dependent way to kill the entire run. That branch is covered
%% by the WebSocket E2E surface instead.

shutdown_non_binary_cookie_denied_test() ->
    assert_shutdown_refused(#{<<"cookie">> => 42}).

subscribe_logs_all_levels_test() ->
    %% Drive every parse_log_level/1 clause and the no-level default.
    Levels = [
        <<"emergency">>,
        <<"alert">>,
        <<"critical">>,
        <<"error">>,
        <<"warning">>,
        <<"notice">>,
        <<"info">>,
        <<"debug">>
    ],
    lists:foreach(
        fun(Level) ->
            Json = op_json(<<"subscribe-logs">>, #{<<"level">> => Level}),
            {_, S} = beamtalk_ws_handler:websocket_handle({text, Json}, authed_state()),
            ?assert(S#ws_state.log_subscribed)
        end,
        Levels
    ),
    %% No level key -> defaults to debug.
    NoLevel = op_json(<<"subscribe-logs">>, #{}),
    {_, S2} = beamtalk_ws_handler:websocket_handle({text, NoLevel}, authed_state()),
    ?assert(S2#ws_state.log_subscribed),
    beamtalk_ws_log_handler:unsubscribe().

%% BT-5018: an unknown level used to become `debug`, the most verbose stream.
%% It is now an error and leaves the subscription exactly as it was.
%% White-box: reads the log-subscriber table to check a refused level leaves no row; the handler has no public reader.
subscribe_logs_unknown_level_is_an_error_test() ->
    beamtalk_ws_log_handler:unsubscribe(),
    lists:foreach(
        fun(Bad) ->
            Json = op_json(<<"subscribe-logs">>, #{<<"level">> => Bad}),
            {Frames, S} = beamtalk_ws_handler:websocket_handle({text, Json}, authed_state()),
            Decoded = first_text(Frames),
            ?assertMatch([<<"done">>, <<"error">>], maps:get(<<"status">>, Decoded)),
            ?assertMatch(<<_/binary>>, maps:get(<<"error">>, Decoded)),
            ?assertNot(S#ws_state.log_subscribed),
            ?assertEqual([], ets:lookup(beamtalk_ws_log_subscribers, self()))
        end,
        [<<"bogus-level">>, <<"DEBUG">>, 7, null]
    ).

%% An unknown level on an existing subscription keeps the old level.
%% White-box: reads the log-subscriber table to check the existing subscription keeps its level; the handler has no public reader.
subscribe_logs_unknown_level_keeps_existing_subscription_test() ->
    Ok = op_json(<<"subscribe-logs">>, #{<<"level">> => <<"error">>}),
    {_, S1} = beamtalk_ws_handler:websocket_handle({text, Ok}, authed_state()),
    Bad = op_json(<<"subscribe-logs">>, #{<<"level">> => <<"nope">>}),
    {Frames, S2} = beamtalk_ws_handler:websocket_handle({text, Bad}, S1),
    ?assertMatch([<<"done">>, <<"error">>], maps:get(<<"status">>, first_text(Frames))),
    ?assert(S2#ws_state.log_subscribed),
    ?assertMatch([{_, error, _, _}], ets:lookup(beamtalk_ws_log_subscribers, self())),
    beamtalk_ws_log_handler:unsubscribe().

%% BT-5018: changing the level 50 times must not grow the processes watching
%% the connection (each change used to leak one unlinked monitor process).
subscribe_logs_level_changes_do_not_leak_processes_test() ->
    Before = length(element(2, process_info(self(), monitored_by))),
    Levels = [<<"debug">>, <<"info">>, <<"warning">>, <<"error">>],
    State = lists:foldl(
        fun(N, S0) ->
            Json = op_json(<<"subscribe-logs">>, #{<<"level">> => lists:nth(N rem 4 + 1, Levels)}),
            {_, S} = beamtalk_ws_handler:websocket_handle({text, Json}, S0),
            S
        end,
        authed_state(),
        lists:seq(1, 50)
    ),
    ?assert(State#ws_state.log_subscribed),
    ok = beamtalk_test_wait:until(fun() ->
        length(element(2, process_info(self(), monitored_by))) >= Before + 1
    end),
    ?assertEqual(Before + 1, length(element(2, process_info(self(), monitored_by)))),
    Off = op_json(<<"unsubscribe-logs">>, #{}),
    {_, _} = beamtalk_ws_handler:websocket_handle({text, Off}, State),
    ok = beamtalk_test_wait:until(fun() ->
        length(element(2, process_info(self(), monitored_by))) =:= Before
    end).

%%% ===========================================================================
%%% websocket_info/2 — streaming + push frames (authenticated, pending eval)
%%% ===========================================================================

eval_out_streams_chunk_test() ->
    State = (authed_state())#ws_state{pending_eval = make_msg(<<"eval">>)},
    Reply = beamtalk_ws_handler:websocket_info({eval_out, <<"chunk">>}, State),
    %% Either streams a text frame or (legacy client) drops to {ok, State}.
    ?assert(element(1, Reply) =:= ok orelse is_list(element(1, Reply))).

need_input_sets_capture_pid_test() ->
    State = (authed_state())#ws_state{pending_eval = make_msg(<<"eval">>)},
    Ref = make_ref(),
    {Frames, State1} = beamtalk_ws_handler:websocket_info(
        {need_input, self(), Ref, <<"Name? ">>}, State
    ),
    ?assertEqual(self(), State1#ws_state.io_capture_pid),
    ?assertEqual(Ref, State1#ws_state.stdin_ref),
    ?assertMatch([{text, _} | _], Frames).

eval_done_sends_result_and_clears_pending_test() ->
    State = (authed_state())#ws_state{pending_eval = make_msg(<<"eval">>)},
    {Frames, State1} = beamtalk_ws_handler:websocket_info(
        {eval_done, 42, <<"out">>, []}, State
    ),
    ?assertEqual(undefined, State1#ws_state.pending_eval),
    ?assertMatch([{text, _} | _], Frames).

eval_error_sends_error_and_clears_pending_test() ->
    State = (authed_state())#ws_state{pending_eval = make_msg(<<"eval">>)},
    {Frames, State1} = beamtalk_ws_handler:websocket_info(
        {eval_error, {error, boom}, <<>>, []}, State
    ),
    ?assertEqual(undefined, State1#ws_state.pending_eval),
    ?assertMatch([{text, _} | _], Frames).

%% BT-4819: the real async path unwraps the reason for the message, so the
%% frames must be taken from the raw `{eval_error, Class, ExObj}` first.
eval_error_response_carries_frames_test() ->
    State = (authed_state())#ws_state{pending_eval = make_msg(<<"eval">>)},
    Stack = [
        {lists, foldl, 3, [{file, "lists.erl"}, {line, 2471}]},
        {gen_server, try_handle_call, 4, [{file, "gen_server.erl"}, {line, 1}]}
    ],
    ExObj = beamtalk_exception_handler:ensure_wrapped(error, badarg, Stack),
    {[{text, Json}], _} = beamtalk_ws_handler:websocket_info(
        {eval_error, {eval_error, error, ExObj}, <<>>, []}, State
    ),
    #{<<"frames">> := [First, Second], <<"error">> := _} = json:decode(Json),
    ?assertEqual(<<"lists:foldl/3 (lists.erl:2471)">>, maps:get(<<"display">>, First)),
    ?assertEqual(<<"lists">>, maps:get(<<"module">>, First)),
    ?assertEqual(false, maps:get(<<"hidden">>, First)),
    ?assertEqual(true, maps:get(<<"hidden">>, Second)).

eval_error_with_compile_location_test() ->
    %% A compile_error reason carrying line + hint exercises
    %% extract_compile_error_location/1's success branch.
    State = (authed_state())#ws_state{pending_eval = make_msg(<<"eval">>)},
    Reason = {compile_error, [#{line => 7, hint => <<"missing period">>}]},
    {Frames, State1} = beamtalk_ws_handler:websocket_info(
        {eval_error, Reason, <<>>, []}, State
    ),
    ?assertEqual(undefined, State1#ws_state.pending_eval),
    ?assertMatch([{text, _} | _], Frames).

eval_error_with_compile_error_no_line_test() ->
    %% compile_error whose diagnostic map lacks a line falls to the #{} branch.
    State = (authed_state())#ws_state{pending_eval = make_msg(<<"eval">>)},
    Reason = {compile_error, [#{message => <<"oops">>}]},
    {Frames, _State1} = beamtalk_ws_handler:websocket_info(
        {eval_error, Reason, <<>>, []}, State
    ),
    ?assertMatch([{text, _} | _], Frames).

%% The push streams arrive as `{beamtalk_announcement, SubRef,
%% Class, Handler, Event}` tuples from the SystemAnnouncer bus. `ann/2` builds one
%% with a fresh ref and the inert push-handler term the facade registers.
ann(Class, Event) ->
    {beamtalk_announcement, make_ref(), Class, repl_push_subscription, Event}.

bindings_changed_pushes_frame_test() ->
    Event = #{
        '$beamtalk_class' => 'BindingChanged',
        name => x,
        value => 1,
        sessionId => <<"sess-1">>
    },
    {Frames, _State} = beamtalk_ws_handler:websocket_info(
        ann('BindingChanged', Event), authed_state()
    ),
    Decoded = first_text(Frames),
    ?assertEqual(<<"bindings">>, maps:get(<<"channel">>, Decoded)),
    ?assertEqual(<<"changed">>, maps:get(<<"event">>, Decoded)),
    ?assertEqual(<<"sess-1">>, maps:get(<<"session">>, maps:get(<<"data">>, Decoded))).

bindings_changed_nil_session_pushes_null_test() ->
    Event = #{'$beamtalk_class' => 'BindingChanged', name => x, value => 1, sessionId => nil},
    {Frames, _State} = beamtalk_ws_handler:websocket_info(
        ann('BindingChanged', Event), authed_state()
    ),
    Decoded = first_text(Frames),
    ?assertEqual(null, maps:get(<<"session">>, maps:get(<<"data">>, Decoded))).

transcript_output_pushes_frame_test() ->
    {Frames, _State} = beamtalk_ws_handler:websocket_info(
        {transcript_output, <<"hello">>}, authed_state()
    ),
    Decoded = first_text(Frames),
    ?assertEqual(<<"transcript">>, maps:get(<<"push">>, Decoded)).

%% BT-5018: `show:` of an unchecked string (`asStringUnchecked`) puts invalid
%% UTF-8 on the transcript; `json:encode/1` raises on it, which killed the
%% connection. The push now carries the hex rendering `ensure_utf8/1` gives.
transcript_output_invalid_utf8_keeps_connection_test() ->
    Bad = <<"ok ", 255, 254, " tail">>,
    {Frames, State} = beamtalk_ws_handler:websocket_info(
        {transcript_output, Bad}, authed_state()
    ),
    Decoded = first_text(Frames),
    ?assertEqual(<<"transcript">>, maps:get(<<"push">>, Decoded)),
    ?assertEqual(<<"<<">>, binary:part(maps:get(<<"text">>, Decoded), 0, 2)),
    %% (`json:decode/1` already rejects invalid UTF-8; this pins that the push survived.)
    ?assertMatch(<<_/binary>>, maps:get(<<"text">>, Decoded)),
    ?assert(State#ws_state.authenticated),
    %% Valid UTF-8 (including multi-byte) is passed through untouched.
    {Ok, _} = beamtalk_ws_handler:websocket_info(
        {transcript_output, <<"caf", 195, 169>>}, authed_state()
    ),
    ?assertEqual(<<"caf", 195, 169>>, maps:get(<<"text">>, first_text(Ok))).

actor_spawned_pushes_frame_test() ->
    Event = #{'$beamtalk_class' => 'ActorSpawned', actorClass => 'Counter', pid => self()},
    {Frames, _State} = beamtalk_ws_handler:websocket_info(
        ann('ActorSpawned', Event), authed_state()
    ),
    Decoded = first_text(Frames),
    ?assertEqual(<<"actors">>, maps:get(<<"channel">>, Decoded)),
    ?assertEqual(<<"spawned">>, maps:get(<<"event">>, Decoded)),
    Data = maps:get(<<"data">>, Decoded),
    ?assertEqual(<<"Counter">>, maps:get(<<"class">>, Data)),
    %% The live spawned frame does not carry spawned_at (the typed
    %% ActorSpawned event has no such field — the connect snapshot still does).
    ?assertNot(maps:is_key(<<"spawned_at">>, Data)).

%% ADR 0150: the connect snapshot is one actor scan; the feed it returns drops
%% the `ActorSpawned` announcement for an actor that is already in the snapshot
%% (spawned between subscribe and scan), and only that one.
actor_snapshot_lists_live_actor_and_dedupes_its_announcement_test() ->
    {ok, ActorPid} = beamtalk_actor:safe_spawn_linked(test_counter, 0),
    try
        {Frames, Feed} = beamtalk_ws_handler:actor_snapshot_frames(),
        PidBin = list_to_binary(pid_to_list(ActorPid)),
        Mine = [
            D
         || {text, J} <- Frames,
            #{<<"data">> := #{<<"pid">> := P} = D} <- [json:decode(J)],
            P =:= PidBin
        ],
        ?assertMatch([#{<<"class">> := <<"Counter">>, <<"spawned_at">> := _}], Mine),
        State = (authed_state())#ws_state{actor_feed = Feed},
        Event = #{'$beamtalk_class' => 'ActorSpawned', actorClass => 'Counter', pid => ActorPid},
        %% Announced between subscribe and scan: already shown, so not pushed again
        {[], State1} = beamtalk_ws_handler:websocket_info(ann('ActorSpawned', Event), State),
        %% An actor the snapshot did not hold is pushed
        Idle = beamtalk_test_proc:spawn_idle(),
        Other = #{'$beamtalk_class' => 'ActorSpawned', actorClass => 'Counter', pid => Idle},
        {OtherFrames, _} = beamtalk_ws_handler:websocket_info(ann('ActorSpawned', Other), State1),
        ?assertMatch([{text, _}], OtherFrames)
    after
        unlink(ActorPid),
        exit(ActorPid, kill)
    end.

actor_stopped_pushes_frame_test() ->
    Event = #{
        '$beamtalk_class' => 'ActorStopped',
        actorClass => 'Counter',
        pid => self(),
        reason => normal
    },
    {Frames, _State} = beamtalk_ws_handler:websocket_info(
        ann('ActorStopped', Event), authed_state()
    ),
    Decoded = first_text(Frames),
    ?assertEqual(<<"stopped">>, maps:get(<<"event">>, Decoded)),
    %% reason is the typed normalized symbol, not a ~P-formatted term.
    ?assertEqual(<<"normal">>, maps:get(<<"reason">>, maps:get(<<"data">>, Decoded))).

actor_stopped_unknown_class_test() ->
    %% A missing actorClass defaults to the typed `#unknown` symbol.
    Event = #{'$beamtalk_class' => 'ActorStopped', pid => self(), reason => crashed},
    {Frames, _State} = beamtalk_ws_handler:websocket_info(
        ann('ActorStopped', Event), authed_state()
    ),
    Data = maps:get(<<"data">>, first_text(Frames)),
    ?assertEqual(<<"unknown">>, maps:get(<<"class">>, Data)),
    ?assertEqual(<<"crashed">>, maps:get(<<"reason">>, Data)).

class_loaded_pushes_frame_test() ->
    Event = #{'$beamtalk_class' => 'ClassLoaded', className => 'Counter'},
    {Frames, _State} = beamtalk_ws_handler:websocket_info(
        ann('ClassLoaded', Event), authed_state()
    ),
    Decoded = first_text(Frames),
    ?assertEqual(<<"classes">>, maps:get(<<"channel">>, Decoded)),
    ?assertEqual(<<"loaded">>, maps:get(<<"event">>, Decoded)),
    ?assertEqual(<<"Counter">>, maps:get(<<"class">>, maps:get(<<"data">>, Decoded))).

class_removed_pushes_frame_test() ->
    %% ClassRemoved is visible on the bus-backed `classes` stream.
    Event = #{'$beamtalk_class' => 'ClassRemoved', className => 'Counter'},
    {Frames, _State} = beamtalk_ws_handler:websocket_info(
        ann('ClassRemoved', Event), authed_state()
    ),
    Decoded = first_text(Frames),
    ?assertEqual(<<"classes">>, maps:get(<<"channel">>, Decoded)),
    ?assertEqual(<<"removed">>, maps:get(<<"event">>, Decoded)),
    ?assertEqual(<<"Counter">>, maps:get(<<"class">>, maps:get(<<"data">>, Decoded))).

flush_completed_normalises_files_test() ->
    %% Mix of binary, charlist, and invalid entries exercises every
    %% normalise_files_for_push/1 branch. No `fileKinds` key at all — an
    %% older producer shape — must default to an empty list rather than
    %% crash (backward-compat tolerance).
    Files = [<<"src/a.bt">>, "src/b.bt", 12345, {bad, tuple}],
    Event = #{'$beamtalk_class' => 'FlushCompleted', files => Files},
    {Frames, _State} = beamtalk_ws_handler:websocket_info(
        ann('FlushCompleted', Event), authed_state()
    ),
    Decoded = first_text(Frames),
    ?assertEqual(<<"workspace">>, maps:get(<<"channel">>, Decoded)),
    ?assertEqual(<<"flush_completed">>, maps:get(<<"event">>, Decoded)),
    Data = maps:get(<<"data">>, Decoded),
    Out = maps:get(<<"files">>, Data),
    %% Only the two valid path entries survive.
    ?assertEqual([<<"src/a.bt">>, <<"src/b.bt">>], Out),
    ?assertEqual([], maps:get(<<"fileKinds">>, Data)).

%% ADR 0113 LSP follow-up: `fileKinds` entries round-trip as
%% `{"file": ..., "kind": ...}` JSON objects, with a malformed entry (missing
%% key, non-binary file, non-atom kind) dropped rather than crashing the push
%% frame — mirrors `flush_completed_normalises_files_test`'s coverage of
%% `normalise_files_for_push/1` for the new `normalise_file_kinds_for_push/1`.
flush_completed_normalises_file_kinds_test() ->
    FileKinds = [
        #{file => <<"src/greeter.bt">>, kind => 'new-class'},
        #{file => <<"src/widget.bt">>, kind => 'remove-class'},
        #{file => <<"src/counter.bt">>, kind => instance},
        %% Malformed: dropped, not surfaced.
        #{file => <<"src/bad.bt">>, kind => <<"not-an-atom">>},
        #{kind => instance},
        not_a_map
    ],
    Event = #{
        '$beamtalk_class' => 'FlushCompleted',
        files => [<<"src/greeter.bt">>, <<"src/widget.bt">>, <<"src/counter.bt">>],
        fileKinds => FileKinds
    },
    {Frames, _State} = beamtalk_ws_handler:websocket_info(
        ann('FlushCompleted', Event), authed_state()
    ),
    Decoded = first_text(Frames),
    Out = maps:get(<<"fileKinds">>, maps:get(<<"data">>, Decoded)),
    ?assertEqual(
        [
            #{<<"file">> => <<"src/greeter.bt">>, <<"kind">> => <<"new-class">>},
            #{<<"file">> => <<"src/widget.bt">>, <<"kind">> => <<"remove-class">>},
            #{<<"file">> => <<"src/counter.bt">>, <<"kind">> => <<"instance">>}
        ],
        Out
    ).

%% ADR 0114 LSP follow-up: a `'rename-class'`-kind entry's
%% `oldFile` round-trips as `"oldFile"`; a non-binary `oldFile` is dropped
%% but the rest of the entry survives (degrades to the ordinary-patch
%% shape rather than losing the whole entry).
flush_completed_normalises_file_kinds_old_file_test() ->
    FileKinds = [
        #{
            file => <<"src/accumulator.bt">>,
            kind => 'rename-class',
            oldFile => <<"src/counter.bt">>
        },
        #{file => <<"src/widget.bt">>, kind => 'rename-class'},
        #{file => <<"src/gadget.bt">>, kind => 'rename-class', oldFile => not_a_binary}
    ],
    Event = #{
        '$beamtalk_class' => 'FlushCompleted',
        files => [<<"src/accumulator.bt">>, <<"src/widget.bt">>, <<"src/gadget.bt">>],
        fileKinds => FileKinds
    },
    {Frames, _State} = beamtalk_ws_handler:websocket_info(
        ann('FlushCompleted', Event), authed_state()
    ),
    Decoded = first_text(Frames),
    Out = maps:get(<<"fileKinds">>, maps:get(<<"data">>, Decoded)),
    ?assertEqual(
        [
            #{
                <<"file">> => <<"src/accumulator.bt">>,
                <<"kind">> => <<"rename-class">>,
                <<"oldFile">> => <<"src/counter.bt">>
            },
            #{<<"file">> => <<"src/widget.bt">>, <<"kind">> => <<"rename-class">>},
            #{<<"file">> => <<"src/gadget.bt">>, <<"kind">> => <<"rename-class">>}
        ],
        Out
    ).

%% ADR 0105 Phase 1: the reload_check/completed push frame —
%% `beamtalk_repl_loader_recheck:publish/3`'s `'ReloadCheckCompleted'`
%% announcement, re-encoded as JSON.
reload_check_completed_pushes_frame_test() ->
    Finding = #{
        owner => <<"Dashboard">>,
        changed_class => <<"Counter">>,
        selector => <<"getCount">>,
        classification => signature_change,
        severity => <<"warning">>,
        category => <<"Dnu">>,
        message => <<"String does not understand '+'">>,
        note => undefined,
        sites => [#{method => <<"refresh">>, line => 14}],
        start => 0,
        'end' => 5
    },
    Event = #{
        '$beamtalk_class' => 'ReloadCheckCompleted',
        changedClass => <<"Counter">>,
        changedSelector => <<"getCount">>,
        classification => signature_change,
        checked => 1,
        notChecked => 0,
        capNote => undefined,
        checkedOwners => [<<"Dashboard">>],
        findings => [Finding]
    },
    {Frames, _State} = beamtalk_ws_handler:websocket_info(
        ann('ReloadCheckCompleted', Event), authed_state()
    ),
    Decoded = first_text(Frames),
    ?assertEqual(<<"reload_check">>, maps:get(<<"channel">>, Decoded)),
    ?assertEqual(<<"completed">>, maps:get(<<"event">>, Decoded)),
    Data = maps:get(<<"data">>, Decoded),
    ?assertEqual(<<"Counter">>, maps:get(<<"changedClass">>, Data)),
    ?assertEqual(<<"signature_change">>, maps:get(<<"classification">>, Data)),
    ?assertEqual(null, maps:get(<<"capNote">>, Data)),
    ?assertEqual([<<"Dashboard">>], maps:get(<<"checkedOwners">>, Data)),
    [FindingOut] = maps:get(<<"findings">>, Data),
    ?assertEqual(<<"Dashboard">>, maps:get(<<"owner">>, FindingOut)),
    ?assertEqual(null, maps:get(<<"note">>, FindingOut)),
    [SiteOut] = maps:get(<<"sites">>, FindingOut),
    ?assertEqual(14, maps:get(<<"line">>, SiteOut)).

reload_check_completed_with_cap_note_and_undefined_category_test() ->
    Finding = #{
        owner => <<"AdminPanel">>,
        changed_class => <<"Counter">>,
        selector => <<"reset">>,
        classification => removal,
        severity => <<"hint">>,
        category => undefined,
        message => <<"'Counter' does not understand 'reset'">>,
        note => <<"removed by the reload of Counter">>,
        sites => [#{method => <<"onClick">>, line => 9}],
        start => 0,
        'end' => 1
    },
    Event = #{
        '$beamtalk_class' => 'ReloadCheckCompleted',
        changedClass => <<"Counter">>,
        changedSelector => <<"reset">>,
        classification => removal,
        checked => 20,
        notChecked => 3,
        capNote => <<"3 more not checked">>,
        checkedOwners => [<<"AdminPanel">>],
        findings => [Finding]
    },
    {Frames, _State} = beamtalk_ws_handler:websocket_info(
        ann('ReloadCheckCompleted', Event), authed_state()
    ),
    Decoded = first_text(Frames),
    Data = maps:get(<<"data">>, Decoded),
    ?assertEqual(<<"3 more not checked">>, maps:get(<<"capNote">>, Data)),
    [FindingOut] = maps:get(<<"findings">>, Data),
    ?assertEqual(null, maps:get(<<"category">>, FindingOut)),
    ?assertEqual(
        <<"removed by the reload of Counter">>, maps:get(<<"note">>, FindingOut)
    ).

log_event_subscribed_pushes_frame_test() ->
    State = (authed_state())#ws_state{log_subscribed = true},
    {Frames, _State} = beamtalk_ws_handler:websocket_info(
        {log_event, #{level => <<"info">>, msg => <<"hi">>, extra => undefined}}, State
    ),
    Decoded = first_text(Frames),
    ?assertEqual(<<"logs">>, maps:get(<<"channel">>, Decoded)),
    Data = maps:get(<<"data">>, Decoded),
    ?assertEqual(<<"info">>, maps:get(<<"level">>, Data)),
    %% undefined values are stripped.
    ?assertNot(maps:is_key(<<"extra">>, Data)).

log_event_not_subscribed_dropped_test() ->
    State = (authed_state())#ws_state{log_subscribed = false},
    ?assertEqual(
        {ok, State},
        beamtalk_ws_handler:websocket_info({log_event, #{level => <<"info">>}}, State)
    ).

%%% ===========================================================================
%%% websocket_info/2 — late messages dropped when no eval pending
%%% ===========================================================================

eval_out_invalid_utf8_keeps_connection_test() ->
    Msg = make_msg(<<"eval">>),
    State = (authed_state())#ws_state{pending_eval = Msg},
    Bad = <<"out ", 255, 254>>,
    {Frames, State1} = beamtalk_ws_handler:websocket_info({eval_out, Bad}, State),
    Decoded = first_text(Frames),
    ?assertEqual(<<"<<">>, binary:part(maps:get(<<"out">>, Decoded), 0, 2)),
    ?assertEqual(Msg, State1#ws_state.pending_eval).

late_eval_out_dropped_test() ->
    State = authed_state(),
    ?assertEqual({ok, State}, beamtalk_ws_handler:websocket_info({eval_out, <<"x">>}, State)).

late_eval_done_dropped_test() ->
    State = authed_state(),
    ?assertEqual({ok, State}, beamtalk_ws_handler:websocket_info({eval_done, 1, <<>>, []}, State)).

late_eval_error_dropped_test() ->
    State = authed_state(),
    ?assertEqual(
        {ok, State}, beamtalk_ws_handler:websocket_info({eval_error, oops, <<>>, []}, State)
    ).

late_need_input_dropped_test() ->
    State = authed_state(),
    ?assertEqual(
        {ok, State},
        beamtalk_ws_handler:websocket_info({need_input, self(), make_ref(), <<"?">>}, State)
    ).

unknown_info_ignored_test() ->
    State = authed_state(),
    ?assertEqual({ok, State}, beamtalk_ws_handler:websocket_info(some_random_message, State)).

%%% ===========================================================================
%%% websocket_info/2 — session DOWN
%%% ===========================================================================

session_down_closes_and_clears_test() ->
    beamtalk_session_table:new(),
    beamtalk_session_table:insert(<<"sess-1">>, self()),
    MonRef = make_ref(),
    State = (authed_state())#ws_state{session_mon = MonRef},
    {Frames, State1} = beamtalk_ws_handler:websocket_info(
        {'DOWN', MonRef, process, self(), shutdown}, State
    ),
    ?assertEqual(false, State1#ws_state.authenticated),
    ?assertEqual(undefined, State1#ws_state.session_id),
    ?assert(lists:keymember(close, 1, Frames)).

%% A client-requested `close` stops the session via its supervisor (`shutdown`),
%% idle shutdown with `normal`: both close with 1000 (BT-5084). A crash or kill
%% keeps 1011.
session_down_close_code_test_() ->
    [
        {iolist_to_binary(io_lib:format("~p", [Reason])), fun() ->
            beamtalk_session_table:new(),
            beamtalk_session_table:insert(<<"sess-1">>, self()),
            MonRef = make_ref(),
            State = (authed_state())#ws_state{session_mon = MonRef},
            {Frames, _} = beamtalk_ws_handler:websocket_info(
                {'DOWN', MonRef, process, self(), Reason}, State
            ),
            ?assertMatch([{close, Code, <<"Session terminated">>}], Frames)
        end}
     || {Reason, Code} <- [
            {normal, 1000},
            {killed, 1011},
            {shutdown, 1000},
            {{badmatch, oops}, 1011}
        ]
    ].

%%% ===========================================================================
%%% terminate/3
%%% ===========================================================================

terminate_no_session_is_noop_test() ->
    ?assertEqual(ok, beamtalk_ws_handler:terminate(normal, #{}, unauth_state())).

terminate_with_session_unsubscribes_test() ->
    %% All five pub/sub unsubscribes are gen_server:cast (safe when the server
    %% is down) and ws_log_handler:unsubscribe guards on ets:info, so this runs
    %% without the workspace supervision tree.
    State = authed_state(),
    ?assertEqual(ok, beamtalk_ws_handler:terminate(normal, #{}, State)).

%%% ===========================================================================
%%% Authentication success + session create/resume (needs session supervisor)
%%% ===========================================================================
%%%
%%% These drive the post-auth `create_session`/`start_or_resume_session`
%%% success paths. They need a live `beamtalk_session_sup` (which spawns a real
%%% `beamtalk_repl_shell`) plus the session ETS table. The pub/sub subscribe
%%% calls are casts that are safe when their servers are down, and
%%% `actor_snapshot_frames/0` is a process scan, so this fixture stays
%%% lightweight.

session_setup() ->
    beamtalk_session_table:new(),
    case beamtalk_session_sup:start_link() of
        {ok, Pid} ->
            %% start_link links the sup to this test process; unlink so the
            %% cleanup kill below doesn't propagate and take down the runner.
            unlink(Pid),
            {started, Pid};
        {error, {already_started, Pid}} ->
            {existing, Pid}
    end.

session_cleanup({started, Pid}) ->
    case is_process_alive(Pid) of
        true ->
            exit(Pid, kill),
            beamtalk_test_wait:dead(Pid, 1000);
        false ->
            ok
    end;
session_cleanup({existing, _Pid}) ->
    %% A supervisor we didn't start (e.g. the workspace app is running in a
    %% combined eunit run) — leave it alone.
    ok.

node_cookie() ->
    atom_to_binary(erlang:get_cookie(), utf8).

auth_json(Extra) ->
    Base = #{
        <<"type">> => <<"auth">>,
        <<"cookie">> => node_cookie(),
        %% The version gate (BT-4327) requires both: default to this node's
        %% own versions so success-path tests exercise a matching client.
        %% Negative tests override one or both keys via `Extra`.
        <<"beamtalk_version">> => beamtalk_version:app_vsn(beamtalk_workspace),
        <<"protocol_version">> => ?PROTOCOL_VERSION
    },
    iolist_to_binary(json:encode(maps:merge(Base, Extra))).

%% An `auth` frame like `auth_json/1` but with NO version keys — a client
%% predating the version handshake (BT-4327).
auth_json_no_versions() ->
    iolist_to_binary(
        json:encode(#{<<"type">> => <<"auth">>, <<"cookie">> => node_cookie()})
    ).

%% Pull the first decoded text frame whose JSON has a key K equal to V.
has_frame_with(Frames, K, V) ->
    lists:any(
        fun
            ({text, Bin}) ->
                case
                    try
                        json:decode(Bin)
                    catch
                        _:_ -> error
                    end
                of
                    M when is_map(M) -> maps:get(K, M, undefined) =:= V;
                    _ -> false
                end;
            (_) ->
                false
        end,
        Frames
    ).

%% Like has_frame_with/3, but returns the decoded frame itself instead of a
%% boolean — used by the shared-corpus checks, which need to compare
%% more than one field on the matched frame.
first_frame_with(Frames, K, V) ->
    Decoded = lists:filtermap(
        fun
            ({text, Bin}) ->
                case
                    try
                        json:decode(Bin)
                    catch
                        _:_ -> error
                    end
                of
                    M when is_map(M) -> {true, M};
                    _ -> false
                end;
            (_) ->
                false
        end,
        Frames
    ),
    case [D || D <- Decoded, maps:get(K, D, undefined) =:= V] of
        [Match | _] -> Match;
        [] -> error({no_frame_with, K, V, Frames})
    end.

auth_session_test_() ->
    {foreach, fun session_setup/0, fun session_cleanup/1, [
        fun(_) -> {"auth success creates session", fun auth_success_creates_session/0} end,
        fun(_) -> {"resume alive session", fun resume_alive_session/0} end,
        fun(_) -> {"resume dead session creates new", fun resume_dead_session_creates_new/0} end,
        fun(_) -> {"resume unknown session creates new", fun resume_unknown_creates_new/0} end,
        fun(_) -> {"non-binary resume creates new", fun resume_non_binary_creates_new/0} end,
        fun(_) ->
            {"auth success matches shared wire corpus",
                fun handshake_success_matches_shared_wire_corpus/0}
        end,
        fun(_) ->
            {"shutdown surface skips version gate", fun shutdown_surface_skips_version_gate/0}
        end,
        fun(_) ->
            {"shutdown-only session rejects eval", fun shutdown_only_session_rejects_eval/0}
        end,
        fun(_) ->
            {"vscode surface checks protocol only", fun vscode_surface_checks_protocol_only/0}
        end,
        fun(_) ->
            {"normal sessions are not shutdown-restricted",
                fun shutdown_restriction_absent_for_normal_sessions/0}
        end
    ]}.

%% The `shutdown` admin surface (`workspace stop`) is exempt from the
%% version lock: stale versions still authenticate. The connection is
%% restricted to the `shutdown` op (see below), so the exemption grants
%% no compilation or eval capability.
shutdown_surface_skips_version_gate() ->
    Json = auth_json(#{
        <<"client">> => <<"shutdown">>,
        <<"beamtalk_version">> => <<"0.0.0-stale">>,
        <<"protocol_version">> => <<"0.0">>
    }),
    {Frames, State} = beamtalk_ws_handler:websocket_handle({text, Json}, unauth_state()),
    ?assert(State#ws_state.authenticated),
    ?assert(State#ws_state.shutdown_only),
    ?assert(has_frame_with(Frames, <<"type">>, <<"auth_ok">>)).

%% The VS Code extension (BT-4373) authenticates with a matching protocol
%% even when its build differs from the node's (or it sends no
%% `beamtalk_version` at all — a marketplace build has no checkout), and it
%% gets a normal, unrestricted session: it needs `eval`, `inspect`, etc.
vscode_surface_checks_protocol_only() ->
    Json = iolist_to_binary(
        json:encode(#{
            <<"type">> => <<"auth">>,
            <<"cookie">> => node_cookie(),
            <<"client">> => <<"vscode">>,
            <<"protocol_version">> => ?PROTOCOL_VERSION
        })
    ),
    {Frames, State} = beamtalk_ws_handler:websocket_handle({text, Json}, unauth_state()),
    ?assert(State#ws_state.authenticated),
    ?assertNot(State#ws_state.shutdown_only),
    ?assert(has_frame_with(Frames, <<"type">>, <<"auth_ok">>)),
    ?assert(has_frame_with(Frames, <<"op">>, <<"session-started">>)),
    {ok, _Id, Meta} = beamtalk_repl_shell:get_session_meta(State#ws_state.session_pid),
    ?assertEqual(<<"vscode">>, maps:get(kind, Meta)).

%% A version-exempt shutdown connection that tries anything but `shutdown`
%% is rejected and closed — a mismatched client must not gain eval.
shutdown_only_session_rejects_eval() ->
    AuthJson = auth_json(#{
        <<"client">> => <<"shutdown">>,
        <<"beamtalk_version">> => <<"0.0.0-stale">>,
        <<"protocol_version">> => <<"0.0">>
    }),
    {_AuthFrames, Authed} = beamtalk_ws_handler:websocket_handle(
        {text, AuthJson}, unauth_state()
    ),
    ?assert(Authed#ws_state.authenticated),
    EvalJson = iolist_to_binary(
        json:encode(#{<<"op">> => <<"eval">>, <<"id">> => <<"msg-1">>})
    ),
    {Frames, _State} = beamtalk_ws_handler:websocket_handle({text, EvalJson}, Authed),
    Decoded = first_text(Frames),
    ?assertEqual(<<"auth_error">>, maps:get(<<"type">>, Decoded)),
    ?assertNotEqual(
        nomatch, binary:match(maps:get(<<"message">>, Decoded), <<"shutdown">>)
    ),
    ?assert(lists:keymember(close, 1, Frames)).

%% A normal (non-shutdown) session is unaffected by the restriction: the
%% flag defaults to false, so eval flows to normal dispatch (covered by the
%% existing eval tests — here we only pin the flag itself).
shutdown_restriction_absent_for_normal_sessions() ->
    {ok, Pid} = beamtalk_session_sup:start_session(<<"normal-sess">>),
    beamtalk_session_table:insert(<<"normal-sess">>, Pid),
    Json = auth_json(#{<<"resume">> => <<"normal-sess">>}),
    {_Frames, State} = beamtalk_ws_handler:websocket_handle({text, Json}, unauth_state()),
    ?assert(State#ws_state.authenticated),
    ?assertNot(State#ws_state.shutdown_only).

auth_success_creates_session() ->
    {Frames, State} = beamtalk_ws_handler:websocket_handle({text, auth_json(#{})}, unauth_state()),
    ?assert(State#ws_state.authenticated),
    ?assertNotEqual(undefined, State#ws_state.session_id),
    ?assert(is_pid(State#ws_state.session_pid)),
    ?assert(has_frame_with(Frames, <<"type">>, <<"auth_ok">>)),
    ?assert(has_frame_with(Frames, <<"op">>, <<"session-started">>)).

%% Completes the shared-corpus conformance checks started above
%% (`handshake_pre_auth_frame_matches_shared_wire_corpus_test/0`,
%% `handshake_auth_error_matches_shared_wire_corpus_test/0`) with the
%% success-path frames, which need this fixture's live session supervisor.
handshake_success_matches_shared_wire_corpus() ->
    Cases = load_ws_auth_handshake_wire_corpus(),
    AuthOk = wire_corpus_case(<<"auth_ok">>, Cases),
    SessionStarted = wire_corpus_case(<<"session_started">>, Cases),
    AuthRequest = wire_corpus_case(<<"auth_request">>, Cases),
    ClientSurface = maps:get(<<"client">>, maps:get(<<"frame">>, AuthRequest)),
    Json = auth_json(#{<<"client">> => ClientSurface}),
    {Frames, State} = beamtalk_ws_handler:websocket_handle({text, Json}, unauth_state()),
    ?assert(State#ws_state.authenticated),
    assert_fixed_fields(AuthOk, first_frame_with(Frames, <<"type">>, <<"auth_ok">>)),
    assert_fixed_fields(
        SessionStarted, first_frame_with(Frames, <<"op">>, <<"session-started">>)
    ).

resume_alive_session() ->
    %% A live process registered as an existing session triggers the resume
    %% branch (monitor + auth_ok + session-started for the SAME id).
    {ok, Pid} = beamtalk_session_sup:start_session(<<"resume-me">>),
    beamtalk_session_table:insert(<<"resume-me">>, Pid),
    Json = auth_json(#{<<"resume">> => <<"resume-me">>}),
    {Frames, State} = beamtalk_ws_handler:websocket_handle({text, Json}, unauth_state()),
    ?assert(State#ws_state.authenticated),
    ?assertEqual(<<"resume-me">>, State#ws_state.session_id),
    ?assertEqual(Pid, State#ws_state.session_pid),
    ?assert(has_frame_with(Frames, <<"op">>, <<"session-started">>)).

resume_dead_session_creates_new() ->
    DeadId = <<"dead-sess">>,
    beamtalk_session_table:insert(DeadId, beamtalk_test_proc:dead_pid()),
    Json = auth_json(#{<<"resume">> => DeadId}),
    {_Frames, State} = beamtalk_ws_handler:websocket_handle({text, Json}, unauth_state()),
    ?assert(State#ws_state.authenticated),
    %% A fresh id was generated, not the dead one.
    ?assertNotEqual(DeadId, State#ws_state.session_id),
    ?assert(is_pid(State#ws_state.session_pid)).

resume_unknown_creates_new() ->
    Json = auth_json(#{<<"resume">> => <<"never-existed">>}),
    {_Frames, State} = beamtalk_ws_handler:websocket_handle({text, Json}, unauth_state()),
    ?assert(State#ws_state.authenticated),
    ?assertNotEqual(<<"never-existed">>, State#ws_state.session_id),
    ?assert(is_pid(State#ws_state.session_pid)).

resume_non_binary_creates_new() ->
    %% A non-binary resume value falls through to the catch-all clause.
    Json = auth_json(#{<<"resume">> => 12345}),
    {_Frames, State} = beamtalk_ws_handler:websocket_handle({text, Json}, unauth_state()),
    ?assert(State#ws_state.authenticated),
    ?assert(is_pid(State#ws_state.session_pid)).

%% BT-5185: an evicted unauthenticated handler closes with 1013, and a handler
%% whose cap-table owner went away closes with 1012 (service restart).
ws_handler_closes_when_evicted_or_owner_restarts_test() ->
    ?assertMatch(
        {[{close, 1013, _}], _},
        beamtalk_ws_handler:websocket_info({beamtalk_ws_conn_cap, evicted}, #ws_state{})
    ),
    %% BT-5744: a notice that arrives after the socket authenticated (it was
    %% evicted while its auth frame was being handled) is ignored.
    Authed = #ws_state{authenticated = true},
    ?assertEqual(
        {ok, Authed},
        beamtalk_ws_handler:websocket_info({beamtalk_ws_conn_cap, evicted}, Authed)
    ),
    Ref = make_ref(),
    ?assertMatch(
        {[{close, 1012, _}], #ws_state{cap_owner_mon = undefined}},
        beamtalk_ws_handler:websocket_info(
            {'DOWN', Ref, process, self(), shutdown}, #ws_state{cap_owner_mon = Ref}
        )
    ).

%%% ===========================================================================
%%% BT-5728: WebSocket eval goes through the op layer — trace parity
%%% ===========================================================================
%%%
%%% One eval-with-trace over both transports: the WebSocket async path
%%% (`websocket_handle/2` → streaming terminal → `websocket_info/2`) and the
%%% synchronous term path dist clients use (`beamtalk_repl_ops:dispatch/4`,
%%% encoded with `beamtalk_repl_ops:encode/2`). The two replies must agree,
%%% trace steps included.

eval_trace_parity_setup() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    ok = beamtalk_test_boot:compiler(),
    ok = beamtalk_test_wait:class('Object'),
    {ok, SessionPid} = beamtalk_repl_shell:start_link(<<"test-ws-eval-trace-parity">>),
    unlink(SessionPid),
    SessionPid.

eval_trace_parity_cleanup(SessionPid) ->
    beamtalk_test_proc:stop(SessionPid),
    _ = application:stop(beamtalk_compiler),
    ok.

ws_eval_trace_matches_op_dispatch_test_() ->
    {setup, fun eval_trace_parity_setup/0, fun eval_trace_parity_cleanup/1, fun(SessionPid) ->
        ?_test(begin
            Json = op_json(<<"eval">>, #{<<"code">> => <<"x := 3. x + 1">>, <<"trace">> => true}),
            State0 = (authed_state())#ws_state{session_pid = SessionPid},
            {ok, State1} = beamtalk_ws_handler:websocket_handle({text, Json}, State0),
            Msg = State1#ws_state.pending_eval,
            {[{text, WsReply}], State2} =
                beamtalk_ws_handler:websocket_info(await_eval_terminal(), State1),
            ?assertEqual(undefined, State2#ws_state.pending_eval),
            SyncReply = beamtalk_repl_ops:encode(
                beamtalk_repl_ops:dispatch(
                    <<"eval">>, beamtalk_repl_protocol:get_params(Msg), Msg, SessionPid
                ),
                Msg
            ),
            WsDecoded = json:decode(WsReply),
            ?assertEqual(json:decode(SyncReply), WsDecoded),
            ?assertMatch(
                [#{<<"src">> := _, <<"value">> := 3}, #{<<"src">> := _, <<"value">> := 4}],
                maps:get(<<"steps">>, WsDecoded, missing)
            )
        end)
    end}.

%% The first terminal message of a streaming eval, skipping streamed output.
await_eval_terminal() ->
    receive
        {eval_out, _} ->
            await_eval_terminal();
        {Tag, _, _, _} = Terminal when
            Tag =:= eval_done;
            Tag =:= eval_trace_done;
            Tag =:= eval_error;
            Tag =:= eval_script_exit
        ->
            Terminal
    after 10000 -> error(no_eval_terminal)
    end.

%%% ===========================================================================
%%% BT-5933: per-request jobs (ADR 0157 Part B), opt-in
%%% ===========================================================================

jobs_state() ->
    (authed_state())#ws_state{request_jobs = true}.

%% Receive the job's report and give it to the handler, as cowboy would.
deliver_job_reply(State) ->
    receive
        {request_job_done, _, _} = Done -> beamtalk_ws_handler:websocket_info(Done, State)
    after 5000 -> error(no_job_reply)
    end.

not_opted_in_answers_in_the_socket_process_test() ->
    {[{text, Bin}], State} = beamtalk_ws_handler:websocket_handle(
        {text, op_json(<<"describe">>, #{})}, authed_state()
    ),
    ?assertEqual(<<"req-1">>, maps:get(<<"id">>, json:decode(Bin))),
    ?assertEqual(#{}, State#ws_state.jobs).

opted_in_runs_the_op_as_a_job_test() ->
    {ok, State} = beamtalk_ws_handler:websocket_handle(
        {text, op_json(<<"describe">>, #{})}, jobs_state()
    ),
    ?assertEqual(1, map_size(State#ws_state.jobs)),
    {[{text, Bin}], State2} = deliver_job_reply(State),
    Reply = json:decode(Bin),
    ?assertEqual(<<"req-1">>, maps:get(<<"id">>, Reply)),
    ?assertEqual(#{<<"request_jobs">> => true}, maps:get(<<"capabilities">>, Reply)),
    ?assertEqual(#{}, State2#ws_state.jobs).

opted_in_interrupt_and_cancel_tests_are_not_jobs_test() ->
    %% W9: they are answered in the socket process, never queued behind a job.
    {[{text, _}], State} = beamtalk_ws_handler:websocket_handle(
        {text, op_json(<<"cancel-tests">>, #{<<"run">> => <<"r-1">>})}, jobs_state()
    ),
    ?assertEqual(#{}, State#ws_state.jobs).

opted_in_duplicate_id_is_refused_test() ->
    Session = self(),
    {ok, Pid, _} = beamtalk_repl_jobs:start(Session, <<"req-1">>, fun() ->
        receive
            never -> ok
        end
    end),
    try
        {[{text, Bin}], _} = beamtalk_ws_handler:websocket_handle(
            {text, op_json(<<"describe">>, #{})}, jobs_state()
        ),
        Reply = json:decode(Bin),
        ?assertEqual(<<"duplicate_request_id">>, maps:get(<<"error_kind">>, Reply, undefined))
    after
        exit(Pid, kill)
    end.

%% BT-6917: the job itself is tested at a real limit in
%% `beamtalk_workspace_process_limit_tests`.
opted_in_request_without_room_for_a_job_is_refused_test() ->
    meck:new(beamtalk_repl_jobs, [passthrough]),
    try
        meck:expect(beamtalk_repl_jobs, start, fun(_, _, _, _, _) -> {error, system_limit} end),
        {[{text, Bin}], State} = beamtalk_ws_handler:websocket_handle(
            {text, op_json(<<"describe">>, #{})}, jobs_state()
        ),
        Reply = json:decode(Bin),
        ?assertEqual(<<"req-1">>, maps:get(<<"id">>, Reply)),
        ?assertEqual(<<"resource_error">>, maps:get(<<"error_kind">>, Reply, undefined)),
        ?assertEqual(#{}, State#ws_state.jobs)
    after
        meck:unload(beamtalk_repl_jobs)
    end.

interrupting_a_job_answers_interrupted_test() ->
    Session = self(),
    {ok, Msg} = beamtalk_repl_protocol:decode(op_json(<<"describe">>, #{})),
    {ok, Pid, MonRef} = beamtalk_repl_jobs:start(Session, <<"req-1">>, fun() ->
        receive
            never -> ok
        end
    end),
    State = (jobs_state())#ws_state{jobs = #{Pid => {MonRef, Msg}}},
    ?assertEqual(ok, beamtalk_repl_jobs:interrupt(Session, <<"req-1">>)),
    receive
        {'DOWN', MonRef, process, Pid, _} = Down ->
            {[{text, Bin}], State2} = beamtalk_ws_handler:websocket_info(Down, State),
            ?assertEqual(<<"req-1">>, maps:get(<<"id">>, json:decode(Bin))),
            ?assertEqual(
                <<"interrupted">>, maps:get(<<"error_kind">>, json:decode(Bin), undefined)
            ),
            ?assertEqual(#{}, State2#ws_state.jobs)
    after 5000 -> error(no_down)
    end,
    ?assertEqual(not_found, beamtalk_repl_jobs:interrupt(Session, <<"req-1">>)).

%%% BT-5934: `cancel-tests` is an alias of `interrupt` for a run id (opted in)

%% A test op's request job, registered under its request id and its `run` id,
%% the way `start_request_job/3` does for `test`, `test-all` and `load-tests`.
start_test_job(Session, ReqId, RunId) ->
    Test = self(),
    {ok, Pid, MonRef} = beamtalk_repl_jobs:start(Session, ReqId, [RunId], fun() ->
        beamtalk_repl_test_runs:run(RunId, fun() ->
            Test ! {run_started, self()},
            receive
                never -> {value, never}
            end
        end)
    end),
    receive
        {run_started, _} -> ok
    after 5000 -> error(run_not_started)
    end,
    {Pid, MonRef}.

run_alias_test_() ->
    {setup,
        fun() ->
            ok = beamtalk_test_proc:stop_registered(beamtalk_repl_test_stops),
            case beamtalk_repl_test_stops:start_link() of
                {ok, Pid} -> unlink(Pid);
                {error, {already_started, _}} -> ok
            end
        end,
        fun(_) -> beamtalk_test_proc:stop_registered(beamtalk_repl_test_stops) end, [
            fun cancel_tests_interrupts_the_job_registered_under_the_run_id/0,
            fun interrupt_target_names_a_run_id_too/0,
            fun cancel_tests_without_a_job_is_unchanged/0
        ]}.

cancel_tests_interrupts_the_job_registered_under_the_run_id() ->
    {ok, Msg} = beamtalk_repl_protocol:decode(op_json(<<"test-all">>, #{})),
    {Pid, MonRef} = start_test_job(self(), <<"req-1">>, <<"run-b2-1">>),
    State = (jobs_state())#ws_state{jobs = #{Pid => {MonRef, Msg}}},
    {[{text, CancelBin}], _} = beamtalk_ws_handler:websocket_handle(
        {text, op_json(<<"cancel-tests">>, #{<<"run">> => <<"run-b2-1">>})}, State
    ),
    %% The reply to `cancel-tests` is unchanged: how many run processes stopped.
    ?assertMatch(#{<<"value">> := #{<<"stopped">> := 1}}, json:decode(CancelBin)),
    receive
        {'DOWN', MonRef, process, Pid, _} = Down ->
            {[{text, Bin}], State2} = beamtalk_ws_handler:websocket_info(Down, State),
            ?assertEqual(
                <<"interrupted">>, maps:get(<<"error_kind">>, json:decode(Bin), undefined)
            ),
            ?assertEqual(#{}, State2#ws_state.jobs)
    after 5000 -> error(no_down)
    end,
    %% The stop was consumed with the run, so the id is free again.
    ?assertEqual(
        {value, #{<<"ok">> => true}},
        beamtalk_repl_test_runs:run(<<"run-b2-1">>, fun() -> {value, #{<<"ok">> => true}} end)
    ).

interrupt_target_names_a_run_id_too() ->
    {Pid, MonRef} = start_test_job(self(), <<"req-2">>, <<"run-b2-2">>),
    ?assertEqual(ok, beamtalk_repl_jobs:interrupt(self(), <<"run-b2-2">>)),
    receive
        {'DOWN', MonRef, process, Pid, _} -> ok
    after 5000 -> error(job_not_killed)
    end,
    ?assertEqual(not_found, beamtalk_repl_jobs:interrupt(self(), <<"req-2">>)).

cancel_tests_without_a_job_is_unchanged() ->
    %% A connection that did not opt in has no job: only the run is stopped.
    ?assertEqual(
        {value, #{<<"stopped">> => 0}},
        beamtalk_repl_test_runs:cancel(<<"run-b2-3">>, self())
    ),
    ?assert(beamtalk_repl_test_stops:consume(<<"run-b2-3">>)).

job_alias_is_the_run_id_of_a_test_op_test() ->
    Params = #{<<"run">> => <<"r-9">>},
    [
        ?assertEqual(<<"r-9">>, beamtalk_repl_test_runs:job_alias(Op, Params))
     || Op <- [<<"test">>, <<"test-all">>, <<"load-tests">>]
    ],
    ?assertEqual(undefined, beamtalk_repl_test_runs:job_alias(<<"describe">>, Params)),
    ?assertEqual(undefined, beamtalk_repl_test_runs:job_alias(<<"test">>, #{})),
    ?assertEqual(undefined, beamtalk_repl_test_runs:job_alias(<<"test">>, #{<<"run">> => 7})).

terminate_kills_request_jobs_test() ->
    {ok, Pid, MonRef} = beamtalk_repl_jobs:start(self(), <<"req-9">>, fun() ->
        receive
            never -> ok
        end
    end),
    State = (jobs_state())#ws_state{jobs = #{Pid => {MonRef, undefined}}},
    ok = beamtalk_ws_handler:terminate(normal, #{}, State),
    receive
        {'DOWN', MonRef, process, Pid, killed} -> ok
    after 5000 -> error(job_not_killed)
    end.

%% BT-6001: a `flush` job writes the workspace's files, so a socket close must
%% not cut it short (BT-5648); a read-only job dies with its connection.
terminate_spares_a_flush_job_test() ->
    {ok, Msg} = beamtalk_repl_protocol:decode(op_json(<<"flush">>, #{})),
    {ok, Pid, MonRef} = beamtalk_repl_jobs:start(
        self(),
        <<"req-flush">>,
        [],
        fun() ->
            receive
                finish -> ok
            end
        end,
        #{detached => true}
    ),
    State = (jobs_state())#ws_state{jobs = #{Pid => {MonRef, Msg}}},
    ok = beamtalk_ws_handler:terminate(normal, #{}, State),
    %% sleep: proves terminate/3 does not kill a detached job
    receive
        {'DOWN', MonRef, process, Pid, _} -> error(flush_job_killed)
    after 200 -> ok
    end,
    Pid ! finish,
    receive
        {'DOWN', MonRef, process, Pid, normal} -> ok
    after 5000 -> error(flush_job_did_not_finish)
    end.

detached_job_outlives_its_owner_test() ->
    Test = self(),
    {Owner, OwnerRef} = spawn_monitor(fun() ->
        {ok, Pid, _} = beamtalk_repl_jobs:start(
            Test,
            <<"req-detached">>,
            [],
            fun() ->
                receive
                    finish -> ok
                end
            end,
            #{detached => true}
        ),
        Test ! {job, Pid}
    end),
    Job =
        receive
            {job, J} -> J
        after 5000 -> error(no_job)
        end,
    receive
        {'DOWN', OwnerRef, process, Owner, _} -> ok
    after 5000 -> error(owner_did_not_exit)
    end,
    ?assert(is_process_alive(Job)),
    exit(Job, kill).

survives_owner_names_only_writing_ops_test() ->
    ?assert(beamtalk_repl_jobs:survives_owner(<<"flush">>)),
    ?assertNot(beamtalk_repl_jobs:survives_owner(<<"eval">>)),
    ?assertNot(beamtalk_repl_jobs:survives_owner(<<"describe">>)).

job_dies_with_its_owner_without_terminate_test() ->
    %% BT-5933 review: an owner that dies without `terminate/3` must not leave
    %% its job running or registered.
    %% BT-6626: the two waits below must fit inside EUnit's 5 s test limit
    %% together. They used to be 5 s each, so a loaded runner that missed the
    %% first one hit the limit first and reported an opaque `{timeout, ...}`.
    %% The owner is monitored too, so a failed `start/3` in it (a crash, not
    %% a missing job) fails at once with its reason.
    Test = self(),
    {Owner, OwnerRef} = spawn_monitor(fun() ->
        {ok, Pid, _} = beamtalk_repl_jobs:start(Test, <<"req-owner">>, fun() ->
            receive
                never -> ok
            end
        end),
        Test ! {job, Pid},
        receive
            never -> ok
        end
    end),
    Job =
        receive
            {job, P} -> P;
            {'DOWN', OwnerRef, process, Owner, Reason} -> error({owner_failed_to_start_job, Reason})
        after 2000 -> error(no_job)
        end,
    MonRef = erlang:monitor(process, Job),
    exit(Owner, kill),
    receive
        {'DOWN', MonRef, process, Job, killed} -> ok
    after 2000 -> error(job_outlived_owner)
    end,
    ?assertEqual(not_found, beamtalk_repl_jobs:interrupt(Test, <<"req-owner">>)).

opted_in_close_by_session_id_stays_in_the_socket_process_test() ->
    %% `close` names the connection by `self()`; in a job it would name the job.
    {[{text, Bin}], State} = beamtalk_ws_handler:websocket_handle(
        {text, op_json(<<"close">>, #{<<"session">> => <<"no-such-session">>})}, jobs_state()
    ),
    ?assertEqual(<<"session_not_found">>, maps:get(<<"error_kind">>, json:decode(Bin))),
    ?assertEqual(#{}, State#ws_state.jobs).

%% Cowboy hands `websocket_info/2` the mailbox in arrival order, not a chosen
%% message first. `interrupt/2` queues its verdict before the kill's `'DOWN'`, so
%% the verdict is handled first (BT-6414).
interrupting_a_job_answers_interrupted_with_the_mailbox_in_arrival_order_test() ->
    Session = self(),
    {ok, Msg} = beamtalk_repl_protocol:decode(op_json(<<"describe">>, #{})),
    {ok, Pid, MonRef} = beamtalk_repl_jobs:start(Session, <<"req-order">>, fun() ->
        receive
            never -> ok
        end
    end),
    State = (jobs_state())#ws_state{jobs = #{Pid => {MonRef, Msg}}},
    ?assertEqual(ok, beamtalk_repl_jobs:interrupt(Session, <<"req-order">>)),
    {Frames, State2} = replay_mailbox_until_down(Pid, State, []),
    [Bin] = [B || {text, B} <- Frames],
    ?assertEqual(<<"interrupted">>, maps:get(<<"error_kind">>, json:decode(Bin), undefined)),
    ?assertEqual(#{}, State2#ws_state.jobs).

%% Two jobs of one session can go by the same id, one of them by its `run` id.
interrupting_an_own_request_leaves_another_connections_job_of_that_name_test() ->
    Session = self(),
    Wait = fun() ->
        receive
            never -> ok
        end
    end,
    Request = op_json(<<"describe">>, #{<<"id">> => <<"same">>}),
    {ok, Msg} = beamtalk_repl_protocol:decode(Request),
    {ok, Own, OwnRef} = beamtalk_repl_jobs:start(Session, <<"same">>, Wait),
    {ok, Other, OtherRef} = beamtalk_repl_jobs:start(Session, <<"other">>, [<<"same">>], Wait),
    State = (jobs_state())#ws_state{
        grant = [read], session_pid = Session, jobs = #{Own => {OwnRef, Msg}}
    },
    {[{text, Reply}], _} = beamtalk_ws_handler:websocket_handle(
        {text, op_json(<<"interrupt">>, #{<<"target">> => <<"same">>})}, State
    ),
    ?assertEqual([<<"done">>], maps:get(<<"status">>, json:decode(iolist_to_binary(Reply)))),
    receive
        {'DOWN', OwnRef, process, Own, killed} -> ok
    end,
    ?assert(is_process_alive(Other)),
    ok = beamtalk_repl_jobs:interrupt_job(Other),
    receive
        {'DOWN', OtherRef, process, Other, killed} -> ok
    end.

%% A verdict that reaches the owner after the job's reply and `'DOWN'`: the job
%% finished by itself while `interrupt/2` was looking it up (BT-6414). The reply
%% stands, the verdict changes nothing, and nothing is left behind.
a_verdict_after_the_reply_and_down_changes_nothing_test() ->
    {ok, Msg} = beamtalk_repl_protocol:decode(op_json(<<"describe">>, #{})),
    {Pid, MonRef} = spawn_monitor(fun() -> ok end),
    receive
        {'DOWN', MonRef, process, Pid, _} -> ok
    end,
    State = (jobs_state())#ws_state{jobs = #{Pid => {erlang:monitor(process, self()), Msg}}},
    {[{text, Reply}], State2} = beamtalk_ws_handler:websocket_info(
        {request_job_done, Pid, <<"{\"done\":true}">>}, State
    ),
    ?assertEqual(<<"{\"done\":true}">>, Reply),
    ?assertEqual(
        {ok, State2},
        beamtalk_ws_handler:websocket_info(
            {request_job_interrupted, Pid, true}, State2
        )
    ),
    ?assertEqual(#{}, State2#ws_state.jobs),
    ?assertEqual(#{}, State2#ws_state.job_verdicts).

%% The same late verdict after a `'DOWN'` that was answered as a crash: the job
%% died by itself first, so it is reported as the crash it was.
a_verdict_after_a_crash_down_changes_nothing_test() ->
    {ok, Msg} = beamtalk_repl_protocol:decode(op_json(<<"describe">>, #{})),
    {Pid, MonRef} = spawn_monitor(fun() -> exit(boom) end),
    Down =
        receive
            {'DOWN', MonRef, process, Pid, _} = D -> D
        end,
    State = (jobs_state())#ws_state{jobs = #{Pid => {MonRef, Msg}}},
    {[{text, Bin}], State2} = beamtalk_ws_handler:websocket_info(Down, State),
    ?assertNotEqual(<<"interrupted">>, maps:get(<<"error_kind">>, json:decode(Bin), undefined)),
    ?assertEqual(
        {ok, State2},
        beamtalk_ws_handler:websocket_info(
            {request_job_interrupted, Pid, false}, State2
        )
    ),
    ?assertEqual(#{}, State2#ws_state.job_verdicts).

%% Give the handler this process's mailbox in order, as cowboy would, until the
%% job's `'DOWN'` has been handled.
replay_mailbox_until_down(Pid, State, Frames) ->
    receive
        {'DOWN', _, process, Pid, _} = Info ->
            {F, S} = beamtalk_ws_handler:websocket_info(Info, State),
            {Frames ++ F, S};
        {request_job_interrupted, Pid, _} = Info ->
            {ok, S} = beamtalk_ws_handler:websocket_info(Info, State),
            replay_mailbox_until_down(Pid, S, Frames)
    after 5000 -> error(no_down)
    end.

job_done_drops_a_late_interrupt_verdict_test() ->
    {ok, Msg} = beamtalk_repl_protocol:decode(op_json(<<"describe">>, #{})),
    {Pid, MonRef} = spawn_monitor(fun() -> ok end),
    receive
        {'DOWN', MonRef, process, Pid, _} -> ok
    end,
    State = (jobs_state())#ws_state{jobs = #{Pid => {erlang:monitor(process, self()), Msg}}},
    self() ! {request_job_interrupted, Pid, false},
    {[{text, _}], _} = beamtalk_ws_handler:websocket_info({request_job_done, Pid, <<"{}">>}, State),
    receive
        {request_job_interrupted, Pid, _} -> error(verdict_left_in_mailbox)
    after 0 -> ok
    end.
