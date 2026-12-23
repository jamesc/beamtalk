%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_ops_tests).

%%% **DDD Context:** REPL Session Context

-moduledoc """
EUnit tests for the term-returning op seam (`beamtalk_repl_ops`) and the live
push-stream subscription facade (`beamtalk_repl_subscriptions`).

These assert the *term* contract (`op_result()`) that dist-attached clients
consume — distinct from the JSON wire format covered by the per-op handle/4
tests. They also assert that encoding a dispatched term at the edge reproduces
the same JSON the WebSocket transport returns via `handle_op/4`.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%%====================================================================
%% Helpers
%%====================================================================

%%====================================================================
%% dispatch/4 — term shapes (no JSON in the core path)
%%====================================================================

%% BT-5727: the one access check. An op runs only for a grant holding its
%% class; an op the table does not name is unknown, never permitted.
check_access_test_() ->
    [
        ?_assertEqual(ok, beamtalk_repl_ops:check_access(<<"git-status">>, [read])),
        ?_assertMatch(
            {error, #beamtalk_error{kind = permission_denied}},
            beamtalk_repl_ops:check_access(<<"git-commit">>, [read])
        ),
        ?_assertMatch(
            {error, #beamtalk_error{kind = permission_denied}},
            beamtalk_repl_ops:check_access(<<"kill">>, [read, change, save])
        ),
        ?_assertEqual(ok, beamtalk_repl_ops:check_access(<<"kill">>, [admin])),
        ?_assertMatch(
            {error, #beamtalk_error{kind = unknown_op}},
            beamtalk_repl_ops:check_access(<<"no-such-op">>, [read, change, save, admin])
        )
    ].

%% `request/4` refuses an op outside the caller's grant before it runs.
request_with_read_grant_refuses_change_op_test() ->
    ?assertMatch(
        {error, #beamtalk_error{kind = permission_denied}},
        beamtalk_repl_ops:request(<<"eval">>, #{<<"code">> => <<"1 + 1">>}, self(), [read])
    ).

parse_grant_test_() ->
    [
        ?_assertEqual({ok, [read, change, save, admin]}, beamtalk_repl_ops:parse_grant(undefined)),
        ?_assertEqual({ok, [read]}, beamtalk_repl_ops:parse_grant([<<"read">>, <<"read">>])),
        ?_assertEqual(error, beamtalk_repl_ops:parse_grant([])),
        ?_assertEqual(error, beamtalk_repl_ops:parse_grant([<<"write">>])),
        ?_assertEqual(error, beamtalk_repl_ops:parse_grant(<<"read">>))
    ].

dispatch_eval_empty_code_returns_error_term_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"id-1">>, undefined),
    %% Empty code short-circuits before touching the session pid.
    Result = beamtalk_repl_ops:dispatch(<<"eval">>, #{<<"code">> => <<>>}, Msg, self()),
    ?assertMatch({error, #beamtalk_error{}}, Result).

%% BT-5728: `dispatch_async/5` routes through the op table to an op's
%% `handle_async/5`; eval streams, an op without one is refused as unknown.
dispatch_async_routes_eval_and_refuses_non_streaming_ops_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"id-1">>, undefined),
    ?assertMatch(
        {error, #beamtalk_error{kind = empty_expression}},
        beamtalk_repl_ops:dispatch_async(<<"eval">>, #{<<"code">> => <<>>}, Msg, self(), self())
    ),
    ?assertMatch(
        {error, #beamtalk_error{kind = unknown_op}},
        beamtalk_repl_ops:dispatch_async(<<"actors">>, #{}, Msg, self(), self())
    ),
    ?assertMatch(
        {error, #beamtalk_error{kind = unknown_op}},
        beamtalk_repl_ops:dispatch_async(<<"no-such-op">>, #{}, Msg, self(), self())
    ).

dispatch_actors_returns_actors_term_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"actors">>, <<"id-1">>, undefined),
    %% One scan; no actor list process needed (ADR 0150).
    ?assertMatch(
        {actors, L} when is_list(L), beamtalk_repl_ops:dispatch(<<"actors">>, #{}, Msg, self())
    ).

dispatch_inspect_invalid_pid_returns_error_term_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"inspect">>, <<"id-1">>, undefined),
    Result = beamtalk_repl_ops:dispatch(
        <<"inspect">>, #{<<"actor">> => <<"not-a-pid">>}, Msg, self()
    ),
    ?assertMatch({error, #beamtalk_error{}}, Result).

dispatch_kill_invalid_pid_returns_error_term_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"kill">>, <<"id-1">>, undefined),
    Result = beamtalk_repl_ops:dispatch(
        <<"kill">>, #{<<"actor">> => <<"bad-pid">>}, Msg, self()
    ),
    ?assertMatch({error, #beamtalk_error{}}, Result).

dispatch_interrupt_dead_session_returns_status_term_test() ->
    %% Dead SessionPid → noproc caught → {status, ok} term.
    Pid = spawn(fun() -> ok end),
    MRef = monitor(process, Pid),
    ?awaitMessage({'DOWN', MRef, process, Pid, _}),
    Msg = beamtalk_test_repl:make_msg(<<"interrupt">>, <<"id-1">>, undefined),
    ?assertEqual({status, ok}, beamtalk_repl_ops:dispatch(<<"interrupt">>, #{}, Msg, Pid)).

dispatch_unknown_op_returns_error_term_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"no-such-op">>, <<"id-1">>, undefined),
    Result = beamtalk_repl_ops:dispatch(<<"no-such-op">>, #{}, Msg, self()),
    ?assertMatch({error, #beamtalk_error{}}, Result),
    {error, Err} = Result,
    ?assertEqual(unknown_op, Err#beamtalk_error.kind).

dispatch_close_returns_status_term_test() ->
    %% `close` is now ported to a native term shape — the {json, Binary}
    %% escape tag was removed once every op returned a native op_result().
    Msg = beamtalk_test_repl:make_msg(<<"close">>, <<"id-1">>, undefined),
    Result = beamtalk_repl_ops:dispatch(<<"close">>, #{}, Msg, self()),
    ?assertEqual({status, ok}, Result).

dispatch_sessions_no_supervisor_returns_sessions_term_test() ->
    %% No beamtalk_session_sup in unit tests → empty sessions list term.
    Msg = beamtalk_test_repl:make_msg(<<"sessions">>, <<"id-1">>, undefined),
    ?assertEqual({sessions, []}, beamtalk_repl_ops:dispatch(<<"sessions">>, #{}, Msg, self())).

dispatch_describe_returns_describe_term_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"describe">>, <<"id-1">>, undefined),
    Result = beamtalk_repl_ops:dispatch(<<"describe">>, #{}, Msg, self()),
    ?assertMatch({describe, Ops, Versions} when is_map(Ops) andalso is_map(Versions), Result).

dispatch_load_source_empty_returns_error_term_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"load-source">>, <<"id-1">>, undefined),
    Result = beamtalk_repl_ops:dispatch(<<"load-source">>, #{<<"source">> => <<>>}, Msg, self()),
    ?assertMatch({error, #beamtalk_error{}}, Result).

%% BT-6243: the one required-param check. For every op the table routes through
%% `dispatch/4`, dropping each declared required param in turn is refused with
%% `missing_parameter`, naming that op and that param as fields (not only in the
%% message), before the handler runs. The other required params are present, so
%% the param named is the one dropped.
dispatch_refuses_each_missing_required_param_test_() ->
    [
        {iolist_to_binary([Op, <<" without ">>, Key]), fun() ->
            Others = maps:from_list([{K, <<"x">>} || K <- Required, K =/= Key]),
            Msg = beamtalk_test_repl:make_msg(Op, <<"id-1">>, undefined),
            ?assertMatch(
                {error, #beamtalk_error{
                    kind = missing_parameter,
                    details = #{op := Op, parameter := Key}
                }},
                beamtalk_repl_ops:dispatch(Op, Others, Msg, self())
            )
        end}
     || #{op := Op, handler := Handler, params := Required} <- beamtalk_repl_op_table:ops(),
        Handler =/= beamtalk_ws_handler,
        Key <- Required
    ].

%% The table has required params to check (the test above is not vacuous), and
%% the WebSocket-served ops, which `dispatch/4` does not route, are left out.
dispatch_required_param_coverage_test() ->
    Routed = [
        {Op, Required}
     || #{op := Op, handler := Handler, params := Required} <- beamtalk_repl_op_table:ops(),
        Handler =/= beamtalk_ws_handler,
        Required =/= []
    ],
    ?assert(length(Routed) >= 30),
    ?assertEqual({ok, [<<"code">>]}, beamtalk_repl_op_table:required(<<"eval">>)),
    ?assertEqual(error, beamtalk_repl_op_table:required(<<"no-such-op">>)).

%% A param is missing when its key is absent; an empty, `null` or wrongly typed
%% value is present, and its handler judges it. An optional param is never
%% required.
dispatch_missing_means_absent_test_() ->
    Msg = beamtalk_test_repl:make_msg(<<"git-diff">>, <<"id-1">>, undefined),
    [
        ?_assertMatch(
            {error, #beamtalk_error{kind = missing_parameter}},
            beamtalk_repl_ops:dispatch(<<"git-diff">>, #{}, Msg, self())
        ),
        %% Present but `null`, blank or mistyped: the handler's own path check.
        ?_assertMatch(
            {error, #beamtalk_error{kind = invalid_argument}},
            beamtalk_repl_ops:dispatch(<<"git-diff">>, #{<<"path">> => null}, Msg, self())
        ),
        ?_assertMatch(
            {error, #beamtalk_error{kind = invalid_argument}},
            beamtalk_repl_ops:dispatch(<<"git-diff">>, #{<<"path">> => <<>>}, Msg, self())
        ),
        %% `git-log` has only an optional `count`: it is not refused for lacking it.
        ?_assertNotMatch(
            {error, #beamtalk_error{kind = missing_parameter}},
            beamtalk_repl_ops:dispatch(<<"git-log">>, #{}, Msg, self())
        )
    ].

%% `request/3` (the dist-attached entry) answers the same error, with its
%% formatted text, and the streaming entry refuses the same way.
missing_parameter_through_request_and_async_test() ->
    {error, #beamtalk_error{kind = missing_parameter, details = Details}} =
        beamtalk_repl_ops:request(<<"git-diff">>, #{}, self()),
    ?assertMatch(
        #{op := <<"git-diff">>, parameter := <<"path">>, formatted := <<_/binary>>}, Details
    ),
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"id-1">>, undefined),
    ?assertMatch(
        {error, #beamtalk_error{
            kind = missing_parameter, details = #{op := <<"eval">>, parameter := <<"code">>}
        }},
        beamtalk_repl_ops:dispatch_async(<<"eval">>, #{}, Msg, self(), self())
    ).

%% On the wire the reply carries `error_kind` plus `op` and `parameter` fields.
encode_missing_parameter_has_structured_fields_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"git-diff">>, <<"id-1">>, undefined),
    Json = json:decode(
        beamtalk_repl_ops:encode(
            {error, beamtalk_repl_ops:missing_parameter(<<"git-diff">>, <<"path">>)}, Msg
        )
    ),
    ?assertMatch(
        #{
            <<"error_kind">> := <<"missing_parameter">>,
            <<"op">> := <<"git-diff">>,
            <<"parameter">> := <<"path">>
        },
        Json
    ).

dispatch_nav_query_missing_kind_returns_error_term_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"id-1">>, undefined),
    Result = beamtalk_repl_ops:dispatch(<<"nav-query">>, #{}, Msg, self()),
    ?assertMatch({error, #beamtalk_error{}}, Result).

dispatch_complete_returns_completions_term_test() ->
    %% Empty prefix → empty completions list, no runtime registry needed.
    Msg = beamtalk_test_repl:make_msg(<<"complete">>, <<"id-1">>, undefined),
    Result = beamtalk_repl_ops:dispatch(<<"complete">>, #{<<"code">> => <<>>}, Msg, self()),
    ?assertEqual({completions, []}, Result).

dispatch_methods_unknown_class_returns_methods_term_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"methods">>, <<"id-1">>, undefined),
    Result = beamtalk_repl_ops:dispatch(
        <<"methods">>, #{<<"class">> => <<"NoSuchClassXyz">>}, Msg, self()
    ),
    ?assertEqual({methods, [], []}, Result).

dispatch_unload_unknown_class_returns_error_term_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"unload">>, <<"id-1">>, undefined),
    Result = beamtalk_repl_ops:dispatch(
        <<"unload">>, #{<<"module">> => <<"NoSuchClassXyz">>}, Msg, self()
    ),
    ?assertMatch({error, #beamtalk_error{}}, Result).

dispatch_show_codegen_no_params_returns_error_term_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"show-codegen">>, <<"id-1">>, undefined),
    Result = beamtalk_repl_ops:dispatch(<<"show-codegen">>, #{}, Msg, self()),
    ?assertMatch({error, #beamtalk_error{}}, Result).

dispatch_tracing_invalid_arg_returns_error_term_test() ->
    %% the tracing ops normalise invalid filter args into an {error, _}
    %% term so dist clients always get an op_result(). An invalid actor PID is
    %% rejected during filter parsing before the trace store is touched, so this
    %% runs without a running store.
    Msg = beamtalk_test_repl:make_msg(<<"get-traces">>, <<"id-1">>, undefined),
    Result = beamtalk_repl_ops:dispatch(
        <<"get-traces">>, #{<<"actor">> => <<"not-a-pid">>}, Msg, self()
    ),
    ?assertMatch({error, #beamtalk_error{}}, Result).

dispatch_nav_symbols_returns_value_term_test() ->
    %% dispatch(<<"nav-symbols">>) delegates to handle_term/4, which always returns
    %% {value, #{<<"classes">> := List}} — whether the class registry is absent
    %% (empty list) or running (stdlib classes present).
    Msg = beamtalk_test_repl:make_msg(<<"nav-symbols">>, <<"id-1">>, undefined),
    Result = beamtalk_repl_ops:dispatch(<<"nav-symbols">>, #{}, Msg, self()),
    ?assertMatch({value, #{<<"classes">> := Classes}} when is_list(Classes), Result).

%% round-trip — encoding a dispatched term reproduces the handle_op JSON.
encode_completions_term_matches_handle_op_json_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"complete">>, <<"id-1">>, undefined),
    Params = #{<<"code">> => <<>>},
    Term = beamtalk_repl_ops:dispatch(<<"complete">>, Params, Msg, self()),
    Encoded = beamtalk_repl_ops:encode(Term, Msg),
    ViaServer = beamtalk_repl_server:handle_op(<<"complete">>, Params, Msg, self()),
    ?assertEqual(ViaServer, Encoded),
    Decoded = json:decode(Encoded),
    ?assertEqual([], maps:get(<<"completions">>, Decoded)).

%%====================================================================
%% encode/2 — term result → JSON at the WebSocket edge
%%====================================================================

encode_actors_term_matches_handle_op_json_test() ->
    %% Encoding a dispatched term at the edge must reproduce exactly what the
    %% WebSocket transport returns via handle_op/4 (wire format unchanged).
    Msg = beamtalk_test_repl:make_msg(<<"actors">>, <<"id-1">>, undefined),
    Term = beamtalk_repl_ops:dispatch(<<"actors">>, #{}, Msg, self()),
    Encoded = beamtalk_repl_ops:encode(Term, Msg),
    ViaServer = beamtalk_repl_server:handle_op(<<"actors">>, #{}, Msg, self()),
    ?assertEqual(ViaServer, Encoded),
    Decoded = json:decode(Encoded),
    ?assert(is_list(maps:get(<<"actors">>, Decoded))).

encode_error_term_produces_error_json_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"inspect">>, <<"id-1">>, undefined),
    Term = beamtalk_repl_ops:dispatch(
        <<"inspect">>, #{<<"actor">> => <<"not-a-pid">>}, Msg, self()
    ),
    Decoded = json:decode(beamtalk_repl_ops:encode(Term, Msg)),
    ?assert(maps:is_key(<<"error">>, Decoded)),
    ?assert(binary:match(maps:get(<<"error">>, Decoded), <<"Invalid actor PID">>) =/= nomatch).

encode_value_term_is_identity_encoded_test() ->
    %% the `value` tag carries an already-wire-shaped JSON value, encoded
    %% with identity (no term_to_json). A map of binaries/lists survives intact.
    Msg = beamtalk_test_repl:make_msg(<<"nav-query">>, <<"id-1">>, undefined),
    Value = #{<<"sites">> => []},
    Encoded = beamtalk_repl_ops:encode({value, Value}, Msg),
    Decoded = json:decode(Encoded),
    ?assertEqual([], maps:get(<<"sites">>, maps:get(<<"value">>, Decoded))),
    ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)).

encode_describe_term_matches_handle_op_json_test() ->
    %% Encoding a dispatched term at the edge must reproduce exactly what the
    %% WebSocket transport returns via handle_op/4 (wire format unchanged).
    Msg = beamtalk_test_repl:make_msg(<<"describe">>, <<"id-1">>, undefined),
    Term = beamtalk_repl_ops:dispatch(<<"describe">>, #{}, Msg, self()),
    Encoded = beamtalk_repl_ops:encode(Term, Msg),
    ViaServer = beamtalk_repl_server:handle_op(<<"describe">>, #{}, Msg, self()),
    ?assertEqual(ViaServer, Encoded).

encode_loaded_term_produces_classes_json_test() ->
    %% {loaded, Classes, Warnings} → JSON with "classes" list and "status": ["done"].
    Msg = beamtalk_test_repl:make_msg(<<"load-source">>, <<"id-1">>, undefined),
    Encoded = beamtalk_repl_ops:encode({loaded, [], []}, Msg),
    Decoded = json:decode(Encoded),
    ?assertEqual([], maps:get(<<"classes">>, Decoded)),
    ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)).

encode_codegen_term_produces_core_erlang_json_test() ->
    %% {codegen, CoreErlang, Warnings} → JSON with "core_erlang" field and "status": ["done"].
    Msg = beamtalk_test_repl:make_msg(<<"show-codegen">>, <<"id-1">>, undefined),
    CoreErl = <<"module 'Foo' ['new'/0] { }">>,
    Encoded = beamtalk_repl_ops:encode({codegen, CoreErl, []}, Msg),
    Decoded = json:decode(Encoded),
    ?assertEqual(CoreErl, maps:get(<<"core_erlang">>, Decoded)),
    ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)).

encode_inspect_binary_produces_state_json_test() ->
    %% encode({inspect, Bin}) when is_binary(Bin) → binary inspect clause (line 243).
    %% The binary form carries an already-serialised inspect string from the runtime.
    Msg = beamtalk_test_repl:make_msg(<<"inspect">>, <<"id-1">>, undefined),
    StateBin = <<"#Actor<foo> state: #{count => 0}">>,
    Encoded = beamtalk_repl_ops:encode({inspect, StateBin}, Msg),
    Decoded = json:decode(Encoded),
    ?assertEqual(StateBin, maps:get(<<"state">>, Decoded)),
    ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)).

%%====================================================================
%% beamtalk_repl_subscriptions — facade
%%====================================================================

streams_lists_all_six_push_streams_test() ->
    ?assertEqual(
        [transcript, actors, classes, bindings, flush, reload_check],
        beamtalk_repl_subscriptions:streams()
    ).

subscribe_all_returns_ok_test() ->
    %% the bus-backed streams register on the SystemAnnouncer bus, so it
    %% must be running; the transcript stream is a tolerant cast. The facade
    %% returns ok across every stream.
    ensure_announcements_bus(),
    ?assertEqual(ok, beamtalk_repl_subscriptions:subscribe_all()),
    ?assertEqual(ok, beamtalk_repl_subscriptions:unsubscribe_all()).

subscribe_single_stream_returns_ok_test() ->
    ensure_announcements_bus(),
    [
        ?assertEqual(ok, beamtalk_repl_subscriptions:subscribe(S))
     || S <- beamtalk_repl_subscriptions:streams()
    ],
    [
        ?assertEqual(ok, beamtalk_repl_subscriptions:unsubscribe(S))
     || S <- beamtalk_repl_subscriptions:streams()
    ].

%% Start the announcements bus if not already running. Start the full runtime
%% app (which supervises the bus) rather than a bare gen_server: a standalone
%% registered bus would leak past this module and break later test modules'
%% application:ensure_all_started(beamtalk_runtime) with already_started.
ensure_announcements_bus() ->
    case whereis(beamtalk_announcements) of
        undefined ->
            {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
            ok;
        _ ->
            ok
    end.
