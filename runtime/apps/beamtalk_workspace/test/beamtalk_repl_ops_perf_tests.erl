%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_ops_perf_tests).

%%% **DDD Context:** REPL Session Context

-moduledoc """
EUnit tests for beamtalk_repl_ops_perf module (ADR 0069 Phase 4).

Tests the enable-tracing, get-traces, and actor-stats REPL protocol ops.
Uses a running trace store for integration-style tests.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%%====================================================================
%% Helpers
%%====================================================================

decode_response(Bin) ->
    json:decode(Bin).

-doc """
Start trace store if not running.
Returns `{started, Pid}` when we started it, `{existing, Pid}` if already running.
""".
setup_trace_store() ->
    %% telemetry must be running before start_link because init/1 calls
    %% attach_telemetry_handlers which calls gen_server:call(telemetry_handler_table, ...).
    ok = beamtalk_test_boot:telemetry(),
    case beamtalk_test_boot:ensure_server(beamtalk_trace_store) of
        {started, _} = Started -> Started;
        {running, Pid} -> {existing, Pid}
    end.

cleanup_trace_store({started, Pid}) ->
    %% Only stop if we started it — avoid interfering with other test modules.
    try
        beamtalk_trace_store:clear(),
        beamtalk_trace_store:disable(),
        gen_server:stop(Pid)
    catch
        exit:{noproc, _} -> ok
    end;
cleanup_trace_store({existing, _Pid}) ->
    %% Someone else owns the process — just reset state, don't stop it.
    try
        beamtalk_trace_store:clear(),
        beamtalk_trace_store:disable()
    catch
        exit:{noproc, _} -> ok
    end.

%%====================================================================
%% enable-tracing tests
%%====================================================================

enable_tracing_test_() ->
    {setup, fun setup_trace_store/0, fun cleanup_trace_store/1, fun(_Setup) ->
        [
            {"enable-tracing returns success", fun() ->
                Result = beamtalk_repl_ops_perf:handle(
                    <<"enable-tracing">>,
                    #{},
                    beamtalk_test_repl:make_msg(
                        <<"enable-tracing">>, <<"test-1">>, <<"session-1">>
                    ),
                    self()
                ),
                Decoded = decode_response(Result),
                ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)),
                %% BT-4167: String messages display quoted.
                ?assertEqual(<<"\"Tracing enabled\"">>, maps:get(<<"value">>, Decoded))
            end},
            {"enable-tracing actually enables", fun() ->
                beamtalk_trace_store:disable(),
                ?assertNot(beamtalk_trace_store:is_enabled()),
                _ = beamtalk_repl_ops_perf:handle(
                    <<"enable-tracing">>,
                    #{},
                    beamtalk_test_repl:make_msg(
                        <<"enable-tracing">>, <<"test-1">>, <<"session-1">>
                    ),
                    self()
                ),
                ?assert(beamtalk_trace_store:is_enabled())
            end}
        ]
    end}.

%%====================================================================
%% get-traces tests
%%====================================================================

get_traces_test_() ->
    {setup, fun setup_trace_store/0, fun cleanup_trace_store/1, fun(_Setup) ->
        [
            {"get-traces returns empty list when no traces", fun() ->
                Result = beamtalk_repl_ops_perf:handle(
                    <<"get-traces">>,
                    #{},
                    beamtalk_test_repl:make_msg(<<"get-traces">>, <<"test-1">>, <<"session-1">>),
                    self()
                ),
                Decoded = decode_response(Result),
                ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)),
                ?assertEqual([], maps:get(<<"value">>, Decoded))
            end},
            {"get-traces with limit param", fun() ->
                Result = beamtalk_repl_ops_perf:handle(
                    <<"get-traces">>,
                    #{<<"limit">> => 5},
                    beamtalk_test_repl:make_msg(<<"get-traces">>, <<"test-1">>, <<"session-1">>),
                    self()
                ),
                Decoded = decode_response(Result),
                ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)),
                ?assertEqual([], maps:get(<<"value">>, Decoded))
            end},
            {"get-traces with actor filter", fun() ->
                PidStr = list_to_binary(pid_to_list(self())),
                Result = beamtalk_repl_ops_perf:handle(
                    <<"get-traces">>,
                    #{<<"actor">> => PidStr},
                    beamtalk_test_repl:make_msg(<<"get-traces">>, <<"test-1">>, <<"session-1">>),
                    self()
                ),
                Decoded = decode_response(Result),
                ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)),
                ?assertEqual([], maps:get(<<"value">>, Decoded))
            end}
        ]
    end}.

%%====================================================================
%% actor-stats tests
%%====================================================================

actor_stats_test_() ->
    {setup, fun setup_trace_store/0, fun cleanup_trace_store/1, fun(_Setup) ->
        [
            {"actor-stats returns success with value when no stats", fun() ->
                Result = beamtalk_repl_ops_perf:handle(
                    <<"actor-stats">>,
                    #{},
                    beamtalk_test_repl:make_msg(<<"actor-stats">>, <<"test-1">>, <<"session-1">>),
                    self()
                ),
                Decoded = decode_response(Result),
                ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)),
                %% Verify response includes a value (empty map serialized by term_to_json)
                ?assert(maps:is_key(<<"value">>, Decoded))
            end},
            {"actor-stats warns that stats are off, as the shared fixture says", fun() ->
                %% BT-5984: the MCP `actor_stats` tool matches this warning by
                %% its prefix; the Rust side reads the same fixture.
                Fixture = beamtalk_test_corpus:load_json_fixture([
                    "runtime",
                    "apps",
                    "beamtalk_workspace",
                    "test",
                    "fixtures",
                    "actor_stats_off.json"
                ]),
                #{<<"warning">> := Warning, <<"warning_prefix">> := Prefix} = Fixture,
                Msg = beamtalk_test_repl:make_msg(<<"actor-stats">>, <<"test-1">>, <<"session-1">>),
                ok = beamtalk_trace_store:disable_stats(),
                ?assertMatch(
                    {ok, _, <<>>, [Warning]},
                    beamtalk_repl_ops_perf:handle_term(<<"actor-stats">>, #{}, Msg, self())
                ),
                ?assertEqual(Prefix, binary:part(Warning, 0, byte_size(Prefix))),
                ok = beamtalk_trace_store:enable_stats(),
                ?assertMatch(
                    {ok, _, <<>>, []},
                    beamtalk_repl_ops_perf:handle_term(<<"actor-stats">>, #{}, Msg, self())
                ),
                ok = beamtalk_trace_store:disable_stats()
            end},
            {"actor-stats with actor filter", fun() ->
                PidStr = list_to_binary(pid_to_list(self())),
                Result = beamtalk_repl_ops_perf:handle(
                    <<"actor-stats">>,
                    #{<<"actor">> => PidStr},
                    beamtalk_test_repl:make_msg(<<"actor-stats">>, <<"test-1">>, <<"session-1">>),
                    self()
                ),
                Decoded = decode_response(Result),
                ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded))
            end}
        ]
    end}.

%%====================================================================
%% export-traces tests
%%====================================================================

export_traces_test_() ->
    {setup, fun setup_trace_store/0, fun cleanup_trace_store/1, fun(_Setup) ->
        [
            {"export-traces with no traces returns path and count", fun() ->
                TmpFile = tmp_export_path("ops_no_traces"),
                Result = beamtalk_repl_ops_perf:handle(
                    <<"export-traces">>,
                    #{<<"path">> => TmpFile},
                    beamtalk_test_repl:make_msg(<<"export-traces">>, <<"test-1">>, <<"session-1">>),
                    self()
                ),
                Decoded = decode_response(Result),
                ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)),
                Value = maps:get(<<"value">>, Decoded),
                ?assertEqual(0, maps:get(<<"count">>, Value)),
                ?assert(is_binary(maps:get(<<"path">>, Value))),
                file:delete(TmpFile)
            end},
            {"export-traces with filters", fun() ->
                beamtalk_trace_store:enable(),
                beamtalk_trace_store:record_trace_event(
                    self(), 'Counter', increment, sync, 5000, ok, #{}, stop
                ),
                TmpFile = tmp_export_path("ops_filtered"),
                PidStr = list_to_binary(pid_to_list(self())),
                Result = beamtalk_repl_ops_perf:handle(
                    <<"export-traces">>,
                    #{
                        <<"path">> => TmpFile,
                        <<"actor">> => PidStr,
                        <<"selector">> => <<"increment">>,
                        <<"limit">> => 10
                    },
                    beamtalk_test_repl:make_msg(<<"export-traces">>, <<"test-1">>, <<"session-1">>),
                    self()
                ),
                Decoded = decode_response(Result),
                ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)),
                Value = maps:get(<<"value">>, Decoded),
                ?assertEqual(1, maps:get(<<"count">>, Value)),
                file:delete(TmpFile)
            end},
            {"export-traces with default path", fun() ->
                Result = beamtalk_repl_ops_perf:handle(
                    <<"export-traces">>,
                    #{},
                    beamtalk_test_repl:make_msg(<<"export-traces">>, <<"test-1">>, <<"session-1">>),
                    self()
                ),
                Decoded = decode_response(Result),
                ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)),
                Value = maps:get(<<"value">>, Decoded),
                Path = maps:get(<<"path">>, Value),
                ?assert(is_binary(Path)),
                file:delete(Path)
            end}
        ]
    end}.

-doc "Generate a unique temporary export path.".
tmp_export_path(Tag) ->
    iolist_to_binary([
        "beamtalk_test_ops_export_",
        Tag,
        "_",
        beamtalk_test_unique:id(),
        ".json"
    ]).

%%====================================================================
%% disable-tracing tests (lines 63-64 in source)
%%====================================================================

disable_tracing_test_() ->
    {setup, fun setup_trace_store/0, fun cleanup_trace_store/1, fun(_Setup) ->
        [
            {"disable-tracing returns success response", fun() ->
                Result = beamtalk_repl_ops_perf:handle(
                    <<"disable-tracing">>,
                    #{},
                    beamtalk_test_repl:make_msg(
                        <<"disable-tracing">>, <<"test-1">>, <<"session-1">>
                    ),
                    self()
                ),
                Decoded = decode_response(Result),
                ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)),
                %% BT-4167: String messages display quoted.
                ?assertEqual(<<"\"Tracing disabled\"">>, maps:get(<<"value">>, Decoded))
            end},
            {"disable-tracing actually disables the trace store", fun() ->
                beamtalk_tracing:enable(),
                ?assert(beamtalk_trace_store:is_enabled()),
                _ = beamtalk_repl_ops_perf:handle(
                    <<"disable-tracing">>,
                    #{},
                    beamtalk_test_repl:make_msg(
                        <<"disable-tracing">>, <<"test-1">>, <<"session-1">>
                    ),
                    self()
                ),
                ?assertNot(beamtalk_trace_store:is_enabled())
            end}
        ]
    end}.

%%====================================================================
%% get-traces filter parameter tests
%%====================================================================

get_traces_outcome_filter_test_() ->
    {setup, fun setup_trace_store/0, fun cleanup_trace_store/1, fun(_Setup) ->
        [
            %% parse_outcome <<"ok">> arm (line 250)
            {"get-traces with outcome=ok returns success", fun() ->
                Result = beamtalk_repl_ops_perf:handle(
                    <<"get-traces">>,
                    #{<<"outcome">> => <<"ok">>},
                    beamtalk_test_repl:make_msg(<<"get-traces">>, <<"test-1">>, <<"session-1">>),
                    self()
                ),
                ?assertMatch(#{<<"status">> := [<<"done">>]}, decode_response(Result))
            end},
            %% parse_outcome <<"error">> arm (line 252)
            {"get-traces with outcome=error returns success", fun() ->
                Result = beamtalk_repl_ops_perf:handle(
                    <<"get-traces">>,
                    #{<<"outcome">> => <<"error">>},
                    beamtalk_test_repl:make_msg(<<"get-traces">>, <<"test-1">>, <<"session-1">>),
                    self()
                ),
                ?assertMatch(#{<<"status">> := [<<"done">>]}, decode_response(Result))
            end},
            %% parse_outcome <<"timeout">> arm (line 254)
            {"get-traces with outcome=timeout returns success", fun() ->
                Result = beamtalk_repl_ops_perf:handle(
                    <<"get-traces">>,
                    #{<<"outcome">> => <<"timeout">>},
                    beamtalk_test_repl:make_msg(<<"get-traces">>, <<"test-1">>, <<"session-1">>),
                    self()
                ),
                ?assertMatch(#{<<"status">> := [<<"done">>]}, decode_response(Result))
            end},
            %% parse_outcome invalid value error (line 256)
            {"invalid outcome returns structured error", fun() ->
                ?assertMatch(
                    {error, #beamtalk_error{kind = invalid_argument, class = 'Tracing'}},
                    beamtalk_repl_ops_perf:handle_term(
                        <<"get-traces">>,
                        #{<<"outcome">> => <<"flying">>},
                        beamtalk_test_repl:make_msg(
                            <<"get-traces">>, <<"test-1">>, <<"session-1">>
                        ),
                        self()
                    )
                )
            end}
        ]
    end}.

get_traces_class_filter_test_() ->
    {setup, fun setup_trace_store/0, fun cleanup_trace_store/1, fun(_Setup) ->
        [
            %% parse_class with a guaranteed-existing atom (line 138, 229)
            {"get-traces with known class atom returns success", fun() ->
                %% 'ok' is always an existing atom in the BEAM atom table
                Result = beamtalk_repl_ops_perf:handle(
                    <<"get-traces">>,
                    #{<<"class">> => <<"ok">>},
                    beamtalk_test_repl:make_msg(<<"get-traces">>, <<"test-1">>, <<"session-1">>),
                    self()
                ),
                ?assertMatch(#{<<"status">> := [<<"done">>]}, decode_response(Result))
            end},
            %% parse_class with unknown atom: badarg error path (lines 228-232)
            {"get-traces with unknown class returns structured error", fun() ->
                ?assertMatch(
                    {error, #beamtalk_error{kind = class_not_found, class = 'Tracing'}},
                    beamtalk_repl_ops_perf:handle_term(
                        <<"get-traces">>,
                        #{<<"class">> => <<"NonExistentClassXYZ99999NightlyTest">>},
                        beamtalk_test_repl:make_msg(
                            <<"get-traces">>, <<"test-1">>, <<"session-1">>
                        ),
                        self()
                    )
                )
            end}
        ]
    end}.

get_traces_min_duration_ns_filter_test_() ->
    {setup, fun setup_trace_store/0, fun cleanup_trace_store/1, fun(_Setup) ->
        [
            %% valid min_duration_ns (line 148)
            {"get-traces with min_duration_ns=1000 returns success", fun() ->
                Result = beamtalk_repl_ops_perf:handle(
                    <<"get-traces">>,
                    #{<<"min_duration_ns">> => 1000},
                    beamtalk_test_repl:make_msg(<<"get-traces">>, <<"test-1">>, <<"session-1">>),
                    self()
                ),
                ?assertMatch(#{<<"status">> := [<<"done">>]}, decode_response(Result))
            end},
            %% invalid min_duration_ns: structured error (lines 150-158)
            {"get-traces with non-integer min_duration_ns returns structured error", fun() ->
                ?assertMatch(
                    {error, #beamtalk_error{kind = invalid_argument, class = 'Tracing'}},
                    beamtalk_repl_ops_perf:handle_term(
                        <<"get-traces">>,
                        #{<<"min_duration_ns">> => <<"not-a-number">>},
                        beamtalk_test_repl:make_msg(
                            <<"get-traces">>, <<"test-1">>, <<"session-1">>
                        ),
                        self()
                    )
                )
            end}
        ]
    end}.

get_traces_limit_fallthrough_test_() ->
    {setup, fun setup_trace_store/0, fun cleanup_trace_store/1, fun(_Setup) ->
        [
            %% apply_limit catch-all: zero is not a positive integer (line 176)
            {"get-traces with limit=0 returns all traces without crashing", fun() ->
                Result = beamtalk_repl_ops_perf:handle(
                    <<"get-traces">>,
                    #{<<"limit">> => 0},
                    beamtalk_test_repl:make_msg(<<"get-traces">>, <<"test-1">>, <<"session-1">>),
                    self()
                ),
                ?assertMatch(#{<<"status">> := [<<"done">>]}, decode_response(Result))
            end}
        ]
    end}.

export_traces_noninteger_limit_test_() ->
    {setup, fun setup_trace_store/0, fun cleanup_trace_store/1, fun(_Setup) ->
        [
            %% build_export_opts: non-integer limit falls through guard (line 115)
            {"export-traces with non-integer limit ignores it and succeeds", fun() ->
                TmpFile = tmp_export_path("nonint_limit"),
                Result = beamtalk_repl_ops_perf:handle(
                    <<"export-traces">>,
                    #{<<"path">> => TmpFile, <<"limit">> => <<"not-a-number">>},
                    beamtalk_test_repl:make_msg(<<"export-traces">>, <<"test-1">>, <<"session-1">>),
                    self()
                ),
                Decoded = decode_response(Result),
                ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)),
                file:delete(TmpFile)
            end}
        ]
    end}.

%%====================================================================
%% Error handling tests
%%====================================================================

error_handling_test_() ->
    {setup, fun setup_trace_store/0, fun cleanup_trace_store/1, fun(_Setup) ->
        [
            %% Invalid filter args are returned as a structured
            %% {error, #beamtalk_error{}} term from handle_term/4 (and encoded as
            %% an error response by handle/4) rather than raised, so dist clients
            %% always receive an op_result().
            {"invalid PID returns structured error term", fun() ->
                ?assertMatch(
                    {error, #beamtalk_error{kind = invalid_argument, class = 'Tracing'}},
                    beamtalk_repl_ops_perf:handle_term(
                        <<"get-traces">>,
                        #{<<"actor">> => <<"not-a-pid">>},
                        beamtalk_test_repl:make_msg(
                            <<"get-traces">>, <<"test-1">>, <<"session-1">>
                        ),
                        self()
                    )
                )
            end},
            {"unknown selector returns structured error term", fun() ->
                PidStr = list_to_binary(pid_to_list(self())),
                ?assertMatch(
                    {error, #beamtalk_error{kind = invalid_argument, class = 'Tracing'}},
                    beamtalk_repl_ops_perf:handle_term(
                        <<"get-traces">>,
                        #{
                            <<"actor">> => PidStr,
                            <<"selector">> => <<"nonexistent_selector_xyz_12345">>
                        },
                        beamtalk_test_repl:make_msg(
                            <<"get-traces">>, <<"test-1">>, <<"session-1">>
                        ),
                        self()
                    )
                )
            end},
            {"invalid PID in actor-stats returns structured error term", fun() ->
                ?assertMatch(
                    {error, #beamtalk_error{kind = invalid_argument, class = 'Tracing'}},
                    beamtalk_repl_ops_perf:handle_term(
                        <<"actor-stats">>,
                        #{<<"actor">> => <<"garbage">>},
                        beamtalk_test_repl:make_msg(
                            <<"actor-stats">>, <<"test-1">>, <<"session-1">>
                        ),
                        self()
                    )
                )
            end},
            {"handle/4 encodes the error as an error response", fun() ->
                Result = beamtalk_repl_ops_perf:handle(
                    <<"get-traces">>,
                    #{<<"actor">> => <<"not-a-pid">>},
                    beamtalk_test_repl:make_msg(<<"get-traces">>, <<"test-1">>, <<"session-1">>),
                    self()
                ),
                Decoded = decode_response(Result),
                ?assert(maps:is_key(<<"error">>, Decoded))
            end}
        ]
    end}.

%%====================================================================
%% profile tests (BT-6061)
%%====================================================================

profile_op_arguments_test_() ->
    Msg = beamtalk_test_repl:make_msg(<<"profile">>, <<"test-1">>, <<"session-1">>),
    [
        {"an empty expression is an error", fun() ->
            ?assertMatch(
                {error, #beamtalk_error{kind = empty_expression}},
                beamtalk_repl_ops_perf:handle_term(
                    <<"profile">>, #{<<"code">> => <<>>}, Msg, self()
                )
            ),
            ?assertMatch(
                {error, #beamtalk_error{kind = empty_expression}},
                beamtalk_repl_ops_perf:handle_term(<<"profile">>, #{}, Msg, self())
            )
        end},
        {"unbalanced brackets are an error, not a partial profile", fun() ->
            lists:foreach(
                fun(Code) ->
                    ?assertMatch(
                        {error, #beamtalk_error{kind = invalid_argument, class = 'Tracing'}},
                        beamtalk_repl_ops_perf:handle_term(
                            <<"profile">>, #{<<"code">> => Code}, Msg, self()
                        )
                    )
                end,
                [<<"1]) . Foo doWork. ([2">>, <<"[1">>, <<"(1">>, <<"1)">>, <<"[1)">>]
            )
        end},
        {"top must be a positive integer", fun() ->
            lists:foreach(
                fun(Top) ->
                    ?assertMatch(
                        {error, #beamtalk_error{kind = invalid_argument, class = 'Tracing'}},
                        beamtalk_repl_ops_perf:handle_term(
                            <<"profile">>,
                            #{<<"code">> => <<"1 + 1">>, <<"top">> => Top},
                            Msg,
                            self()
                        )
                    )
                end,
                [0, -1, <<"3">>, 1.5]
            )
        end}
    ].
