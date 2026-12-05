%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_ops_eval_tests).

%%% **DDD Context:** REPL Session Context

-moduledoc """
EUnit tests for `beamtalk_repl_ops_eval` — the `eval` op handler
(ADR 0017 Phase 3).

Covers:
* empty code → `{error, #beamtalk_error{kind=empty_expression}}` (no session
  needed — short-circuits before touching the session pid);
* non-empty expression that succeeds → `{ok, Value, Output, Warnings}`;
* non-empty expression that fails at runtime → `{error, #beamtalk_error{}, Output, Warnings}`
  (verify `beamtalk_repl_errors:ensure_structured_error/1` wrapping);
* `Program exit: N` in non-trace mode → `{script_exit, N, Output, Warnings}`;
* trace mode success → `{trace, Steps, Output, Warnings}`;
* trace mode error → `{error, #beamtalk_error{}, Output, Warnings}` (ensure_structured_error wrap);
* `Program exit: N` in trace mode → `{script_exit, N, Output, Warnings}`;
* `handle/4` WebSocket edge wrapper → encodes the term result to a JSON binary;
* BT-4167: Character-typed results tagged for `$X` display, Strings quoted.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%%====================================================================
%% Helpers
%%====================================================================

setup(SessionId) ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    ok = beamtalk_test_boot:compiler(),
    %% Allow the runtime to register its bootstrap classes before compiling.
    ok = beamtalk_test_wait:class('Object'),
    {ok, SessionPid} = beamtalk_repl_shell:start_link(SessionId),
    SessionPid.

setup_with_stdlib(SessionId) ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    ok = beamtalk_test_boot:compiler(),
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_stdlib),
    %% Poll until the Program class is registered (stdlib loads classes asynchronously).
    ok = beamtalk_test_wait:class('Program', 1500),
    {ok, SessionPid} = beamtalk_repl_shell:start_link(SessionId),
    SessionPid.

teardown(SessionPid) ->
    try
        beamtalk_repl_shell:stop(SessionPid)
    catch
        _:_ -> ok
    end,
    %% Restore baseline "compiler not running" state so subsequent test modules
    %% that test no-compiler error paths see the expected initial state.
    _ = application:stop(beamtalk_compiler),
    ok.

%%====================================================================
%% handle_term/4 — empty code (no session required)
%%====================================================================

handle_term_empty_code_returns_empty_expression_error_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"id-1">>, undefined),
    Result = beamtalk_repl_ops_eval:handle_term(
        <<"eval">>, #{<<"code">> => <<>>}, Msg, self()
    ),
    ?assertMatch({error, #beamtalk_error{kind = empty_expression}}, Result).

%% BT-5728: a non-String `code` is a structured error on the sync path too
%% (it used to crash `binary_to_list/1`), the same one the streaming path returns.
handle_term_non_binary_code_returns_invalid_code_error_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"id-1">>, undefined),
    Params = #{<<"code">> => 42},
    ?assertMatch(
        {error, #beamtalk_error{kind = invalid_code}},
        beamtalk_repl_ops_eval:handle_term(<<"eval">>, Params, Msg, self())
    ),
    ?assertMatch(
        {error, #beamtalk_error{kind = invalid_code}},
        beamtalk_repl_ops_eval:handle_async(<<"eval">>, Params, Msg, self(), self())
    ).

handle_async_empty_code_returns_empty_expression_error_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"id-1">>, undefined),
    ?assertMatch(
        {error, #beamtalk_error{kind = empty_expression}},
        beamtalk_repl_ops_eval:handle_async(
            <<"eval">>, #{<<"code">> => <<>>}, Msg, self(), self()
        )
    ).

handle_async_dead_session_returns_session_down_error_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"id-1">>, undefined),
    ?assertMatch(
        {error, #beamtalk_error{kind = session_down}},
        beamtalk_repl_ops_eval:handle_async(
            <<"eval">>, #{<<"code">> => <<"1">>}, Msg, beamtalk_test_proc:dead_pid(), self()
        )
    ).

%% The streaming trace eval ends in `{eval_trace_done, Steps, …}` carrying the
%% same steps the synchronous trace path returns.
handle_async_trace_streams_trace_terminal_test_() ->
    {setup, fun() -> setup(<<"test-eval-ops-async-trace">>) end, fun teardown/1, fun(SessionPid) ->
        [
            ?_test(begin
                Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"id-1">>, undefined),
                Params = #{<<"code">> => <<"1 + 2">>, <<"trace">> => true},
                ok = beamtalk_repl_ops_eval:handle_async(
                    <<"eval">>, Params, Msg, SessionPid, self()
                ),
                Steps =
                    receive
                        {eval_trace_done, S, _, _} -> S
                    after 10000 -> error(no_trace_terminal)
                    end,
                ?assertMatch(
                    {trace, Steps, _, _},
                    beamtalk_repl_ops_eval:handle_term(<<"eval">>, Params, Msg, SessionPid)
                )
            end)
        ]
    end}.

%%====================================================================
%% handle_term/4 — non-empty eval paths (session required)
%%====================================================================

handle_term_non_empty_eval_success_test_() ->
    {setup, fun() -> setup(<<"test-eval-ops-success">>) end, fun teardown/1, fun(SessionPid) ->
        [
            ?_test(begin
                Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"id-1">>, undefined),
                Result = beamtalk_repl_ops_eval:handle_term(
                    <<"eval">>, #{<<"code">> => <<"1 + 2">>}, Msg, SessionPid
                ),
                ?assertMatch({ok, 3, _, _}, Result)
            end)
        ]
    end}.

handle_term_eval_error_wraps_in_beamtalk_error_test_() ->
    {setup, fun() -> setup(<<"test-eval-ops-error">>) end, fun teardown/1, fun(SessionPid) ->
        [
            ?_test(begin
                Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"id-1">>, undefined),
                %% Unary message not understood by Integer → does_not_understand.
                Result = beamtalk_repl_ops_eval:handle_term(
                    <<"eval">>, #{<<"code">> => <<"1 unknownMsg">>}, Msg, SessionPid
                ),
                ?assertMatch({error, #beamtalk_error{}, _, _}, Result)
            end)
        ]
    end}.

%%====================================================================
%% handle_term/4 — non-trace script_exit path
%%
%% `Program exit: N` in a non-node-owning session throws a tagged
%% `{beamtalk_script_exit, N}` signal that the shell catches and
%% converts to `{script_exit, N, Output, Warnings}`. This covers the
%% uncovered branch at line 72 of beamtalk_repl_ops_eval.erl.
%% Each script_exit test uses a fresh session because the shell
%% terminates after surfacing the exit status (ADR 0099 §3).
%%====================================================================

%% A REPL session runs under a workspace supervisor, which records `shared`
%% capabilities; without them `Program exit:` has no program or workspace to end
%% (BT-3634). Cleared again by `teardown_shared_workspace/1`.
setup_shared_workspace(Name) ->
    ok = beamtalk_capability:set(#{
        mode => workspace, include_compiler => true, node_owning => false
    }),
    setup_with_stdlib(Name).

teardown_shared_workspace(Ctx) ->
    teardown(Ctx),
    beamtalk_capability:clear().

handle_term_non_trace_script_exit_test_() ->
    {setup, fun() -> setup_shared_workspace(<<"test-eval-ops-script-exit-nontrace">>) end,
        fun teardown_shared_workspace/1, fun(SessionPid) ->
            [
                ?_test(begin
                    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"id-1">>, undefined),
                    Result = beamtalk_repl_ops_eval:handle_term(
                        <<"eval">>, #{<<"code">> => <<"Program exit: 5">>}, Msg, SessionPid
                    ),
                    ?assertMatch({script_exit, 5, _, _}, Result)
                end)
            ]
        end}.

%%====================================================================
%% handle_term/4 — trace mode
%%====================================================================

handle_term_trace_mode_returns_trace_shape_test_() ->
    {setup, fun() -> setup(<<"test-eval-ops-trace">>) end, fun teardown/1, fun(SessionPid) ->
        [
            ?_test(begin
                Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"id-1">>, undefined),
                Result = beamtalk_repl_ops_eval:handle_term(
                    <<"eval">>,
                    #{<<"code">> => <<"1 + 2">>, <<"trace">> => true},
                    Msg,
                    SessionPid
                ),
                ?assertMatch({trace, _, _, _}, Result)
            end)
        ]
    end}.

handle_term_trace_mode_error_wraps_in_beamtalk_error_test_() ->
    {setup, fun() -> setup(<<"test-eval-ops-trace-error">>) end, fun teardown/1, fun(SessionPid) ->
        [
            ?_test(begin
                Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"id-1">>, undefined),
                %% Unary message not understood by Integer in trace mode →
                %% does_not_understand, wrapped by ensure_structured_error.
                %% Covers the error branch at lines 63–64 of
                %% beamtalk_repl_ops_eval.erl.
                Result = beamtalk_repl_ops_eval:handle_term(
                    <<"eval">>,
                    #{<<"code">> => <<"1 unknownMsg">>, <<"trace">> => true},
                    Msg,
                    SessionPid
                ),
                ?assertMatch({error, #beamtalk_error{}, _, _}, Result)
            end)
        ]
    end}.

handle_term_trace_mode_script_exit_test_() ->
    {setup, fun() -> setup_shared_workspace(<<"test-eval-ops-script-exit-trace">>) end,
        fun teardown_shared_workspace/1, fun(SessionPid) ->
            [
                ?_test(begin
                    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"id-1">>, undefined),
                    %% `Program exit: N` in trace mode also surfaces as
                    %% `{script_exit, N, Output, Warnings}`.
                    %% Covers the uncovered branch at line 61 of
                    %% beamtalk_repl_ops_eval.erl.
                    Result = beamtalk_repl_ops_eval:handle_term(
                        <<"eval">>,
                        #{<<"code">> => <<"Program exit: 7">>, <<"trace">> => true},
                        Msg,
                        SessionPid
                    ),
                    ?assertMatch({script_exit, 7, _, _}, Result)
                end)
            ]
        end}.

%%====================================================================
%% handle/4 — WebSocket edge wrapper
%%====================================================================

handle_websocket_encodes_eval_result_to_json_test_() ->
    {setup, fun() -> setup(<<"test-eval-ops-ws">>) end, fun teardown/1, fun(SessionPid) ->
        [
            ?_test(begin
                Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"id-1">>, undefined),
                Result = beamtalk_repl_ops_eval:handle(
                    <<"eval">>, #{<<"code">> => <<"1 + 2">>}, Msg, SessionPid
                ),
                ?assert(is_binary(Result)),
                Decoded = json:decode(Result),
                ?assert(is_map(Decoded)),
                ?assert(maps:is_key(<<"value">>, Decoded)),
                ?assertEqual(3, maps:get(<<"value">>, Decoded))
            end)
        ]
    end}.

%%====================================================================
%% BT-4167 — REPL value display: Characters, Strings, Binaries, Classes
%%====================================================================

handle_term_character_literal_tags_result_test_() ->
    {setup, fun() -> setup(<<"test-eval-ops-char">>) end, fun teardown/1, fun(SessionPid) ->
        [
            ?_test(begin
                Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"id-1">>, undefined),
                Result = beamtalk_repl_ops_eval:handle_term(
                    <<"eval">>, #{<<"code">> => <<"$A">>}, Msg, SessionPid
                ),
                %% Statically Character-typed: tagged for $A display.
                ?assertMatch({ok, {beamtalk_character, 65}, _, _}, Result)
            end),
            ?_test(begin
                Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"id-1">>, undefined),
                Result = beamtalk_repl_ops_eval:handle_term(
                    <<"eval">>, #{<<"code">> => <<"65">>}, Msg, SessionPid
                ),
                %% Plain Integer: untagged, displays as 65.
                ?assertMatch({ok, 65, _, _}, Result)
            end)
            %% NOTE: `Character value: 65` factory tagging is pinned by the
            %% `repl_value_display.btscript` repl-protocol case instead — it
            %% needs full stdlib (Character class), while this EUnit uses the
            %% lightweight `setup` without stdlib.
        ]
    end}.

handle_websocket_character_displays_distinctly_test_() ->
    {setup, fun() -> setup(<<"test-eval-ops-char-ws">>) end, fun teardown/1, fun(SessionPid) ->
        [
            ?_test(begin
                Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"id-1">>, undefined),
                Result = beamtalk_repl_ops_eval:handle(
                    <<"eval">>, #{<<"code">> => <<"$A">>}, Msg, SessionPid
                ),
                Decoded = json:decode(Result),
                ?assertEqual(<<"$A">>, maps:get(<<"value">>, Decoded))
            end),
            ?_test(begin
                Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"id-1">>, undefined),
                Result = beamtalk_repl_ops_eval:handle(
                    <<"eval">>, #{<<"code">> => <<"\"hello\"">>}, Msg, SessionPid
                ),
                Decoded = json:decode(Result),
                %% Strings display quoted.
                ?assertEqual(<<"\"hello\"">>, maps:get(<<"value">>, Decoded))
            end)
        ]
    end}.
