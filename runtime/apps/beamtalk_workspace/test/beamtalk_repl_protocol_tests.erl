%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_protocol_tests).

-moduledoc "Tests for beamtalk_repl_protocol module".
-include_lib("eunit/include/eunit.hrl").

%%% Decode tests

decode_new_format_eval_test() ->
    {ok, Msg} = beamtalk_repl_protocol:decode(
        <<"{\"op\": \"eval\", \"id\": \"msg-001\", \"session\": \"alice\", \"code\": \"1 + 2\"}">>
    ),
    ?assertEqual(<<"eval">>, element(2, Msg)),
    ?assertEqual(<<"msg-001">>, element(3, Msg)),
    ?assertEqual(<<"alice">>, element(4, Msg)),
    ?assertEqual(#{<<"code">> => <<"1 + 2">>}, element(5, Msg)).

decode_new_format_load_file_test() ->
    {ok, Msg} = beamtalk_repl_protocol:decode(
        <<"{\"op\": \"load-file\", \"id\": \"msg-003\", \"path\": \"examples/counter.bt\"}">>
    ),
    ?assertEqual(<<"load-file">>, element(2, Msg)),
    ?assertEqual(#{<<"path">> => <<"examples/counter.bt">>}, element(5, Msg)).

decode_new_format_actors_test() ->
    {ok, Msg} = beamtalk_repl_protocol:decode(
        <<"{\"op\": \"actors\"}">>
    ),
    ?assertEqual(<<"actors">>, element(2, Msg)),
    ?assertEqual(undefined, element(3, Msg)).

decode_new_format_sessions_test() ->
    {ok, Msg} = beamtalk_repl_protocol:decode(
        <<"{\"op\": \"sessions\", \"id\": \"msg-005\"}">>
    ),
    ?assertEqual(<<"sessions">>, element(2, Msg)).

decode_new_format_inspect_test() ->
    {ok, Msg} = beamtalk_repl_protocol:decode(
        <<"{\"op\": \"inspect\", \"id\": \"msg-006\", \"actor\": \"<0.123.0>\"}">>
    ),
    ?assertEqual(<<"inspect">>, element(2, Msg)),
    ?assertEqual(#{<<"actor">> => <<"<0.123.0>">>}, element(5, Msg)).

decode_new_format_complete_test() ->
    {ok, Msg} = beamtalk_repl_protocol:decode(
        <<"{\"op\": \"complete\", \"id\": \"msg-007\", \"code\": \"Coun\"}">>
    ),
    ?assertEqual(<<"complete">>, element(2, Msg)),
    ?assertEqual(#{<<"code">> => <<"Coun">>}, element(5, Msg)).

%% session field must be accessible via get_session/1, NOT via get_params/1.
%% The protocol decoder strips op/id/session from params — handlers must use
%% get_session(Msg) to retrieve the session ID for binding lookups.
decode_complete_with_session_accessible_via_get_session_test() ->
    {ok, Msg} = beamtalk_repl_protocol:decode(
        <<"{\"op\": \"complete\", \"id\": \"c-1\", \"session\": \"main-session-42\", \"code\": \"s \", \"cursor\": 2}">>
    ),
    %% session is in the message-level session field
    ?assertEqual(<<"main-session-42">>, beamtalk_repl_protocol:get_session(Msg)),
    %% session is NOT in params — handlers must NOT use maps:get(<<"session">>, Params)
    Params = beamtalk_repl_protocol:get_params(Msg),
    ?assertEqual(false, maps:is_key(<<"session">>, Params)),
    %% cursor and code ARE in params
    ?assertEqual(<<"s ">>, maps:get(<<"code">>, Params)),
    ?assertEqual(2, maps:get(<<"cursor">>, Params)).

decode_new_format_info_test() ->
    {ok, Msg} = beamtalk_repl_protocol:decode(
        <<"{\"op\": \"info\", \"id\": \"msg-008\", \"symbol\": \"Counter\"}">>
    ),
    ?assertEqual(<<"info">>, element(2, Msg)),
    ?assertEqual(#{<<"symbol">> => <<"Counter">>}, element(5, Msg)).

decode_new_format_health_test() ->
    {ok, Msg} = beamtalk_repl_protocol:decode(
        <<"{\"op\": \"health\"}">>
    ),
    ?assertEqual(<<"health">>, beamtalk_repl_protocol:get_op(Msg)),
    ?assertEqual(#{}, beamtalk_repl_protocol:get_params(Msg)).

decode_new_format_shutdown_test() ->
    {ok, Msg} = beamtalk_repl_protocol:decode(
        <<"{\"op\": \"shutdown\", \"cookie\": \"secret123\"}">>
    ),
    ?assertEqual(<<"shutdown">>, beamtalk_repl_protocol:get_op(Msg)),
    ?assertEqual(#{<<"cookie">> => <<"secret123">>}, beamtalk_repl_protocol:get_params(Msg)).

%%% Non-JSON decode (BT-6235: the raw-line-as-eval fallback is gone)

decode_non_json_line_is_invalid_request_test() ->
    ?assertEqual(
        {error, {invalid_request, not_json}}, beamtalk_repl_protocol:decode(<<"1 + 2">>)
    ).

%% base_response omits id/session when undefined.
response_shape_without_id_or_session_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, undefined, undefined),
    Result = beamtalk_repl_protocol:encode_result(3, Msg, fun identity/1),
    Decoded = json:decode(Result),
    ?assertEqual(3, maps:get(<<"value">>, Decoded)),
    ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)),
    ?assertEqual(error, maps:find(<<"id">>, Decoded)),
    ?assertEqual(error, maps:find(<<"session">>, Decoded)),
    ?assertEqual(error, maps:find(<<"type">>, Decoded)).

decode_empty_expression_test() ->
    ?assertEqual({error, empty_expression}, beamtalk_repl_protocol:decode(<<>>)).

decode_whitespace_only_test() ->
    ?assertEqual({error, empty_expression}, beamtalk_repl_protocol:decode(<<"   ">>)).

%%% Encode tests

encode_result_new_format_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"msg-001">>, <<"alice">>),
    Result = beamtalk_repl_protocol:encode_result(42, Msg, fun identity/1),
    Decoded = json:decode(Result),
    ?assertEqual(<<"msg-001">>, maps:get(<<"id">>, Decoded)),
    ?assertEqual(<<"alice">>, maps:get(<<"session">>, Decoded)),
    ?assertEqual(42, maps:get(<<"value">>, Decoded)),
    ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)).

%% BT-4912: `value_type` is an optional, additive top-level tag.
encode_result_omits_value_type_by_default_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"msg-001">>, <<"alice">>),
    Decoded = json:decode(beamtalk_repl_protocol:encode_result(42, Msg, fun identity/1)),
    ?assertNot(maps:is_key(<<"value_type">>, Decoded)).

encode_result_includes_value_type_when_classified_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"msg-001">>, <<"alice">>),
    Result = beamtalk_repl_protocol:encode_result(
        3.14, Msg, fun identity/1, <<>>, [], fun(_) -> <<"float">> end
    ),
    Decoded = json:decode(Result),
    ?assertEqual(<<"float">>, maps:get(<<"value_type">>, Decoded)),
    ?assertEqual(3.14, maps:get(<<"value">>, Decoded)),
    ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)).

encode_result_omits_value_type_when_undefined_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"msg-001">>, <<"alice">>),
    Result = beamtalk_repl_protocol:encode_result(
        1, Msg, fun identity/1, <<>>, [], fun(_) -> undefined end
    ),
    ?assertNot(maps:is_key(<<"value_type">>, json:decode(Result))).

%% BT-4819 (ADR 0139 decision 4): the frames come from the raw eval_error
%% reason, complete, both forms per frame, hidden frames flagged not removed.
frames_metadata_carries_structured_frames_test() ->
    Stack = [
        {lists, foldl, 3, [{file, "lists.erl"}, {line, 2471}]},
        {gen_server, try_handle_call, 4, [{file, "gen_server.erl"}, {line, 1}]}
    ],
    ExObj = beamtalk_exception_handler:ensure_wrapped(error, badarg, Stack),
    #{<<"frames">> := [First, Second]} =
        beamtalk_repl_protocol:frames_metadata({eval_error, error, ExObj}),
    ?assertEqual(<<"lists">>, maps:get(<<"module">>, First)),
    ?assertEqual(<<"lists:foldl/3 (lists.erl:2471)">>, maps:get(<<"display">>, First)),
    ?assertEqual(false, maps:get(<<"hidden">>, First)),
    ?assertEqual(true, maps:get(<<"hidden">>, Second)),
    ?assertEqual(lists:sort(frame_fixture_fields()), lists:sort(maps:keys(First))).

frames_metadata_empty_without_stacktrace_test() ->
    ?assertEqual(#{}, beamtalk_repl_protocol:frames_metadata(some_reason)),
    ?assertEqual(#{}, beamtalk_repl_protocol:frames_metadata({eval_error, error, #{}})).

frame_fixture_fields() ->
    #{<<"frame_fields">> := Fields} = beamtalk_test_corpus:load_json_fixture([
        "tests", "repl-protocol", "frame_fields.json"
    ]),
    Fields.

encode_error_new_format_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"msg-002">>, <<"bob">>),
    Result = encode_error(some_error, Msg, <<>>, []),
    Decoded = json:decode(Result),
    ?assertEqual(<<"msg-002">>, maps:get(<<"id">>, Decoded)),
    ?assertEqual(<<"bob">>, maps:get(<<"session">>, Decoded)),
    ?assert(is_binary(maps:get(<<"error">>, Decoded))),
    ?assertEqual([<<"done">>, <<"error">>], maps:get(<<"status">>, Decoded)).

encode_status_new_format_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"clear">>, <<"msg-003">>, undefined),
    Result = beamtalk_repl_protocol:encode_status(ok, Msg, fun atom_to_binary/1),
    Decoded = json:decode(Result),
    ?assertEqual(<<"msg-003">>, maps:get(<<"id">>, Decoded)),
    ?assertEqual(<<"ok">>, maps:get(<<"value">>, Decoded)),
    ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)),
    ?assertEqual(error, maps:find(<<"session">>, Decoded)).

encode_loaded_new_format_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"load-file">>, <<"msg-005">>, undefined),
    Classes = [#{name => "Counter"}, #{name => "Logger"}],
    Result = beamtalk_repl_protocol:encode_loaded(Classes, Msg, []),
    Decoded = json:decode(Result),
    ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)),
    ?assertEqual([<<"Counter">>, <<"Logger">>], maps:get(<<"classes">>, Decoded)).

encode_sessions_new_format_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"sessions">>, <<"msg-006">>, undefined),
    Sessions = [#{id => <<"s1">>}, #{id => <<"s2">>, created_at => 12345}],
    Result = beamtalk_repl_protocol:encode_sessions(Sessions, Msg),
    Decoded = json:decode(Result),
    ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)),
    SessionList = maps:get(<<"sessions">>, Decoded),
    ?assertEqual(2, length(SessionList)).

%% Connected-session `Program exit:` reply carries the POSIX exit status
%% in `exit_code`, alongside a `done` status and a null value — NOT an error.
encode_script_exit_new_format_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"msg-exit-1">>, <<"alice">>),
    Result = beamtalk_repl_protocol:encode_script_exit(5, Msg, <<>>, []),
    Decoded = json:decode(Result),
    ?assertEqual(<<"msg-exit-1">>, maps:get(<<"id">>, Decoded)),
    ?assertEqual(<<"alice">>, maps:get(<<"session">>, Decoded)),
    ?assertEqual(5, maps:get(<<"exit_code">>, Decoded)),
    ?assertEqual(null, maps:get(<<"value">>, Decoded)),
    ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)),
    %% Crucially a success, not an error: no "error" flag in status.
    ?assertNot(lists:member(<<"error">>, maps:get(<<"status">>, Decoded))).

encode_script_exit_with_output_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"msg-exit-2">>, undefined),
    Result = beamtalk_repl_protocol:encode_script_exit(0, Msg, <<"bye\n">>, []),
    Decoded = json:decode(Result),
    ?assertEqual(0, maps:get(<<"exit_code">>, Decoded)),
    ?assertEqual(<<"bye\n">>, maps:get(<<"output">>, Decoded)).

%%% Encode tests (with output field)

encode_result_with_output_new_format_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"msg-010">>, <<"alice">>),
    Result = encode_result(42, Msg, <<"Hello\n">>, []),
    Decoded = json:decode(Result),
    ?assertEqual(<<"msg-010">>, maps:get(<<"id">>, Decoded)),
    ?assertEqual(42, maps:get(<<"value">>, Decoded)),
    ?assertEqual(<<"Hello\n">>, maps:get(<<"output">>, Decoded)),
    ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)).

encode_result_with_empty_output_omitted_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"msg-011">>, undefined),
    Result = encode_result(42, Msg, <<>>, []),
    Decoded = json:decode(Result),
    ?assertEqual(42, maps:get(<<"value">>, Decoded)),
    %% Empty output should NOT appear in response
    ?assertEqual(error, maps:find(<<"output">>, Decoded)).

encode_error_with_output_new_format_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"msg-012">>, <<"alice">>),
    Result = encode_error(some_error, Msg, <<"Captured\n">>, []),
    Decoded = json:decode(Result),
    ?assertEqual(<<"msg-012">>, maps:get(<<"id">>, Decoded)),
    ?assert(maps:is_key(<<"error">>, Decoded)),
    ?assertEqual(<<"Captured\n">>, maps:get(<<"output">>, Decoded)),
    ?assertEqual([<<"done">>, <<"error">>], maps:get(<<"status">>, Decoded)).

encode_error_with_empty_output_omitted_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"msg-013">>, undefined),
    Result = encode_error(some_error, Msg, <<>>, []),
    Decoded = json:decode(Result),
    ?assertEqual(error, maps:find(<<"output">>, Decoded)).

%%% Roundtrip tests

roundtrip_new_format_test() ->
    Input = <<"{\"op\": \"eval\", \"id\": \"rt-1\", \"session\": \"s1\", \"code\": \"42\"}">>,
    {ok, Msg} = beamtalk_repl_protocol:decode(Input),
    Result = beamtalk_repl_protocol:encode_result(42, Msg, fun identity/1),
    Decoded = json:decode(Result),
    %% Response should echo id and session
    ?assertEqual(<<"rt-1">>, maps:get(<<"id">>, Decoded)),
    ?assertEqual(<<"s1">>, maps:get(<<"session">>, Decoded)),
    ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)).

%%% Helpers

identity(X) -> X.

%% The widest encoders, with the test-default term/format funs.
encode_result(Value, Msg, Output, Warnings) ->
    beamtalk_repl_protocol:encode_result(
        Value, Msg, fun identity/1, Output, Warnings, fun(_) -> undefined end
    ).

encode_error(Reason, Msg, Output, Warnings) ->
    beamtalk_repl_protocol:encode_error(Reason, Msg, fun format_err/1, Output, Warnings, #{}).

format_err(Reason) ->
    iolist_to_binary(io_lib:format("~p", [Reason])).

atom_to_binary(A) ->
    erlang:atom_to_binary(A, utf8).

%%% Accessor tests

get_id_test() ->
    {ok, Msg} = beamtalk_repl_protocol:decode(
        <<"{\"op\": \"eval\", \"id\": \"my-id\", \"code\": \"1\"}">>
    ),
    ?assertEqual(<<"my-id">>, beamtalk_repl_protocol:get_id(Msg)).

get_id_undefined_test() ->
    {ok, Msg} = beamtalk_repl_protocol:decode(
        <<"{\"op\": \"eval\", \"code\": \"1\"}">>
    ),
    ?assertEqual(undefined, beamtalk_repl_protocol:get_id(Msg)).

get_session_test() ->
    {ok, Msg} = beamtalk_repl_protocol:decode(
        <<"{\"op\": \"eval\", \"session\": \"s99\", \"code\": \"1\"}">>
    ),
    ?assertEqual(<<"s99">>, beamtalk_repl_protocol:get_session(Msg)).

get_session_undefined_test() ->
    {ok, Msg} = beamtalk_repl_protocol:decode(
        <<"{\"op\": \"actors\"}">>
    ),
    ?assertEqual(undefined, beamtalk_repl_protocol:get_session(Msg)).

%%% Encode result/error with warnings

encode_result_with_warnings_new_format_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"msg-w1">>, <<"alice">>),
    Result = encode_result(
        42, Msg, <<"out">>, [<<"warn1">>, <<"warn2">>]
    ),
    Decoded = json:decode(Result),
    ?assertEqual(42, maps:get(<<"value">>, Decoded)),
    ?assertEqual(<<"out">>, maps:get(<<"output">>, Decoded)),
    ?assertEqual([<<"warn1">>, <<"warn2">>], maps:get(<<"warnings">>, Decoded)),
    ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)).

encode_result_with_empty_warnings_omitted_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"msg-w2">>, undefined),
    Result = encode_result(1, Msg, <<>>, []),
    Decoded = json:decode(Result),
    ?assertEqual(error, maps:find(<<"warnings">>, Decoded)).

encode_error_with_warnings_new_format_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"msg-e1">>, <<"bob">>),
    Result = encode_error(bad, Msg, <<"captured">>, [<<"w1">>]),
    Decoded = json:decode(Result),
    ?assert(is_binary(maps:get(<<"error">>, Decoded))),
    ?assertEqual(<<"captured">>, maps:get(<<"output">>, Decoded)),
    ?assertEqual([<<"w1">>], maps:get(<<"warnings">>, Decoded)),
    ?assertEqual([<<"done">>, <<"error">>], maps:get(<<"status">>, Decoded)).

encode_error_with_empty_warnings_omitted_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"msg-e2">>, undefined),
    Result = encode_error(err, Msg, <<>>, []),
    Decoded = json:decode(Result),
    ?assertEqual(error, maps:find(<<"warnings">>, Decoded)).

%%% BT-4449: structured port warnings carry their hint as its own field

structured_warning_messages_stay_plain_strings_test() ->
    %% `warnings' stays a list of message strings (old clients keep working);
    %% hint-less port warnings add no `warning_details'.
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"msg-h0">>, undefined),
    Result = encode_result(
        1, Msg, <<>>, [#{message => <<"plain">>}, <<"runtime">>]
    ),
    Decoded = json:decode(Result),
    ?assertEqual([<<"plain">>, <<"runtime">>], maps:get(<<"warnings">>, Decoded)),
    ?assertEqual(error, maps:find(<<"warning_details">>, Decoded)).

structured_warning_hint_goes_to_warning_details_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"msg-h1">>, undefined),
    Warnings = [
        #{message => <<"X class does not conform to P class">>, hint => <<"missing: class m">>},
        <<"collision">>
    ],
    Result = encode_result(1, Msg, <<>>, Warnings),
    Decoded = json:decode(Result),
    ?assertEqual(
        [<<"X class does not conform to P class">>, <<"collision">>],
        maps:get(<<"warnings">>, Decoded)
    ),
    ?assertEqual(
        [
            #{
                <<"message">> => <<"X class does not conform to P class">>,
                <<"hint">> => <<"missing: class m">>
            },
            #{<<"message">> => <<"collision">>}
        ],
        maps:get(<<"warning_details">>, Decoded)
    ).

structured_warning_hint_on_error_response_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"msg-h2">>, undefined),
    Result = encode_error(
        bad, Msg, <<>>, [#{message => <<"m">>, hint => <<"h">>}]
    ),
    Decoded = json:decode(Result),
    ?assertEqual([<<"m">>], maps:get(<<"warnings">>, Decoded)),
    ?assertEqual(
        [#{<<"message">> => <<"m">>, <<"hint">> => <<"h">>}],
        maps:get(<<"warning_details">>, Decoded)
    ).

structured_warning_hint_on_codegen_response_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"show-codegen">>, <<"msg-h3">>, undefined),
    Result = beamtalk_repl_ops:encode(
        {codegen, <<"core">>, [#{message => <<"m">>, hint => <<"h">>}]}, Msg
    ),
    Decoded = json:decode(Result),
    ?assertEqual([<<"m">>], maps:get(<<"warnings">>, Decoded)),
    ?assertEqual(
        [#{<<"message">> => <<"m">>, <<"hint">> => <<"h">>}],
        maps:get(<<"warning_details">>, Decoded)
    ).

structured_warning_hint_on_trace_response_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"msg-h4">>, undefined),
    Result = beamtalk_repl_protocol:encode_trace_result(
        [], Msg, fun identity/1, <<>>, [#{message => <<"m">>, hint => <<"h">>}]
    ),
    Decoded = json:decode(Result),
    ?assertEqual(
        [#{<<"message">> => <<"m">>, <<"hint">> => <<"h">>}],
        maps:get(<<"warning_details">>, Decoded)
    ).

%%% encode_error/6 — with metadata

encode_error_with_metadata_new_format_test() ->
    %% Metadata (line/hint) merged into JSON response
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"msg-m1">>, <<"s1">>),
    Metadata = #{<<"line">> => 3, <<"hint">> => <<"prefix with _">>},
    Result = beamtalk_repl_protocol:encode_error(
        err, Msg, fun format_err/1, <<>>, [], Metadata
    ),
    Decoded = json:decode(Result),
    ?assertEqual(3, maps:get(<<"line">>, Decoded)),
    ?assertEqual(<<"prefix with _">>, maps:get(<<"hint">>, Decoded)),
    ?assertEqual([<<"done">>, <<"error">>], maps:get(<<"status">>, Decoded)).

encode_error_with_empty_metadata_test() ->
    %% Empty metadata adds no extra fields
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"msg-m2">>, undefined),
    Result = beamtalk_repl_protocol:encode_error(
        err, Msg, fun format_err/1, <<>>, [], #{}
    ),
    Decoded = json:decode(Result),
    ?assertEqual(error, maps:find(<<"line">>, Decoded)),
    ?assertEqual(error, maps:find(<<"hint">>, Decoded)).

%%% encode_inspect/2 (binary version)

encode_inspect_binary_new_format_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"inspect">>, <<"msg-i1">>, <<"s1">>),
    Result = beamtalk_repl_ops:encode({inspect, <<"state_str">>}, Msg),
    Decoded = json:decode(Result),
    ?assertEqual(<<"msg-i1">>, maps:get(<<"id">>, Decoded)),
    ?assertEqual(<<"state_str">>, maps:get(<<"state">>, Decoded)),
    ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)).

%%% encode_inspect/3 (map version)

encode_inspect_map_new_format_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"inspect">>, <<"msg-i2">>, undefined),
    Result = beamtalk_repl_protocol:encode_inspect(
        #{count => 42, name => <<"foo">>}, Msg, fun identity/1
    ),
    Decoded = json:decode(Result),
    StateMap = maps:get(<<"state">>, Decoded),
    ?assertEqual(42, maps:get(<<"count">>, StateMap)),
    ?assertEqual(<<"foo">>, maps:get(<<"name">>, StateMap)),
    ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)).

%%% docs reply (via encode/2)

encode_docs_new_format_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"docs">>, <<"msg-d1">>, <<"s1">>),
    Result = beamtalk_repl_ops:encode({docs, <<"Integer: A whole number">>}, Msg),
    Decoded = json:decode(Result),
    ?assertEqual(<<"msg-d1">>, maps:get(<<"id">>, Decoded)),
    ?assertEqual(<<"Integer: A whole number">>, maps:get(<<"docs">>, Decoded)),
    ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)).

%%% encode_actors/3 new format

encode_actors_new_format_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"actors">>, <<"msg-a1">>, undefined),
    Actors = [#{pid => self(), class => 'Counter', module => counter, spawned_at => 12345}],
    Result = beamtalk_repl_protocol:encode_actors(Actors, Msg),
    Decoded = json:decode(Result),
    ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)),
    ActorList = maps:get(<<"actors">>, Decoded),
    ?assertEqual(1, length(ActorList)),
    [A] = ActorList,
    ?assertEqual(<<"Counter">>, maps:get(<<"class">>, A)),
    ?assertEqual(<<"counter">>, maps:get(<<"module">>, A)).

%%% base_response edge cases

base_response_with_both_id_and_session_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"id1">>, <<"sess1">>),
    Base = beamtalk_repl_protocol:base_response(Msg),
    ?assertEqual(<<"id1">>, maps:get(<<"id">>, Base)),
    ?assertEqual(<<"sess1">>, maps:get(<<"session">>, Base)).

base_response_with_no_id_no_session_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, undefined, undefined),
    Base = beamtalk_repl_protocol:base_response(Msg),
    ?assertEqual(error, maps:find(<<"id">>, Base)),
    ?assertEqual(error, maps:find(<<"session">>, Base)).

%%% decode edge cases

decode_missing_op_test() ->
    Result = beamtalk_repl_protocol:decode(<<"{\"foo\": \"bar\"}">>),
    ?assertMatch({error, {invalid_request, missing_op}}, Result),
    %% The legacy "type"-field format is rejected, not translated
    LegacyResult = beamtalk_repl_protocol:decode(<<"{\"type\": \"eval\"}">>),
    ?assertMatch({error, {invalid_request, missing_op}}, LegacyResult).

%%% R7: Non-map JSON decode tests

decode_json_array_returns_error_test() ->
    Result = beamtalk_repl_protocol:decode(<<"[1, 2, 3]">>),
    ?assertMatch({error, {invalid_request, non_object_json}}, Result).

decode_json_string_returns_error_test() ->
    Result = beamtalk_repl_protocol:decode(<<"\"hello\"">>),
    ?assertMatch({error, {invalid_request, non_object_json}}, Result).

decode_json_number_returns_error_test() ->
    Result = beamtalk_repl_protocol:decode(<<"42">>),
    ?assertMatch({error, {invalid_request, non_object_json}}, Result).

%%% describe reply (via encode/2)

encode_describe_new_format_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"describe">>, <<"msg-040">>, undefined),
    Ops = #{
        <<"eval">> => #{<<"params">> => [<<"code">>]},
        <<"describe">> => #{<<"params">> => []}
    },
    Versions = #{<<"protocol">> => <<"1.0">>, <<"beamtalk">> => <<"0.1.0">>},
    Result = beamtalk_repl_ops:encode({describe, Ops, Versions}, Msg),
    Decoded = json:decode(Result),
    ?assertEqual(<<"msg-040">>, maps:get(<<"id">>, Decoded)),
    ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)),
    ?assert(is_map(maps:get(<<"ops">>, Decoded))),
    ?assertEqual(
        #{<<"params">> => [<<"code">>]},
        maps:get(<<"eval">>, maps:get(<<"ops">>, Decoded))
    ),
    ?assertEqual(
        #{<<"protocol">> => <<"1.0">>, <<"beamtalk">> => <<"0.1.0">>},
        maps:get(<<"versions">>, Decoded)
    ).

%%% encode_need_input tests

encode_need_input_new_format_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"msg-050">>, <<"sess1">>),
    Result = beamtalk_repl_protocol:encode_need_input(<<"Name: ">>, Msg),
    Decoded = json:decode(Result),
    ?assertEqual(<<"msg-050">>, maps:get(<<"id">>, Decoded)),
    ?assertEqual(<<"sess1">>, maps:get(<<"session">>, Decoded)),
    ?assertEqual([<<"need-input">>], maps:get(<<"status">>, Decoded)),
    ?assertEqual(<<"Name: ">>, maps:get(<<"prompt">>, Decoded)).

encode_need_input_no_session_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"msg-051">>, undefined),
    Result = beamtalk_repl_protocol:encode_need_input(<<"? ">>, Msg),
    Decoded = json:decode(Result),
    ?assertEqual(<<"msg-051">>, maps:get(<<"id">>, Decoded)),
    ?assertEqual([<<"need-input">>], maps:get(<<"status">>, Decoded)),
    ?assertEqual(<<"? ">>, maps:get(<<"prompt">>, Decoded)),
    ?assertEqual(error, maps:find(<<"session">>, Decoded)).

%%% encode_trace_result tests

encode_trace_result_empty_steps_new_format_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"tr-001">>, <<"s1">>),
    Result = beamtalk_repl_protocol:encode_trace_result([], Msg, fun identity/1, <<>>, []),
    Decoded = json:decode(Result),
    ?assertEqual(<<"tr-001">>, maps:get(<<"id">>, Decoded)),
    ?assertEqual(<<"s1">>, maps:get(<<"session">>, Decoded)),
    ?assertEqual([], maps:get(<<"steps">>, Decoded)),
    ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)).

encode_trace_result_single_step_new_format_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"tr-002">>, <<"s1">>),
    Steps = [{<<"1 + 2">>, 3}],
    Result = beamtalk_repl_protocol:encode_trace_result(Steps, Msg, fun identity/1, <<>>, []),
    Decoded = json:decode(Result),
    [Step] = maps:get(<<"steps">>, Decoded),
    ?assertEqual(<<"1 + 2">>, maps:get(<<"src">>, Step)),
    ?assertEqual(3, maps:get(<<"value">>, Step)),
    ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)).

encode_trace_result_multiple_steps_new_format_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"tr-003">>, undefined),
    Steps = [{<<"x := 1">>, 1}, {<<"y := 2">>, 2}, {<<"x + y">>, 3}],
    Result = beamtalk_repl_protocol:encode_trace_result(Steps, Msg, fun identity/1, <<>>, []),
    Decoded = json:decode(Result),
    StepList = maps:get(<<"steps">>, Decoded),
    ?assertEqual(3, length(StepList)),
    [S1, S2, S3] = StepList,
    ?assertEqual(<<"x := 1">>, maps:get(<<"src">>, S1)),
    ?assertEqual(1, maps:get(<<"value">>, S1)),
    ?assertEqual(<<"y := 2">>, maps:get(<<"src">>, S2)),
    ?assertEqual(2, maps:get(<<"value">>, S2)),
    ?assertEqual(<<"x + y">>, maps:get(<<"src">>, S3)),
    ?assertEqual(3, maps:get(<<"value">>, S3)).

encode_trace_result_with_output_new_format_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"tr-004">>, <<"s1">>),
    Steps = [{<<"Transcript show: 'hi'">>, nil}],
    Result = beamtalk_repl_protocol:encode_trace_result(
        Steps, Msg, fun identity/1, <<"hi\n">>, []
    ),
    Decoded = json:decode(Result),
    ?assertEqual(<<"hi\n">>, maps:get(<<"output">>, Decoded)),
    ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)).

encode_trace_result_empty_output_omitted_new_format_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"tr-005">>, undefined),
    Result = beamtalk_repl_protocol:encode_trace_result([], Msg, fun identity/1, <<>>, []),
    Decoded = json:decode(Result),
    ?assertEqual(error, maps:find(<<"output">>, Decoded)).

encode_trace_result_with_warnings_new_format_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"tr-006">>, <<"s1">>),
    Steps = [{<<"42">>, 42}],
    Result = beamtalk_repl_protocol:encode_trace_result(
        Steps, Msg, fun identity/1, <<>>, [<<"unused var">>, <<"deprecated">>]
    ),
    Decoded = json:decode(Result),
    ?assertEqual([<<"unused var">>, <<"deprecated">>], maps:get(<<"warnings">>, Decoded)).

encode_trace_result_empty_warnings_omitted_new_format_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"tr-007">>, undefined),
    Result = beamtalk_repl_protocol:encode_trace_result([], Msg, fun identity/1, <<>>, []),
    Decoded = json:decode(Result),
    ?assertEqual(error, maps:find(<<"warnings">>, Decoded)).

encode_trace_result_applies_term_to_json_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"tr-010">>, undefined),
    %% TermToJson converts atom to binary
    Steps = [{<<"some_atom">>, hello}],
    Result = beamtalk_repl_protocol:encode_trace_result(
        Steps, Msg, fun(A) -> atom_to_binary(A, utf8) end, <<>>, []
    ),
    Decoded = json:decode(Result),
    [Step] = maps:get(<<"steps">>, Decoded),
    ?assertEqual(<<"hello">>, maps:get(<<"value">>, Step)).

%%% Test results encoding

encode_test_results_skip_entry_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"test">>, <<"t-001">>, undefined),
    TestResult = #{
        '$beamtalk_class' => 'TestResult',
        total => 3,
        passed => 1,
        failed => 1,
        skipped => 1,
        duration => 0.5,
        tests => [
            #{name => testPassing, class => 'MyTest', status => pass},
            #{
                name => testFailing,
                class => 'MyTest',
                status => fail,
                error => <<"assertion failed">>
            },
            #{name => testSkipped, class => 'MyTest', status => skip, reason => <<"Unix only">>}
        ]
    },
    Result = beamtalk_repl_protocol:encode_test_results(TestResult, Msg),
    Decoded = json:decode(Result),
    ?assertEqual([<<"done">>, <<"test-error">>], maps:get(<<"status">>, Decoded)),
    Results = maps:get(<<"results">>, Decoded),
    ?assertEqual(3, maps:get(<<"total">>, Results)),
    ?assertEqual(1, maps:get(<<"passed">>, Results)),
    ?assertEqual(1, maps:get(<<"failed">>, Results)),
    ?assertEqual(1, maps:get(<<"skipped">>, Results)),
    Tests = maps:get(<<"tests">>, Results),
    ?assertEqual(3, length(Tests)),
    %% Verify skip entry has correct status and reason
    [SkipEntry] = [T || T <- Tests, maps:get(<<"status">>, T) =:= <<"skip">>],
    ?assertEqual(<<"testSkipped">>, maps:get(<<"name">>, SkipEntry)),
    ?assertEqual(<<"skip">>, maps:get(<<"status">>, SkipEntry)),
    ?assertEqual(<<"Unix only">>, maps:get(<<"reason">>, SkipEntry)),
    ?assertEqual(<<"MyTest">>, maps:get(<<"class">>, SkipEntry)).

%% ADR 0163 decision 3: a failed property test's entry carries the same
%% `property` object on the `test` op's wire as in `beamtalk test --format json`,
%% and both are the shared fixture's, which the MCP `TestOutcome` reads too.
encode_test_results_property_matches_cli_json_and_fixture_test() ->
    #{<<"cases">> := Cases} = beamtalk_test_corpus:load_json_fixture([
        "tests", "conformance", "property_object_conformance.json"
    ]),
    ?assert(length(Cases) > 0),
    Msg = beamtalk_test_repl:make_msg(<<"test">>, <<"t-prop">>, undefined),
    lists:foreach(
        fun(#{<<"name">> := Case, <<"property">> := Expected}) ->
            Property = #{binary_to_atom(K, utf8) => V || K := V <- Expected},
            Result = #{
                '$beamtalk_class' => 'TestResult',
                total => 1,
                passed => 0,
                failed => 1,
                skipped => 0,
                duration => 0.1,
                tests => [
                    #{
                        name => testProp,
                        class => 'PropTest',
                        status => fail,
                        error => <<"property falsified">>,
                        property => Property
                    }
                ]
            },
            #{<<"results">> := #{<<"tests">> := [Wire]}} =
                json:decode(beamtalk_repl_protocol:encode_test_results(Result, Msg)),
            #{<<"tests">> := [Cli]} =
                json:decode(beamtalk_test_runner:result_to_json(Result)),
            ?assertEqual({Case, Expected}, {Case, maps:get(<<"property">>, Wire)}),
            ?assertEqual({Case, Expected}, {Case, maps:get(<<"property">>, Cli)})
        end,
        Cases
    ).

encode_test_results_profile_test() ->
    %% BT-6061: a profiled run's report goes out as the runtime's JSON document;
    %% an unprofiled run has no `profile`.
    Msg = beamtalk_test_repl:make_msg(<<"test">>, <<"t-profile">>, undefined),
    Base = #{
        '$beamtalk_class' => 'TestResult',
        total => 1,
        passed => 1,
        failed => 0,
        skipped => 0,
        duration => 0.1,
        tests => [#{name => testA, class => 'MyTest', status => pass}]
    },
    Plain = json:decode(beamtalk_repl_protocol:encode_test_results(Base, Msg)),
    ?assertNot(maps:is_key(<<"profile">>, maps:get(<<"results">>, Plain))),
    Report = #{
        wall_ms => 12.5,
        methods => [
            #{
                class => <<"Counter">>,
                selector => increment,
                calls => 3,
                total_us => 30,
                mean_us => 10.0,
                errors => 1
            }
        ]
    },
    Profiled = json:decode(
        beamtalk_repl_protocol:encode_test_results(Base#{profile => Report}, Msg)
    ),
    ?assertEqual(
        beamtalk_tracing:profile_json(Report),
        maps:get(<<"profile">>, maps:get(<<"results">>, Profiled))
    ),
    ?assertMatch(
        #{
            <<"wall_ms">> := 12.5,
            <<"methods">> := [
                #{<<"class">> := <<"Counter">>, <<"selector">> := <<"increment">>, <<"calls">> := 3}
            ]
        },
        maps:get(<<"profile">>, maps:get(<<"results">>, Profiled))
    ).

encode_test_results_all_skipped_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"test">>, <<"t-002">>, undefined),
    TestResult = #{
        '$beamtalk_class' => 'TestResult',
        total => 2,
        passed => 0,
        failed => 0,
        skipped => 2,
        duration => 0.1,
        tests => [
            #{name => testA, class => 'SkipTest', status => skip, reason => <<"not implemented">>},
            #{name => testB, class => 'SkipTest', status => skip, reason => <<"platform mismatch">>}
        ]
    },
    Result = beamtalk_repl_protocol:encode_test_results(TestResult, Msg),
    Decoded = json:decode(Result),
    %% No failures, so status is just ["done"]
    ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)),
    Results = maps:get(<<"results">>, Decoded),
    ?assertEqual(2, maps:get(<<"skipped">>, Results)),
    ?assertEqual(0, maps:get(<<"failed">>, Results)),
    Tests = maps:get(<<"tests">>, Results),
    [T1, T2] = Tests,
    ?assertEqual(<<"skip">>, maps:get(<<"status">>, T1)),
    ?assertEqual(<<"skip">>, maps:get(<<"status">>, T2)).

encode_test_results_skip_without_class_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"test">>, <<"t-003">>, undefined),
    TestResult = #{
        '$beamtalk_class' => 'TestResult',
        total => 1,
        passed => 0,
        failed => 0,
        skipped => 1,
        duration => 0.0,
        tests => [
            #{name => testNoClass, status => skip, reason => <<"skipped">>}
        ]
    },
    Result = beamtalk_repl_protocol:encode_test_results(TestResult, Msg),
    Decoded = json:decode(Result),
    Results = maps:get(<<"results">>, Decoded),
    [Entry] = maps:get(<<"tests">>, Results),
    ?assertEqual(<<"skip">>, maps:get(<<"status">>, Entry)),
    ?assertEqual(<<"skipped">>, maps:get(<<"reason">>, Entry)),
    %% No class field when not provided
    ?assertEqual(error, maps:find(<<"class">>, Entry)).

encode_test_results_skip_without_reason_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"test">>, <<"t-004">>, undefined),
    TestResult = #{
        '$beamtalk_class' => 'TestResult',
        total => 1,
        passed => 0,
        failed => 0,
        skipped => 1,
        duration => 0.0,
        tests => [
            #{name => testNoReason, class => 'MyTest', status => skip}
        ]
    },
    Result = beamtalk_repl_protocol:encode_test_results(TestResult, Msg),
    Decoded = json:decode(Result),
    Results = maps:get(<<"results">>, Decoded),
    [Entry] = maps:get(<<"tests">>, Results),
    ?assertEqual(<<"skip">>, maps:get(<<"status">>, Entry)),
    %% No reason field when not provided
    ?assertEqual(error, maps:find(<<"reason">>, Entry)).

%%====================================================================
%% encode_diagnostics/2
%%====================================================================

encode_diagnostics_projects_atom_keyed_maps_test() ->
    %% Backend diagnostics carry atom keys with byte-offset spans; the encoder
    %% must project them onto the binary-keyed wire shape with a `done` status.
    Msg = beamtalk_test_repl:make_msg(<<"diagnostics">>, <<"dg-100">>, undefined),
    Diagnostics = [
        #{message => <<"unexpected token">>, severity => <<"error">>, start => 4, 'end' => 6}
    ],
    Result = beamtalk_repl_protocol:encode_diagnostics(Diagnostics, Msg),
    Decoded = json:decode(Result),
    ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)),
    [Entry] = maps:get(<<"diagnostics">>, Decoded),
    ?assertEqual(<<"unexpected token">>, maps:get(<<"message">>, Entry)),
    ?assertEqual(<<"error">>, maps:get(<<"severity">>, Entry)),
    ?assertEqual(4, maps:get(<<"start">>, Entry)),
    ?assertEqual(6, maps:get(<<"end">>, Entry)).

encode_diagnostics_empty_list_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"diagnostics">>, <<"dg-101">>, undefined),
    Result = beamtalk_repl_protocol:encode_diagnostics([], Msg),
    Decoded = json:decode(Result),
    ?assertEqual([], maps:get(<<"diagnostics">>, Decoded)),
    ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)).

%%% BT-4901: the top-level response key set is pinned by
%%% tests/repl-protocol/response_keys.json. The Rust `ReplResponse` struct is
%%% checked against `rust_keys` there; every encoder in this module must emit
%%% only keys listed in `rust_keys` or `erlang_only_keys` (keys the struct does
%%% not model, which clients read from the raw JSON), and every
%%% `erlang_only_keys` entry must still be emitted by some encoder.

response_keys_fixture() ->
    beamtalk_test_corpus:load_json_fixture(["tests", "repl-protocol", "response_keys.json"]).

%% One decoded response per encoder family, called with its optional fields populated so
%% their keys appear. Keyed op_results go through `beamtalk_repl_ops:encode/2`.
all_encoder_responses() ->
    Msg = beamtalk_test_repl:make_msg(<<"x">>, <<"id-1">>, <<"sess-1">>),
    TJ = fun identity/1,
    Warn = [#{message => <<"w">>, hint => <<"h">>}],
    Meta = #{<<"line">> => 3, <<"hint">> => <<"h">>, <<"frames">> => []},
    Results = #{
        '$beamtalk_class' => 'TestResult',
        total => 1,
        passed => 1,
        failed => 0,
        skipped => 0,
        duration => 0,
        tests => [#{name => t, status => pass}]
    },
    Encoded = [
        beamtalk_repl_protocol:encode_result(1, Msg, TJ, <<"out">>, Warn, fun(_) ->
            <<"integer">>
        end),
        beamtalk_repl_protocol:encode_script_exit(0, Msg, <<"out">>, Warn),
        beamtalk_repl_protocol:encode_error(boom, Msg, fun format_err/1, <<"out">>, Warn, Meta),
        beamtalk_repl_protocol:encode_status(ok, Msg, TJ),
        beamtalk_repl_protocol:encode_out(<<"chunk">>, Msg, <<"out">>),
        beamtalk_repl_protocol:encode_need_input(<<"prompt">>, Msg),
        beamtalk_repl_protocol:encode_loaded([#{name => "Counter"}], Msg, Warn),
        beamtalk_repl_protocol:encode_actors([], Msg),
        beamtalk_repl_protocol:encode_sessions([], Msg),
        beamtalk_repl_ops:encode({inspect, <<"state">>}, Msg),
        beamtalk_repl_protocol:encode_inspect(#{x => 1}, Msg, TJ),
        beamtalk_repl_ops:encode({docs, <<"docs">>}, Msg),
        beamtalk_repl_ops:encode({describe, #{}, #{}}, Msg),
        beamtalk_repl_protocol:encode_test_results(Results, Msg),
        beamtalk_repl_protocol:encode_trace_result([{<<"1">>, 1}], Msg, TJ, <<"out">>, Warn),
        beamtalk_repl_ops:encode({completions, [<<"c">>]}, Msg),
        beamtalk_repl_protocol:encode_diagnostics([], Msg),
        beamtalk_repl_ops:encode({codegen, <<"core">>, Warn}, Msg),
        beamtalk_repl_ops:encode({methods, [], []}, Msg),
        beamtalk_repl_ops:encode({inherited_methods, []}, Msg),
        beamtalk_repl_ops:encode({class_list, []}, Msg),
        beamtalk_repl_ops:encode({health, <<"ws">>, <<"nonce">>}, Msg),
        beamtalk_repl_ops:encode({load_project, [], [], <<"summary">>, Warn}, Msg),
        %% BT-6243: carries the `op` and `parameter` fields.
        beamtalk_repl_ops:encode(
            {error, beamtalk_repl_ops:missing_parameter(<<"git-diff">>, <<"path">>)}, Msg
        )
    ],
    [json:decode(E) || E <- Encoded].

response_keys_emitted() ->
    lists:usort(lists:append([maps:keys(R) || R <- all_encoder_responses()])).

response_keys_are_all_declared_test() ->
    #{<<"rust_keys">> := RustKeys, <<"erlang_only_keys">> := ErlangOnly} =
        response_keys_fixture(),
    Declared = lists:usort(RustKeys ++ ErlangOnly),
    ?assertEqual([], response_keys_emitted() -- Declared).

response_keys_erlang_only_entries_are_still_emitted_test() ->
    #{<<"erlang_only_keys">> := ErlangOnly} = response_keys_fixture(),
    ?assertEqual([], lists:usort(ErlangOnly) -- response_keys_emitted()).

response_keys_erlang_only_entries_are_not_rust_keys_test() ->
    #{<<"rust_keys">> := RustKeys, <<"erlang_only_keys">> := ErlangOnly} =
        response_keys_fixture(),
    ?assertEqual([], [K || K <- ErlangOnly, lists:member(K, RustKeys)]).
