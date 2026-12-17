%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_os_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
EUnit tests for beamtalk_os module.

Tests cover:
- run: success path (trimmed stdout)
- run: type error (non-binary argument)
- run:timeout: success path with explicit timeout
- run:timeout: type error (non-binary command)
- run:timeout: type error (non-integer timeout)
- run:timeout: timeout expiry raises #timeout error
- output exceeding MAX_OUTPUT_BYTES raises output_too_large error
- command output with invalid UTF-8 bytes raises parse_error
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%%% ============================================================================
%%% run: — success path
%%% ============================================================================

run_returns_trimmed_stdout_test() ->
    %% `echo hello` works on both Unix (/bin/echo on PATH) and Windows (cmd builtin).
    ?assertEqual({beamtalk_string, <<"hello">>}, beamtalk_os:run(<<"echo hello">>)).

run_trims_trailing_newline_test() ->
    case os:type() of
        {unix, _} ->
            Result = beamtalk_os:run(<<"printf 'line1\nline2\n'">>),
            ?assertEqual({beamtalk_string, <<"line1\nline2">>}, Result);
        {win32, _} ->
            %% cmd echo emits \r\n; string:trim(trailing) strips the final \r\n
            %% but internal \r survive since trim only strips from the end.
            Result = beamtalk_os:run(<<"echo line1& echo line2">>),
            ?assertEqual({beamtalk_string, <<"line1\r\nline2">>}, Result)
    end.

run_empty_output_test() ->
    Cmd =
        case os:type() of
            {unix, _} -> <<"true">>;
            {win32, _} -> <<"ver >nul">>
        end,
    ?assertEqual({beamtalk_string, <<>>}, beamtalk_os:run(Cmd)).

%%% ============================================================================
%%% run: — type error
%%% ============================================================================

run_type_error_integer_test() ->
    ?assertBtError(type_error, 'OS', beamtalk_os:run(42)).

run_type_error_atom_test() ->
    ?assertBtError(type_error, 'OS', beamtalk_os:run(echo)).

%%% ============================================================================
%%% run:timeout: — success path
%%% ============================================================================

run_timeout_returns_stdout_test() ->
    ?assertEqual({beamtalk_string, <<"hi">>}, beamtalk_os:run(<<"echo hi">>, 5000)).

%%% ============================================================================
%%% run:timeout: — type errors
%%% ============================================================================

run_timeout_type_error_non_binary_cmd_test() ->
    ?assertBtError(type_error, 'OS', beamtalk_os:run(42, 5000)).

run_timeout_type_error_non_integer_timeout_test() ->
    ?assertBtError(type_error, 'OS', beamtalk_os:run(<<"echo hi">>, <<"5000">>)).

%%% ============================================================================
%%% run:timeout: — timeout expiry
%%% ============================================================================

run_timeout_raises_on_expiry_test() ->
    Cmd =
        case os:type() of
            {unix, _} -> <<"sleep 60">>;
            {win32, _} -> <<"ping -n 100 127.0.0.1">>
        end,
    ?assertBtError(timeout, 'OS', beamtalk_os:run(Cmd, 100)).

%%% ============================================================================
%%% output_too_large
%%% ============================================================================

run_output_too_large_test() ->
    case os:type() of
        {unix, _} ->
            %% Generate ~11 MB of output via dd (exceeds 10 MB limit).
            ?assertBtError(
                output_too_large,
                'OS',
                beamtalk_os:run(<<"dd if=/dev/zero bs=1048576 count=11 2>/dev/null | cat">>)
            );
        _ ->
            {skip, "Unix-only: no dd equivalent on Windows"}
    end.

%%% ============================================================================
%%% UTF-8 validation (BT-4170)
%%% ============================================================================

run_invalid_utf8_output_test() ->
    case os:type() of
        {unix, _} ->
            %% printf '\200' emits a single byte 0x80, which is not valid UTF-8.
            %% This exercises the {error, Offset} branch of beamtalk_binary:check_utf8/1
            %% inside collect/4 and the parse_error raise path.
            ?assertBtError(
                parse_error,
                'OS',
                'run:',
                beamtalk_os:run(<<"printf '\\200'">>)
            );
        {win32, _} ->
            {skip, "Unix-only: octal printf escapes unavailable on Windows"}
    end.

run_timeout_invalid_utf8_output_test() ->
    case os:type() of
        {unix, _} ->
            %% Same path via run:timeout: to verify the selector is threaded correctly.
            ?assertBtError(
                parse_error,
                beamtalk_os:run(<<"printf '\\200'">>, 5000)
            );
        {win32, _} ->
            {skip, "Unix-only: octal printf escapes unavailable on Windows"}
    end.

%%% ============================================================================
%%% BT-6390 — class name and non-ASCII commands
%%% ============================================================================

run_invalid_utf8_output_timeout_variant_class_is_os_test() ->
    case os:type() of
        {unix, _} ->
            ?assertBtError(
                parse_error,
                'OS',
                'run:timeout:',
                beamtalk_os:run(<<"printf '\\200'">>, 5000)
            );
        {win32, _} ->
            {skip, "Unix-only: octal printf escapes unavailable on Windows"}
    end.

run_non_ascii_command_is_sent_as_utf8_test() ->
    %% BT-6390: `binary_to_list/1` sent the UTF-8 bytes as Latin-1 code points,
    %% so a Unicode VM re-encoded them (mojibake).
    case os:type() of
        {unix, _} ->
            Text = <<"héllo ✓"/utf8>>,
            Cmd = <<"printf '%s' '", Text/binary, "'">>,
            ?assertEqual({beamtalk_string, Text}, beamtalk_os:run(Cmd));
        {win32, _} ->
            {skip, "Unix-only: relies on printf"}
    end.
