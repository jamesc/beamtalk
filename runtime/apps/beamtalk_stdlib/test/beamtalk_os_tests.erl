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

%%% ============================================================================
%%% BT-7118 — all of the output, whenever the exit is reported
%%% ============================================================================

%% `exit_status` on Windows is reported before the output has been read.
end_option_is_the_end_of_the_output_test() ->
    ?assertEqual(eof, beamtalk_os:end_option({win32, nt})),
    ?assertEqual(exit_status, beamtalk_os:end_option({unix, linux})).

%% The Windows way of collecting, which works on Unix too.
collect_ends_at_the_end_of_the_output_test_() ->
    case os:type() of
        {unix, _} ->
            fun() ->
                Port = open_port(
                    {spawn_executable, "/bin/sh"},
                    [{args, ["-c", "echo a; echo b"]}, beamtalk_os:end_option({win32, nt}), binary]
                ),
                Timer = erlang:start_timer(3000, self(), os_run_timeout),
                ?assertEqual(
                    {beamtalk_string, <<"a\nb">>}, beamtalk_os:collect(Port, <<>>, Timer, 'run:')
                ),
                ?assertEqual(undefined, erlang:port_info(Port)),
                ?assertEqual(false, erlang:read_timer(Timer))
            end;
        _ ->
            []
    end.

%%% ============================================================================
%%% BT-6771 — the whole command line runs in a shell
%%% ============================================================================

shell_syntax_test_() ->
    Cases = [
        {"semicolon", <<"echo a; echo b">>, <<"a\nb">>},
        {"and list", <<"true && echo b">>, <<"b">>},
        {"or list", <<"false || echo b">>, <<"b">>},
        {"pipe", <<"printf 'b\\na\\n' | sort">>, <<"a\nb">>},
        {"leading assignment", <<"X=1; echo $X">>, <<"1">>},
        {"assignment prefix", <<"X=1 sh -c 'echo $X'">>, <<"1">>},
        {"cd and pwd", <<"cd / && pwd">>, <<"/">>},
        {"for loop", <<"for i in 1 2 3; do echo $i; done">>, <<"1\n2\n3">>},
        {"subshell", <<"(echo a; echo b)">>, <<"a\nb">>},
        {"quotes", <<"echo \"two  words\" 'and $HOME'">>, <<"two  words and $HOME">>},
        {"non-ASCII", <<"echo héllo && echo '✓ ok'"/utf8>>, <<"héllo\n✓ ok"/utf8>>},
        {"leading dash", <<"-no-such-command 2>/dev/null; echo ran">>, <<"ran">>},
        %% The exit status is not an error: `run:` answers stdout.
        {"failing command", <<"echo a; exit 3">>, <<"a">>}
    ],
    unix_only([
        {Title, ?_assertEqual({beamtalk_string, Expected}, beamtalk_os:run(Cmd))}
     || {Title, Cmd, Expected} <- Cases
    ]).

%%% ============================================================================
%%% BT-6840 — `cmd.exe` gets the command line as written
%%% ============================================================================

windows_command_line_test_() ->
    windows_only([
        {Title, ?_assertEqual({beamtalk_string, Expected}, beamtalk_os:run(Cmd))}
     || {Title, Cmd, Expected} <- [
            {"quotes are kept", <<"echo \"two  words\"">>, <<"\"two  words\"">>},
            {"several quoted parts", <<"echo \"a b\" c \"d e\"">>, <<"\"a b\" c \"d e\"">>},
            {"quoted first and last", <<"\"cmd\" /c echo \"a b\"">>, <<"\"a b\"">>},
            {"operators in quotes", <<"echo \"a & b | c > d\"">>, <<"\"a & b | c > d\"">>},
            {"an unpaired quote", <<"echo a\"b">>, <<"a\"b">>},
            {"backslash before a quote", <<"echo \"C:\\a b\\\"">>, <<"\"C:\\a b\\\"">>},
            {"pipe", <<"(echo b& echo a) | findstr \"a\"">>, <<"a">>},
            {"and list", <<"ver >nul && echo \"b c\"">>, <<"\"b c\"">>},
            {"failing command", <<"echo \"a\"& exit 3">>, <<"\"a\"">>},
            {"variable", <<"set \"X=a b\"& call echo %X%">>, <<"a b">>},
            {"caret", <<"echo a^&b">>, <<"a&b">>},
            {"no quotes", <<"echo two  words">>, <<"two  words">>},
            {"non-ASCII", <<"chcp 65001 >nul& echo \"héllo ✓\""/utf8>>, <<"\"héllo ✓\""/utf8>>}
        ]
    ]).

%% A quoted path with a space and a non-ASCII letter names the file, read and
%% through a redirection.
run_command_line_with_quoted_paths_test() ->
    Dir = beamtalk_test_fs:tmp_dir("os run"),
    try
        In = filename:join(Dir, <<"in pût.txt"/utf8>>),
        Out = filename:join(Dir, <<"out pût.txt"/utf8>>),
        ok = file:write_file(In, <<"data">>),
        {Type, Native} =
            case os:type() of
                {win32, _} -> {"type", fun filename:nativename/1};
                _ -> {"cat", fun(P) -> P end}
            end,
        Quoted = fun(P) -> ["\"", Native(P), "\""] end,
        Run = fun(Cmd) -> beamtalk_os:run(unicode:characters_to_binary(Cmd)) end,
        Data = {beamtalk_string, <<"data">>},
        ?assertEqual(Data, Run([Type, " ", Quoted(In)])),
        ?assertEqual({beamtalk_string, <<>>}, Run([Type, " ", Quoted(In), " > ", Quoted(Out)])),
        ?assertEqual({ok, <<"data">>}, file:read_file(Out)),
        ?assertEqual(Data, Run([Type, " < ", Quoted(In), " ", Quoted(Out)]))
    after
        beamtalk_test_fs:rm_rf(Dir)
    end.

run_empty_command_test_() ->
    [
        ?_assertEqual({beamtalk_string, <<>>}, beamtalk_os:run(Cmd))
     || Cmd <- [<<>>, <<" ">>]
    ].

%%% ============================================================================
%%% BT-6771 — nothing is left running after `run:` gives up
%%% ============================================================================

timeout_kills_command_test_() ->
    Cases = [
        {"alone", fun(Sleep) -> Sleep end},
        {"second command", fun(Sleep) -> "echo a; " ++ Sleep end},
        {"in a pipe", fun(Sleep) -> Sleep ++ " | cat" end},
        {"in the background", fun(Sleep) -> Sleep ++ " & echo a" end}
    ],
    unix_only([
        {Title, fun() ->
            Seconds = unique_seconds(),
            Cmd = list_to_binary(Command("sleep " ++ Seconds)),
            ?assertBtError(timeout, 'OS', beamtalk_os:run(Cmd, 300)),
            assert_not_running("sleep " ++ Seconds)
        end}
     || {Title, Command} <- Cases
    ]).

output_too_large_kills_command_test_() ->
    unix_only([
        fun() ->
            Seconds = unique_seconds(),
            Cmd = list_to_binary(
                "dd if=/dev/zero bs=1048576 count=11 2>/dev/null; sleep " ++ Seconds
            ),
            ?assertBtError(output_too_large, 'OS', beamtalk_os:run(Cmd)),
            assert_not_running("sleep " ++ Seconds)
        end
    ]).

unix_only(Tests) ->
    case os:type() of
        {unix, _} -> Tests;
        {win32, _} -> []
    end.

windows_only(Tests) ->
    case os:type() of
        {win32, _} -> Tests;
        {unix, _} -> []
    end.

%% A `sleep` argument no other process on the machine has.
unique_seconds() ->
    %% Fixed widths, so that no node's argument is a prefix of another's.
    lists:flatten(
        io_lib:format("471.~10..0B~20..0B", [
            list_to_integer(os:getpid()), erlang:abs(beamtalk_test_unique:sequence())
        ])
    ).

%% The kill is sent before `run:` raises, but the process exits a moment later.
assert_not_running(Command) ->
    Gone = fun() ->
        Lines = string:split(os:cmd("ps -A -o stat=,args="), "\n", all),
        not lists:any(
            fun(Line) ->
                %% A zombie (state Z) has exited and only awaits its parent.
                not lists:prefix("Z", Line) andalso string:find(Line, Command) =/= nomatch
            end,
            Lines
        )
    end,
    %% Under EUnit's 5 s limit, so that a failure says what it waited for.
    beamtalk_test_wait:until(Gone, 3000, 50).
