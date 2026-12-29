%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_dependency_build_tests).

%%% **DDD Context:** Workspace Context

-moduledoc "Running the command that builds a project's dependencies (BT-6888).".

-include_lib("eunit/include/eunit.hrl").

run_test_() ->
    case os:type() of
        {unix, _} ->
            {foreach, fun() -> beamtalk_test_fs:tmp_dir("bt6888_build") end,
                fun beamtalk_test_fs:rm_rf/1, [
                    fun succeeds/1,
                    fun says_which_version_it_builds_for/1,
                    fun knows_a_refusal_from_a_failure/1,
                    fun answers_what_was_raised/1,
                    fun answers_what_a_failed_build_printed/1,
                    fun keeps_the_end_of_a_long_output/1,
                    fun gives_up_on_a_build_that_hangs/1,
                    fun asks_no_port_for_an_exit_status/1,
                    fun answers_a_command_that_cannot_start/1,
                    fun names_the_status_of_a_silent_failure/1,
                    fun builds_without_the_helper/1
                ]};
        _ ->
            []
    end.

%% A command that runs `Script`.
command(Dir, Script) ->
    File = filename:join(Dir, "beamtalk"),
    ok = file:write_file(File, ["#!/bin/sh\n", Script, "\n"]),
    ok = file:change_mode(File, 8#755),
    File.

answers_what_was_raised(Dir) ->
    Line = "http 0.4.0 -> 0.4.1 (linear 0.1.6 needs 0.4.1)",
    Cli = command(Dir, ["echo '  ", Line, "' >&2; echo '  other -> thing'"]),
    ?_assertEqual(
        {ok, [list_to_binary(Line)]}, beamtalk_workspace_dependency_build:run(Cli, Dir)
    ).

%% `deps/graph.rs` checks that the command prints these lines.
version_notes_conformance_test_() ->
    Cases = beamtalk_test_corpus:load_json_fixture([
        "runtime",
        "apps",
        "beamtalk_runtime",
        "test",
        "fixtures",
        "dependency_version_notes_conformance.json"
    ]),
    [
        {binary_to_list(Line), fun() ->
            Expected = [string:trim(Line) || Shown],
            Output = <<"Building\n", Line/binary, "\n">>,
            ?assertEqual(Expected, beamtalk_workspace_dependency_build:version_notes(Output))
        end}
     || #{<<"line">> := Line, <<"shown">> := Shown} <- Cases
    ].

succeeds(Dir) ->
    Cli = command(Dir, "echo noise; echo \"$@\" > args"),
    [
        ?_assertEqual({ok, []}, beamtalk_workspace_dependency_build:run(Cli, Dir)),
        %% Run in the project's directory.
        ?_assertEqual({ok, <<"deps build\n">>}, file:read_file(filename:join(Dir, "args")))
    ].

says_which_version_it_builds_for(Dir) ->
    Cli = command(Dir, "echo \"for $BEAMTALK_BUILD_FOR_VERSION\"; exit 1"),
    Expected = {error, <<"for ", (beamtalk_version:app_vsn(beamtalk_runtime))/binary>>},
    [
        ?_assertEqual(Expected, beamtalk_workspace_dependency_build:run(Cli, Dir)),
        ?_assertEqual(Expected, without_helper(Dir, Cli, 5000))
    ].

%% `main.rs` of the command checks its exit status against the same fixture.
knows_a_refusal_from_a_failure(Dir) ->
    #{<<"exit_status">> := Status} = beamtalk_test_corpus:load_json_fixture([
        "runtime",
        "apps",
        "beamtalk_runtime",
        "test",
        "fixtures",
        "dependency_build_refused.json"
    ]),
    Cli = command(Dir, ["echo why >&2; exit ", integer_to_list(Status)]),
    [
        ?_assertEqual({refused, <<"why">>}, beamtalk_workspace_dependency_build:run(Cli, Dir)),
        ?_assertEqual({refused, <<"why">>}, without_helper(Dir, Cli, 5000))
    ].

answers_what_a_failed_build_printed(Dir) ->
    Cli = command(Dir, "echo 'out'; echo \"wrong: caf\\303\\251\" >&2; exit 1"),
    {error, Output} = beamtalk_workspace_dependency_build:run(Cli, Dir),
    [?_assertMatch(<<"out\nwrong", _/binary>>, Output), ?_assert(is_binary(Output))].

keeps_the_end_of_a_long_output(Dir) ->
    Cli = command(Dir, "head -c 100000 /dev/zero | tr '\\0' x; echo; echo the reason; exit 1"),
    {error, Output} = beamtalk_workspace_dependency_build:run(Cli, Dir),
    [
        ?_assertEqual(nomatch, string:find(Output, "not finish")),
        ?_assertEqual(<<"the reason">>, lists:last(binary:split(Output, <<"\n">>, [global]))),
        ?_assert(byte_size(Output) =< 16384)
    ].

gives_up_on_a_build_that_hangs(Dir) ->
    Cli = command(Dir, "read forever"),
    {error, Output} = beamtalk_workspace_dependency_build:run(Cli, Dir, 20),
    [
        ?_assertEqual(<<"the build did not finish in time">>, Output),
        ?_assertEqual(nothing, receive_any())
    ].

%% On Windows such a port can end before its output has been read, which leaves
%% the error of a failed build empty (BT-7118). The packets of `beamtalk-exec`
%% end with the exit, so its own port may ask.
asks_no_port_for_an_exit_status(Dir) ->
    Cli = command(Dir, "echo reason; exit 1"),
    ?_assertEqual(
        {{error, <<"reason">>}, []},
        beamtalk_test_open_port:lossy(fun() ->
            beamtalk_workspace_dependency_build:run(Cli, Dir)
        end)
    ).

%% The port's messages do not stay in the caller's mailbox.
receive_any() ->
    receive
        Message -> Message
    after 0 -> nothing
    end.

answers_a_command_that_cannot_start(Dir) ->
    {error, Output} = beamtalk_workspace_dependency_build:run(filename:join(Dir, "none"), Dir),
    ?_assertNotEqual(nomatch, string:find(Output, "could not be run")).

names_the_status_of_a_silent_failure(Dir) ->
    Cli = command(Dir, "exit 3"),
    Expected = {error, <<"the build ended with status 3">>},
    [
        ?_assertEqual(Expected, beamtalk_workspace_dependency_build:run(Cli, Dir)),
        ?_assertEqual(Expected, without_helper(Dir, Cli, 5000))
    ].

%% A `beamtalk` installed or linked without `beamtalk-exec` can still build.
builds_without_the_helper(Dir) ->
    [
        ?_assertEqual(
            {ok, [<<"http 0.4.0 -> 0.4.1 (linear 0.1.6 needs 0.4.1)">>]},
            without_helper(
                Dir,
                command(Dir, "echo '  http 0.4.0 -> 0.4.1 (linear 0.1.6 needs 0.4.1)' >&2"),
                5000
            )
        ),
        ?_assertEqual(
            {error, <<"out\nreason">>},
            without_helper(Dir, command(Dir, "echo out; echo reason >&2; exit 1"), 5000)
        ),
        ?_assertEqual(
            {error, <<"the build did not finish in time">>},
            without_helper(Dir, command(Dir, "read forever"), 20)
        ),
        ?_assertEqual(nothing, receive_any()),
        ?_assertMatch({error, _}, without_helper(Dir, filename:join(Dir, "none"), 5000))
    ].

%% Run `Cli` where the helper is a file that cannot be executed.
without_helper(Dir, Cli, TimeoutMs) ->
    Helper = filename:join(Dir, "beamtalk-exec"),
    ok = file:write_file(Helper, <<>>),
    Old = os:getenv("BEAMTALK_EXEC_PORT_BIN"),
    true = os:putenv("BEAMTALK_EXEC_PORT_BIN", Helper),
    try
        beamtalk_workspace_dependency_build:run(Cli, Dir, TimeoutMs)
    after
        case Old of
            false -> os:unsetenv("BEAMTALK_EXEC_PORT_BIN");
            _ -> os:putenv("BEAMTALK_EXEC_PORT_BIN", Old)
        end
    end.
