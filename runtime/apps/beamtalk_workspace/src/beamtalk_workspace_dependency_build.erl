%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_dependency_build).

%%% **DDD Context:** Workspace Context

-moduledoc """
Runs `beamtalk deps build` for a workspace whose dependencies changed
(`beamtalk_workspace_dependency_sync`). The command resolves, fetches and compiles
them under the project's build lock, as `beamtalk build` does.
""".

-export([run/2, run/3]).

-ifdef(TEST).
-export([version_notes/1]).
-endif.

%% A dependency may have to be fetched and compiled from nothing.
-define(BUILD_TIMEOUT_MS, 600000).
%% The end of the build's output is where its error is.
-define(MAX_BUILD_OUTPUT, 16384).
%% The exit status of a command that can't build for this workspace. `main.rs` of the
%% command has it too; the fixture `dependency_build_refused.json` checks both.
-define(REFUSED, 78).

-type result() :: {ok, [binary()]} | {error, binary()} | {refused, binary()}.

-doc """
Build the dependencies of the project at `ProjectPath` with the command `Cli`.
`{ok, Notes}` has the lines about versions for the user to see (ADR 0171): a package
that is now used in a higher version because another one needs it, or in one that
`[overrides]` sets against what another one needs.
`{error, Output}` has the end of what the command printed, its stderr last, or why it
has no answer. `{refused, Why}`: the command can't build for this workspace, and `Why`
says what to do. A build that takes too long is killed; without `beamtalk-exec` only its
port is closed, and it ends when it next writes.
""".
-spec run(file:filename(), file:filename()) -> result().
run(Cli, ProjectPath) ->
    run(Cli, ProjectPath, ?BUILD_TIMEOUT_MS).

-spec run(file:filename(), file:filename(), timeout()) -> result().
run(Cli, ProjectPath, TimeoutMs) ->
    Options = #{
        dir => beamtalk_native_text:from_native(ProjectPath),
        env => maps:from_list([{beamtalk_native_text:from_native(K), V} || {K, V} <- environment()]),
        timeout => TimeoutMs,
        max_output => ?MAX_BUILD_OUTPUT
    },
    Executable = beamtalk_native_text:from_native(Cli),
    %% A port of its own that reports the exit status can lose the output on
    %% Windows (BT-7118).
    case beamtalk_exec_port:run(Executable, [<<"deps">>, <<"build">>], Options) of
        {ok, 0, Stdout, Stderr} ->
            {ok, version_notes(<<Stdout/binary, "\n", Stderr/binary>>)};
        {ok, Status, Stdout, Stderr} ->
            failed(Status, tail(<<Stdout/binary, Stderr/binary>>));
        {error, timeout} ->
            timed_out();
        {error, {no_helper, _}} ->
            run_in_port(Cli, ProjectPath, TimeoutMs);
        {error, Reason} ->
            {error, beamtalk_error:format_text("~ts could not be run: ~ts", [Cli, Reason])}
    end.

%% With its version a `beamtalk` that was replaced while this node runs refuses to build
%% for it (BT-7416): this node loads only what its own version compiled.
-spec environment() -> [{string(), binary()}].
environment() ->
    [
        {"NO_COLOR", <<"1">>},
        {"BEAMTALK_BUILD_FOR_VERSION", beamtalk_version:app_vsn(beamtalk_runtime)}
    ].

%% Without `beamtalk-exec` (a `beamtalk` that is installed or linked on its own)
%% the build still runs, in a plain port. Its exit status is right on every
%% platform; only on Windows can the output of a failed build be incomplete.
-spec run_in_port(file:filename(), file:filename(), timeout()) -> result().
run_in_port(Cli, ProjectPath, TimeoutMs) ->
    try
        open_port({spawn_executable, Cli}, [
            {args, ["deps", "build"]},
            {cd, ProjectPath},
            {env, [{Name, binary_to_list(Value)} || {Name, Value} <- environment()]},
            binary,
            exit_status,
            hide,
            stderr_to_stdout
        ])
    of
        Port ->
            Timer = erlang:start_timer(TimeoutMs, self(), dependency_build),
            Result = await_build(Port, Timer, <<>>),
            _ = erlang:cancel_timer(Timer),
            ok = flush(Port, Timer),
            Result
    catch
        error:Reason ->
            {error, beamtalk_error:format_text("~ts could not be run: ~tp", [Cli, Reason])}
    end.

-spec await_build(port(), reference(), binary()) -> result().
await_build(Port, Timer, Output) ->
    receive
        {Port, {data, Data}} ->
            await_build(Port, Timer, tail(<<Output/binary, Data/binary>>));
        {Port, {exit_status, 0}} ->
            {ok, version_notes(Output)};
        {Port, {exit_status, Status}} ->
            failed(Status, Output);
        {timeout, Timer, dependency_build} ->
            %% The command ends itself when it next writes to the closed port.
            try port_close(Port) of
                true -> ok
            catch
                %% It ended just now.
                error:badarg -> ok
            end,
            timed_out()
    end.

-spec flush(port(), reference()) -> ok.
flush(Port, Timer) ->
    receive
        {Port, _} -> flush(Port, Timer);
        {'EXIT', Port, _} -> flush(Port, Timer);
        {timeout, Timer, dependency_build} -> flush(Port, Timer)
    after 0 -> ok
    end.

%% The lines about raised and overridden packages. Which these are is also in the fixture
%% `dependency_version_notes_conformance.json`, which the test of the text in the command
%% (`deps/graph.rs`) reads too.
-spec version_notes(binary()) -> [binary()].
version_notes(Output) ->
    Lines = binary:split(printable(Output), [<<"\n">>, <<"\r\n">>], [global]),
    [
        string:trim(Line)
     || Line <- Lines,
        re:run(
            Line,
            <<"^  \\w+ \\S+ (-> [\\d.]+ \\(\\w+ \\S+|\\(override; \\w+ \\S+) needs [\\d.]+(; .*)?\\)$">>
        ) =/= nomatch
    ].

%% What a failed build printed, or its exit status if it printed nothing.
-spec failed(integer(), binary()) -> {error | refused, binary()}.
failed(?REFUSED, Output) ->
    {refused, string:trim(printable(Output))};
failed(Status, Output) ->
    case string:trim(printable(Output)) of
        <<>> -> {error, beamtalk_error:format_text("the build ended with status ~b", [Status])};
        Text -> {error, Text}
    end.

-spec timed_out() -> {error, binary()}.
timed_out() ->
    {error, <<"the build did not finish in time">>}.

-spec tail(binary()) -> binary().
tail(Output) when byte_size(Output) > ?MAX_BUILD_OUTPUT ->
    binary:part(Output, byte_size(Output), -?MAX_BUILD_OUTPUT);
tail(Output) ->
    Output.

%% `Output` as UTF-8, whatever a compiler wrote and wherever `tail/1` cut.
-spec printable(binary()) -> binary().
printable(Output) ->
    case unicode:characters_to_binary(Output) of
        Text when is_binary(Text) -> Text;
        _ -> unicode:characters_to_binary(Output, latin1)
    end.
