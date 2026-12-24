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

%% A dependency may have to be fetched and compiled from nothing.
-define(BUILD_TIMEOUT_MS, 600000).
%% The end of the build's output is where its error is.
-define(MAX_BUILD_OUTPUT, 16384).

-doc """
Build the dependencies of the project at `ProjectPath` with the command `Cli`.
`{error, Output}` has the end of what the command printed, its stderr last, or why it
has no answer. A build that takes too long is killed.
""".
-spec run(file:filename(), file:filename()) -> ok | {error, binary()}.
run(Cli, ProjectPath) ->
    run(Cli, ProjectPath, ?BUILD_TIMEOUT_MS).

-spec run(file:filename(), file:filename(), timeout()) -> ok | {error, binary()}.
run(Cli, ProjectPath, TimeoutMs) ->
    Options = #{
        dir => beamtalk_native_text:from_native(ProjectPath),
        env => #{<<"NO_COLOR">> => <<"1">>},
        timeout => TimeoutMs,
        max_output => ?MAX_BUILD_OUTPUT
    },
    Executable = beamtalk_native_text:from_native(Cli),
    %% Not a port of its own: one that reports the exit status can lose the
    %% output on Windows (BT-7118).
    case beamtalk_exec_port:run(Executable, [<<"deps">>, <<"build">>], Options) of
        {ok, 0, _, _} ->
            ok;
        {ok, _, Stdout, Stderr} ->
            {error, string:trim(printable(tail(<<Stdout/binary, Stderr/binary>>)))};
        {error, timeout} ->
            {error, <<"the build did not finish in time">>};
        {error, Reason} ->
            {error, beamtalk_error:format_text("~ts could not be run: ~ts", [Cli, Reason])}
    end.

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
