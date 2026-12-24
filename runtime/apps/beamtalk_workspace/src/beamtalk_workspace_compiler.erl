%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_compiler).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Starts the compiler of a node that is meant to have one, and says why it can't
(BT-6928).

Only the start of a development workspace fails with the compiler
(`beamtalk_workspace_sup:init/1'): nothing can be evaluated there without it. A
program (`beamtalk run', a release) may never compile anything, so it runs on.
A compiler that dies later is restarted by its own supervisor; if that gives up,
the workspace stays and the next compile tries once more (`restart/0').
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([start/0, restart/0]).

-doc "Start the compiler application.".
-spec start() -> ok | {error, #beamtalk_error{}}.
start() ->
    case application:ensure_all_started(beamtalk_compiler) of
        {ok, _} -> ok;
        {error, Reason} -> {error, unavailable(reason_text(Reason))}
    end.

-doc """
Start the compiler application again, if this node is meant to have one.
`none' if it is not, or if nothing has recorded what it has.
""".
-spec restart() -> ok | none | {error, #beamtalk_error{}}.
restart() ->
    case beamtalk_capability:recorded() of
        {ok, #{include_compiler := true}} -> start();
        _ -> none
    end.

-spec unavailable(binary()) -> #beamtalk_error{}.
unavailable(Text) ->
    beamtalk_error:with_hint(
        beamtalk_error:with_message(
            beamtalk_error:new(compiler_unavailable, 'Workspace'),
            Text
        ),
        <<
            "Set BEAMTALK_COMPILER_PORT_BIN to the path of beamtalk-compiler-port, "
            "or install Beamtalk again."
        >>
    ).

-spec reason_text(term()) -> binary().
reason_text(
    {beamtalk_compiler, {
        {shutdown, {failed_to_start_child, _, {compiler_unavailable, Text}}}, _StartedBy
    }}
) ->
    Text;
reason_text(Reason) ->
    beamtalk_error:format_text("The compiler did not start: ~tp", [Reason]).
