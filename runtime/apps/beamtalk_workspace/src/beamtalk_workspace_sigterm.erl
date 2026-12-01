%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_sigterm).

%%% **DDD Context:** Workspace Context

-moduledoc """
`erl_signal_server` handler that removes in-flight flush staging files when
the workspace node gets SIGTERM (BT-5409).

OTP's own handler (`erl_signal_handler`) answers SIGTERM with `init:stop/0`.
This one is added in front of it (`gen_event:add_handler/3` puts a new handler
first, and handlers run in order in the event manager's process), so
`beamtalk_workspace_staging:abort_all/0` has deleted the staging files before
the orderly stop begins. It does not replace OTP's handler, and it ignores
every other signal.
""".

-behaviour(gen_event).

-export([install/0]).
-export([init/1, handle_event/2, handle_call/2, handle_info/2, terminate/2]).

-doc """
Add the handler to `erl_signal_server`, once. A no-op when it is already
there or the signal server is not running.
""".
-spec install() -> ok.
install() ->
    case whereis(erl_signal_server) of
        undefined ->
            ok;
        _ ->
            case lists:member(?MODULE, gen_event:which_handlers(erl_signal_server)) of
                true -> ok;
                false -> gen_event:add_handler(erl_signal_server, ?MODULE, [])
            end
    end.

-spec init([]) -> {ok, []}.
init([]) ->
    {ok, []}.

-spec handle_event(term(), []) -> {ok, []}.
handle_event(sigterm, State) ->
    _ = beamtalk_workspace_staging:abort_all(),
    {ok, State};
handle_event(_Signal, State) ->
    {ok, State}.

-spec handle_call(term(), []) -> {ok, ok, []}.
handle_call(_Request, State) ->
    {ok, ok, State}.

-spec handle_info(term(), []) -> {ok, []}.
handle_info(_Info, State) ->
    {ok, State}.

-spec terminate(term(), []) -> ok.
terminate(_Reason, _State) ->
    ok.
