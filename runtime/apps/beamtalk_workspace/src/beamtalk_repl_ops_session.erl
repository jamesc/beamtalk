%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_ops_session).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Op handlers for sessions, close, health, and shutdown operations.

Extracted from beamtalk_repl_server.
""".

-include_lib("kernel/include/logger.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([handle/4, handle_term/4, leave_session/1, join_error/2, join_error_text/1]).

%% The `close` refusal for an unknown id, for the wire payload fixture.
-ifdef(TEST).
-export([session_not_found_error/1]).
-endif.

-doc """
Handle sessions/close/health/shutdown ops for the WebSocket transport —
encodes the term result to JSON at the edge.
""".
-spec handle(binary(), map(), beamtalk_repl_protocol:protocol_msg(), pid()) -> binary().
handle(Op, Params, Msg, SessionPid) ->
    beamtalk_repl_ops:encode(handle_term(Op, Params, Msg, SessionPid), Msg).

-doc """
Term-returning handler for sessions/close/health/shutdown.
Returns `{sessions, [Meta]}`, `{status, ok}` (close/shutdown), `{health, WorkspaceId, Nonce}`, or
`{error, #beamtalk_error{}}` — no JSON in this path.
""".
-spec handle_term(binary(), map(), beamtalk_repl_protocol:protocol_msg(), pid()) ->
    beamtalk_repl_ops:op_result().
handle_term(<<"sessions">>, _Params, _Msg, _SessionPid) ->
    %% Report the protocol session ids, not the shell pids (BT-5012). Only the
    %% sessions registered in `beamtalk_session_table` are listed: those are the
    %% ids `resume` and `close` with a `session` field can act on (BT-5807). A
    %% LiveView session is private to its front and is not listed.
    %% `connections` (BT-5768): how many shells are connected to the session. A
    %% shell that does not answer within the bounded window reports 0 rather than
    %% hiding the session, since the id is still one `close`/`:join` can act on.
    {sessions, [
        #{id => Id, connections => connection_count(Pid)}
     || {Id, Pid} <- beamtalk_session_table:list_alive()
    ]};
handle_term(<<"close">>, _Params, Msg, SessionPid) ->
    %% Stop the session shell; its terminate removes the table row (BT-5012).
    %% Only children of the session supervisor are stopped, so a caller that is
    %% not a session (e.g. an in-process test) is left alone.
    %%
    %% BT-5199: a `session` field names another session to close — VS Code
    %% closes the session of a REPL terminal it started once that terminal
    %% ends. It never falls back to the caller's own session. An id that names
    %% no live registered session is refused with `session_not_found`
    %% (BT-5807), so a caller is never told a close happened when none did.
    case beamtalk_repl_protocol:get_session(Msg) of
        undefined ->
            %% BT-5768: on a joined session `close` only disconnects the caller;
            %% the session ends when its last connection does. Any other session
            %% is stopped as before.
            case leave_or_stop(SessionPid) of
                ok -> {status, ok};
                {error, unavailable} -> {error, session_unavailable_on_close()}
            end;
        TargetSession ->
            case beamtalk_session_table:lookup_alive(TargetSession) of
                {ok, TargetPid} ->
                    %% BT-5899: an id-targeted `close` follows the same leave
                    %% rule as the untargeted one. On a joined session it drops
                    %% only the caller's connection (a caller that is not
                    %% connected drops nothing); the session ends when its last
                    %% connection goes. A session nobody joined is stopped.
                    case beamtalk_repl_shell:leave(TargetPid, self()) of
                        not_joined ->
                            case stop_session(TargetPid) of
                                ok -> {status, ok};
                                {error, Reason} -> close_failed(TargetSession, TargetPid, Reason)
                            end;
                        {error, unavailable} ->
                            {error, session_unavailable_on_close()};
                        _LeftEndedGoneOrNotConnected ->
                            {status, ok}
                    end;
                error ->
                    {error, session_not_found_error(TargetSession)}
            end
    end;
handle_term(<<"health">>, _Params, _Msg, _SessionPid) ->
    %% BT-5507: a healthy answer means the startup lines are in workspace.log;
    %% `workspace create --background` returns on it and `workspace logs`
    %% reads the file straight after.
    ok = beamtalk_workspace_sup:sync_file_logger(),
    {ok, Nonce} = beamtalk_repl_server:get_nonce(),
    WorkspaceId =
        case beamtalk_workspace_meta:get_metadata() of
            {ok, Meta} -> maps:get(workspace_id, Meta, <<>>);
            {error, _} -> <<>>
        end,
    {health, WorkspaceId, Nonce};
handle_term(<<"shutdown">>, Params, _Msg, _SessionPid) ->
    ProvidedCookie = maps:get(<<"cookie">>, Params, <<>>),
    ValidCookie = beamtalk_ws_cookie:valid(ProvidedCookie),
    case ValidCookie of
        true ->
            ?LOG_INFO("Shutdown requested via protocol", #{domain => [beamtalk, runtime]}),
            erlang:send_after(100, beamtalk_repl_server, shutdown_requested),
            {status, ok};
        false ->
            ?LOG_WARNING("Shutdown rejected: invalid cookie", #{domain => [beamtalk, runtime]}),
            {error,
                beamtalk_repl_errors:make(
                    auth_error,
                    'REPL',
                    <<"Invalid cookie">>,
                    <<"Provide the correct node cookie for shutdown.">>
                )}
    end.

%% `stop_session/1` refused a session `lookup_alive/1` had just found. If it
%% has since ended (idle timeout, a concurrent close), the id is now unknown;
%% otherwise the session is live but could not be stopped, which is not "not
%% found" and must not say so.
-spec close_failed(binary(), pid(), term()) -> {error, #beamtalk_error{}}.
close_failed(SessionId, Pid, Reason) ->
    case is_process_alive(Pid) of
        false ->
            {error, session_not_found_error(SessionId)};
        true ->
            {error,
                beamtalk_error:with_details(
                    beamtalk_repl_errors:make(
                        session_unavailable,
                        'REPL',
                        <<"Session could not be closed">>,
                        <<"The session is still running; try again.">>
                    ),
                    #{session => SessionId, reason => Reason}
                )}
    end.

-doc """
The structured refusal for a `join` that cannot attach (BT-5768): `invalid_session_id`
(malformed), `session_not_found` (unknown or ended) or `session_unavailable` (the
session is alive but did not answer). Each names the id and points at
`workspace status`, where ids are listed.
""".
-spec join_error(invalid_session_id | session_not_found | session_unavailable, term()) ->
    #beamtalk_error{}.
join_error(Kind, Id) ->
    Hint = <<"Run `beamtalk workspace status` to list session ids, or `Workspace sessions`.">>,
    Message =
        case Kind of
            invalid_session_id -> <<"Invalid session id">>;
            session_not_found -> <<"Session not found">>;
            session_unavailable -> <<"Session did not answer">>
        end,
    beamtalk_error:with_details(
        beamtalk_repl_errors:make(Kind, 'REPL', Message, Hint),
        #{session => beamtalk_session_table:printable_id(Id)}
    ).

%% The one-line text a client prints: message, the id, then the hint.
-spec join_error_text(#beamtalk_error{}) -> binary().
join_error_text(#beamtalk_error{
    message = {beamtalk_string, Message}, hint = Hint, details = Details
}) ->
    Id = maps:get(session, Details, <<>>),
    HintText =
        case Hint of
            {beamtalk_string, H} -> H;
            _ -> <<>>
        end,
    iolist_to_binary([Message, <<": '">>, Id, <<"'. ">>, HintText]).

-spec session_not_found_error(binary()) -> #beamtalk_error{}.
session_not_found_error(SessionId) ->
    beamtalk_error:with_details(
        beamtalk_repl_errors:make(
            session_not_found,
            'REPL',
            <<"Session not found">>,
            <<"No live session has that id; `sessions` lists the ids `close` accepts.">>
        ),
        #{session => SessionId}
    ).

-spec connection_count(pid()) -> non_neg_integer().
connection_count(Pid) ->
    case beamtalk_repl_shell:connections(Pid, 1000) of
        {ok, N} -> N;
        {error, _} -> 0
    end.

%% Stop the session only when its shell answered that nobody joined it. A shell
%% that did not answer in time is alive and maybe shared, so it is neither
%% stopped nor reported closed; one already `gone`, a caller that already left
%% (`not_connected`), and a real leave all count as closed (BT-5768).
-spec leave_or_stop(term()) -> ok | {error, unavailable}.
leave_or_stop(SessionPid) when is_pid(SessionPid) ->
    case beamtalk_repl_shell:leave(SessionPid, self()) of
        not_joined ->
            _ = stop_session(SessionPid),
            ok;
        {error, unavailable} = Error ->
            Error;
        _LeftGoneOrNotConnected ->
            ok
    end;
leave_or_stop(Other) ->
    _ = stop_session(Other),
    ok.

-doc """
Disconnect the caller from its own session, which ends only when no other client
ever used it (`beamtalk_repl_shell:leave_or_end/2`). This is `close` for a connection without `change` access.
""".
-spec leave_session(pid()) -> beamtalk_repl_ops:op_result().
leave_session(SessionPid) ->
    case beamtalk_repl_shell:leave_or_end(SessionPid, self()) of
        {error, unavailable} -> {error, session_unavailable_on_close()};
        _LeftEndedGoneOrNotConnected -> {status, ok}
    end.

-spec session_unavailable_on_close() -> #beamtalk_error{}.
session_unavailable_on_close() ->
    beamtalk_repl_errors:make(
        session_unavailable,
        'REPL',
        <<"Session could not be closed">>,
        <<"The session did not answer in time; try again.">>
    ).

-spec stop_session(term()) -> ok | {error, term()}.
stop_session(SessionPid) when is_pid(SessionPid) ->
    case whereis(beamtalk_session_sup) of
        undefined -> {error, not_found};
        _ -> beamtalk_session_sup:stop_session(SessionPid)
    end;
stop_session(_) ->
    {error, not_found}.
