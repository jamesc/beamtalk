%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_ops_actors).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Op handlers for actors, inspect, kill, and interrupt operations.

Extracted from beamtalk_repl_server. These are the actor read-surface
ops; `handle_term/4` returns native `beamtalk_repl_ops:op_result()` terms
(ADR 0017 Phase 3) so dist-attached clients receive live actor pids
and field maps rather than flattened JSON. `handle/4` is the WebSocket-edge
wrapper that encodes the term result via `beamtalk_repl_ops:encode/2`.
""".

-include_lib("kernel/include/logger.hrl").

-export([handle/4, handle_term/4]).

-doc """
Handle actors/inspect/kill/interrupt ops for the WebSocket transport — encodes
the term result to JSON at the edge.
""".
-spec handle(binary(), map(), beamtalk_repl_protocol:protocol_msg(), pid()) -> binary().
handle(Op, Params, Msg, SessionPid) ->
    beamtalk_repl_ops:encode(handle_term(Op, Params, Msg, SessionPid), Msg).

-doc """
Term-returning handler for actors/inspect/kill/interrupt. Returns
`{actors, [Meta]}` (each with `pid_text`, the pid as this node prints it, and what its process does: `queue_depth`, `doing`), `{inspect, map() | binary()}`, `{status, ok}`, or
`{error, #beamtalk_error{}}` — no JSON in this path.
""".
-spec handle_term(binary(), map(), beamtalk_repl_protocol:protocol_msg(), pid()) ->
    beamtalk_repl_ops:op_result().
handle_term(<<"actors">>, _Params, _Msg, _SessionPid) ->
    {actors, [with_process(Actor) || Actor <- beamtalk_workspace_actors:list()]};
handle_term(<<"inspect">>, Params, _Msg, _SessionPid) ->
    case beamtalk_repl_params:actor_pid(Params) of
        {error, _} = Err ->
            Err;
        {ok, Pid, PidBin} ->
            case is_process_alive(Pid) of
                true ->
                    %% Keep the whole introspection inside the try body (not a
                    %% `try ... of`): is_tagged/field_names/maps:with must also be
                    %% guarded, so a failure there returns inspect_failed rather
                    %% than crashing the op handler.
                    try
                        %% BT-6762: never show a slot declared secret.
                        %% BT-6812: nor a secret field of a value in one.
                        State = beamtalk_value_redaction:redact(
                            beamtalk_runtime_api:redact_process_state(
                                Pid, sys:get_state(Pid, 5000)
                            )
                        ),
                        case State of
                            M when is_map(M) ->
                                case beamtalk_runtime_api:is_tagged(M) of
                                    true ->
                                        %% Return only user-visible instance fields
                                        %% (filters out $beamtalk_class, __methods__, etc.)
                                        UserFields = beamtalk_runtime_api:field_names(M),
                                        {inspect, maps:with(UserFields, M)};
                                    false ->
                                        {inspect, M}
                                end;
                            _ ->
                                {inspect, beamtalk_error:term_text(State)}
                        end
                    catch
                        _:_ ->
                            {error,
                                beamtalk_repl_errors:make(
                                    inspect_failed,
                                    'Actor',
                                    iolist_to_binary([<<"Failed to inspect actor: ">>, PidBin])
                                )}
                    end;
                false ->
                    {error,
                        beamtalk_repl_errors:make(
                            actor_not_alive,
                            'Actor',
                            iolist_to_binary([<<"Actor is not alive: ">>, PidBin])
                        )}
            end
    end;
handle_term(<<"kill">>, Params, _Msg, _SessionPid) ->
    case beamtalk_repl_params:actor_pid(Params) of
        {error, _} = Err ->
            Err;
        {ok, Pid, PidBin} ->
            case beamtalk_workspace_actors:lookup(Pid) of
                {ok, #{system := true, class := Class}} ->
                    %% BT-4960: killing a runtime-started actor (`Transcript`)
                    %% would drop its buffer and every subscriber.
                    {error,
                        beamtalk_repl_errors:make(
                            system_actor,
                            'Actor',
                            iolist_to_binary([
                                <<"Cannot kill a system actor: ">>,
                                PidBin,
                                <<" (">>,
                                atom_to_binary(Class, utf8),
                                <<")">>
                            ]),
                            <<"System actors are started by the runtime; use :actors to find user actors.">>
                        )};
                {error, not_found} ->
                    %% BT-5199: no longer an actor between the param check and
                    %% here — refuse rather than report a kill that never ran.
                    {error, not_killable_error(Pid, PidBin)};
                {ok, _} ->
                    kill_and_wait(Pid),
                    {status, ok}
            end
    end;
handle_term(<<"interrupt">>, Params, Msg, SessionPid) ->
    %% Interrupt a running evaluation.
    %% Session is stripped from Params by the protocol decoder — use get_session(Msg).
    TargetPid =
        case beamtalk_repl_protocol:get_session(Msg) of
            undefined ->
                SessionPid;
            TargetSession ->
                case beamtalk_session_table:lookup(TargetSession) of
                    {ok, Pid} ->
                        Pid;
                    error ->
                        ?LOG_WARNING("Interrupt target session not found", #{
                            session => TargetSession,
                            domain => [beamtalk, runtime]
                        }),
                        SessionPid
                end
        end,
    try
        %% BT-5768: `target` names the eval (its protocol message id) the interrupt is
        %% for, so on a joined session it never reaches another shell's eval.
        %% BT-5900: a request `id` may be a JSON string or number, and the shell
        %% records it as sent, so `target` must keep either form to match it.
        TargetId =
            case maps:get(<<"target">>, Params, undefined) of
                Id when is_binary(Id); is_number(Id) -> Id;
                _ -> undefined
            end,
        case interrupt_target(TargetPid, TargetId) of
            ok ->
                {status, ok};
            {error, target_required} ->
                {error,
                    beamtalk_repl_errors:make(
                        interrupt_target_required,
                        'REPL',
                        <<"Name the evaluation to interrupt">>,
                        <<
                            "This session is shared by several shells; send `target` "
                            "with the id of the evaluation to cancel."
                        >>
                    )};
            {error, target_ambiguous} ->
                {error,
                    beamtalk_repl_errors:make(
                        interrupt_target_ambiguous,
                        'REPL',
                        <<"More than one evaluation has that id">>,
                        <<
                            "Two shells on this session used the same message id; "
                            "use ids that are unique per client."
                        >>
                    )}
        end
    catch
        exit:{Reason, _} when Reason =:= noproc; Reason =:= normal; Reason =:= shutdown ->
            %% Gone before, or while, the call was in flight: nothing to interrupt.
            {status, ok};
        exit:{timeout, _} ->
            %% The shell did not answer in 5 s: it is alive but wedged. Say so
            %% rather than letting the exit crash the caller.
            {error,
                beamtalk_repl_errors:make(
                    session_busy,
                    'REPL',
                    <<"Session did not answer">>,
                    <<"The session is busy; try again.">>
                )}
    end.

%% BT-5933 (ADR 0157 W3): `target` may name a request job, which any op can be.
%% An eval's id is never registered as a job, so a miss falls through to the
%% session's eval interrupt.
interrupt_target(SessionPid, TargetId) ->
    case beamtalk_repl_jobs:interrupt(SessionPid, TargetId) of
        ok -> ok;
        not_found -> beamtalk_repl_shell:interrupt(SessionPid, TargetId)
    end.

%% BT-5205: `pid_text` is the pid as this node prints it (`<0.123.0>`, the form
%% every other surface shows). A client attached over distribution holds the
%% live pid, which it cannot format this way itself. `queue_depth` is how many
%% messages wait for the actor, and `doing` the function that it runs or waits in
%% (`gen:do_call/4`), or `null` while it only waits for a message. The WebSocket
%% encoder picks its own fields, so the wire is unchanged.
-spec with_process(map()) -> map().
with_process(#{pid := Pid} = Actor) ->
    {Depth, Doing} =
        case erlang:process_info(Pid, [message_queue_len, current_function]) of
            [{message_queue_len, Len}, {current_function, Function}] -> {Len, doing(Function)};
            undefined -> {0, null}
        end,
    Actor#{pid_text => list_to_binary(pid_to_list(Pid)), queue_depth => Depth, doing => Doing}.

%% A process's status does not tell: an actor that waits for the answer of another
%% one is `waiting` as well, but takes no message. A `native:` actor may be a
%% `gen_statem`, which waits in `loop_receive` before OTP 28.
-spec doing(term()) -> binary() | null.
doing({Behaviour, Loop, _}) when
    (Behaviour =:= gen_server orelse Behaviour =:= gen_statem) andalso
        (Loop =:= loop orelse Loop =:= loop_receive orelse
            Loop =:= loop_hibernate orelse Loop =:= loop_wakeup)
->
    null;
doing({erlang, hibernate, _}) ->
    null;
doing(Function) ->
    beamtalk_log_format:format_mfa_or(Function, null).

%% BT-5199: reply only once the actor is gone, so a client that reads `actors`
%% right after the reply (the VS Code and LiveView "Kill actor" actions do)
%% never lists it. `exit/2` only sends the signal. Bounded: a process that is
%% somehow still alive after 5 s is left to die on its own.
-define(KILL_WAIT_MS, 5000).

-spec kill_and_wait(pid()) -> ok.
kill_and_wait(Pid) ->
    MRef = erlang:monitor(process, Pid),
    exit(Pid, kill),
    receive
        {'DOWN', MRef, process, Pid, _Reason} -> ok
    after ?KILL_WAIT_MS ->
        erlang:demonitor(MRef, [flush]),
        ok
    end.

%% Why `kill` refuses a pid the actor scan does not list: it has stopped, or it
%% is a live process that is not an actor (BT-5199).
-spec not_killable_error(pid(), binary()) -> beamtalk_error:error().
not_killable_error(Pid, PidBin) ->
    case is_process_alive(Pid) of
        true ->
            beamtalk_repl_errors:make(
                not_an_actor,
                'Actor',
                iolist_to_binary([<<"Not an actor: ">>, PidBin]),
                <<"Use :actors to find actors.">>
            );
        false ->
            beamtalk_repl_errors:make(
                actor_not_alive,
                'Actor',
                iolist_to_binary([<<"Actor is not alive: ">>, PidBin])
            )
    end.
