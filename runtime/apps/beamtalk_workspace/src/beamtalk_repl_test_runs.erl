%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_test_runs).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Test runs a client can stop (BT-5728).

`test`, `test-all`, `load-tests` and `load-project` take an optional `run` param, a client-chosen
id. With one, the work runs in its own process, registered under that id in the
node-local `pg` scope (`beamtalk_local_pg`), and the request waits for it. The
`cancel-tests` op with the same `run` kills that process, and the request
answers a structured `interrupted` error. Without `run`, the op runs as before,
in the process serving the request, and cannot be stopped.

So a client stops a run through an operation, not by signalling a process on
the workspace node itself (LiveView's Stop used to kill the `:erpc` worker it
found among its task's monitors).

## Stop before start

`cancel-tests` can reach the node before the run it names has registered (the
two requests travel separately). So the stop is recorded first: `cancel-tests`
records it with `beamtalk_repl_test_stops` (one supervised process holding
every stop, BT-5826), then kills the run's members; a run joins its group,
then asks whether a stop is recorded and does not start when one is. Each of
the two writes before it reads, and both writes are complete when their calls
return, so either the stop sees the run or the run sees the stop. A stop is
remembered for a minute, far longer than the gap it covers. The run the stop
ended (or kept from starting) consumes it. A stop for a run that had already
finished stays recorded for that period, so a `run` id is for one run: reuse it
within a minute of such a stop and the new run is refused.

## Not orphaned

The run is killed if the process serving its request goes away, as it was when
the work ran in that process. The run itself starts the watcher that does this,
and waits until the watcher is in place before it does anything else: started
by the request process after the run, it left a gap in which the request could
die with nothing yet watching it (BT-5828). Linking the run to the request
process would not do: `cancel-tests` kills the run, and the link would take
the request down with it.

The run and its watcher are deliberately not supervised: each lives only as
long as the request that started it.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

-export([run/2, cancel/1, cancel/2, job_alias/1, run_id/1, stopped_error/0]).
-ifdef(TEST).
-export([job_alias/2]).
-endif.

%% A run id is a client token, not data: bound it.
-define(MAX_RUN_ID_BYTES, 256).

-doc """
Run `Work` for a test op. `Run` is the op's `run` param (`undefined` when it has
none). With one, `Work` runs in its own process that `cancel/1` can stop;
otherwise it runs here. An invalid `run` is `invalid_argument` and `Work` does
not run.
""".
-spec run(term(), fun(() -> beamtalk_repl_ops:op_result())) -> beamtalk_repl_ops:op_result().
run(Run, Work) when is_function(Work, 0) ->
    case run_id(Run) of
        none -> Work();
        {ok, RunId} -> run_stoppable(RunId, Work);
        {error, _} = Invalid -> Invalid
    end.

-doc """
The `cancel-tests` op: stop the run registered under the `run` id `Run`, or the
one that registers under it next. Answers `{value, #{<<"stopped">> => N}}`, N
being how many running processes were stopped (0 when the run had finished or
not yet started). `run` is required.

When the stop cannot be recorded (no `beamtalk_repl_test_stops` server, or it
holds its cap of live stops and the run has not registered, BT-5830), a
registered run is still killed but the answer is a `stop_not_recorded`
error: a run that has not registered yet would not see the stop.
""".
-spec cancel(term()) -> beamtalk_repl_ops:op_result().
cancel(Run) ->
    cancel(Run, undefined).

-doc """
`cancel/1` for a request of session `SessionPid` (BT-5934, ADR 0157 W4): an
alias of `interrupt {target: Run}`. A test op of an opted-in connection runs as
a request job registered under its `run` id (`job_alias/2`), so the job is
interrupted as `interrupt` would, and answers `interrupted`. The stop is still
recorded first (a cancel from another connection can beat the request, and a
connection that did not opt in has no job to find), and the processes of the
run are still killed. The reply is unchanged.

The job is killed before the run's processes, so a job that was found cannot
answer from the run's own `Stop`; the run's watcher kills the run with its
requester, and the stop the run would have consumed is consumed here.
""".
-spec cancel(term(), pid() | undefined) -> beamtalk_repl_ops:op_result().
cancel(Run, SessionPid) ->
    case run_id(Run) of
        {ok, RunId} ->
            Marked = beamtalk_repl_test_stops:mark(RunId),
            %% The workspace's own load of the tests ends between two files, and is not killed (BT-7374).
            case beamtalk_workspace_test_load:stop(RunId) of
                true ->
                    _ = beamtalk_repl_test_stops:consume(RunId),
                    {value, #{<<"stopped">> => 1}};
                false ->
                    cancel_run(RunId, Marked, SessionPid)
            end;
        none ->
            {error, invalid_run_error(<<"'run' is required">>)};
        {error, _} = Invalid ->
            Invalid
    end.

%% `Marked` is what recording the stop answered.
-spec cancel_run(binary(), ok | {error, not_running | full}, pid() | undefined) ->
    beamtalk_repl_ops:op_result().
cancel_run(RunId, Marked, SessionPid) ->
    Running = beamtalk_local_pg:local_members(run_group(RunId)),
    JobStopped = interrupt_job(SessionPid, RunId),
    Recorded =
        case {Marked, Running} of
            %% Too many stops held (BT-5830), but the run is here:
            %% record its stop all the same, so it answers a Stop.
            {{error, full}, [_ | _]} -> beamtalk_repl_test_stops:mark_running(RunId);
            _ -> Marked
        end,
    lists:foreach(fun(Pid) -> exit(Pid, kill) end, Running),
    %% The run is accounted for, so the stop it would have consumed is not
    %% left to block the id (`Marked` was `ok` or the run was registered).
    _ = JobStopped andalso Recorded =:= ok andalso beamtalk_repl_test_stops:consume(RunId),
    case Recorded of
        ok ->
            {value, #{<<"stopped">> => length(Running)}};
        {error, _} ->
            %% No stop recorded (no server, or too many held): a
            %% registered run is killed all the same, but one not yet
            %% registered would still start, so say so rather than
            %% answer a stop that may not hold.
            {error, stop_not_recorded_error()}
    end.

-doc """
The id a request job of a test op is also registered under, so `cancel-tests`
(and `interrupt {target}`) can find it: its `run` param. `undefined` for any
other op, or a `run` that `run/2` would refuse. Also for a load in the
background: its request answers at once, and killing it would not tell whether
the load has started. `cancel/2` stops the load itself.
""".
-spec job_alias(beamtalk_repl_protocol:protocol_msg()) -> binary() | undefined.
job_alias(Msg) ->
    job_alias(beamtalk_repl_protocol:get_op(Msg), beamtalk_repl_protocol:get_params(Msg)).

-spec job_alias(binary(), map()) -> binary() | undefined.
job_alias(<<"load-tests">>, #{<<"background">> := true}) ->
    undefined;
job_alias(Op, Params) when
    Op =:= <<"test">>;
    Op =:= <<"test-all">>;
    Op =:= <<"load-tests">>;
    Op =:= <<"load-project">>
->
    case run_id(maps:get(<<"run">>, Params, undefined)) of
        {ok, RunId} -> RunId;
        _ -> undefined
    end;
job_alias(_Op, _Params) ->
    undefined.

%%% Internals

%% Interrupt the request job registered under `RunId`, if the cancel came with
%% a session. Whether a job was found.
-spec interrupt_job(pid() | undefined, binary()) -> boolean().
interrupt_job(undefined, _RunId) -> false;
interrupt_job(SessionPid, RunId) -> beamtalk_repl_jobs:interrupt(SessionPid, RunId) =:= ok.

-doc "The id in a `run` param.".
-spec run_id(term()) -> {ok, binary()} | none | {error, #beamtalk_error{}}.
run_id(undefined) ->
    none;
run_id(RunId) when is_binary(RunId), RunId =/= <<>>, byte_size(RunId) =< ?MAX_RUN_ID_BYTES ->
    {ok, RunId};
run_id(_) ->
    {error, invalid_run_error(<<"'run' must be a non-empty String of at most 256 bytes">>)}.

-spec run_stoppable(binary(), fun(() -> beamtalk_repl_ops:op_result())) ->
    beamtalk_repl_ops:op_result().
run_stoppable(RunId, Work) ->
    Parent = self(),
    Tag = make_ref(),
    Run = beamtalk_refactor_support:keep_save_mark(Work),
    {Pid, MRef} = spawn_monitor(fun() ->
        %% Watched before anything else (see the moduledoc).
        ok = watch_requester(Parent),
        ok = beamtalk_local_pg:join(run_group(RunId), self()),
        case beamtalk_repl_test_stops:is_stopped(RunId) of
            false -> Parent ! {Tag, Run()};
            true -> exit(stopped)
        end
    end),
    receive
        {Tag, Result} ->
            erlang:demonitor(MRef, [flush]),
            Result;
        {'DOWN', MRef, process, Pid, Reason} ->
            %% Only a recorded stop makes this a Stop; anything else that ended
            %% the run is a failure. The stop is consumed, so the id is free again.
            case beamtalk_repl_test_stops:consume(RunId) of
                true -> {error, stopped_error()};
                false -> {error, failed_error(RunId, Reason)}
            end
    end.

%% Called by the run, first: start a watcher that kills the run when the
%% request process `Requester` goes, and ends when the run does, and wait
%% until it monitors both. A requester already gone is still seen: monitoring
%% a dead process delivers its `'DOWN'` at once.
-spec watch_requester(pid()) -> ok.
watch_requester(Requester) ->
    Run = self(),
    {Watcher, WRef} = spawn_monitor(fun() ->
        RqRef = monitor(process, Requester),
        RunRef = monitor(process, Run),
        Run ! {watching, self()},
        receive
            {'DOWN', RqRef, process, _, _} -> exit(Run, kill);
            {'DOWN', RunRef, process, _, _} -> ok
        end
    end),
    receive
        {watching, Watcher} ->
            demonitor(WRef, [flush]),
            ok;
        {'DOWN', WRef, process, Watcher, Reason} ->
            exit({no_watcher, Reason})
    end.

-spec failed_error(binary(), term()) -> #beamtalk_error{}.
failed_error(RunId, Reason) ->
    ?LOG_ERROR("test run ~ts failed: ~p", [RunId, Reason], #{domain => [beamtalk, runtime]}),
    beamtalk_repl_errors:make(
        runtime_error,
        'TestRunner',
        beamtalk_error:format_text("Test run failed: ~tp", [Reason])
    ).

-spec run_group(binary()) -> {?MODULE, run, binary()}.
run_group(RunId) -> {?MODULE, run, RunId}.

%% A distinct kind, so a client can tell "send it again" from a refusal.
-spec stop_not_recorded_error() -> #beamtalk_error{}.
stop_not_recorded_error() ->
    beamtalk_repl_errors:make(
        stop_not_recorded,
        'TestRunner',
        <<"The test run's stop could not be recorded on this node">>,
        <<"A run that has not started yet may still start: send cancel-tests again.">>
    ).

-spec stopped_error() -> #beamtalk_error{}.
stopped_error() ->
    beamtalk_repl_errors:make(interrupted, 'TestRunner', <<"Test run stopped">>).

-spec invalid_run_error(binary()) -> #beamtalk_error{}.
invalid_run_error(Message) ->
    beamtalk_repl_errors:make(invalid_argument, 'TestRunner', Message).
