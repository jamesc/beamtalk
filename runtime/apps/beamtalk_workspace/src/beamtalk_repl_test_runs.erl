%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_test_runs).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Test runs a client can stop (BT-5728).

`test`, `test-all` and `load-tests` take an optional `run` param, a client-chosen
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
joins a short-lived marker process to the run's stop group, then kills the
run's members; a run joins its group, then checks the stop group and does not
start when the marker is there. `pg` applies joins one at a time, so either the
stop sees the run or the run sees the stop. The marker lives for
`?STOP_MARK_TTL_MS`, far longer than the gap it covers. The run the stop
ended (or kept from starting) consumes the marker. A stop for a run that had
already finished leaves its marker for that period, so a `run` id is for one run:
reuse it within a minute of such a stop and the new run is refused.

## Not orphaned

The run is killed if the process serving its request goes away, as it was when
the work ran in that process.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

-export([run/2, cancel/1]).

%% How long a stop is remembered for a run that has not registered yet.
-define(STOP_MARK_TTL_MS, 60000).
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
""".
-spec cancel(term()) -> beamtalk_repl_ops:op_result().
cancel(Run) ->
    case run_id(Run) of
        {ok, RunId} ->
            ok = mark_stopped(RunId),
            Running = beamtalk_local_pg:local_members(run_group(RunId)),
            lists:foreach(fun(Pid) -> exit(Pid, kill) end, Running),
            {value, #{<<"stopped">> => length(Running)}};
        none ->
            {error, invalid_run_error(<<"'run' is required">>)};
        {error, _} = Invalid ->
            Invalid
    end.

%%% Internals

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
    {Pid, MRef} = spawn_monitor(fun() ->
        ok = beamtalk_local_pg:join(run_group(RunId), self()),
        case beamtalk_local_pg:local_members(stop_group(RunId)) of
            [] -> Parent ! {Tag, Work()};
            [_ | _] -> exit(stopped)
        end
    end),
    ok = stop_with(Parent, Pid),
    receive
        {Tag, Result} ->
            erlang:demonitor(MRef, [flush]),
            Result;
        {'DOWN', MRef, process, Pid, Reason} ->
            %% Only a recorded stop makes this a Stop; anything else that ended
            %% the run is a failure. The stop is consumed, so the id is free again.
            case consume_stop(RunId) of
                true -> {error, stopped_error()};
                false -> {error, failed_error(RunId, Reason)}
            end
    end.

%% The run must not outlive the request that started it (before BT-5728 the
%% work ran in that process and died with it). A watcher kills the run when the
%% request process goes, and ends when the run does.
-spec stop_with(pid(), pid()) -> ok.
stop_with(Parent, Run) ->
    _ = spawn(fun() ->
        PRef = monitor(process, Parent),
        RRef = monitor(process, Run),
        receive
            {'DOWN', PRef, process, _, _} -> exit(Run, kill);
            {'DOWN', RRef, process, _, _} -> ok
        end
    end),
    ok.

%% Record the stop for a run that has not registered yet (see the moduledoc).
%% One marker per id: a later stop of the same id restarts the marker's period
%% rather than adding a process, so stops one after another never pile up
%% markers (two at once may each add one; `consume_stop/1` clears them all).
-spec mark_stopped(binary()) -> ok.
mark_stopped(RunId) ->
    Group = stop_group(RunId),
    case lists:any(fun refresh_mark/1, beamtalk_local_pg:local_members(Group)) of
        true -> ok;
        false -> beamtalk_local_pg:join(Group, spawn(fun() -> stop_mark(Group) end))
    end.

%% Restart a marker's period; false if it has ended or been consumed, so the
%% caller records the stop with a new one. Refresh and consume both go through
%% the marker's mailbox, so a refresh it acknowledges came before any consume.
-spec refresh_mark(pid()) -> boolean().
refresh_mark(Mark) ->
    ask_mark(Mark, refresh).

%% Send `Request` to `Mark` and wait for its answer: true if it answered, false
%% if it had ended first.
-spec ask_mark(pid(), refresh | consume) -> boolean().
ask_mark(Mark, Request) ->
    MRef = monitor(process, Mark),
    Mark ! {Request, self(), MRef},
    receive
        {done, MRef} ->
            demonitor(MRef, [flush]),
            true;
        {'DOWN', MRef, process, Mark, _} ->
            false
    end.

%% A stop marker: lives `?STOP_MARK_TTL_MS` after its last stop. When consumed
%% it leaves `Group` itself before it answers, so the stop is gone by the time
%% `consume_stop/1` returns: `pg` would otherwise drop it only when the scope
%% handles the marker's `'DOWN'`, so a run started with the same id straight
%% after could still see it and be refused.
-spec stop_mark(term()) -> ok.
stop_mark(Group) ->
    receive
        {refresh, From, Ref} ->
            From ! {done, Ref},
            stop_mark(Group);
        {consume, From, Ref} ->
            _ = beamtalk_local_pg:leave(Group, self()),
            From ! {done, Ref},
            ok
    after ?STOP_MARK_TTL_MS -> ok
    end.

%% Whether a stop was recorded for `RunId`; clears it if so.
-spec consume_stop(binary()) -> boolean().
consume_stop(RunId) ->
    Group = stop_group(RunId),
    case beamtalk_local_pg:local_members(Group) of
        [] ->
            false;
        Marks ->
            lists:foreach(
                fun(M) ->
                    %% One that ended on its own may still be listed: drop it.
                    _ = ask_mark(M, consume) orelse beamtalk_local_pg:leave(Group, M)
                end,
                Marks
            ),
            true
    end.

-spec failed_error(binary(), term()) -> #beamtalk_error{}.
failed_error(RunId, Reason) ->
    ?LOG_ERROR("test run ~ts failed: ~p", [RunId, Reason], #{domain => [beamtalk, runtime]}),
    beamtalk_repl_errors:make(
        runtime_error,
        'TestRunner',
        beamtalk_error:chars_to_binary(io_lib:format("Test run failed: ~tp", [Reason]))
    ).

-spec run_group(binary()) -> {?MODULE, run, binary()}.
run_group(RunId) -> {?MODULE, run, RunId}.

-spec stop_group(binary()) -> {?MODULE, stop, binary()}.
stop_group(RunId) -> {?MODULE, stop, RunId}.

-spec stopped_error() -> #beamtalk_error{}.
stopped_error() ->
    beamtalk_repl_errors:make(interrupted, 'TestRunner', <<"Test run stopped">>).

-spec invalid_run_error(binary()) -> #beamtalk_error{}.
invalid_run_error(Message) ->
    beamtalk_repl_errors:make(invalid_argument, 'TestRunner', Message).
