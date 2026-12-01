%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%%% **DDD Context:** REPL Session Context

-module(beamtalk_eval_limits_tests).

-moduledoc """
Per-evaluation resource limits (BT-5418): a workspace evaluation worker that
recurses without bound, or floods Transcript or stdout, is stopped with a
structured `resource_limit` error that names the limit, instead of running
until the node runs out of memory.

The workers are spawned by the shell's own `spawn_eval_worker/1`, under limits
set through the same application env the CLI sets from `[workspace]`.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

-define(WAIT_MS, 60000).

%%% Fixtures

with_limits(HeapMb, OutputMb, Test) ->
    {setup,
        fun() ->
            application:set_env(beamtalk_workspace, eval_max_heap_mb, HeapMb),
            application:set_env(beamtalk_workspace, eval_max_output_mb, OutputMb),
            {ok, Stream} = beamtalk_transcript_stream:start_link({local, 'Transcript'}, 10),
            unlink(Stream),
            Stream
        end,
        fun(Stream) ->
            beamtalk_test_proc:stop(Stream),
            application:unset_env(beamtalk_workspace, eval_max_heap_mb),
            application:unset_env(beamtalk_workspace, eval_max_output_mb)
        end,
        fun(_) -> {timeout, 120, Test} end}.

%% Run `Fun` in a shell evaluation worker; answer `{returned, Value}` or
%% `{down, Error}` (the error the shell reports for the worker's exit).
run_worker(Fun) ->
    Self = self(),
    {Pid, Ref} = beamtalk_repl_shell:spawn_eval_worker(fun() ->
        Self ! {self(), returned, Fun()}
    end),
    receive
        {Pid, returned, Value} ->
            receive
                {'DOWN', Ref, process, Pid, _} -> ok
            end,
            {returned, Value};
        {'DOWN', Ref, process, Pid, Reason} ->
            {down, beamtalk_repl_shell:worker_down_error(Reason)}
    after ?WAIT_MS ->
        error(worker_never_finished)
    end.

%% Recursion that is not a tail call, like the uat `Deep down:`.
deep(0) -> 0;
deep(N) -> 1 + deep(N - 1).

flood_transcript(0) ->
    done;
flood_transcript(N) ->
    beamtalk_transcript_facade:showCr(binary:copy(<<"x">>, 99)),
    flood_transcript(N - 1).

flood_stdout(0) ->
    done;
flood_stdout(N) ->
    io:put_chars(binary:copy(<<"x">>, 1000)),
    flood_stdout(N - 1).

assert_limit_error(#beamtalk_error{kind = Kind, message = Message, hint = Hint}, Words) ->
    ?assertEqual(resource_limit, Kind),
    Text = render(Message),
    [?assertNotEqual(nomatch, binary:match(Text, W), {Text, W}) || W <- Words],
    ?assertNotEqual(nomatch, binary:match(render(Hint), <<"[workspace]">>)).

render({beamtalk_string, Text}) -> Text;
render(Text) when is_binary(Text) -> Text.

%%% Tests

deep_recursion_stops_at_the_heap_limit_test_() ->
    with_limits(8, 16, fun() ->
        {down, Err} = run_worker(fun() -> deep(100000000) end),
        assert_limit_error(Err, [<<"heap limit (8 MB)">>, <<"recursion">>])
    end).

recursion_within_the_heap_limit_answers_test_() ->
    with_limits(8, 16, fun() ->
        ?assertEqual({returned, 10000}, run_worker(fun() -> deep(10000) end))
    end).

an_unlimited_heap_is_not_capped_test_() ->
    with_limits(0, 16, fun() ->
        ?assertEqual({returned, 1000000}, run_worker(fun() -> deep(1000000) end))
    end).

%% The worker is spawned holding the session state (its closure). That is not
%% the evaluation's allocation: a session holding more than the limit can still
%% evaluate.
session_state_does_not_count_against_the_heap_limit_test_() ->
    with_limits(8, 16, fun() ->
        Bindings = lists:seq(1, 3000000),
        ?assertEqual(
            {returned, {3000000, 2}},
            run_worker(fun() -> {length(Bindings), 1 + 1} end)
        )
    end).

transcript_flood_stops_at_the_output_limit_test_() ->
    with_limits(512, 1, fun() ->
        %% 100 MB asked for (the uat loop); 1 MB allowed. Charged in the
        %% process that writes, like the evaluation worker.
        ok = beamtalk_eval_limits:start_output_budget(1),
        try
            ?assertBtError(resource_limit, 'Workspace', flood_transcript(1000000)),
            ?assertEqual({true, 1}, beamtalk_eval_limits:output_exceeded())
        after
            beamtalk_eval_limits:start_output_budget(0)
        end
    end).

transcript_limit_error_names_the_limit_and_the_key_test() ->
    assert_limit_error(
        beamtalk_eval_limits:output_limit_error(1), [<<"output limit (1 MB)">>, <<"Transcript">>]
    ).

transcript_within_the_output_limit_answers_test_() ->
    with_limits(512, 1, fun() ->
        ?assertEqual({returned, done}, run_worker(fun() -> flood_transcript(100) end))
    end).

%% Stdout past the limit: the worker's write is refused, so the flood stops;
%% the output up to the limit is kept; the worker finishes normally (its
%% cleanup runs) and knows its output went over.
stdout_flood_stops_at_the_output_limit_test_() ->
    with_limits(512, 1, fun() ->
        {returned, {Kept, Exceeded}} = run_worker(fun() ->
            Capture = beamtalk_io_capture:start(undefined),
            Stopped = (catch flood_stdout(100000)),
            Output = beamtalk_io_capture:stop(Capture),
            {Stopped =/= done andalso byte_size(Output), beamtalk_eval_limits:output_exceeded()}
        end),
        %% Whole writes are kept, up to the limit.
        Limit = beamtalk_eval_limits:mb_to_bytes(1),
        ?assert(Kept =< Limit andalso Kept > Limit - 1000, Kept),
        ?assertEqual({true, 1}, Exceeded)
    end).

%% A process the evaluation started shares its captured stdout. Its writes
%% past the limit are dropped, not refused: it is not the evaluation.
a_child_writing_past_the_limit_is_not_hurt_test_() ->
    with_limits(512, 1, fun() ->
        {returned, ChildResult} = run_worker(fun() ->
            Capture = beamtalk_io_capture:start(undefined),
            Self = self(),
            Child = spawn(fun() -> Self ! {child, catch flood_stdout(2000)} end),
            Result =
                receive
                    {child, R} -> R
                after ?WAIT_MS -> timeout
                end,
            _ = Child,
            _ = beamtalk_io_capture:stop(Capture),
            Result
        end),
        ?assertEqual(done, ChildResult)
    end).

a_process_with_no_budget_is_not_charged_test() ->
    ?assertEqual(unlimited, beamtalk_eval_limits:output_limit_bytes()),
    ?assertEqual(ok, beamtalk_eval_limits:charge_output(1 bsl 40)).

the_budget_raises_on_every_write_once_spent_test() ->
    Self = self(),
    spawn(fun() ->
        ok = beamtalk_eval_limits:start_output_budget(1),
        ok = beamtalk_eval_limits:charge_output(1024 * 1024),
        First = catch beamtalk_eval_limits:charge_output(1),
        Second = catch beamtalk_eval_limits:charge_output(0),
        Self ! {budget, First, Second}
    end),
    receive
        {budget, First, Second} ->
            ?assertMatch({'EXIT', _}, First),
            ?assertMatch({'EXIT', _}, Second)
    after ?WAIT_MS -> error(timeout)
    end.
