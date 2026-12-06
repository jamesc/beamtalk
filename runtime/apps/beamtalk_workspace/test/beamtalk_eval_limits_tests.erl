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
set through the same application env the CLI sets from `[eval]`.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

-define(WAIT_MS, 60000).

%%% Fixtures

with_limits(HeapMb, OutputMb, Test) ->
    {setup,
        fun() ->
            %% TranscriptStream builds its `Queue` state through the class registry.
            ok = beamtalk_test_boot:boot_real_stdlib('Queue'),
            application:set_env(beamtalk_workspace, eval_max_heap_mb, HeapMb),
            application:set_env(beamtalk_workspace, eval_max_output_mb, OutputMb),
            {ok, Stream} = 'bt@stdlib@transcript_stream':start_link({local, 'Transcript'}, #{
                maxBuffer => 10
            }),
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
            {down, beamtalk_repl_shell:worker_down_error(Pid, Reason)}
    after ?WAIT_MS ->
        error(worker_never_finished)
    end.

%% `Fun()`, or `{raised, Class, Reason}` if it raises.
attempt(Fun) ->
    try
        Fun()
    catch
        Class:Reason -> {raised, Class, Reason}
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
    ?assertNotEqual(nomatch, binary:match(render(Hint), <<"[eval]">>)).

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
            Stopped = attempt(fun() -> flood_stdout(100000) end),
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
        {returned, {ChildResult, OwnWrite, Exceeded, Output}} = run_worker(fun() ->
            Capture = beamtalk_io_capture:start(undefined),
            Self = self(),
            _Child = spawn(fun() -> Self ! {child, attempt(fun() -> flood_stdout(2000) end)} end),
            ChildR =
                receive
                    {child, R} -> R
                after ?WAIT_MS -> timeout
                end,
            %% The child filled its share; the evaluation's own small write
            %% still goes through, and the evaluation is not over its limit.
            %% (1000 bytes: more than the room the child's writes leave.)
            Own = attempt(fun() -> io:put_chars(binary:copy(<<"m">>, 1000)) end),
            Output = beamtalk_io_capture:stop(Capture),
            {ChildR, Own, beamtalk_eval_limits:output_exceeded(), Output}
        end),
        ?assertEqual(done, ChildResult),
        ?assertEqual(ok, OwnWrite),
        ?assertEqual(false, Exceeded),
        %% At most the limit is kept, whoever wrote it, and the output says
        %% it was cut short.
        Limit = beamtalk_eval_limits:mb_to_bytes(1),
        Note = <<"[output truncated: the evaluation output limit (1 MB) was reached]">>,
        ?assertNotEqual(nomatch, binary:match(Output, Note)),
        ?assert(byte_size(Output) =< Limit + byte_size(Note) + 2, byte_size(Output))
    end).

%% A streaming client (the REPL) prints chunks as they come and never sees the
%% final buffer, so it is sent the truncation note as a chunk too, once.
a_streaming_client_is_sent_the_truncation_note_test_() ->
    with_limits(512, 1, fun() ->
        Client = self(),
        {returned, ok} = run_worker(fun() ->
            Capture = beamtalk_io_capture:start(Client),
            Me = self(),
            _Child = spawn(fun() -> Me ! {child, attempt(fun() -> flood_stdout(2000) end)} end),
            receive
                {child, done} -> ok
            after ?WAIT_MS -> error(child_timeout)
            end,
            _ = beamtalk_io_capture:stop(Capture),
            ok
        end),
        Chunks = drain_chunks([]),
        Notes = [C || C <- Chunks, binary:match(C, <<"[output truncated">>) =/= nomatch],
        ?assertEqual(1, length(Notes))
    end).

drain_chunks(Acc) ->
    receive
        {eval_out, Chunk} -> drain_chunks([Chunk | Acc])
        %% Chunks come from the capture process, the worker's reply from the
        %% worker: no order between the two pairs, so wait a little.
    after 100 -> lists:reverse(Acc)
    end.

%% Once the evaluation's own write is refused, so is every later one, however
%% small: the kept output is whole writes up to the limit, with no gap.
an_evaluation_refused_once_stays_refused_test_() ->
    with_limits(512, 1, fun() ->
        {returned, {After, Output}} = run_worker(fun() ->
            Capture = beamtalk_io_capture:start(undefined),
            {raised, _, _} = attempt(fun() -> flood_stdout(100000) end),
            Small = attempt(fun() -> io:put_chars(<<"done">>) end),
            {Small, beamtalk_io_capture:stop(Capture)}
        end),
        ?assertMatch({raised, _, _}, After),
        ?assertEqual(nomatch, binary:match(Output, <<"done">>)),
        ?assertEqual(0, byte_size(Output) rem 1000)
    end).

%% A worker with no heap limit (a connected `run`) that is killed gets the
%% plain crash error, not advice about a setting that does not apply to it,
%% even right after a limited evaluation worker ran.
an_unlimited_worker_killed_is_a_plain_crash_test_() ->
    with_limits(8, 16, fun() ->
        {Limited, _} = beamtalk_repl_shell:spawn_eval_worker(fun() -> ok end),
        {Unlimited, _} = spawn_monitor(fun() -> ok end),
        ?assertMatch(
            #beamtalk_error{kind = resource_limit},
            beamtalk_repl_shell:worker_down_error(Limited, killed)
        ),
        ?assertMatch(
            #beamtalk_error{kind = eval_crashed},
            beamtalk_repl_shell:worker_down_error(Unlimited, killed)
        )
    end).

%% A garbage collection briefly holds a second copy of the session state; that
%% must not count as the evaluation's allocation.
a_collection_over_a_large_session_state_is_not_a_heap_kill_test_() ->
    with_limits(8, 16, fun() ->
        Bindings = lists:seq(1, 3000000),
        ?assertMatch(
            {returned, 3000000},
            run_worker(fun() ->
                true = erlang:garbage_collect(),
                length(Bindings)
            end)
        )
    end).

%% Over the limit, the result is the limit error, on the state of a failed
%% evaluation: its input bindings, with the error in `_error`. What it
%% assigned (here `x`) is dropped.
an_evaluation_over_its_output_limit_answers_the_error_on_its_input_state_test() ->
    Self = self(),
    spawn(fun() ->
        ok = beamtalk_eval_limits:start_output_budget(1),
        ok = beamtalk_eval_limits:mark_output_exceeded(),
        State0 = beamtalk_repl_state:new(undefined, 0),
        Done = beamtalk_repl_state:set_bindings(#{x => 42}, State0),
        Self !
            {result,
                beamtalk_repl_eval:apply_output_limit(
                    {ok, 42, <<"kept">>, [], Done}, #{y => 1}, State0
                )}
    end),
    receive
        {result, {error, Err, Output, [], State}} ->
            assert_limit_error(Err, [<<"output limit (1 MB)">>]),
            ?assertEqual(<<"kept">>, Output),
            Bindings = beamtalk_repl_state:get_bindings(State),
            ?assertEqual(1, maps:get(y, Bindings)),
            ?assertNot(maps:is_key(x, Bindings)),
            ?assertMatch(
                #{error := #beamtalk_error{kind = resource_limit}}, maps:get('_error', Bindings)
            )
    after ?WAIT_MS -> error(timeout)
    end.

%% An owner killed mid-eval (its heap limit) never collects its output: the
%% capture hands the processes still writing to it back to the original
%% group leader, rather than keeping them, and itself, forever.
a_capture_whose_owner_dies_hands_its_writers_back_test() ->
    Self = self(),
    OldGL = group_leader(),
    Owner = spawn(fun() ->
        {CapturePid, _} = beamtalk_io_capture:start(undefined),
        Child = spawn(fun() ->
            receive
                stop -> ok
            end
        end),
        Self ! {started, CapturePid, Child},
        receive
            never -> ok
        end
    end),
    {CapturePid, Child} =
        receive
            {started, C, Ch} -> {C, Ch}
        after ?WAIT_MS -> error(timeout)
        end,
    ?assertEqual({group_leader, CapturePid}, erlang:process_info(Child, group_leader)),
    exit(Owner, kill),
    beamtalk_test_wait:until(fun() ->
        erlang:process_info(Child, group_leader) =:= {group_leader, OldGL}
    end),
    Child ! stop.

a_process_with_no_budget_is_not_charged_test() ->
    ?assertEqual(unlimited, beamtalk_eval_limits:output_limit_bytes()),
    ?assertEqual(ok, beamtalk_eval_limits:charge_output(1 bsl 40)).

the_budget_raises_on_every_write_once_spent_test() ->
    Self = self(),
    spawn(fun() ->
        ok = beamtalk_eval_limits:start_output_budget(1),
        ok = beamtalk_eval_limits:charge_output(1024 * 1024),
        First = attempt(fun() -> beamtalk_eval_limits:charge_output(1) end),
        Second = attempt(fun() -> beamtalk_eval_limits:charge_output(0) end),
        Self ! {budget, First, Second}
    end),
    receive
        {budget, First, Second} ->
            ?assertMatch({raised, error, _}, First),
            ?assertMatch({raised, error, _}, Second)
    after ?WAIT_MS -> error(timeout)
    end.
