%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_transcript_stream_tests).

-moduledoc """
EUnit tests for the `TranscriptStream` actor (`stdlib/src/transcript_stream.bt`,
BT-5862): the buffer and its bound, `recent` / `clear`, subscribe: / unsubscribe:,
dropping a dead subscriber, and the `invalid_max_buffer` refusal.

The actor is a plain compiled Beamtalk class, driven here through the Beamtalk
send protocol (`beamtalk_actor:sync_send/3`).
""".
-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

-define(STREAM, 'bt@stdlib@transcript_stream').

%% Started the way the workspace supervisor starts it: linked, and awaiting
%% `initialize`, so a refused buffer size fails the start.
start_result(MaxBuffer) ->
    beamtalk_actor:safe_spawn_linked(?STREAM, #{maxBuffer => MaxBuffer}).

start(MaxBuffer) ->
    {ok, Pid} = start_result(MaxBuffer),
    Pid.

stop(Pid) ->
    unlink(Pid),
    gen_server:stop(Pid).

call(Pid, Selector, Args) ->
    beamtalk_actor:sync_send(Pid, Selector, Args).

show(Pid, Value) -> call(Pid, 'show:', [Value]).

recent(Pid) -> call(Pid, recent, []).

str(Bin) -> {beamtalk_string, Bin}.

flush_transcript() ->
    receive
        {transcript_output, _} -> flush_transcript()
    after 0 -> ok
    end.

show_writes_to_buffer_test() ->
    Pid = start(10),
    show(Pid, str(<<"Hello">>)),
    ?assertEqual([str(<<"Hello">>)], recent(Pid)),
    stop(Pid).

show_converts_non_strings_test() ->
    Pid = start(10),
    show(Pid, 42),
    show(Pid, hello),
    ?assertEqual([str(<<"42">>), str(<<"hello">>)], recent(Pid)),
    stop(Pid).

cr_writes_newline_test() ->
    Pid = start(10),
    show(Pid, str(<<"a">>)),
    call(Pid, cr, []),
    ?assertEqual([str(<<"a">>), str(<<"\n">>)], recent(Pid)),
    stop(Pid).

recent_empty_test() ->
    Pid = start(10),
    ?assertEqual([], recent(Pid)),
    stop(Pid).

clear_empties_buffer_test() ->
    Pid = start(10),
    show(Pid, str(<<"data">>)),
    call(Pid, clear, []),
    ?assertEqual([], recent(Pid)),
    show(Pid, str(<<"again">>)),
    ?assertEqual([str(<<"again">>)], recent(Pid)),
    stop(Pid).

buffer_overflow_drops_oldest_test() ->
    Pid = start(3),
    [show(Pid, str(integer_to_binary(N))) || N <- lists:seq(1, 5)],
    ?assertEqual([str(<<"3">>), str(<<"4">>), str(<<"5">>)], recent(Pid)),
    stop(Pid).

default_buffer_is_1000_entries_test() ->
    {ok, Pid} = beamtalk_actor:safe_spawn_linked(?STREAM, #{}),
    [show(Pid, N) || N <- lists:seq(1, 1005)],
    Lines = recent(Pid),
    ?assertEqual(1000, length(Lines)),
    ?assertEqual(str(<<"6">>), hd(Lines)),
    stop(Pid).

subscriber_receives_raw_bytes_test() ->
    Pid = start(10),
    call(Pid, 'subscribe:', [self()]),
    show(Pid, str(<<"msg1">>)),
    show(Pid, str(<<"caf", 195, 169>>)),
    ?awaitMessage({transcript_output, <<"msg1">>}, 500),
    ?awaitMessage({transcript_output, <<"caf", 195, 169>>}, 500),
    stop(Pid).

unsubscribe_stops_output_test() ->
    Pid = start(10),
    call(Pid, 'subscribe:', [self()]),
    call(Pid, 'unsubscribe:', [self()]),
    show(Pid, str(<<"x">>)),
    ?assertEqual(
        ok,
        receive
            {transcript_output, _} -> got
        after 50 -> ok
        end
    ),
    stop(Pid).

unsubscribe_never_subscribed_is_safe_test() ->
    Pid = start(10),
    call(Pid, 'unsubscribe:', [self()]),
    show(Pid, str(<<"ok">>)),
    ?assertEqual([str(<<"ok">>)], recent(Pid)),
    stop(Pid).

duplicate_subscribe_delivers_once_test() ->
    Pid = start(10),
    call(Pid, 'subscribe:', [self()]),
    call(Pid, 'subscribe:', [self()]),
    show(Pid, str(<<"once">>)),
    ?awaitMessage({transcript_output, <<"once">>}, 500),
    ?assertEqual(
        ok,
        receive
            {transcript_output, _} -> dup
        after 50 -> ok
        end
    ),
    stop(Pid).

dead_subscriber_is_dropped_test() ->
    Pid = start(10),
    Sub = erlang:spawn(fun() ->
        receive
            stop -> ok
        end
    end),
    call(Pid, 'subscribe:', [Sub]),
    exit(Sub, kill),
    ok = beamtalk_test_wait:dead(Sub),
    ok = beamtalk_test_wait:sync(Pid),
    %% The DOWN has been handled: the stream no longer monitors or sends to Sub.
    ?assertEqual({monitors, []}, process_info(Pid, monitors)),
    show(Pid, str(<<"after_death">>)),
    ?assertEqual([str(<<"after_death">>)], recent(Pid)),
    ?assert(is_process_alive(Pid)),
    stop(Pid).

subscribe_monitors_and_unsubscribe_demonitors_test() ->
    Pid = start(10),
    Sub = erlang:spawn(fun() ->
        receive
            stop -> ok
        end
    end),
    call(Pid, 'subscribe:', [Sub]),
    {monitored_by, M1} = process_info(Sub, monitored_by),
    ?assert(lists:member(Pid, M1)),
    call(Pid, 'unsubscribe:', [Sub]),
    {monitored_by, M2} = process_info(Sub, monitored_by),
    ?assertNot(lists:member(Pid, M2)),
    exit(Sub, kill),
    stop(Pid).

invalid_max_buffer_is_refused_test_() ->
    [
        ?_test(begin
            process_flag(trap_exit, true),
            Result = start_result(Bad),
            ?assertMatch({error, _}, Result),
            flush_transcript()
        end)
     || Bad <- [0, -1]
    ].

unknown_message_to_handle_info_is_ignored_test() ->
    Pid = start(10),
    Pid ! some_random_message,
    ok = beamtalk_test_wait:sync(Pid),
    show(Pid, str(<<"still alive">>)),
    ?assertEqual([str(<<"still alive">>)], recent(Pid)),
    stop(Pid).

unknown_selector_raises_dnu_test() ->
    Pid = start(10),
    ?assertBtError(does_not_understand, call(Pid, noSuchSelector, [])),
    stop(Pid).
