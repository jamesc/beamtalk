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

stream_suite_test_() ->
    {setup, fun() -> ok = beamtalk_test_boot:boot_transcript_stream() end, fun(_) -> ok end, [
        fun show_writes_to_buffer/0,
        fun show_converts_non_strings/0,
        fun show_invalid_charlist/0,
        fun show_incomplete_charlist/0,
        fun show_mixed_list/0,
        fun show_non_utf8_binary/0,
        fun show_truncated_utf8_binary/0,
        fun show_valid_utf8_binary_unchanged/0,
        fun cr_writes_newline/0,
        fun recent_empty/0,
        fun clear_empties_buffer/0,
        fun buffer_overflow_drops_oldest/0,
        fun default_buffer_is_1000_entries/0,
        fun subscriber_receives_raw_bytes/0,
        fun unsubscribe_stops_output/0,
        fun unsubscribe_never_subscribed_is_safe/0,
        fun duplicate_subscribe_delivers_once/0,
        fun dead_subscriber_is_dropped/0,
        fun subscribe_monitors_and_unsubscribe_demonitors/0,
        fun invalid_max_buffer_is_refused/0,
        fun unknown_message_to_handle_info_is_ignored/0,
        fun unknown_selector_raises_dnu/0
    ]}.

show_writes_to_buffer() ->
    Pid = start(10),
    show(Pid, str(<<"Hello">>)),
    ?assertEqual([str(<<"Hello">>)], recent(Pid)),
    stop(Pid).

show_converts_non_strings() ->
    Pid = start(10),
    show(Pid, 42),
    show(Pid, hello),
    ?assertEqual([str(<<"42">>), str(<<"hello">>)], recent(Pid)),
    stop(Pid).

%% BT-5867: odd `show:` inputs (restored from the pre-actor suite). The entry
%% in `recent` and the bytes a subscriber receives must both be valid UTF-8, and
%% must not crash the stream. Returns the (string) entry.
show_odd(Value) ->
    Pid = start(10),
    call(Pid, 'subscribe:', [self()]),
    show(Pid, Value),
    [{beamtalk_string, Entry}] = recent(Pid),
    ?assertEqual(Entry, unicode:characters_to_binary(Entry)),
    Pushed =
        receive
            {transcript_output, Bin} -> Bin
        after 500 -> error(no_transcript_output)
        end,
    ?assertEqual(Entry, Pushed),
    ?assertEqual(Pushed, unicode:characters_to_binary(Pushed)),
    %% The stream is still alive and serving requests.
    ?assertEqual([str(Entry)], recent(Pid)),
    stop(Pid),
    flush_transcript(),
    Entry.

%% What `value displayString` gives through the Beamtalk send protocol, which
%% is what `show:` writes.
display_string(Value) ->
    case beamtalk_primitive:send(Value, displayString, []) of
        {beamtalk_string, Bin} -> Bin;
        Bin when is_binary(Bin) -> Bin
    end.

show_invalid_charlist() ->
    %% Code points above 0x10FFFF are not a Unicode charlist.
    Entry = show_odd([16#110000, 16#FFFFFF]),
    ?assertEqual(display_string([16#110000, 16#FFFFFF]), Entry).

show_incomplete_charlist() ->
    %% A lone high surrogate is not a valid code point.
    Entry = show_odd([65, 66, 16#D800]),
    ?assertEqual(display_string([65, 66, 16#D800]), Entry).

show_mixed_list() ->
    Value = [1, two, <<"three">>],
    Entry = show_odd(Value),
    ?assertEqual(display_string(Value), Entry).

show_non_utf8_binary() ->
    Entry = show_odd(<<255, 254, 0, 1>>),
    %% Never the raw invalid bytes.
    ?assertNotEqual(<<255, 254, 0, 1>>, Entry).

show_truncated_utf8_binary() ->
    Entry = show_odd(<<16#E0, 16#A0>>),
    ?assertNotEqual(<<16#E0, 16#A0>>, Entry).

%% A raw (untagged) binary is shown the way `displayString` renders it: valid
%% UTF-8 bytes pass through intact inside the quoting. (The pre-actor stream
%% wrote them with no quotes; BT-5867 accepts the `displayString` form.)
show_valid_utf8_binary_unchanged() ->
    Valid = <<"Hello, 世界!"/utf8>>,
    Entry = show_odd(Valid),
    ?assertEqual(display_string(Valid), Entry),
    ?assertNotEqual(nomatch, binary:match(Entry, Valid)).

cr_writes_newline() ->
    Pid = start(10),
    show(Pid, str(<<"a">>)),
    call(Pid, cr, []),
    ?assertEqual([str(<<"a">>), str(<<"\n">>)], recent(Pid)),
    stop(Pid).

recent_empty() ->
    Pid = start(10),
    ?assertEqual([], recent(Pid)),
    stop(Pid).

clear_empties_buffer() ->
    Pid = start(10),
    show(Pid, str(<<"data">>)),
    call(Pid, clear, []),
    ?assertEqual([], recent(Pid)),
    show(Pid, str(<<"again">>)),
    ?assertEqual([str(<<"again">>)], recent(Pid)),
    stop(Pid).

buffer_overflow_drops_oldest() ->
    Pid = start(3),
    [show(Pid, str(integer_to_binary(N))) || N <- lists:seq(1, 5)],
    ?assertEqual([str(<<"3">>), str(<<"4">>), str(<<"5">>)], recent(Pid)),
    stop(Pid).

default_buffer_is_1000_entries() ->
    {ok, Pid} = beamtalk_actor:safe_spawn_linked(?STREAM, #{}),
    [show(Pid, N) || N <- lists:seq(1, 1005)],
    Lines = recent(Pid),
    ?assertEqual(1000, length(Lines)),
    ?assertEqual(str(<<"6">>), hd(Lines)),
    stop(Pid).

subscriber_receives_raw_bytes() ->
    Pid = start(10),
    call(Pid, 'subscribe:', [self()]),
    show(Pid, str(<<"msg1">>)),
    show(Pid, str(<<"caf", 195, 169>>)),
    ?awaitMessage({transcript_output, <<"msg1">>}, 500),
    ?awaitMessage({transcript_output, <<"caf", 195, 169>>}, 500),
    stop(Pid).

unsubscribe_stops_output() ->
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

unsubscribe_never_subscribed_is_safe() ->
    Pid = start(10),
    call(Pid, 'unsubscribe:', [self()]),
    show(Pid, str(<<"ok">>)),
    ?assertEqual([str(<<"ok">>)], recent(Pid)),
    stop(Pid).

duplicate_subscribe_delivers_once() ->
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

dead_subscriber_is_dropped() ->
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

subscribe_monitors_and_unsubscribe_demonitors() ->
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

invalid_max_buffer_is_refused() ->
    process_flag(trap_exit, true),
    lists:foreach(
        fun(Bad) ->
            ?assertMatch({error, _}, start_result(Bad)),
            flush_transcript()
        end,
        [0, -1]
    ).

unknown_message_to_handle_info_is_ignored() ->
    Pid = start(10),
    Pid ! some_random_message,
    ok = beamtalk_test_wait:sync(Pid),
    show(Pid, str(<<"still alive">>)),
    ?assertEqual([str(<<"still alive">>)], recent(Pid)),
    stop(Pid).

unknown_selector_raises_dnu() ->
    Pid = start(10),
    ?assertBtError(does_not_understand, call(Pid, noSuchSelector, [])),
    stop(Pid).
