%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_script_harness_tests).

-moduledoc """
Tests for the stop-request flag of `beamtalk_script_harness` (BT-3634).

An actor's `Program exit:` requests a graceful stop from a process off the
entry's causal call chain. The entry may then complete normally; its implicit
`halt/1` must defer to the requested stop rather than win the race. `init:stop/1`
cannot run under EUnit, so these tests set the flag directly.
""".

-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

setup() ->
    beamtalk_script_harness:clear_stop_requested().

teardown(_) ->
    beamtalk_script_harness:clear_stop_requested().

stop_requested_defaults_to_none_test() ->
    setup(),
    ?assertEqual(none, beamtalk_script_harness:stop_requested()).

first_stop_request_wins_test_() ->
    {setup, fun setup/0, fun teardown/1, fun(_) ->
        [
            ?_assertEqual(ok, beamtalk_script_harness:mark_stop_requested(3)),
            ?_assertEqual(ok, beamtalk_script_harness:mark_stop_requested(9)),
            ?_assertEqual({ok, 3}, beamtalk_script_harness:stop_requested())
        ]
    end}.

%% flush_loggers/0 is exported and can be called directly in EUnit. The default
%% OTP logger configuration includes at least the 'default' handler (logger_std_h),
%% whose module exports filesync/1. A handler whose module does not (the test-only
%% beamtalk_noop_log_handler below) is skipped.
flush_loggers_returns_ok_test_() ->
    %% flush_loggers/0 calls logger_std_h:filesync/1 on every logger_std_h
    %% handler in turn. Each is a gen_server:call with OTP's own 5000 ms
    %% timeout (a timeout comes back as {error, handler_busy}, which
    %% flush_loggers ignores). The test sys.config has two such handlers
    %% (console and warnings_file, which fsyncs), so the worst legitimate case
    %% is about 2 x 5 s; eunit's default 5 s per-test timeout is below it.
    %% Size the test from that: the flush gets 15 s of its own, the test 20 s.
    {timeout, 20, fun flush_loggers_returns_ok/0}.

flush_loggers_returns_ok() ->
    {Pid, Ref} = spawn_monitor(fun() -> exit({flushed, beamtalk_script_harness:flush_loggers()}) end),
    receive
        {'DOWN', Ref, process, Pid, {flushed, Result}} ->
            ?assertEqual(ok, Result);
        {'DOWN', Ref, process, Pid, Reason} ->
            erlang:error({flush_loggers_crashed, Reason})
    after 15000 ->
        Stack = erlang:process_info(Pid, current_stacktrace),
        exit(Pid, kill),
        %% Name what the flush was waiting on: each std handler's process,
        %% its mailbox and what it is doing.
        Handlers = [
            {Id, Reg, handler_process_info(Reg)}
         || #{id := Id, module := logger_std_h} <- logger:get_handler_config(),
            Reg <- [list_to_atom(lists:concat([logger_std_h, "_", Id]))]
        ],
        erlang:error(
            {flush_loggers_did_not_return, #{
                flusher_stacktrace => Stack,
                std_handlers => Handlers,
                run_queue => erlang:statistics(run_queue)
            }}
        )
    end.

handler_process_info(Reg) ->
    case whereis(Reg) of
        undefined -> not_registered;
        HPid -> erlang:process_info(HPid, [message_queue_len, status, current_stacktrace])
    end.

flush_loggers_skips_non_std_handler_test_() ->
    HandlerId = beamtalk_flush_loggers_noop_test_handler,
    {setup,
        fun() ->
            ok = logger:add_handler(HandlerId, beamtalk_noop_log_handler, #{}),
            HandlerId
        end,
        fun(Id) ->
            _ = logger:remove_handler(Id)
        end,
        fun(_Id) ->
            %% Same worst case as flush_loggers_returns_ok_test_ (the std handlers'
            %% filesync calls, 5 s each), so the same sized bound.
            [{timeout, 20, fun flush_loggers_returns_ok/0}]
        end}.

%% The decoupled case: a stop is requested from a process that is not on the
%% entry's call chain, then the entry completes normally (implicit status 0). The
%% harness must defer (block) instead of halting the VM with 0.
entry_completion_defers_to_requested_stop_test_() ->
    {setup, fun setup/0, fun teardown/1, fun(_) ->
        fun() ->
            Parent = self(),
            %% "Actor": a separate process requests the stop synchronously.
            spawn_link(fun() ->
                beamtalk_script_harness:mark_stop_requested(3),
                Parent ! requested
            end),
            ?awaitMessage(requested, 1000),
            %% "Entry": completes normally and reaches its implicit halt.
            Entry = spawn(fun() -> beamtalk_script_harness:halt_unless_stopping(0) end),
            Ref = erlang:monitor(process, Entry),
            %% sleep: proves the entry process stays alive (does not reach halt) while a stop is requested
            receive
                {'DOWN', Ref, process, Entry, _} -> ?assert(false)
            after 200 -> ok
            end,
            ?assert(is_process_alive(Entry)),
            ?assertEqual({ok, 3}, beamtalk_script_harness:stop_requested()),
            exit(Entry, kill)
        end
    end}.

%%% BT-4821: `--raw-mfa` lists every frame with its raw MFA.
raw_trace_lists_every_frame_with_raw_mfa_test() ->
    Stack = [
        {'bt@user@A', m1, 0, [{file, "a.bt"}, {line, 1}]},
        {gen_server, loop, 7, [{file, "gen_server.erl"}, {line, 2}]}
    ],
    Out = iolist_to_binary(beamtalk_script_harness:raw_trace(#{raw_mfa => true}, boom, Stack)),
    ?assertEqual(2, length(binary:matches(Out, <<"  at ">>))),
    ?assertNotEqual(nomatch, binary:match(Out, <<"[bt@user@A:m1/0]">>)),
    ?assertNotEqual(nomatch, binary:match(Out, <<"[gen_server:loop/7]">>)).

%%% BT-4835: the default lists the visible frames and names what it left out.
raw_trace_default_lists_visible_frames_and_notice_test() ->
    Stack = [
        {maps, get, 2, [{file, "maps.erl"}, {line, 1}]},
        {gen_server, loop, 7, [{file, "gen_server.erl"}, {line, 2}]}
    ],
    Out = iolist_to_binary(
        beamtalk_script_harness:raw_trace(#{raw_mfa => false}, boom, Stack)
    ),
    ?assertNotEqual(nomatch, binary:match(Out, <<"  at maps:get/2">>)),
    ?assertEqual(nomatch, binary:match(Out, <<"gen_server">>)),
    ?assertNotEqual(nomatch, binary:match(Out, <<"(1 frame hidden; --raw-mfa shows all)">>)).

%%% BT-4835: a caller with no `--raw-mfa` switch (a built escript calls dispatch/3)
%%% gets the frames but not a hint pointing at it.
raw_trace_without_the_option_has_no_hint_test() ->
    Stack = [
        {maps, get, 2, [{file, "maps.erl"}, {line, 1}]},
        {gen_server, loop, 7, [{file, "gen_server.erl"}, {line, 2}]}
    ],
    Out = iolist_to_binary(beamtalk_script_harness:raw_trace(#{}, boom, Stack)),
    ?assertNotEqual(nomatch, binary:match(Out, <<"  at maps:get/2">>)),
    ?assertEqual(nomatch, binary:match(Out, <<"--raw-mfa">>)).

%%% BT-4835: a wrapped exception's own (raise-site) frames win over the catch stack.
raw_trace_prefers_the_exceptions_own_frames_test() ->
    Raise = [{maps, get, 2, [{file, "maps.erl"}, {line, 1}]}],
    Catch = [{beamtalk_script_harness, dispatch, 4, []}],
    Exc = (beamtalk_exception_handler:wrap(beamtalk_error:new(type_error, 'Object')))#{
        raw_stacktrace => Raise
    },
    Out = iolist_to_binary(beamtalk_script_harness:raw_trace(#{raw_mfa => true}, Exc, Catch)),
    ?assertNotEqual(nomatch, binary:match(Out, <<"[maps:get/2]">>)),
    ?assertEqual(nomatch, binary:match(Out, <<"dispatch/4">>)).

%%% ============================================================================
%%% entry_args/1 — program arguments are Strings, not Binaries (BT-6569)
%%% ============================================================================

entry_args_test_() ->
    [
        ?_assertEqual(
            [[{beamtalk_string, <<"a">>}, {beamtalk_string, <<"caf", 16#C3, 16#A9>>}]],
            beamtalk_script_harness:entry_args([[<<"a">>, <<"caf", 16#C3, 16#A9>>]])
        ),
        ?_assertEqual(
            'String',
            beamtalk_primitive:class_of(
                hd(hd(beamtalk_script_harness:entry_args([[<<"a">>]])))
            )
        ),
        ?_assertEqual([[]], beamtalk_script_harness:entry_args([[]])),
        ?_assertEqual([], beamtalk_script_harness:entry_args([])),
        ?_test(
            ?assertBtError(
                invalid_argument,
                'Program',
                beamtalk_script_harness:entry_args([[<<255, 254>>]])
            )
        )
    ].

%% BT-7407: `class main: path :: String` gets a List.
an_entry_that_is_not_declared_a_list_is_told_test_() ->
    Warning = fun(Type) ->
        with_entry_type(Type, fun() ->
            beamtalk_script_harness:declared_not_a_list('Bt7407Entry', 'main:', [[<<"a">>]])
        end)
    end,
    [
        ?_assertEqual(
            <<
                "`main:` gets a List of Strings, the arguments of the program, but its parameter is "
                "declared String. Declare it as List(String)."
            >>,
            Warning('String')
        ),
        ?_assertMatch(
            {_, _},
            binary:match(Warning({generic, 'Dictionary', ['String', 'String']}), <<"Dictionary">>)
        ),
        [?_assertEqual(none, Warning(T)) || T <- [none, 'List', {generic, 'List', ['String']}]],
        ?_assertEqual(none, beamtalk_script_harness:declared_not_a_list('Bt7407No', 'main:', [[]])),
        ?_assertEqual(none, beamtalk_script_harness:declared_not_a_list('Bt7407No', run, []))
    ].

with_entry_type(Type, Fun) ->
    Meta = #{class_method_info => #{'main:' => #{param_types => [Type]}}},
    meck:new(beamtalk_class_metadata, [passthrough]),
    try
        meck:expect(beamtalk_class_metadata, lookup_module, fun(_) -> {ok, bt7407_entry} end),
        meck:expect(beamtalk_class_metadata, read_meta, fun(_) -> {ok, Meta} end),
        Fun()
    after
        meck:unload(beamtalk_class_metadata)
    end.

%% BT-7406: the throw of a `Program exit:` is found in what wraps it, and the reports about
%% the processes that it ends are dropped, and no others.
exit_status_in_finds_the_wrapped_exit_test() ->
    Exit = {beamtalk_script_exit, 6},
    ?assertEqual({ok, 6}, beamtalk_script_harness:exit_status_in({shutdown, [a, #{r => Exit}]})),
    ?assertEqual({ok, 6}, beamtalk_script_harness:exit_status_in([a | Exit])),
    ?assertEqual(none, beamtalk_script_harness:exit_status_in({beamtalk_script_exit, 999})),
    ?assertEqual(none, beamtalk_script_harness:exit_status_in({shutdown, [a, #{r => b}]})).

request_stop_after_start_drops_only_the_reports_of_the_exit_test() ->
    Event = fun(Reason) ->
        #{level => error, meta => #{}, msg => {report, #{label => crash, reason => Reason}}}
    end,
    try
        ok = beamtalk_script_harness:request_stop_after_start(6),
        ?assertEqual({ok, 6}, beamtalk_script_harness:stop_requested()),
        #{filters := Filters} = logger:get_primary_config(),
        [{Filter, Extra}] = [F || {beamtalk_program_exit, F} <- Filters],
        ?assertEqual(stop, Filter(Event({throw, {beamtalk_script_exit, 6}}), Extra)),
        ?assertEqual(ignore, Filter(Event(badarg), Extra)),
        %% An actor's `initialize` logs its text, with the reason beside it.
        Logged = #{
            level => error,
            meta => #{reason => {throw, {beamtalk_script_exit, 6}}},
            msg => {string, <<"text">>}
        },
        ?assertEqual(stop, Filter(Logged, Extra))
    after
        beamtalk_script_harness:clear_stop_requested()
    end.
