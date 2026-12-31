%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_timer_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
EUnit tests for beamtalk_timer module.

Tests class methods (after:do:, every:do:, send:to:after:, send:to:every:,
sleep:), instance methods
(cancel, isActive, printString), the ack-based cancel protocol,
FFI shims (after/2, every/2, sleep/1), and error paths.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%%% ============================================================================
%%% Helpers
%%% ============================================================================

-doc """
Block until the given process exits or the timeout (ms) elapses.
Fails the test if the process does not exit within Timeout ms.
""".
wait_for_exit(Pid, Timeout) ->
    MRef = erlang:monitor(process, Pid),
    receive
        {'DOWN', MRef, process, Pid, _Reason} -> ok
    after Timeout ->
        erlang:demonitor(MRef, [flush]),
        ?assert(false, "process did not exit within timeout")
    end.

%%% ============================================================================
%%% after:do: — construction
%%% ============================================================================

after_do_returns_timer_map_test() ->
    T = beamtalk_timer:'after'(10000, fun() -> ok end),
    ?assertEqual('Timer', maps:get('$beamtalk_class', T)),
    ?assert(is_pid(maps:get(pid, T))),
    beamtalk_timer:cancel(T).

after_do_process_is_alive_test() ->
    T = beamtalk_timer:'after'(10000, fun() -> ok end),
    ?assert(erlang:is_process_alive(maps:get(pid, T))),
    beamtalk_timer:cancel(T).

after_do_zero_delay_test() ->
    %% Zero-delay timers are valid (fires immediately)
    T = beamtalk_timer:'after'(0, fun() -> ok end),
    ?assertEqual('Timer', maps:get('$beamtalk_class', T)).

after_do_negative_delay_test() ->
    ?assertBtError(type_error, beamtalk_timer:'after'(-1, fun() -> ok end)).

%% BT-6388: a delay above the receive-after limit is rejected before spawning
%% (it used to crash the linked timer process with `timeout_value`).
after_do_delay_too_large_test() ->
    Self = self(),
    ?assertBtError(type_error, beamtalk_timer:'after'(4294967296, fun() -> ok end)),
    ?assertBtError(
        type_error,
        beamtalk_timer:'after'(beamtalk_duration:days(60), fun() -> ok end)
    ),
    ?assert(is_process_alive(Self)).

after_do_max_delay_test() ->
    T = beamtalk_timer:'after'(4294967295, fun() -> ok end),
    ?assertEqual('Timer', maps:get('$beamtalk_class', T)),
    ?assert(beamtalk_timer:cancel(T)).

every_do_interval_too_large_test() ->
    ?assertBtError(type_error, beamtalk_timer:every(4294967296, fun() -> ok end)),
    ?assert(is_process_alive(self())).

every_do_max_interval_test() ->
    T = beamtalk_timer:every(4294967295, fun() -> ok end),
    ?assertEqual('Timer', maps:get('$beamtalk_class', T)),
    ?assert(beamtalk_timer:cancel(T)).

after_do_non_integer_delay_test() ->
    ?assertBtError(type_error, beamtalk_timer:'after'(1.5, fun() -> ok end)).

after_do_non_block_test() ->
    ?assertBtError(type_error, beamtalk_timer:'after'(100, not_a_fun)).

%%% ============================================================================
%%% every:do: — construction
%%% ============================================================================

every_do_returns_timer_map_test() ->
    T = beamtalk_timer:every(10000, fun() -> ok end),
    ?assertEqual('Timer', maps:get('$beamtalk_class', T)),
    ?assert(is_pid(maps:get(pid, T))),
    beamtalk_timer:cancel(T).

every_do_zero_delay_test() ->
    %% Zero interval is invalid (must be positive)
    ?assertBtError(type_error, beamtalk_timer:every(0, fun() -> ok end)).

every_do_negative_delay_test() ->
    ?assertBtError(type_error, beamtalk_timer:every(-10, fun() -> ok end)).

every_do_non_integer_delay_test() ->
    ?assertBtError(type_error, beamtalk_timer:every(1.0, fun() -> ok end)).

%%% ============================================================================
%%% sleep:
%%% ============================================================================

sleep_returns_nil_test() ->
    %% sleep: the code under test is the sleep itself
    ?assertEqual(nil, beamtalk_timer:sleep(1)).

sleep_zero_test() ->
    %% sleep: the code under test is the sleep itself
    ?assertEqual(nil, beamtalk_timer:sleep(0)).

sleep_negative_test() ->
    %% sleep: the code under test is the sleep itself
    ?assertBtError(type_error, beamtalk_timer:sleep(-1)).

sleep_non_integer_test() ->
    %% sleep: the code under test is the sleep itself
    ?assertBtError(type_error, beamtalk_timer:sleep(<<"500">>)).

%%% ============================================================================
%%% cancel/1 — ack-based protocol
%%% ============================================================================

cancel_pending_timer_returns_true_test() ->
    T = beamtalk_timer:'after'(10000, fun() -> ok end),
    ?assert(beamtalk_timer:cancel(T)).

cancel_already_cancelled_returns_false_test() ->
    T = beamtalk_timer:'after'(10000, fun() -> ok end),
    beamtalk_timer:cancel(T),
    ?assertNot(beamtalk_timer:cancel(T)).

cancel_fired_timer_returns_false_test() ->
    T = beamtalk_timer:'after'(10, fun() -> ok end),
    wait_for_exit(maps:get(pid, T), 1000),
    ?assertNot(beamtalk_timer:cancel(T)).

cancel_repeating_timer_returns_true_test() ->
    T = beamtalk_timer:every(10000, fun() -> ok end),
    ?assert(beamtalk_timer:cancel(T)).

cancel_is_deterministic_test() ->
    %% cancel/1 must only return true when it confirmed the process received
    %% the cancel message before the block ran (ack protocol).
    %% After cancel returns true, the process must be dead.
    T = beamtalk_timer:'after'(10000, fun() -> ok end),
    Result = beamtalk_timer:cancel(T),
    ?assert(Result),
    %% Process has confirmed cancel — must be dead now
    ?assertNot(erlang:is_process_alive(maps:get(pid, T))).

%%% ============================================================================
%%% isActive/1
%%% ============================================================================

is_active_pending_test() ->
    T = beamtalk_timer:'after'(10000, fun() -> ok end),
    ?assert(beamtalk_timer:'isActive'(T)),
    beamtalk_timer:cancel(T).

is_active_after_cancel_test() ->
    T = beamtalk_timer:'after'(10000, fun() -> ok end),
    beamtalk_timer:cancel(T),
    ?assertNot(beamtalk_timer:'isActive'(T)).

is_active_after_fired_test() ->
    T = beamtalk_timer:'after'(10, fun() -> ok end),
    wait_for_exit(maps:get(pid, T), 1000),
    ?assertNot(beamtalk_timer:'isActive'(T)).

is_active_repeating_stays_active_test() ->
    Self = self(),
    T = beamtalk_timer:every(20, fun() -> Self ! tick end),
    %% Let the timer fire several times: a repeating timer stays active.
    [
        ?awaitMessage(tick, 2000)
     || _ <- [1, 2, 3]
    ],
    ?assert(beamtalk_timer:'isActive'(T)),
    beamtalk_timer:cancel(T).

%%% ============================================================================
%%% printString/1
%%% ============================================================================

print_string_active_test() ->
    T = beamtalk_timer:'after'(10000, fun() -> ok end),
    ?assertEqual({beamtalk_string, <<"Timer(active)">>}, beamtalk_timer:'printString'(T)),
    beamtalk_timer:cancel(T).

print_string_inactive_test() ->
    T = beamtalk_timer:'after'(10000, fun() -> ok end),
    beamtalk_timer:cancel(T),
    ?assertEqual({beamtalk_string, <<"Timer(inactive)">>}, beamtalk_timer:'printString'(T)).

%%% ============================================================================
%%% FFI shims
%%% ============================================================================

ffi_shim_after_returns_timer_test() ->
    T = beamtalk_timer:'after'(10000, fun() -> ok end),
    ?assertEqual('Timer', maps:get('$beamtalk_class', T)),
    beamtalk_timer:cancel(T).

ffi_shim_every_returns_timer_test() ->
    T = beamtalk_timer:every(10000, fun() -> ok end),
    ?assertEqual('Timer', maps:get('$beamtalk_class', T)),
    beamtalk_timer:cancel(T).

%%% ============================================================================
%%% spawn_link — automatic cleanup on caller death
%%% ============================================================================

after_timer_dies_when_caller_dies_test() ->
    %% Spawn a wrapper process that creates a timer, then exits.
    %% The timer should die because it's linked to the wrapper.
    Parent = self(),
    Wrapper = spawn(fun() ->
        T = beamtalk_timer:'after'(10000, fun() -> ok end),
        Parent ! {timer, T},
        %% Exit abnormally — the link propagates this to the timer
        exit(shutdown)
    end),
    T =
        begin
            ?awaitMessage({timer, Timer}, 1000),
            Timer
        end,
    wait_for_exit(Wrapper, 1000),
    wait_for_exit(maps:get(pid, T), 1000).

every_timer_dies_when_caller_dies_test() ->
    Parent = self(),
    Wrapper = spawn(fun() ->
        T = beamtalk_timer:every(10000, fun() -> ok end),
        Parent ! {timer, T},
        exit(shutdown)
    end),
    T =
        begin
            ?awaitMessage({timer, Timer}, 1000),
            Timer
        end,
    wait_for_exit(Wrapper, 1000),
    wait_for_exit(maps:get(pid, T), 1000).

%%% ============================================================================
%%% cancel/1 while the block runs (BT-7029)
%%% ============================================================================

%% A block that reports the process it runs in, then waits to be released.
gated_block(Test) ->
    fun() ->
        Test ! {running, self()},
        receive
            release -> Test ! finished
        end
    end.

cancel_during_a_tick_stops_further_ticks_test() ->
    T = beamtalk_timer:every(1, gated_block(self())),
    ?awaitMessage({running, Runner}, 1000),
    ?assert(beamtalk_timer:cancel(T)),
    ?assertNot(beamtalk_timer:'isActive'(T)),
    ?assertNot(beamtalk_timer:cancel(T)),
    Runner ! release,
    ?awaitMessage(finished, 1000),
    wait_for_exit(maps:get(pid, T), 1000),
    wait_for_exit(Runner, 1000).

cancel_during_a_one_shot_block_returns_false_test() ->
    T = beamtalk_timer:'after'(1, gated_block(self())),
    ?awaitMessage({running, Runner}, 1000),
    ?assertNot(beamtalk_timer:cancel(T)),
    ?assert(beamtalk_timer:'isActive'(T)),
    Runner ! release,
    ?awaitMessage(finished, 1000),
    wait_for_exit(maps:get(pid, T), 1000).

cancel_of_a_held_up_timer_answers_what_happens_test() ->
    T = beamtalk_timer:'after'(60000, fun() -> ok end),
    Pid = maps:get(pid, T),
    true = erlang:suspend_process(Pid),
    Test = self(),
    _ = spawn_link(fun() -> Test ! {answer, beamtalk_timer:cancel(T)} end),
    beamtalk_test_wait:until(fun() ->
        process_info(Pid, message_queue_len) =:= {message_queue_len, 1}
    end),
    true = erlang:resume_process(Pid),
    ?awaitMessage({answer, true}, 1000),
    wait_for_exit(Pid, 1000).

cancel_between_ticks_ends_the_block_process_test() ->
    Test = self(),
    T = beamtalk_timer:every(100, fun() -> Test ! {tick_in, self()} end),
    ?awaitMessage({tick_in, Runner}, 1000),
    %% It monitors the timer once it waits for the next tick.
    beamtalk_test_wait:until(fun() ->
        process_info(Runner, monitors) =:= {monitors, [{process, maps:get(pid, T)}]}
    end),
    ?assert(beamtalk_timer:cancel(T)),
    wait_for_exit(Runner, 1000).

a_fired_one_shot_leaves_no_process_test() ->
    Test = self(),
    T = beamtalk_timer:'after'(1, fun() -> Test ! {ran_in, self()} end),
    ?awaitMessage({ran_in, Runner}, 1000),
    wait_for_exit(maps:get(pid, T), 1000),
    wait_for_exit(Runner, 1000).

a_block_can_cancel_its_own_timer_test() ->
    Test = self(),
    Block = fun() ->
        receive
            {timer, T} -> Test ! {cancelled, beamtalk_timer:cancel(T)}
        end
    end,
    T = beamtalk_timer:every(1, Block),
    beamtalk_test_wait:until(fun() ->
        process_info(maps:get(pid, T), links) =/= {links, [self()]}
    end),
    {links, Links} = process_info(maps:get(pid, T), links),
    [Runner] = Links -- [self()],
    Runner ! {timer, T},
    ?awaitMessage({cancelled, true}, 1000),
    wait_for_exit(maps:get(pid, T), 1000).

every_tick_runs_in_the_same_process_test() ->
    Test = self(),
    T = beamtalk_timer:every(1, fun() -> Test ! {tick_in, self()} end),
    ?awaitMessage({tick_in, First}, 1000),
    ?awaitMessage({tick_in, Second}, 1000),
    ?assertEqual(First, Second),
    beamtalk_timer:cancel(T).

a_running_block_dies_with_the_caller_test() ->
    Test = self(),
    Wrapper = spawn(fun() ->
        _ = beamtalk_timer:'after'(1, gated_block(Test)),
        receive
            stop -> exit(shutdown)
        end
    end),
    ?awaitMessage({running, Runner}, 1000),
    Wrapper ! stop,
    wait_for_exit(Runner, 1000).

%%% ============================================================================
%%% A block that fails is logged (BT-7290)
%%% ============================================================================

-define(RELOADED, beamtalk_timer_tests_reloaded).

%% Load version `N` of a module with a block, as a reload of its class does. The
%% third load drops the code of the first version.
load_version(N) ->
    ok = beamtalk_test_module:load(
        ?RELOADED,
        io_lib:format(
            "-module(~ts).~n-export([block/1, run/1]).~n"
            "run(Test) -> (block(Test))(), ok.~n"
            "block(Test) -> fun() -> Test ! {running, ~b, self()}, "
            "receive release -> Test ! {finished, ~b} end end.~n",
            [?RELOADED, N, N]
        )
    ).

reload_until_purged() ->
    lists:foreach(fun load_version/1, [2, 3]).

%% The next logged event whose text has `Text` in it.
await_log(Text) ->
    beamtalk_test_log:await(
        fun(Event) -> string:find(log_text(Event), Text) =/= nomatch end, 1000
    ).

log_text(#{msg := {report, _}}) -> "";
log_text(#{msg := {string, Text}}) -> unicode:characters_to_list(Text);
log_text(#{msg := {Format, Args}}) -> lists:flatten(io_lib:format(Format, Args)).

%% How often the errors with this reason had happened when each was logged.
logged_failures(Events, Reason) ->
    [N || #{meta := #{error := R, failures := N}} <- Events, R =:= Reason].

after_do_logs_the_error_of_its_block_test() ->
    beamtalk_test_log:with_capture(fun() ->
        T = beamtalk_timer:'after'(1, fun() -> error(some_reason) end),
        {ok, #{level := Level, meta := Meta} = Event} = await_log("after:do:"),
        ?assertEqual(warning, Level),
        ?assertMatch(
            #{
                error_class := error,
                error := some_reason,
                stacktrace := [{?MODULE, _, _, _} | _],
                domain := [beamtalk, stdlib]
            },
            Meta
        ),
        ?assertNotEqual(nomatch, string:find(log_text(Event), "some_reason")),
        wait_for_exit(maps:get(pid, T), 1000)
    end).

every_do_logs_an_error_and_goes_on_test() ->
    Test = self(),
    beamtalk_test_log:with_capture(fun() ->
        T = beamtalk_timer:every(1, fun() ->
            Test ! {tick_in, self()},
            throw(some_reason)
        end),
        {ok, #{meta := Meta}} = await_log("every:do:"),
        ?assertMatch(#{error_class := throw, error := some_reason, failures := 1}, Meta),
        [?awaitMessage({tick_in, _}, 1000) || _ <- lists:seq(1, 3)],
        ?assert(beamtalk_timer:'isActive'(T)),
        ?assert(beamtalk_timer:cancel(T))
    end).

%% The 21st tick starts after the 20th was logged or not.
every_do_does_not_flood_the_log_test() ->
    Test = self(),
    beamtalk_test_log:with_capture(fun() ->
        T = beamtalk_timer:every(1, fun() ->
            Tick = get_tick(),
            Tick =:= 21 andalso hold(Test),
            error(some_reason)
        end),
        ?awaitMessage({held, Runner}, 4000),
        Events = beamtalk_test_log:drain(),
        ?assertEqual([1, 2, 4, 8, 16], logged_failures(Events, some_reason)),
        ?assertNotEqual(
            nomatch, string:find(log_text(lists:last(Events)), "16 times so far")
        ),
        ?assert(beamtalk_timer:cancel(T)),
        Runner ! release,
        wait_for_exit(maps:get(pid, T), 1000)
    end).

%% A different error is not hidden by those before it.
every_do_logs_a_new_error_at_once_test() ->
    Test = self(),
    beamtalk_test_log:with_capture(fun() ->
        T = beamtalk_timer:every(1, fun() ->
            case get_tick() of
                Tick when Tick < 7 ->
                    error(old_reason);
                7 ->
                    error(new_reason);
                _ ->
                    hold(Test)
            end
        end),
        ?awaitMessage({held, Runner}, 4000),
        Events = beamtalk_test_log:drain(),
        ?assertEqual([1, 2, 4], logged_failures(Events, old_reason)),
        ?assertEqual([1], logged_failures(Events, new_reason)),
        ?assert(beamtalk_timer:cancel(T)),
        Runner ! release,
        wait_for_exit(maps:get(pid, T), 1000)
    end).

%% The number of this tick: every tick runs in the same process.
get_tick() ->
    Tick =
        case get(tick) of
            undefined -> 1;
            N -> N + 1
        end,
    put(tick, Tick),
    Tick.

%% Stop at this tick until the test has looked at the log.
hold(Test) ->
    Test ! {held, self()},
    gated_wait().

gated_wait() ->
    receive
        release -> ok
    end.

an_error_with_a_secret_is_redacted_test() ->
    ok = beamtalk_actor_redaction:install_crash_report_filter(),
    ok = beamtalk_test_class:ensure_fixture_loaded('SecretApiKey', 'bt@secret_api_key'),
    Marker = "timer-secret-marker",
    Key = 'bt@secret_api_key':'new'(#{
        owner => {beamtalk_string, <<"ann">>}, key => {beamtalk_string, list_to_binary(Marker)}
    }),
    beamtalk_test_log:with_capture(fun() ->
        _ = beamtalk_timer:'after'(1, fun() -> error({refused, Key}) end),
        {ok, #{meta := Meta} = Event} = await_log("after:do:"),
        ?assertNotEqual(nomatch, string:find(log_text(Event), "refused")),
        ?assertEqual(nomatch, string:find(log_text(Event), Marker)),
        ?assertEqual(nomatch, string:find(io_lib:format("~tp", [Meta]), Marker))
    end).

%% A purge does not end a timer that waits, since holding a block is not running it. The
%% call of the block fails.
a_block_purged_while_the_timer_waits_is_logged_test_() ->
    [
        {atom_to_list(Kind), fun() -> purged_while_waiting(Kind, Load, Text) end}
     || {Kind, Load, Text} <- [
            {'after', fun reload_until_purged/0, "after:do:"},
            {every, fun reload_until_purged/0, "every:do:"},
            {'after', fun() -> beamtalk_test_module:unload(?RELOADED) end, "after:do:"}
        ]
    ].

purged_while_waiting(Kind, Load, Selector) ->
    load_version(1),
    Test = self(),
    try
        beamtalk_test_log:with_capture(fun() ->
            %% Hold the timer, so that the loads are done before it fires.
            T = beamtalk_timer:Kind(1000, ?RELOADED:block(Test)),
            Pid = maps:get(pid, T),
            Load(),
            ?assert(is_process_alive(Pid)),
            {ok, #{meta := Meta} = Event} = beamtalk_test_log:await(
                fun(E) -> string:find(log_text(E), Selector) =/= nomatch end, 3000
            ),
            Text = log_text(Event),
            %% The name was read before the code was gone.
            ?assertNotEqual(nomatch, string:find(Text, "beamtalk_timer_tests_reloaded")),
            ?assertNotEqual(nomatch, string:find(Text, "block/1")),
            ?assertNotEqual(nomatch, string:find(Text, "no longer loaded")),
            ?assertNotEqual(nomatch, string:find(Text, "a new block uses the current code")),
            ?assertMatch(#{error_class := error, stacktrace := [_ | _]}, Meta),
            ?assertEqual(Kind =:= every, beamtalk_timer:cancel(T))
        end)
    after
        beamtalk_test_module:unload(?RELOADED)
    end.

%% An actor can keep a block, and set a timer with it after the code is gone. The VM has
%% no name for such a block, and the caller has to survive the error.
a_block_purged_before_the_timer_is_set_is_logged_test_() ->
    [
        {atom_to_list(Kind) ++ ", " ++ Case, fun() -> purged_before(Kind, Load) end}
     || Kind <- ['after', every],
        {Case, Load} <- [
            {"class loaded again", fun reload_until_purged/0},
            {"class removed", fun() -> beamtalk_test_module:unload(?RELOADED) end}
        ]
    ].

purged_before(Kind, Load) ->
    load_version(1),
    Test = self(),
    Block = ?RELOADED:block(Test),
    Load(),
    try
        beamtalk_test_log:with_capture(fun() ->
            {Caller, CallerRef} = spawn_monitor(fun() ->
                Test ! {timer, beamtalk_timer:Kind(1, Block)},
                gated_wait()
            end),
            ?awaitMessage({timer, #{pid := Pid} = T}, 1000),
            {ok, Event} = await_log(atom_to_list(Kind) ++ ":do:"),
            Text = log_text(Event),
            ?assertNotEqual(nomatch, string:find(Text, "a block of beamtalk_timer_tests_reloaded")),
            ?assertNotEqual(nomatch, string:find(Text, "no longer loaded")),
            case Kind of
                every -> ?assert(beamtalk_timer:cancel(T));
                'after' -> ok
            end,
            wait_for_exit(Pid, 1000),
            Caller ! release,
            ?awaitMessage({'DOWN', CallerRef, process, Caller, normal}, 1000)
        end)
    after
        beamtalk_test_module:unload(?RELOADED)
    end.

%% A native function can throw or exit with a value, which is a tagged map as an exception is.
every_do_goes_on_after_a_thrown_value_test_() ->
    [
        {atom_to_list(Class), fun() ->
            Test = self(),
            T = beamtalk_timer:every(1, fun() ->
                Test ! {tick_of, Class},
                erlang:raise(Class, beamtalk_duration:milliseconds(5), [])
            end),
            [?awaitMessage({tick_of, Class}, 1000) || _ <- lists:seq(1, 5)],
            ?assert(beamtalk_timer:cancel(T))
        end}
     || Class <- [throw, exit, error]
    ].

%% The timer's block is fine, but it calls another one whose code is gone. To set the
%% timer again would not help.
a_stale_block_called_by_the_block_is_told_apart_test() ->
    load_version(1),
    Handler = ?RELOADED:block(self()),
    reload_until_purged(),
    try
        beamtalk_test_log:with_capture(fun() ->
            _ = beamtalk_timer:'after'(1, fun() -> Handler() end),
            {ok, Event} = await_log("after:do:"),
            Text = log_text(Event),
            ?assertNotEqual(nomatch, string:find(Text, "a block that it called")),
            ?assertNotEqual(nomatch, string:find(Text, "Make that block again")),
            ?assertEqual(nomatch, string:find(Text, "et the timer again"))
        end)
    after
        beamtalk_test_module:unload(?RELOADED)
    end.

%% The block's own class is current, but it runs a method of one that is loaded again.
a_block_killed_in_a_method_of_another_class_is_logged_test() ->
    load_version(1),
    Test = self(),
    try
        beamtalk_test_log:with_capture(fun() ->
            Caller = spawn(fun() ->
                _ = beamtalk_timer:every(1, fun() -> ?RELOADED:run(Test) end),
                gated_wait()
            end),
            ?awaitMessage({running, 1, _Runner}, 1000),
            reload_until_purged(),
            {ok, Event} = await_log("was ended"),
            Text = log_text(Event),
            ?assertNotEqual(
                nomatch, string:find(Text, "runs a method of a class that was loaded again")
            ),
            ?assertNotEqual(nomatch, string:find(Text, "Set the timer again")),
            wait_for_exit(Caller, 1000)
        end)
    after
        beamtalk_test_module:unload(?RELOADED)
    end.

%% A purge kills a process that runs the block, and its `try` does not see that.
a_block_killed_by_a_purge_is_logged_test() ->
    load_version(1),
    Test = self(),
    try
        beamtalk_test_log:with_capture(fun() ->
            {Caller, CallerRef} = spawn_monitor(fun() ->
                Test ! {timer, beamtalk_timer:every(1, ?RELOADED:block(Test))},
                gated_wait()
            end),
            ?awaitMessage({timer, T}, 1000),
            ?awaitMessage({running, 1, Runner}, 1000),
            reload_until_purged(),
            {ok, #{level := Level, meta := Meta} = Event} = await_log("was ended"),
            ?assertEqual(warning, Level),
            ?assertMatch(#{exit_reason := killed, block_pid := Runner}, Meta),
            Text = log_text(Event),
            ?assertNotEqual(nomatch, string:find(Text, "every:do:")),
            ?assertNotEqual(nomatch, string:find(Text, "its class was loaded again")),
            ?assertNotEqual(nomatch, string:find(Text, "Set the timer again")),
            %% The link to the caller works as before.
            wait_for_exit(maps:get(pid, T), 1000),
            ?awaitMessage({'DOWN', CallerRef, process, Caller, killed}, 1000)
        end)
    after
        beamtalk_test_module:unload(?RELOADED)
    end.

%% One reload keeps the old version, so the block goes on.
a_block_runs_after_one_reload_test() ->
    load_version(1),
    try
        T = beamtalk_timer:'after'(50, ?RELOADED:block(self())),
        load_version(2),
        ?awaitMessage({running, 1, Runner}, 1000),
        Runner ! release,
        ?awaitMessage({finished, 1}, 1000),
        wait_for_exit(maps:get(pid, T), 1000)
    after
        beamtalk_test_module:unload(?RELOADED)
    end.

a_block_process_ended_from_outside_is_logged_test() ->
    Test = self(),
    beamtalk_test_log:with_capture(fun() ->
        Caller = spawn(fun() ->
            _ = beamtalk_timer:every(60000, fun() -> ok end),
            _ = beamtalk_timer:every(1, gated_block(Test)),
            gated_wait()
        end),
        ?awaitMessage({running, Runner}, 1000),
        exit(Runner, helper_crashed),
        {ok, Event} = await_log("was ended"),
        ?assertNotEqual(nomatch, string:find(log_text(Event), "helper_crashed")),
        wait_for_exit(Caller, 1000)
    end).

%% The caller is no actor, as a script or an evaluation in the REPL: its timer stays
%% (BT-7402; for an actor see stdlib/test/timer_ends_with_actor_test.bt).
a_timer_goes_on_after_a_normal_exit_of_the_caller_test() ->
    Test = self(),
    Caller = spawn(fun() ->
        T = beamtalk_timer:every(1, fun() -> Test ! {tick_in, self()} end),
        Test ! {timer, T}
    end),
    ?awaitMessage({timer, T}, 1000),
    wait_for_exit(Caller, 1000),
    [?awaitMessage({tick_in, _}, 1000) || _ <- lists:seq(1, 20)],
    ?assert(beamtalk_timer:cancel(T)).

%%% ============================================================================
%%% send:to:after: / send:to:every: — message timers (BT-4048)
%%% ============================================================================

send_after_to_pid_delivers_message_test() ->
    T = beamtalk_timer:sendAfter({tick, 1}, self(), 10),
    ?assertMatch(#{'$beamtalk_class' := 'Timer', tref := _}, T),
    ?awaitMessage({tick, 1}, 1000),
    ?assertNot(beamtalk_timer:'isActive'(T)),
    ?assertNot(beamtalk_timer:cancel(T)).

send_after_to_actor_object_delivers_message_test() ->
    Obj = #beamtalk_object{class = 'Foo', class_mod = foo, pid = self()},
    _ = beamtalk_timer:'sendAfter'(tick, Obj, 5),
    ?awaitMessage(tick, 1000).

send_after_to_registered_name_test() ->
    Name = beamtalk_timer_tests_target,
    true = register(Name, self()),
    try
        Obj = #beamtalk_object{class = 'Foo', class_mod = foo, pid = {registered, Name}},
        _ = beamtalk_timer:sendAfter(tick, Obj, 5),
        ?awaitMessage(tick, 1000)
    after
        unregister(Name)
    end.

send_after_cancel_before_fire_test() ->
    T = beamtalk_timer:sendAfter(never, self(), 10000),
    ?assert(beamtalk_timer:'isActive'(T)),
    ?assertEqual({beamtalk_string, <<"Timer(active)">>}, beamtalk_timer:'printString'(T)),
    ?assert(beamtalk_timer:cancel(T)),
    ?assertNot(beamtalk_timer:'isActive'(T)),
    ?assertNot(beamtalk_timer:cancel(T)),
    %% sleep: proves the cancelled timer never delivers; the timer was set for 10 s, so 50 ms is ample
    receive
        never -> ?assert(false, "cancelled timer delivered")
    after 50 -> ok
    end.

send_after_dead_target_is_silent_test() ->
    Dead = spawn(fun() -> ok end),
    wait_for_exit(Dead, 1000),
    %% send_after/3 to a dead local pid cancels the timer at once.
    T = beamtalk_timer:sendAfter(tick, Dead, 10000),
    ?assertNot(beamtalk_timer:'isActive'(T)),
    ?assertNot(beamtalk_timer:cancel(T)).

%% A pid on another node (never connected): send_after/3 would raise badarg,
%% so the one-shot falls back to a cancellable process.
send_after_remote_pid_uses_process_test() ->
    Remote = fake_remote_pid(),
    T = beamtalk_timer:sendAfter(tick, Remote, 10000),
    ?assertMatch(#{'$beamtalk_class' := 'Timer', pid := _}, T),
    ?assert(beamtalk_timer:'isActive'(T)),
    ?assert(beamtalk_timer:cancel(T)),
    ?assertNot(beamtalk_timer:'isActive'(T)).

send_after_remote_registered_uses_process_test() ->
    Obj = #beamtalk_object{
        class = 'Foo', class_mod = foo, pid = {registered, bt4048_far, 'bt4048@nowhere'}
    },
    T = beamtalk_timer:sendAfter(tick, Obj, 10000),
    ?assert(beamtalk_timer:'isActive'(T)),
    ?assert(beamtalk_timer:cancel(T)).

send_after_remote_pid_fires_test() ->
    T = beamtalk_timer:sendAfter(tick, fake_remote_pid(), 1),
    wait_for_exit(maps:get(pid, T), 1000),
    ?assertNot(beamtalk_timer:cancel(T)).

send_after_delay_too_large_raises_test() ->
    ?assertBtError(type_error, beamtalk_timer:sendAfter(tick, self(), 4294967296)),
    ?assertBtError(type_error, beamtalk_timer:sendEvery(tick, self(), 4294967296)).

%% A repeating timer to a registered name stops when the named process dies,
%% so a restarted process under the same name does not inherit its ticks.
send_every_registered_name_stops_when_holder_dies_test() ->
    Name = bt4048_every_target,
    Holder = spawn(fun() ->
        receive
            stop -> ok
        end
    end),
    true = register(Name, Holder),
    Obj = #beamtalk_object{class = 'Foo', class_mod = foo, pid = {registered, Name}},
    T = beamtalk_timer:sendEvery(tick, Obj, 10),
    Holder ! stop,
    wait_for_exit(maps:get(pid, T), 1000).

send_every_unregistered_name_stops_test() ->
    Obj = #beamtalk_object{class = 'Foo', class_mod = foo, pid = {registered, bt4048_nobody}},
    T = beamtalk_timer:sendEvery(tick, Obj, 10),
    wait_for_exit(maps:get(pid, T), 1000).

%% Steady delivery: a running timer keeps ticking, and never early.
%%
%% Despite its name, this is not the drift guard. Phase-keeping is pinned
%% without any timing by `next_deadline_test_` (each deadline is computed from
%% the previous deadline, never from "now"), and missed-tick handling by
%% `send_every_skips_missed_ticks_test`. The name is kept so existing flake
%% history and CI logs (BT-4249, #4734) still find it (BT-4382).
%%
%% Load-independent by construction (BT-4249). Counting ticks in a time
%% window cannot work: when the timer process is descheduled its missed ticks
%% are skipped by design, so a loaded runner legitimately delivers fewer (the
%% `N >= 8` bound failed on the macOS nightly for exactly that reason). What
%% holds under any load:
%%   1. liveness: each of the next ticks arrives within a generous timeout;
%%   2. never early: the loop's first deadline is at least `T0 + Ms` and
%%      deadlines strictly increase by whole periods, so the k-th received
%%      tick (1-based) cannot arrive before `T0 + k * Ms`. A burst or a loop
%%      that ignores its deadline fails this.
send_every_does_not_drift_test() ->
    Ms = 20,
    T0 = erlang:monotonic_time(millisecond),
    T = beamtalk_timer:sendEvery(tick, self(), Ms),
    Arrivals = [
        begin
            ?awaitMessage(tick),
            erlang:monotonic_time(millisecond)
        end
     || K <- lists:seq(1, 5)
    ],
    ?assert(beamtalk_timer:cancel(T)),
    flush_ticks(),
    lists:foreach(
        fun({K, At}) ->
            ?assert(
                At >= T0 + K * Ms,
                io_lib:format("tick ~p arrived ~p ms after start, before its ~p ms phase point", [
                    K, At - T0, K * Ms
                ])
            )
        end,
        lists:zip(lists:seq(1, 5), Arrivals)
    ).

%% Ticks missed while the timer process is descheduled are skipped, not
%% replayed as a burst.
%%
%% Synchronised on observable conditions, not guessed sleeps:
%%   1. the first tick proves the process is inside send_loop with a deadline;
%%   2. it is suspended until 10 of its deadlines have passed (asserted);
%%   3. the overdue tick it sends on resume proves it is running again;
%%   4. `status = waiting` proves it has finished sending and is blocked on
%%      its next deadline, so the mailbox now holds everything it sent.
%% The old burst-replay loop never reaches `waiting` until it has sent all
%% ~10 missed ticks, so the final count is 9+ there and at most 1 here (a
%% phase point may legitimately fall between resume and cancel).
send_every_skips_missed_ticks_test() ->
    Ms = 20,
    T = beamtalk_timer:sendEvery(tick, self(), Ms),
    Pid = maps:get(pid, T),
    ?awaitMessage(tick, 1000),
    true = erlang:suspend_process(Pid),
    MissedUntil = erlang:monotonic_time(millisecond) + 10 * Ms,
    wait_until(MissedUntil),
    ?assert(erlang:monotonic_time(millisecond) >= MissedUntil),
    %% Nothing can be sent while suspended; drop any tick sent before it.
    flush_ticks(),
    true = erlang:resume_process(Pid),
    ?awaitMessage(tick, 1000),
    wait_for_status(Pid, waiting, 5000),
    ?assert(beamtalk_timer:cancel(T)),
    ?assert(count_ticks(0) =< 1).

%% The skip arithmetic itself, with no timing involved.
next_deadline_test_() ->
    [
        %% sent on time or slightly late: the next phase point
        ?_assertEqual(120, beamtalk_timer:next_deadline(100, 100, 20)),
        ?_assertEqual(120, beamtalk_timer:next_deadline(100, 119, 20)),
        %% exactly one interval late: skip one
        ?_assertEqual(140, beamtalk_timer:next_deadline(100, 120, 20)),
        %% ten deadlines missed: jump to the first one after Now, keeping phase
        ?_assertEqual(320, beamtalk_timer:next_deadline(100, 305, 20)),
        ?_assertEqual(0, (beamtalk_timer:next_deadline(100, 305, 20) - 100) rem 20),
        %% Now before Next (clock read early): still one interval on
        ?_assertEqual(120, beamtalk_timer:next_deadline(100, 90, 20))
    ].

%% Block until the monotonic clock reaches Deadline (ms). This is the test's
%% precondition (deadlines must be missed), not a synchronisation guess.
wait_until(Deadline) ->
    case Deadline - erlang:monotonic_time(millisecond) of
        Left when Left > 0 ->
            receive
            after Left -> wait_until(Deadline)
            end;
        _ ->
            ok
    end.

%% Yield until Pid reports Status, failing after Timeout ms.
wait_for_status(Pid, Status, Timeout) ->
    wait_for_status(Pid, Status, erlang:monotonic_time(millisecond) + Timeout, poll).

wait_for_status(Pid, Status, Deadline, poll) ->
    case erlang:process_info(Pid, status) of
        {status, Status} ->
            ok;
        _ ->
            ?assert(erlang:monotonic_time(millisecond) < Deadline),
            erlang:yield(),
            wait_for_status(Pid, Status, Deadline, poll)
    end.

count_ticks(N) ->
    receive
        tick -> count_ticks(N + 1)
    after 0 -> N
    end.

fake_remote_pid() ->
    Node = atom_to_binary('bt4048@nowhere'),
    binary_to_term(
        <<131, 88, 119, (byte_size(Node)), Node/binary, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 1>>
    ).

send_after_unregistered_global_is_inert_test() ->
    Obj = #beamtalk_object{class = 'Foo', class_mod = foo, pid = {global, bt4048_nobody}},
    T = beamtalk_timer:sendAfter(tick, Obj, 1),
    ?assertNot(beamtalk_timer:'isActive'(T)),
    ?assertNot(beamtalk_timer:cancel(T)).

send_after_bad_target_raises_test() ->
    ?assertBtError(type_error, beamtalk_timer:sendAfter(tick, 42, 10)).

send_after_negative_delay_raises_test() ->
    ?assertBtError(type_error, beamtalk_timer:sendAfter(tick, self(), -1)).

send_every_delivers_until_cancelled_test() ->
    T = beamtalk_timer:'sendEvery'(tick, self(), 10),
    ?assertMatch(#{'$beamtalk_class' := 'Timer', pid := _}, T),
    lists:foreach(
        fun(_) ->
            ?awaitMessage(tick, 1000)
        end,
        [1, 2, 3]
    ),
    ?assert(beamtalk_timer:'isActive'(T)),
    ?assert(beamtalk_timer:cancel(T)),
    ?assertNot(beamtalk_timer:'isActive'(T)),
    flush_ticks(),
    %% sleep: proves no tick arrives after cancel; flush_ticks/0 already drained any in flight
    receive
        tick -> ?assert(false, "tick after cancel")
    after 50 -> ok
    end.

send_every_stops_when_target_dies_test() ->
    Target = spawn(fun() ->
        receive
            stop -> ok
        end
    end),
    T = beamtalk_timer:sendEvery(tick, Target, 10),
    Target ! stop,
    wait_for_exit(maps:get(pid, T), 1000),
    ?assertNot(beamtalk_timer:'isActive'(T)).

send_every_zero_interval_raises_test() ->
    ?assertBtError(type_error, beamtalk_timer:sendEvery(tick, self(), 0)).

flush_ticks() ->
    receive
        tick -> flush_ticks()
    after 0 -> ok
    end.

%%% ============================================================================
%%% (self after: ms) message — what the runtime checks (ADR 0172)
%%% ============================================================================

%% This process stands in for an actor that handles a message.
in_actor(Fun) ->
    Self = #beamtalk_object{class = 'Watch', class_mod = ?MODULE, pid = self()},
    Old = beamtalk_actor_state:install(#{'$beamtalk_class' => 'Watch'}),
    try
        Fun(Self)
    after
        beamtalk_actor_state:uninstall(Old)
    end.

%% The compiler half is `the_refused_selectors_match_the_fixture` in
%% `actor_send_forms.rs`.
later_refuses_what_is_no_message_test() ->
    #{<<"refused">> := Refused, <<"allowed">> := Allowed} =
        beamtalk_test_corpus:load_json_fixture([
            "runtime",
            "apps",
            "beamtalk_runtime",
            "test",
            "fixtures",
            "later_send_refused_selectors.json"
        ]),
    in_actor(fun(Self) ->
        [
            begin
                {Selector, Args} = message(Name),
                ?assertBtError(
                    unsupported_operation, beamtalk_timer:later(Self, 60000, Selector, Args)
                ),
                ?assertBtError(
                    unsupported_operation,
                    beamtalk_timer:later(Self, 60000, 'perform:withArguments:', [Selector, Args])
                )
            end
         || Name <- Refused
        ],
        [
            begin
                {Selector, Args} = message(Name),
                Timer = beamtalk_timer:later(Self, 60000, Selector, Args),
                ?assert(beamtalk_timer:cancel(Timer))
            end
         || Name <- Allowed
        ]
    end).

%% The selector `Name` with as many arguments as it takes, each a symbol.
message(Name) ->
    Selector = binary_to_atom(Name),
    {Selector, lists:duplicate(beamtalk_class_builder:selector_arity(Selector), look)}.

later_checks_delay_name_and_arguments_test() ->
    in_actor(fun(Self) ->
        ?assertBtError(type_error, beamtalk_timer:later(Self, -1, look, [])),
        ?assertBtError(type_error, beamtalk_timer:later(Self, nil, look, [])),
        [
            ?assertBtError(type_error, beamtalk_timer:later(Self, 1, Selector, Args))
         || {Selector, Args} <- [
                {'perform:', [<<"look">>]},
                {'perform:withArguments:', [<<"look">>, []]},
                {'perform:withArguments:timeout:', [<<"look">>, [], 5]},
                {'perform:withArguments:', ['perform:', [<<"look">>]]},
                {'perform:withArguments:', [look, 1]},
                {'perform:withArguments:', ['perform:withArguments:', [look, 1]]}
            ]
        ],
        ?assertBtError(arity_mismatch, beamtalk_timer:later(Self, 1, 'perform:', ['look:'])),
        Timer = beamtalk_timer:later(
            Self, beamtalk_duration:seconds(60), 'perform:', [look]
        ),
        ?assert(beamtalk_timer:'isActive'(Timer)),
        ?assertEqual(
            {beamtalk_string, <<"Timer(active)">>}, beamtalk_timer:'printString'(Timer)
        ),
        ?assert(beamtalk_timer:cancel(Timer)),
        ?assertNot(beamtalk_timer:cancel(Timer))
    end).

later_says_what_delay_came_test() ->
    in_actor(fun(Self) ->
        ?assertBtErrorMatch(
            #beamtalk_error{
                kind = type_error,
                class = 'Actor',
                selector = 'after:',
                message =
                    {beamtalk_string,
                        <<"`after:` got -1. Delay must be an Integer or a Duration from 0 to 4294967295 ms.">>},
                hint =
                    {beamtalk_string,
                        <<"Delay must be an Integer or a Duration from 0 to 4294967295 ms">>}
            },
            beamtalk_timer:later(Self, -1, look, [])
        )
    end).

later_is_only_for_the_actor_itself_test() ->
    in_actor(fun(Self) ->
        Timer = beamtalk_timer:later(Self, 60000, look, []),
        Me = self(),
        %% A block of the actor that runs in another process, and its timer there.
        spawn_link(fun() ->
            ?assertBtError(
                unsupported_operation, beamtalk_timer:later(Self, 1, look, [])
            ),
            ?assertBtError(unsupported_operation, beamtalk_timer:cancel(Timer)),
            ?assertBtError(unsupported_operation, beamtalk_timer:'isActive'(Timer)),
            Me ! checked
        end),
        receive
            checked -> ok
        after 2000 -> error(not_checked)
        end,
        ?assert(beamtalk_timer:cancel(Timer))
    end),
    ?assertBtError(unsupported_operation, beamtalk_timer:afterOnlyForSelf(5)),
    ?assertBtError(
        unsupported_operation,
        beamtalk_timer:later(#beamtalk_object{class = 'Watch', pid = self()}, 1, look, [])
    ).
