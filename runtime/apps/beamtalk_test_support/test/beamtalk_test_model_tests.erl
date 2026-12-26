%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_test_model_tests).

%%% **DDD Context:** Runtime Context (test support)

-moduledoc """
Self-tests for `beamtalk_test_model` (BT-6423, ADR 0162 phase 1), run against the
trivial counter model `beamtalk_test_model_fixture`:

- the guard test: the fixed seeds generate the same command lists on every run, and
  a pinned generation catches a PropEr release that changes `pick/3`;
- `check/3` passes, fails with a saved counterexample, and skips when not enabled;
- `soak/3` is empty without `BT_MODEL_CASES`, runs both properties with it, and
  saves a counterexample.

These tests set `BT_MODEL_CASES` and `BT_MODEL_SEED` themselves and restore them,
so a nightly run that sets them for the model modules does not change what they do.
""".

-include_lib("eunit/include/eunit.hrl").

-define(FIXTURE, beamtalk_test_model_fixture).

%%% ---------------------------------------------------------------------
%%% Guard test
%%% ---------------------------------------------------------------------

seeds_are_fixed_test() ->
    Seeds = beamtalk_test_model:seeds(),
    ?assertEqual(100, length(Seeds)),
    ?assertEqual(100, length(lists:usort(Seeds))),
    ?assertEqual(Seeds, beamtalk_test_model:seeds()),
    %% Case I's seed depends on I alone.
    ?assertEqual({1972461013, 1585157669, 1197854325}, beamtalk_test_model:seed(50)),
    ?assertEqual(lists:nth(1, Seeds), beamtalk_test_model:seed(1)).

%% The guard of ADR 0162 decision 4: the same seeds generate the same command lists, in
%% any process and whatever `rand` held before.
same_seeds_generate_same_commands_test() ->
    First = beamtalk_test_model:generate(?FIXTURE, 30),
    _ = rand:seed(exsss, {7, 7, 7}),
    _ = [rand:uniform() || _ <- lists:seq(1, 10)],
    Second = beamtalk_test_model:generate(?FIXTURE, 30),
    {Pid, Ref} = spawn_monitor(fun() ->
        exit({generated, beamtalk_test_model:generate(?FIXTURE, 30)})
    end),
    Third =
        receive
            {'DOWN', Ref, process, Pid, {generated, Cmds}} -> Cmds
        after 5000 -> error(generation_timeout)
        end,
    ?assertEqual(First, Second),
    ?assertEqual(First, Third),
    %% A real sample, not thirty empty lists.
    ?assert(lists:any(fun(Cmds) -> length(Cmds) >= 5 end, First)),
    ok.

%% Pins what `pick/3` does today for one fixed seed and size. When a PropEr upgrade
%% changes it, this fails, and not a model: re-pin it (the model's pull-request
%% sequences change with it, ADR 0162 decision 4) or fall back to checked-in sequences.
pick_is_pinned_test() ->
    Commands = beamtalk_test_model:generate(?FIXTURE, 3),
    ?assertEqual(
        [
            [{set, {var, 1}, {call, ?FIXTURE, incr, []}}],
            [
                {set, {var, 1}, {call, ?FIXTURE, incr, []}},
                {set, {var, 2}, {call, ?FIXTURE, add, [1]}}
            ],
            []
        ],
        Commands
    ).

%%% ---------------------------------------------------------------------
%%% check/3
%%% ---------------------------------------------------------------------

check_test_() ->
    {foreach, fun fixture_setup/0, fun fixture_teardown/1, [
        fun check_passes/1,
        fun check_skips_when_not_enabled/1,
        fun check_reads_the_enabled_flag/1,
        fun check_fails_with_a_saved_counterexample/1,
        fun check_wraps_every_case_in_around_case/1,
        fun parts_run_each_case_once/1,
        fun check_rejects_a_non_sequential_kind/1
    ]}.

fixture_setup() ->
    ?FIXTURE:setup(),
    beamtalk_test_fs:tmp_dir("model").

fixture_teardown(Dir) ->
    ?FIXTURE:teardown(ok),
    beamtalk_test_fs:rm_rf(Dir).

check_passes(Dir) ->
    fun() ->
        ?assertEqual(
            ok, beamtalk_test_model:check(sequential, ?FIXTURE, opts(Dir, #{enabled => true}))
        ),
        ?assertEqual([], filelib:wildcard(filename:join(Dir, "*.term")))
    end.

check_skips_when_not_enabled(Dir) ->
    fun() ->
        %% Not enabled: skips even though the system under test is broken, and says so.
        ?FIXTURE:set_bug(true),
        Output = capture(fun() ->
            beamtalk_test_model:check(sequential, ?FIXTURE, opts(Dir, #{}))
        end),
        ?assertMatch({ok, _}, Output),
        {ok, Text} = Output,
        ?assertNotEqual(nomatch, string:find(Text, "SKIPPED")),
        ?assertEqual([], filelib:wildcard(filename:join(Dir, "*.term")))
    end.

check_reads_the_enabled_flag(Dir) ->
    fun() ->
        ?FIXTURE:set_enabled(true),
        ?assertEqual(ok, beamtalk_test_model:check(sequential, ?FIXTURE, opts(Dir, #{}))),
        %% Enabled and broken: the flag the model exports is what turns the run on.
        ?FIXTURE:set_bug(true),
        ?assertError(
            {model_failure, ?FIXTURE, sequential, _},
            beamtalk_test_model:check(sequential, ?FIXTURE, opts(Dir, #{}))
        )
    end.

check_fails_with_a_saved_counterexample(Dir) ->
    fun() ->
        ?FIXTURE:set_bug(true),
        Opts = opts(Dir, #{enabled => true, max_shrinks => 200}),
        {error, {model_failure, ?FIXTURE, sequential, Info}, Text} =
            capture_error(fun() -> beamtalk_test_model:check(sequential, ?FIXTURE, Opts) end),
        File = maps:get(file, Info),
        ?assertEqual(Dir, filename:dirname(File)),
        {ok, Terms} = file:consult(File),
        ?assertEqual(?FIXTURE, proplists:get_value(module, Terms)),
        ?assertEqual(sequential, proplists:get_value(kind, Terms)),
        ?assertEqual(100, proplists:get_value(cases, Terms)),
        ?assertEqual(maps:get(seed, Info), proplists:get_value(seed, Terms)),
        ?assertEqual(maps:get(case_index, Info), proplists:get_value(case_index, Terms)),
        ?assertEqual(true, proplists:get_value(shrunk, Terms)),
        Commands = proplists:get_value(commands, Terms),
        %% The bug needs a fourth increment: shrinking leaves about that.
        ?assert(length(Commands) =< 6),
        ?assert(length(Commands) >= 4),
        %% The saved sequence still fails, replayed on its own.
        ?FIXTURE:reset(),
        {_, _, Result} = proper_statem:run_commands(?FIXTURE, Commands),
        ?assertNotEqual(ok, Result),
        %% The counterexample is in the log, where ci-triage.yml reads it.
        ?assertNotEqual(nomatch, string:find(Text, "counterexample:")),
        ?assertNotEqual(nomatch, string:find(Text, "incr")),
        ?assertNotEqual(nomatch, string:find(Text, File))
    end.

check_wraps_every_case_in_around_case(Dir) ->
    fun() ->
        ?assertEqual(
            ok,
            beamtalk_test_model:check(
                sequential, ?FIXTURE, opts(Dir, #{enabled => true, cases => 7})
            )
        ),
        ?assertEqual(7, ?FIXTURE:cases_run())
    end.

%% Seven cases in three tests: seven runs, and a test runs only the cases of its own part.
parts_run_each_case_once(Dir) ->
    fun() ->
        ?FIXTURE:set_enabled(true),
        _ = [ok = Test() || {_, Test} <- beamtalk_test_model:sequential_parts(?FIXTURE, 7, 3)],
        ?assertEqual(7, ?FIXTURE:cases_run()),
        ?FIXTURE:set_bug(true),
        Failed = [
            begin
                Opts = opts(Dir, #{part => {Part, 3}, max_shrinks => 0}),
                {error, {model_failure, _, _, #{case_index := Index}}, _} =
                    capture_error(fun() ->
                        beamtalk_test_model:check(sequential, ?FIXTURE, Opts)
                    end),
                Index rem 3
            end
         || Part <- [1, 2, 3]
        ],
        ?assertEqual([1, 2, 0], Failed)
    end.

check_rejects_a_non_sequential_kind(Dir) ->
    fun() ->
        ?assertError(
            {unsupported_model_check, parallel, ?FIXTURE, _},
            beamtalk_test_model:check(parallel, ?FIXTURE, opts(Dir, #{enabled => true}))
        )
    end.

%% The unshrunk case is on disk before shrinking starts: with `max_shrinks => 0` the
%% saved file is the unshrunk one and says so.
unshrunk_case_is_saved_first_test() ->
    Dir = beamtalk_test_fs:tmp_dir("model"),
    ?FIXTURE:setup(),
    try
        ?FIXTURE:set_bug(true),
        Opts = opts(Dir, #{enabled => true, max_shrinks => 0}),
        {error, {model_failure, _, _, Info}, _} =
            capture_error(fun() -> beamtalk_test_model:check(sequential, ?FIXTURE, Opts) end),
        {ok, Terms} = file:consult(maps:get(file, Info)),
        ?assertEqual(false, proplists:get_value(shrunk, Terms)),
        ?assert(length(proplists:get_value(commands, Terms)) >= 4)
    after
        ?FIXTURE:teardown(ok),
        beamtalk_test_fs:rm_rf(Dir)
    end.

%%% ---------------------------------------------------------------------
%%% soak/3
%%% ---------------------------------------------------------------------

soak_is_empty_without_the_env_test() ->
    with_env([{"BT_MODEL_CASES", false}], fun() ->
        ?assertEqual([], beamtalk_test_model:soak(?FIXTURE, fun() -> ok end, fun(_) -> ok end))
    end).

%% EUnit gives each test in a group its own 5 s default: the raise is on each property.
soak_gives_each_property_its_own_timeout_test() ->
    with_env([{"BT_MODEL_CASES", "1"}, {"BT_MODEL_SEED", "1,2,3"}], fun() ->
        {setup, _, _, Tests} =
            beamtalk_test_model:soak(?FIXTURE, fun() -> ok end, fun(_) -> ok end),
        ?assertMatch(
            [{"sequential property", {timeout, _, _}}, {"parallel property", {timeout, _, _}}],
            Tests
        )
    end).

%% A model may give each property a module, and so a node, of its own.
soak_of_one_kind_has_that_property_alone_test() ->
    Soak = fun(Kinds) ->
        beamtalk_test_model:soak(Kinds, ?FIXTURE, fun() -> ok end, fun(_) -> ok end)
    end,
    with_env([{"BT_MODEL_CASES", "1"}, {"BT_MODEL_SEED", "1,2,3"}], fun() ->
        ?assertMatch({setup, _, _, [{"sequential property", _}]}, Soak([sequential])),
        ?assertMatch({setup, _, _, [{"parallel property", _}]}, Soak([parallel]))
    end).

soak_rejects_a_bad_case_count_test() ->
    with_env([{"BT_MODEL_CASES", "many"}], fun() ->
        ?assertError(
            {bad_env, "BT_MODEL_CASES", "many"},
            beamtalk_test_model:soak(?FIXTURE, fun() -> ok end, fun(_) -> ok end)
        )
    end).

soak_rejects_a_bad_seed_test() ->
    with_env([{"BT_MODEL_CASES", "5"}, {"BT_MODEL_SEED", "1,2"}], fun() ->
        ?assertError(
            {bad_env, "BT_MODEL_SEED", "1,2", _},
            beamtalk_test_model:soak(?FIXTURE, fun() -> ok end, fun(_) -> ok end)
        )
    end).

soak_prints_the_seed_first_and_runs_both_properties_test() ->
    with_env([{"BT_MODEL_CASES", "25"}, {"BT_MODEL_SEED", "11,22,33"}], fun() ->
        {ok, Text, Spec} = capture_value(fun() ->
            beamtalk_test_model:soak(?FIXTURE, fun ?FIXTURE:setup/0, fun ?FIXTURE:teardown/1)
        end),
        ?assertNotEqual(nomatch, string:find(Text, "seed {11,22,33}")),
        ?assertNotEqual(nomatch, string:find(Text, "BT_MODEL_SEED=11,22,33")),
        {setup, Setup, Teardown, Tests} = Spec,
        ?assertMatch([{"sequential property", _}, {"parallel property", _}], Tests),
        Setup(),
        try
            [Run() || {_Name, {timeout, _, Run}} <- Tests]
        after
            Teardown(ok)
        end
    end).

soak_saves_a_counterexample_and_prints_it_test() ->
    with_env([{"BT_MODEL_CASES", "200"}, {"BT_MODEL_SEED", "5,6,7"}], fun() ->
        {setup, Setup, Teardown, [{_, {timeout, _, Sequential}} | _]} =
            beamtalk_test_model:soak(?FIXTURE, fun ?FIXTURE:setup/0, fun ?FIXTURE:teardown/1),
        Setup(),
        %% The soak saves to the real failure directory; the file goes whatever fails below.
        File = beamtalk_test_model:failure_file(?FIXTURE, sequential, "5"),
        try
            ?FIXTURE:set_bug(true),
            {error, {model_failure, ?FIXTURE, sequential, Info}, Text} = capture_error(Sequential),
            ?assertEqual(File, maps:get(file, Info)),
            ?assertEqual({5, 6, 7}, maps:get(seed, Info)),
            {ok, Terms} = file:consult(File),
            ?assertEqual({5, 6, 7}, proplists:get_value(seed, Terms)),
            ?assertEqual(200, proplists:get_value(cases, Terms)),
            ?assertMatch([_ | _], proplists:get_value(commands, Terms)),
            ?assertNotEqual(nomatch, string:find(Text, "counterexample:"))
        after
            _ = file:delete(File),
            Teardown(ok)
        end
    end).

%% A command that never returns fails the soak with a counterexample (BT-6489): the case is
%% killed at its deadline, the unshrunk case is saved and printed before shrinking, and
%% shrinking stops at its budget. Without the deadline this run would hang until EUnit
%% killed it, with nothing saved.
soak_hang_fails_with_a_counterexample_test() ->
    with_env([{"BT_MODEL_CASES", "200"}, {"BT_MODEL_SEED", "12,13,14"}], fun() ->
        {setup, Setup, Teardown, [{_, {timeout, _, Sequential}} | _]} =
            beamtalk_test_model:soak(?FIXTURE, fun ?FIXTURE:setup/0, fun ?FIXTURE:teardown/1),
        Setup(),
        File = beamtalk_test_model:failure_file(?FIXTURE, sequential, "12"),
        try
            ?FIXTURE:set_bug(hang),
            {error, {model_failure, ?FIXTURE, sequential, Info}, Text} =
                beamtalk_test_boot:with_app_env(
                    beamtalk_test_support, model_case_deadline_ms, 100, fun() ->
                        beamtalk_test_boot:with_app_env(
                            beamtalk_test_support, model_shrink_budget_ms, 1000, fun() ->
                                capture_error(Sequential)
                            end
                        )
                    end
                ),
            ?assertEqual(File, maps:get(file, Info)),
            {ok, Terms} = file:consult(File),
            ?assertMatch([_ | _], proplists:get_value(commands, Terms)),
            ?assertNotEqual(nomatch, string:find(Text, "{case_timeout,100,")),
            ?assertNotEqual(nomatch, string:find(Text, "unshrunk case saved")),
            ?assertNotEqual(nomatch, string:find(Text, "counterexample:"))
        after
            _ = file:delete(File),
            Teardown(ok)
        end
    end).

%% The deadline itself: a case that ends answers its value, one that raises raises here,
%% and one still running is killed, with the linked processes it started, and answers
%% `OnTimeout({case_timeout, Ms, Stacks})` with the stack of each.
with_deadline_answers_the_value_test() ->
    ?assertEqual(42, beamtalk_test_model:with_deadline(fun() -> 42 end, fun(T) -> T end, 1000)).

with_deadline_raises_what_the_case_raises_test() ->
    ?assertError(
        boom,
        beamtalk_test_model:with_deadline(fun() -> error(boom) end, fun(T) -> T end, 1000)
    ).

with_deadline_kills_a_hung_case_and_its_branches_test() ->
    Parent = self(),
    Hang = fun Hang() ->
        receive
            never_sent -> Hang()
        end
    end,
    {case_timeout, 50, Stacks} = beamtalk_test_model:with_deadline(
        fun() ->
            Branch = spawn_link(Hang),
            Parent ! {procs, self(), Branch},
            Hang()
        end,
        fun(T) -> T end,
        50
    ),
    {Case, Branch} =
        receive
            {procs, C, B} -> {C, B}
        after 1000 -> error(no_procs)
        end,
    ?assertEqual([Case, Branch], [P || {P, _Stack} <- Stacks]),
    ?assertNot(is_process_alive(Case)),
    beamtalk_test_wait:until(fun() -> not is_process_alive(Branch) end).

%%% ---------------------------------------------------------------------
%%% Real-time check (BT-6436)
%%% ---------------------------------------------------------------------

-define(REG, beamtalk_test_model_register_fixture).

real_time_test_() ->
    {foreach,
        fun() ->
            ?REG:setup()
        end,
        fun ?REG:teardown/1, [
            fun stale_read_passes_plain_proper_and_fails_real_time/0,
            fun equal_timestamps_keep_the_order/0,
            fun fresh_read_passes_both/0,
            fun real_time_search_on_hand_made_histories/0,
            fun real_time_is_opt_in/0,
            fun concurrent_only_while_a_parallel_run_is_judged/0,
            fun soak_parallel_failure_saves_timestamps/0,
            fun soak_parallel_raise_is_reported_with_its_case_and_history/0,
            fun run_parallel_branch_raise_keeps_the_histories/0
        ]}.

%% A sequential case is judged exactly: `concurrent/0` is true only while a parallel run is
%% judged (BT-6437), and a finished parallel run leaves nothing behind.
concurrent_only_while_a_parallel_run_is_judged() ->
    ?assertEqual(false, beamtalk_test_model:concurrent()),
    {ok, _} = beamtalk_test_model:run_parallel(?REG, stale_then_write_case(), #{real_time => true}),
    ?assertEqual(false, beamtalk_test_model:concurrent()).

%% `read` waits (`await`) until `write(1)` has returned, so it is called after the write
%% returned and may not answer 0. Plain PropEr still has an explanation: the read first.
stale_then_write_case() ->
    W = {set, {var, 1}, {call, ?REG, write, [1]}},
    A = {set, {var, 2}, {call, ?REG, await, [1]}},
    R = {set, {var, 3}, {call, ?REG, read, []}},
    {[], [[W], [A, R]]}.

stale_read_passes_plain_proper_and_fails_real_time() ->
    Case = stale_then_write_case(),
    ?REG:set_stale(true),
    {Plain, _} = beamtalk_test_model:run_parallel(?REG, Case, #{real_time => false}),
    ?assertEqual(ok, Plain),
    {Timed, #{timing := Timing}} =
        beamtalk_test_model:run_parallel(?REG, Case, #{real_time => true}),
    ?assertEqual(no_real_time_order, Timed),
    %% The write returned before the read was called: the stamps may tie on a coarse clock
    %% (Windows), so they can only be ordered `=<`; the strict order is the sequence number.
    {1, 1, _, WriteReturn} = lists:keyfind(1, 1, Timing),
    {3, 2, ReadCall, _} = lists:keyfind(3, 1, Timing),
    ?assert(WriteReturn =< ReadCall).

%% A coarse clock (Windows) gives the write's return and the read's call the same
%% nanosecond stamp. The order is in the sequence numbers, so the stale read is still
%% rejected, and the same history with overlapping sequence numbers stays linearizable
%% (BT-6504).
equal_timestamps_keep_the_order() ->
    W = {set, {var, 1}, {call, ?REG, write, [1]}},
    A = {set, {var, 2}, {call, ?REG, await, [1]}},
    R = {set, {var, 3}, {call, ?REG, read, []}},
    Same = 1000,
    History = fun(ReadCallSeq) ->
        [
            [{W, ok, Same, Same, 1, 2}],
            [{A, ok, Same, Same, 3, 4}, {R, 0, Same, Same, ReadCallSeq, 7}]
        ]
    end,
    {After, _} = beamtalk_test_model:judge(?REG, 0, [], History(5)),
    ?assertEqual(no_real_time_order, After),
    %% The read was called before the write returned: the stale 0 is a valid order.
    {Overlap, _} = beamtalk_test_model:judge(?REG, 0, [], [
        [{W, ok, Same, Same, 1, 6}],
        [{A, ok, Same, Same, 3, 4}, {R, 0, Same, Same, 5, 7}]
    ]),
    ?assertEqual(ok, Overlap).

fresh_read_passes_both() ->
    Case = stale_then_write_case(),
    ?assertMatch({ok, _}, beamtalk_test_model:run_parallel(?REG, Case, #{real_time => false})),
    ?assertMatch({ok, _}, beamtalk_test_model:run_parallel(?REG, Case, #{real_time => true})),
    %% The default is the model's `real_time_order/0`.
    ?assertMatch({ok, _}, beamtalk_test_model:run_parallel(?REG, Case)).

%% A read that no write explains at all is `no_possible_interleaving`, not an ordering fault.
real_time_search_on_hand_made_histories() ->
    ?REG:set_stale(true),
    W = {set, {var, 1}, {call, ?REG, write, [2]}},
    R = {set, {var, 2}, {call, ?REG, read, []}},
    %% Branch 1 writes 2 and reads: the stale 0 has no explanation, in any order.
    {Result, _} = beamtalk_test_model:run_parallel(?REG, {[], [[W, R], []]}),
    ?assertEqual(no_possible_interleaving, Result).

real_time_is_opt_in() ->
    %% The counter model does not export `real_time_order/0`: PropEr's own check runs.
    beamtalk_test_model_fixture:setup(),
    try
        {Result, Details} = beamtalk_test_model:run_parallel(beamtalk_test_model_fixture, {[], []}),
        ?assertEqual(ok, Result),
        ?assertEqual([], maps:get(timing, Details))
    after
        beamtalk_test_model_fixture:teardown(ok)
    end.

%% A parallel failure's file holds the timestamps of the run that failed.
soak_parallel_failure_saves_timestamps() ->
    with_env([{"BT_MODEL_CASES", "200"}, {"BT_MODEL_SEED", "8,9,10"}], fun() ->
        {setup, _, _, [_, {_, {timeout, _, Parallel}}]} =
            beamtalk_test_model:soak(?REG, fun() -> ok end, fun(_) -> ok end),
        File = beamtalk_test_model:failure_file(?REG, parallel, "8"),
        try
            ?REG:setup(),
            ?REG:set_stale(branches_only),
            {error, {model_failure, ?REG, parallel, _}, Text} = capture_error(Parallel),
            {ok, Terms} = file:consult(File),
            ?assertMatch([_ | _], proplists:get_value(real_time, Terms)),
            ?assertNotEqual(nomatch, string:find(Text, "real-time order"))
        after
            _ = file:delete(File)
        end
    end).

%% A branch that raises is a failing run with its histories so far, not an exception (BT-6511).
run_parallel_branch_raise_keeps_the_histories() ->
    ?REG:set_stale(raise_in_branch),
    W = {set, {var, 1}, {call, ?REG, write, [2]}},
    R = {set, {var, 2}, {call, ?REG, read, []}},
    {Result, #{history := {[], [Done, Other]}}} =
        beamtalk_test_model:run_parallel(?REG, {[], [[W, R], [W]]}, #{real_time => true}),
    ?assertMatch({raised, error, read_boom, [_ | _]}, Result),
    ?assertEqual([{W, ok}], Done -- [{R, ok}]),
    ?assert(length(Other) =< 1).

%% A parallel soak case that raises is reported at its own case, with the exception and the
%% history of the branches, and saves its counterexample like any failure (BT-6511).
soak_parallel_raise_is_reported_with_its_case_and_history() ->
    with_env([{"BT_MODEL_CASES", "200"}, {"BT_MODEL_SEED", "15,16,17"}], fun() ->
        {setup, _, _, [_, {_, {timeout, _, Parallel}}]} =
            beamtalk_test_model:soak(?REG, fun() -> ok end, fun(_) -> ok end),
        File = beamtalk_test_model:failure_file(?REG, parallel, "15"),
        try
            ?REG:setup(),
            ?REG:set_stale(raise_in_branch),
            {error, {model_failure, ?REG, parallel, Info}, Text} = capture_error(Parallel),
            ?assertEqual(File, maps:get(file, Info)),
            ?assert(maps:get(case_index, Info) >= 1),
            ?assertNotEqual(nomatch, string:find(Text, "model property FAILED at case ")),
            ?assertEqual(nomatch, string:find(Text, "at case 0 ")),
            ?assertNotEqual(nomatch, string:find(Text, "{raised,error,read_boom,")),
            ?assertNotEqual(nomatch, string:find(Text, "end of its history")),
            ?assertNotEqual(nomatch, string:find(Text, "counterexample:")),
            {ok, Terms} = file:consult(File),
            ?assertMatch({_, [_ | _]}, proplists:get_value(commands, Terms))
        after
            _ = file:delete(File)
        end
    end).

%%% ---------------------------------------------------------------------
%%% Helpers
%%% ---------------------------------------------------------------------

opts(Dir, Extra) -> maps:merge(#{failure_dir => Dir}, Extra).

%% Run `Fun` with the group leader replaced by a string-collecting process.
capture(Fun) ->
    {ok, Text, Value} = capture_value(Fun),
    _ = Value,
    {ok, Text}.

capture_value(Fun) ->
    {Text, Result} = with_captured_output(fun() ->
        try
            {ok, Fun()}
        catch
            error:Reason -> {error, Reason}
        end
    end),
    case Result of
        {ok, Value} -> {ok, Text, Value};
        {error, Reason} -> erlang:error(Reason)
    end.

capture_error(Fun) ->
    {Text, Result} = with_captured_output(fun() ->
        try
            {ok, Fun()}
        catch
            error:Reason -> {error, Reason}
        end
    end),
    case Result of
        {error, Reason} -> {error, Reason, Text};
        {ok, Value} -> erlang:error({expected_failure, Value})
    end.

with_captured_output(Fun) ->
    Self = self(),
    Collector = spawn_link(fun() -> collect(Self, []) end),
    Old = erlang:group_leader(),
    true = erlang:group_leader(Collector, self()),
    try Fun() of
        Result ->
            true = erlang:group_leader(Old, self()),
            Collector ! {done, self()},
            receive
                {text, Text} -> {Text, Result}
            after 5000 -> error(capture_timeout)
            end
    catch
        Class:Reason:Stack ->
            true = erlang:group_leader(Old, self()),
            unlink(Collector),
            exit(Collector, kill),
            erlang:raise(Class, Reason, Stack)
    end.

collect(Owner, Acc) ->
    receive
        {io_request, From, ReplyAs, {put_chars, _Enc, Chars}} ->
            From ! {io_reply, ReplyAs, ok},
            collect(Owner, [Chars | Acc]);
        {io_request, From, ReplyAs, {put_chars, _Enc, M, F, A}} ->
            From ! {io_reply, ReplyAs, ok},
            collect(Owner, [apply(M, F, A) | Acc]);
        {io_request, From, ReplyAs, _Other} ->
            From ! {io_reply, ReplyAs, {error, enotsup}},
            collect(Owner, Acc);
        {done, Owner} ->
            Owner ! {text, unicode:characters_to_list(lists:reverse(Acc))}
    end.

with_env(Pairs, Fun) ->
    Old = [{Name, os:getenv(Name)} || {Name, _} <- Pairs],
    [set_env(Name, Value) || {Name, Value} <- Pairs],
    try
        Fun()
    after
        [set_env(Name, Value) || {Name, Value} <- Old]
    end.

set_env(Name, false) -> os:unsetenv(Name);
set_env(Name, Value) -> os:putenv(Name, Value).
