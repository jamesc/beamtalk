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
