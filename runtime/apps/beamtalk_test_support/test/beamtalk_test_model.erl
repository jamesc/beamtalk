%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_test_model).

%%% **DDD Context:** Runtime Context (test support)

-moduledoc """
Model-based test helper (ADR 0162, decision 1; BT-6423).

The **only** module that includes a PropEr header or calls a PropEr function,
and the only reader of `BT_MODEL_CASES` and `BT_MODEL_SEED`. That keeps the
code that touches a GPL library to one module (the licence exception in
`docs/development/architecture-principles.md`). It lives in
`beamtalk_test_support/test/`, not `src/`: PropEr exists only in the `test`
profile, and `src/` is compiled in the default profile and dialyzed.

A *model module* is a plain `proper_statem` callback module
(`initial_state/0`, `command/1`, `precondition/2`, `next_state/3`,
`postcondition/3`) that builds its generators through the wrappers below, so it
includes no PropEr header. Optional callbacks:

- `reset/0` runs before every case, and before every re-run while shrinking
  (the per-case fixture reset of ADR 0162, decision 2).
- `around_case/1` takes the fun that runs one case's commands and runs it
  (`beamtalk_test_log:quietly/1` per case, decision 2). It wraps the commands
  only, after `reset/0`, so it covers every command of a parallel case and never
  overlaps another case.
- `real_time_order/0` returns `true` to make the parallel property check
  real-time order as well (BT-6436, see below).
- `midway/3` and `finish/3` describe a command that readers may see half done (see "Real-time
  order").
- `soak_divisor/0` returns `N` for a model whose cases take long: the nightly runs
  one case of it for `N` of another model.
- `pull_request_enabled/0` returns `true` once the model's sequential property
  may run on a pull request (stage 1, phase 3 adds it). Without it, `check/2`
  skips and says so.

## Pull-request form

`check(sequential, Module)`: case `I` is generated from its own fixed seed
(`seed/1`) with `proper_gen:pick/3` and run with `proper_statem:run_commands/2`,
so one changed case shifts no other. A failing case is written to disk
**before** shrinking starts, then shrunk with `{max_shrinks, N}` for a small
`N` (a property still shrinking when EUnit's 5 s timeout fires prints
nothing), and the shrunk case overwrites the file.

A model whose cases load modules divides them over several tests with `sequential_parts/3`. A load
takes longer the more modules the node has: 5 ms alone, over 20 ms at the end of the whole suite in one
node, as Windows runs it (BT-7230).

## Nightly form

`soak(Module, Setup, Teardown)` returns an EUnit test set that is empty unless
`BT_MODEL_CASES` is set. It uses a random seed (`BT_MODEL_SEED=A,B,C` pins one),
prints the seed first, and runs the sequential and the parallel property for
that many cases each. `soak/4` takes the properties to run.

A hang fails as a counterexample, never as a run the step's timeout kills (BT-6489).
Each case runs in a process of its own; one still running after 60 s is killed and
fails with `{case_timeout, Ms, Stacks}`, the stacks of the case and of its parallel
branches. The first failing run is saved to the counterexample file and printed
before shrinking starts, and shrinking stops after 5 minutes with the smallest
failing case found by then (every re-run of a hanging case costs the whole deadline).

## Real-time order (opt-in, BT-6436)

PropEr's parallel check (`proper_statem:run_parallel_commands/3`) records only
`{Cmd, Result}` per branch and accepts any interleaving that keeps each branch's
order and satisfies the postconditions. That is serializability: it ignores that an
operation which had *returned* before another was *called* must come first. A model
that exports `real_time_order/0` returning `true` runs its parallel cases through
`run_parallel/2,3` instead: each command records a monotonic call time and return
time, and a case passes only if some interleaving explains the results **and** puts
no operation after one that had not yet been called when it returned. The search is
a depth-first search over the branches with memoised dead ends. A failure is
`no_real_time_order` when a plain interleaving exists and `no_possible_interleaving`
when none does. The recorded times are wider than the true interval (taken just
outside the call), so an overlap is never reported as an order: the check can miss a
violation, it cannot invent one.

A command takes effect at one instant, unless the model exports `midway/3` and `finish/3`.
`midway(State, Result, Call)` answers `at_once`, or `{midway, State1}` for a command that the
contract lets readers see half done: other branches' commands may then be placed at `State1`,
until `finish(State1, Result, Call)` answers the state after it. Both instants lie between the
command's call and its return.

## Counterexample file

Saved to `_build/test/model-failures/<Module>-<Kind>-<Tag>.term` in
`file:consult/1` form: the command sequence, the seed and the case count (and
`kind`, `size`, `case_index`, `shrunk`, `result`). The term is also printed in
the log, where `ci-triage.yml` reads it. Replay tooling is out of scope until
the first nightly counterexample needs it (ADR 0162, decision 5).
""".

%% Runs
-export([check/2, check/3, sequential_parts/3, soak/3, soak/4, generate/2]).
%% Parallel runs with the real-time check
-export([run_parallel/2, run_parallel/3, await_return/1, concurrent/0, with_deadline/3]).
%% Judging a recorded history (the tie test hands it one)
-export([judge/4]).
%% Seeds (the guard test pins them)
-export([seed/1, case_size/1, seeds/0, failure_file/3]).
%% Generator wrappers: a model module calls these, never PropEr.
-export([
    oneof/1,
    elements/1,
    frequency/1,
    exactly/1,
    call/3,
    integer/0,
    integer/2,
    non_neg_integer/0,
    pos_integer/0,
    boolean/0,
    atom/0,
    binary/0,
    list/1,
    non_empty/1,
    vector/2,
    tuple/1,
    union/1,
    bind/2,
    such_that/2,
    sized/1,
    resize/2
]).

-export_type([kind/0, opts/0, seed/0, timing/0]).

-type timing() :: [
    {VarNumber :: pos_integer(), Branch :: pos_integer(), Call :: integer(), Return :: integer()}
].

-type kind() :: sequential | parallel.
-type seed() :: {non_neg_integer(), non_neg_integer(), non_neg_integer()}.
-type opts() :: #{
    cases => pos_integer(),
    part => {pos_integer(), pos_integer()},
    max_shrinks => non_neg_integer(),
    failure_dir => file:filename_all(),
    enabled => boolean()
}.

%% Pull-request run: 100 cases (ADR 0162, decision 4), each shrunk at most 20 steps.
-define(PR_CASES, 100).
-define(PR_MAX_SHRINKS, 20).
%% The nightly property may shrink fully: nobody waits on it but the job's own timeout.
-define(SOAK_MAX_SHRINKS, 500).
%% The soak step has its own, shorter timeout in the workflow; this only stops EUnit's 5 s.
-define(SOAK_TIMEOUT_S, 3600).
-define(FIRST_FAILURE, {?MODULE, first_failure}).
%% A soak case that runs longer than this fails as `{case_timeout, Ms, Stacks}` (BT-6489): a
%% command that never returns is a counterexample, not a run the step's timeout kills. A
%% case's own waits are bounded (`beamtalk_test_wait`, 6 s each), so this is far above any
%% case that ends. The self-tests lower it through the `beamtalk_test_support` application
%% variable `model_case_deadline_ms`.
-define(SOAK_CASE_DEADLINE_MS, 60000).
%% Shrinking stops after this much time (BT-6489): every re-run of a hanging case costs the
%% whole deadline, so `?SOAK_MAX_SHRINKS` re-runs could outlast the step. Past it the
%% property passes each further shrink candidate without running it, so PropEr ends with the
%% smallest failing case found so far. Application variable `model_shrink_budget_ms`.
-define(SOAK_SHRINK_BUDGET_MS, 300000).
-define(SHRINK_DEADLINE, {?MODULE, shrink_deadline}).
-define(RETURNS, beamtalk_test_model_returns).
-define(CASES_ENV, "BT_MODEL_CASES").
-define(SEED_ENV, "BT_MODEL_SEED").

%%% ---------------------------------------------------------------------
%%% Generator wrappers
%%% ---------------------------------------------------------------------

-doc "A symbolic call, `{call, M, F, Args}`; `Args` may hold generators.".
-spec call(module(), atom(), [term()]) -> term().
call(M, F, Args) when is_atom(M), is_atom(F), is_list(Args) -> {call, M, F, Args}.

-doc "Wraps `proper_types:oneof/1`.".
-spec oneof([term()]) -> term().
oneof(Choices) -> proper_types:oneof(Choices).

-doc "Wraps `proper_types:elements/1`: one of the given constants.".
-spec elements([term()]) -> term().
elements(Choices) -> proper_types:elements(Choices).

-doc "Wraps `proper_types:frequency/1`: `[{Weight, Generator}]`.".
-spec frequency([{pos_integer(), term()}]) -> term().
frequency(Choices) -> proper_types:frequency(Choices).

-doc "Wraps `proper_types:exactly/1`.".
-spec exactly(term()) -> term().
exactly(Value) -> proper_types:exactly(Value).

-doc "Wraps `proper_types:integer/0`.".
-spec integer() -> term().
integer() -> proper_types:integer().

-doc "Wraps `proper_types:integer/2`.".
-spec integer(integer(), integer()) -> term().
integer(Low, High) -> proper_types:integer(Low, High).

-doc "Wraps `proper_types:non_neg_integer/0`.".
-spec non_neg_integer() -> term().
non_neg_integer() -> proper_types:non_neg_integer().

-doc "Wraps `proper_types:pos_integer/0`.".
-spec pos_integer() -> term().
pos_integer() -> proper_types:pos_integer().

-doc "Wraps `proper_types:boolean/0`.".
-spec boolean() -> term().
boolean() -> proper_types:boolean().

-doc "Wraps `proper_types:atom/0`.".
-spec atom() -> term().
atom() -> proper_types:atom().

-doc "Wraps `proper_types:binary/0`.".
-spec binary() -> term().
binary() -> proper_types:binary().

-doc "Wraps `proper_types:list/1`.".
-spec list(term()) -> term().
list(Elem) -> proper_types:list(Elem).

-doc "Wraps `proper_types:non_empty/1`.".
-spec non_empty(term()) -> term().
non_empty(ListType) -> proper_types:non_empty(ListType).

-doc "Wraps `proper_types:vector/2`.".
-spec vector(non_neg_integer(), term()) -> term().
vector(Len, Elem) -> proper_types:vector(Len, Elem).

-doc "Wraps `proper_types:tuple/1`: a tuple with one generator per element.".
-spec tuple([term()]) -> term().
tuple(Fields) -> proper_types:tuple(Fields).

-doc "Wraps `proper_types:union/1`.".
-spec union([term()]) -> term().
union(Choices) -> proper_types:union(Choices).

-doc """
Generate `Gen`, then build a value from it with `Fun` (what `?LET` does). The
result shrinks through `Gen`.
""".
-spec bind(term(), fun((term()) -> term())) -> term().
bind(Gen, Fun) when is_function(Fun, 1) -> proper_types:bind(Gen, Fun, false).

-doc "Keeps only values for which `Pred` is true (what `?SUCHTHAT` does).".
-spec such_that(term(), fun((term()) -> boolean())) -> term().
such_that(Gen, Pred) when is_function(Pred, 1) ->
    proper_types:add_constraint(Gen, Pred, true).

-doc "Wraps `proper_types:sized/1`.".
-spec sized(fun((non_neg_integer()) -> term())) -> term().
sized(Fun) -> proper_types:sized(Fun).

-doc "Wraps `proper_types:resize/2`.".
-spec resize(non_neg_integer(), term()) -> term().
resize(Size, Gen) -> proper_types:resize(Size, Gen).

%%% ---------------------------------------------------------------------
%%% Seeds
%%% ---------------------------------------------------------------------

-doc """
The fixed seed of pull-request case `I` (1-based).

Pure integer arithmetic (a linear congruential step per component), so the list
depends on nothing but this function: not on `rand`'s algorithm, not on PropEr.
A case's seed does not depend on any other case.
""".
-spec seed(pos_integer()) -> seed().
seed(I) when is_integer(I), I >= 1 ->
    {lcg(I, 1), lcg(I, 2), lcg(I, 3)}.

lcg(I, Stream) ->
    %% Park-Miller step on I * Stream + a constant; 1 =< result < 2^31 - 1.
    (16807 * (I * 7919 + Stream * 104729)) rem 2147483647 + 1.

-doc """
The generation size of pull-request case `I`: cycles 2..41 so a run has short
and long sequences.
""".
-spec case_size(pos_integer()) -> pos_integer().
case_size(I) when is_integer(I), I >= 1 -> 2 + (I - 1) rem 40.

-doc "The seeds of the default pull-request run, in case order.".
-spec seeds() -> [seed()].
seeds() -> [seed(I) || I <- lists:seq(1, ?PR_CASES)].

-doc """
The command lists the first `Cases` fixed seeds generate for `Module`.

`check(sequential, ...)` runs exactly these. The guard test generates them twice
and compares.
""".
-spec generate(module(), pos_integer()) -> [term()].
generate(Module, Cases) when is_integer(Cases), Cases >= 1 ->
    [pick_case(Module, I) || I <- lists:seq(1, Cases)].

pick_case(Module, I) ->
    pick(Module, case_size(I), seed(I)).

%% `proper_gen:pick/3` seeds `rand` only when the process has no `rand` state, so a caller
%% that already used `rand` would get other sequences for the same seed. Clear it first and
%% put the caller's state back after, so a case depends on its seed and nothing else.
pick(Module, Size, Seed) ->
    Saved = rand:export_seed(),
    ok = proper_arith:rand_stop(),
    try proper_gen:pick(proper_statem:commands(Module), Size, Seed) of
        {ok, Cmds} -> Cmds;
        error -> erlang:error({model_generation_failed, Module, Size, Seed})
    after
        restore_rand(Saved)
    end.

restore_rand(undefined) ->
    proper_arith:rand_stop();
restore_rand(State) ->
    _ = rand:seed(State),
    ok.

%%% ---------------------------------------------------------------------
%%% Pull-request form
%%% ---------------------------------------------------------------------

-doc "`check(Kind, Module, #{})`.".
-spec check(kind(), module()) -> ok.
check(Kind, Module) -> check(Kind, Module, #{}).

-doc """
Run the pull-request property of `Module`. Only `sequential` runs on a pull
request (ADR 0162, decision 4).

Skips, saying so, unless `Module:pull_request_enabled/0` returns `true` (or
`enabled => true` is passed). Raises `{model_failure, Module, sequential, Info}`
after saving the counterexample.

Options: `cases` (default 100, at most the number of fixed seeds), `part` (`{I, N}` runs every
`N`th case from the `I`th on; default `{1, 1}`), `max_shrinks` (default 20), `failure_dir`, `enabled`.
""".
-spec check(kind(), module(), opts()) -> ok.
check(sequential, Module, Opts) when is_atom(Module), is_map(Opts) ->
    case enabled(Module, Opts) of
        false ->
            io:format(
                "~p: sequential model property SKIPPED, the model is not enabled for "
                "pull requests (pull_request_enabled/0)~n",
                [Module]
            );
        true ->
            Cases = maps:get(cases, Opts, ?PR_CASES),
            {Part, Parts} = maps:get(part, Opts, {1, 1}),
            run_cases(Module, Part, Parts, Cases, Opts)
    end;
check(Kind, Module, _Opts) ->
    erlang:error({unsupported_model_check, Kind, Module, "only sequential runs on a pull request"}).

-doc """
The cases 1 to `Cases` of `check/3` as `Parts` EUnit tests, each case in exactly one. A case is
larger the higher its number (`case_size/1`), so each test takes every `Parts`th one.
""".
-spec sequential_parts(module(), pos_integer(), pos_integer()) -> [{string(), fun(() -> ok)}].
sequential_parts(Module, Cases, Parts) ->
    [
        {
            lists:concat(["sequential property, part ", Part, " of ", Parts]),
            fun() -> check(sequential, Module, #{cases => Cases, part => {Part, Parts}}) end
        }
     || Part <- lists:seq(1, Parts)
    ].

enabled(_Module, #{enabled := Flag}) when is_boolean(Flag) ->
    Flag;
enabled(Module, _Opts) ->
    _ = code:ensure_loaded(Module),
    erlang:function_exported(Module, pull_request_enabled, 0) andalso
        Module:pull_request_enabled() =:= true.

run_cases(_Module, I, _Step, Cases, _Opts) when I > Cases ->
    ok;
run_cases(Module, I, Step, Cases, Opts) ->
    Seed = seed(I),
    Size = case_size(I),
    Cmds = pick(Module, Size, Seed),
    case run_sequential(Module, Cmds) of
        ok ->
            run_cases(Module, I + Step, Step, Cases, Opts);
        Result ->
            Info = #{
                module => Module,
                kind => sequential,
                seed => Seed,
                size => Size,
                cases => Cases,
                case_index => I,
                tag => integer_to_list(I),
                result => Result
            },
            fail(Module, Info, Cmds, Opts)
    end.

run_sequential(Module, Cmds) ->
    {_History, _State, Result} = run_sequential_full(Module, Cmds),
    Result.

run_sequential_full(Module, Cmds) ->
    reset(Module),
    around_case(Module, fun() -> proper_statem:run_commands(Module, Cmds) end).

around_case(Module, Fun) ->
    case erlang:function_exported(Module, around_case, 1) of
        true -> Module:around_case(Fun);
        false -> Fun()
    end.

reset(Module) ->
    case erlang:function_exported(Module, reset, 0) of
        true -> Module:reset();
        false -> ok
    end.

%% Save the unshrunk case first, then shrink, then overwrite with the shrunk one.
fail(Module, Info, Cmds, Opts) ->
    MaxShrinks = maps:get(max_shrinks, Opts, ?PR_MAX_SHRINKS),
    Unshrunk = save(Opts, Info#{shrunk => false}, Cmds),
    io:format(
        "~p: sequential model property FAILED at case ~b of ~b (seed ~w, size ~b)~n"
        "  unshrunk case saved: ~s~n",
        [
            Module,
            maps:get(case_index, Info),
            maps:get(cases, Info),
            maps:get(seed, Info),
            maps:get(size, Info),
            Unshrunk
        ]
    ),
    {Final, Saved, Shrunk} =
        case shrink(Module, maps:get(seed, Info), maps:get(size, Info), MaxShrinks) of
            {ok, Smaller} ->
                Done = MaxShrinks > 0,
                {Smaller, save(Opts, Info#{shrunk => Done}, Smaller), Done};
            not_reproduced ->
                io:format("  shrinking did not reproduce the failure; keeping the unshrunk case~n"),
                {Cmds, Unshrunk, false}
        end,
    Reported = Info#{file => Saved, shrunk => Shrunk},
    report(Reported, Final),
    erlang:error({model_failure, Module, sequential, Reported}).

%% Re-generates the failing case from its seed and size, so PropEr's shrinker has the
%% structure it needs, and shrinks it. `rand` is seeded first because quickcheck only
%% seeds when nothing has. This depends on PropEr's seeding, so it is best effort: the
%% unshrunk case is already on disk, and `not_reproduced` keeps it.
shrink(Module, Seed, Size, MaxShrinks) ->
    _ = rand:seed(exsplus, Seed),
    Prop = proper:forall(
        proper_statem:commands(Module),
        fun(Cmds) -> run_sequential(Module, Cmds) =:= ok end
    ),
    Options = [quiet, {numtests, 1}, {start_size, Size}, {max_shrinks, MaxShrinks}],
    case proper:quickcheck(Prop, Options) of
        false ->
            [Shrunk] = proper:counterexample(),
            {ok, Shrunk};
        _ ->
            not_reproduced
    end.

%%% ---------------------------------------------------------------------
%%% Nightly form
%%% ---------------------------------------------------------------------

-doc """
The nightly property set of `Module`, as an EUnit test set.

Empty unless `BT_MODEL_CASES` is set to a positive integer. Otherwise it prints
the seed first (`BT_MODEL_SEED=A,B,C` pins it, else it is random), then runs the
sequential and the parallel property for that many cases each, with `Setup` and
`Teardown` around both. `Module:reset/0` still runs before every case.
""".
-spec soak(module(), fun(() -> term()), fun((term()) -> term())) -> term().
soak(Module, Setup, Teardown) ->
    soak([sequential, parallel], Module, Setup, Teardown).

-doc """
`soak/3` with only the properties `Kinds`. For a model whose two properties need too long for one
node: each goes into a `*_model_tests` module of its own, and so gets a node and its time limit.
""".
-spec soak([kind()], module(), fun(() -> term()), fun((term()) -> term())) -> term().
soak(Kinds, Module, Setup, Teardown) ->
    case cases_from_env() of
        undefined ->
            [];
        AllCases ->
            Cases = max(1, AllCases div soak_divisor(Module)),
            Seed = seed_from_env(),
            io:format(
                "~p: model soak, ~b cases per property, seed ~w; rerun with ~s=~b,~b,~b ~s=~b~n",
                [Module, Cases, Seed, ?SEED_ENV] ++ tuple_to_list(Seed) ++
                    [?CASES_ENV, AllCases]
            ),
            {setup, Setup, Teardown, [
                {
                    atom_to_list(Kind) ++ " property",
                    slow(fun() -> soak_property(Kind, Module, Cases, Seed) end)
                }
             || Kind <- Kinds
            ]}
    end.

%% The printed line to rerun a failure names all cases, so it takes the divisor back.
-spec soak_divisor(module()) -> pos_integer().
soak_divisor(Module) ->
    _ = code:ensure_loaded(Module),
    case erlang:function_exported(Module, soak_divisor, 0) of
        true -> Module:soak_divisor();
        false -> 1
    end.

%% EUnit applies a group's timeout to the group and gives each test inside its own
%% default of 5 s, so the raise has to be on each test.
slow(Fun) -> {timeout, ?SOAK_TIMEOUT_S, Fun}.

cases_from_env() ->
    case os:getenv(?CASES_ENV) of
        false ->
            undefined;
        "" ->
            undefined;
        Text ->
            case string:to_integer(string:trim(Text)) of
                {N, ""} when N > 0 -> N;
                _ -> erlang:error({bad_env, ?CASES_ENV, Text})
            end
    end.

seed_from_env() ->
    case os:getenv(?SEED_ENV) of
        Text when Text =:= false; Text =:= "" ->
            {A, B, C} = os:timestamp(),
            {A, B, C + erlang:phash2(beamtalk_test_unique:id())};
        Text ->
            case [string:to_integer(string:trim(P)) || P <- string:split(Text, ",", all)] of
                [{A, ""}, {B, ""}, {C, ""}] when A >= 0, B >= 0, C >= 0 -> {A, B, C};
                _ ->
                    erlang:error(
                        {bad_env, ?SEED_ENV, Text, "expected A,B,C (non-negative integers)"}
                    )
            end
    end.

soak_property(Kind, Module, Cases, Seed) ->
    erlang:erase(?FIRST_FAILURE),
    erlang:erase(?SHRINK_DEADLINE),
    Counter = counters:new(2, []),
    Base = #{
        module => Module,
        kind => Kind,
        seed => Seed,
        size => undefined,
        cases => Cases,
        tag => integer_to_list(element(1, Seed)),
        deadline_ms => app_env(model_case_deadline_ms, ?SOAK_CASE_DEADLINE_MS),
        shrink_budget_ms => app_env(model_shrink_budget_ms, ?SOAK_SHRINK_BUDGET_MS)
    },
    Prop = soak_prop(Kind, Module, Counter, Base),
    _ = rand:seed(exsplus, Seed),
    Options = [quiet, {numtests, Cases}, {max_shrinks, ?SOAK_MAX_SHRINKS}],
    case proper:quickcheck(Prop, Options) of
        true ->
            ok;
        false ->
            [Counterexample] = proper:counterexample(),
            Info = #{
                module => Module,
                kind => Kind,
                seed => Seed,
                size => undefined,
                cases => Cases,
                case_index => counters:get(Counter, 2),
                tag => integer_to_list(element(1, Seed)),
                shrunk => true,
                result => failed
            },
            Timing = erlang:get({?MODULE, timing, Counterexample}),
            Saved = save(#{}, Info#{timing => Timing}, Counterexample),
            report(Info#{file => Saved}, Counterexample),
            report_timing(Timing),
            report_first_failure(erlang:get(?FIRST_FAILURE)),
            erlang:error({model_failure, Module, Kind, Info#{file => Saved}});
        Other ->
            erlang:error({model_property_error, Module, Kind, Other})
    end.

%% `Counter` slot 1 counts every run, slot 2 holds the run number of the first failure.
%% Every case runs under the case deadline (`with_deadline/3`).
soak_prop(sequential, Module, Counter, Base) ->
    proper:forall(
        proper_statem:commands(Module),
        fun(Cmds) ->
            shrink_budget_left() orelse
                begin
                    {History, _State, Result} =
                        raised_as_result(
                            fun() ->
                                with_deadline(
                                    fun() -> run_sequential_full(Module, Cmds) end,
                                    fun(T) -> {[], undefined, T} end,
                                    maps:get(deadline_ms, Base)
                                )
                            end,
                            fun(Raised) -> {[], undefined, Raised} end
                        ),
                    first_failure(Result, History, Cmds, Counter, Base),
                    note(Counter, Result =:= ok),
                    Result =:= ok
                end
        end
    );
soak_prop(parallel, Module, Counter, Base) ->
    proper:forall(
        proper_statem:parallel_commands(Module),
        fun(Testcase) ->
            shrink_budget_left() orelse
                begin
                    {Result, #{history := History, timing := Timing}} =
                        raised_as_result(
                            fun() ->
                                with_deadline(
                                    fun() -> run_parallel(Module, Testcase) end,
                                    fun(T) -> {T, #{history => {[], []}, timing => []}} end,
                                    maps:get(deadline_ms, Base)
                                )
                            end,
                            fun(Raised) -> {Raised, #{history => {[], []}, timing => []}} end
                        ),
                    _ = [remember_timing(Testcase, Timing) || Result =/= ok],
                    first_failure(Result, {History, Timing}, Testcase, Counter, Base),
                    note(Counter, Result =:= ok),
                    Result =:= ok
                end
        end
    ).

%% A case that raises (from `reset/0`, `around_case/1`, a prefix or the judge) is a failing
%% case like any other, with its class, reason and stack as the result (BT-6511). Left to
%% propagate, PropEr reports it without the case number, the history or a saved file.
raised_as_result(Run, OnRaise) ->
    try
        Run()
    catch
        Class:Reason:Stack -> OnRaise({raised, Class, Reason, Stack})
    end.

%% The first failing run of a soak, before shrinking (BT-6489): kept for the final report,
%% saved to the counterexample file and printed now, so a run that is killed while it
%% shrinks still leaves its counterexample. It also starts the shrink budget.
first_failure(ok, _History, _Case, _Counter, _Base) ->
    ok;
first_failure(Result, History, Case, Counter, Base) ->
    case erlang:get(?FIRST_FAILURE) of
        undefined ->
            erlang:put(?FIRST_FAILURE, {Result, tail(History)}),
            Budget = maps:get(shrink_budget_ms, Base),
            erlang:put(?SHRINK_DEADLINE, now_ms() + Budget),
            Info = (maps:without([deadline_ms, shrink_budget_ms], Base))#{
                case_index => counters:get(Counter, 1) + 1,
                shrunk => false,
                result => Result
            },
            Saved = save(#{}, Info, Case),
            io:format(
                "~p: ~p model property FAILED at case ~b of ~b (seed ~w): ~tp~n"
                "  unshrunk case saved: ~s~n  shrinking (at most ~b ms)~n",
                [
                    maps:get(module, Info),
                    maps:get(kind, Info),
                    maps:get(case_index, Info),
                    maps:get(cases, Info),
                    maps:get(seed, Info),
                    Result,
                    Saved,
                    Budget
                ]
            );
        _ ->
            ok
    end.

%% True once the shrink budget is spent: the candidate passes without running.
shrink_budget_left() ->
    case erlang:get(?SHRINK_DEADLINE) of
        undefined -> false;
        Deadline -> now_ms() > Deadline
    end.

now_ms() -> erlang:monotonic_time(millisecond).

app_env(Key, Default) -> application:get_env(beamtalk_test_support, Key, Default).

-doc """
Run one case in a process of its own under a deadline of `Ms` (BT-6489). Answers
`Run()`'s value, or, when the case is still running at the deadline, `OnTimeout(Timeout)`
where `Timeout` is `{case_timeout, Ms, Stacks}`: the stack of the case process and of each
process it linked (a parallel case's branches), taken before they are killed. A failing
run is only diagnosable from the run that saw it (the shrunk counterexample may pass when
it is run again), so the stacks are the evidence of where it hung. The case process starts
with the caller's process dictionary, so PropEr's `$`-keys reach it as they reach a
parallel branch (`spawn_branch/5`).
""".
-spec with_deadline(fun(() -> T), fun((term()) -> T), pos_integer()) -> T.
with_deadline(Run, OnTimeout, Ms) ->
    Dict = [KV || {K, _} = KV <- erlang:get(), K =/= '$ancestors', K =/= '$initial_call'],
    Caller = self(),
    {Pid, Ref} = spawn_monitor(fun() ->
        lists:foreach(fun({K, V}) -> erlang:put(K, V) end, Dict),
        Caller !
            try Run() of
                Value -> {self(), done, Value}
            catch
                Class:Reason:Stack -> {self(), raised, Class, Reason, Stack}
            end
    end),
    receive
        {Pid, done, Value} ->
            erlang:demonitor(Ref, [flush]),
            Value;
        {Pid, raised, Class, Reason, Stack} ->
            %% The case raised: raise it here, where PropEr reports it.
            erlang:demonitor(Ref, [flush]),
            erlang:raise(Class, Reason, Stack);
        {'DOWN', Ref, process, Pid, Reason} ->
            %% Killed from outside (a branch it linked took it down).
            erlang:exit(Reason)
    after Ms ->
        Stacks = case_stacks(Pid),
        exit(Pid, kill),
        receive
            {'DOWN', Ref, process, Pid, _} -> ok
        end,
        %% A case that ended just before the kill answers as it ended.
        receive
            {Pid, done, Value} -> Value
        after 0 -> OnTimeout({case_timeout, Ms, Stacks})
        end
    end.

%% `[{Pid, Stack}]` of the case process and each process it links: where the case hangs.
case_stacks(Pid) ->
    Linked =
        case erlang:process_info(Pid, links) of
            {links, Links} -> [P || P <- Links, is_pid(P), P =/= self()];
            undefined -> []
        end,
    [
        {P, Stack}
     || P <- [Pid | Linked],
        {current_stacktrace, Stack} <- [erlang:process_info(P, current_stacktrace)]
    ].

%% Timing of every failing parallel run, by case: the shrunk counterexample is one of them,
%% and its timestamps go in the saved file.
remember_timing(_Testcase, []) ->
    ok;
remember_timing(Testcase, Timing) ->
    erlang:put({?MODULE, timing, Testcase}, Timing),
    ok.

tail(History) when is_list(History) ->
    lists:nthtail(max(0, length(History) - 3), History);
tail(History) ->
    History.

note(Counter, Passed) ->
    counters:add(Counter, 1, 1),
    case Passed orelse counters:get(Counter, 2) =/= 0 of
        true -> ok;
        false -> counters:put(Counter, 2, counters:get(Counter, 1))
    end.

%%% ---------------------------------------------------------------------
%%% Parallel runs and the real-time check (BT-6436)
%%% ---------------------------------------------------------------------

-doc "`run_parallel(Module, Testcase, #{})`.".
-spec run_parallel(module(), term()) -> {term(), map()}.
run_parallel(Module, Testcase) -> run_parallel(Module, Testcase, #{}).

-doc """
Run one `proper_statem:parallel_commands/1` test case after `reset/0`, inside
`around_case/1`. Returns `{Result, #{history => _, timing => _}}`.

With the real-time check on (`real_time => true`, default `Module:real_time_order/0`,
else off) each branch command records its call and return time (see the module
documentation), `Result` is `ok`, `no_real_time_order`, `no_possible_interleaving` or
a prefix failure, and `timing` lists `{VarNumber, Branch, CallNs, ReturnNs}`. Off, it is
PropEr's own parallel check and `timing` is `[]`.
""".
-spec run_parallel(module(), term(), #{real_time => boolean()}) -> {term(), map()}.
run_parallel(Module, Testcase, Opts) ->
    reset(Module),
    RealTime = maps:get(real_time, Opts, real_time_enabled(Module)),
    around_case(Module, fun() ->
        case RealTime of
            true ->
                run_timed(Module, Testcase);
            false ->
                {Seq, Par, Result} = proper_statem:run_parallel_commands(Module, Testcase),
                {Result, #{history => {Seq, Par}, timing => []}}
        end
    end).

real_time_enabled(Module) ->
    _ = code:ensure_loaded(Module),
    erlang:function_exported(Module, real_time_order, 0) andalso
        Module:real_time_order() =:= true.

-doc """
Block until the parallel command that binds `{var, VarNumber}` has returned, i.e. its
return time is recorded. For the self-test fakes (a command that must start strictly
after another has returned); outside a `real_time` run there is nothing to wait for and it returns at once.
""".
-spec await_return(pos_integer()) -> ok.
await_return(VarNumber) ->
    case ets:whereis(?RETURNS) of
        undefined ->
            ok;
        Tab ->
            beamtalk_test_wait:until(fun() -> ets:member(Tab, VarNumber) end),
            ok
    end.

-doc """
True while a parallel run's results are being judged, false in a sequential case. A
postcondition that must hold exactly for a sequential case may allow a wider answer here:
a read that spans several classes is linearizable per step, not a snapshot (BT-6437).
""".
-spec concurrent() -> boolean().
concurrent() ->
    ets:whereis(?RETURNS) =/= undefined.

%% Same shape as `proper_statem:run_parallel_commands/3`: the prefix, then one process per
%% branch, then a search for an order that explains the results.
run_timed(Module, {Sequential, Branches}) ->
    case proper_statem:run_commands(Module, Sequential) of
        {SeqHistory, State, ok} ->
            Env = seq_env(Sequential, SeqHistory),
            %% One parallel run at a time per node (the soak runs its cases in turn).
            Tab = ets:new(?RETURNS, [public, set, named_table]),
            try
                try pmap_timed(Branches, Env, Tab) of
                    Runs ->
                        {Result, Timing} = judge(Module, State, Env, Runs),
                        {Result, #{
                            history =>
                                {SeqHistory, [[{C, R} || {C, R, _, _, _, _} <- B] || B <- Runs]},
                            timing => Timing
                        }}
                catch
                    error:{'EXIT', {{Class, Reason}, Stack}} ->
                        %% A branch raised (BT-6511): the run's result, with what each
                        %% branch had done by then, not an exception that loses the case.
                        {{raised, Class, Reason, Stack}, #{
                            history => {SeqHistory, branch_progress(Tab, length(Branches))},
                            timing => []
                        }}
                end
            after
                ets:delete(Tab)
            end;
        {SeqHistory, _State, Failure} ->
            {Failure, #{history => {SeqHistory, []}, timing => []}}
    end.

%% The variables the prefix bound, as `run_commands` threads them.
seq_env(Commands, History) ->
    Sets = [N || {set, {var, N}, _} <- Commands],
    lists:reverse(lists:zip(Sets, [R || {_State, R} <- History])).

pmap_timed(Branches, Env, Tab) ->
    Parent = self(),
    Pids = [
        spawn_branch(Parent, Cmds, Env, Tab, I)
     || {I, Cmds} <- lists:zip(lists:seq(1, length(Branches)), Branches)
    ],
    [await_run(Pid, Pids) || Pid <- Pids].

%% `[[{Cmd, Result}]]`: what each branch had finished, in order, when a branch raised.
branch_progress(Tab, Count) ->
    [
        [
            {C, R}
         || {{done, _, _}, {C, R, _, _, _, _}} <- lists:sort(
                ets:match_object(Tab, {{done, I, '_'}, '_'})
            )
        ]
     || I <- lists:seq(1, Count)
    ].

%% As PropEr's `spawn_link_cp` does, scan done per branch in the parent before the spawn
%% and all: a branch starts with the parent's `$`-keys in its process dictionary (the runtime
%% reads some) and its own random state. Same start-up gap between branches as PropEr's own
%% runner, so the schedule the model sees does not change, only what is recorded and checked.
spawn_branch(Parent, Cmds, Env, Tab, Branch) ->
    Inherited = [
        KV
     || {K, _} = KV <- erlang:get(),
        is_atom(K),
        re:run(atom_to_list(K), ["^[$]"], [{capture, none}]) =:= match
    ],
    spawn_link(fun() ->
        lists:foreach(fun({K, V}) -> erlang:put(K, V) end, Inherited),
        proper_arith:rand_reseed(),
        Outcome =
            try
                {ok, execute_timed(Cmds, Env, Tab, Branch)}
            catch
                Class:Reason:Stack -> {'EXIT', {{Class, Reason}, Stack}}
            end,
        Parent ! {self(), Outcome}
    end).

await_run(Pid, Pids) ->
    receive
        {Pid, {ok, Run}} ->
            Run;
        {Pid, {'EXIT', _} = Err} ->
            %% Unlink first: a killed branch would take this process down with it.
            _ = [(unlink(P) andalso exit(P, kill)) || P <- Pids, P =/= Pid],
            erlang:error(Err)
    end.

%% `{Cmd, Result, Call, Return, CallSeq, ReturnSeq}`. Call and Return are monotonic
%% nanoseconds, kept for the report only: a coarse clock (Windows) gives equal values to
%% operations that ran one after the other. The order check uses the strictly increasing
%% sequence numbers (BT-6504). All are taken just outside the call, so the recorded interval
%% contains the true one, and a ReturnSeq lower than a CallSeq still means the first
%% operation had returned before the second was called.
execute_timed([], _Env, _Tab, _Branch) ->
    [];
execute_timed([{set, {var, N}, {call, M, F, A}} = Cmd | Rest], Env, Tab, Branch) ->
    M2 = proper_symb:eval(Env, M),
    F2 = proper_symb:eval(Env, F),
    A2 = proper_symb:eval(Env, A),
    S0 = beamtalk_test_unique:sequence(),
    T0 = erlang:monotonic_time(nanosecond),
    Res = apply(M2, F2, A2),
    T1 = erlang:monotonic_time(nanosecond),
    S1 = beamtalk_test_unique:sequence(),
    Entry = {Cmd, Res, T0, T1, S0, S1},
    ets:insert(Tab, [{N, T1}, {{done, Branch, N}, Entry}]),
    [Entry | execute_timed(Rest, [{N, Res} | Env], Tab, Branch)].

judge(Module, State, Env, Runs) ->
    Branches = [
        [
            #{n => N, call => Cmd, res => Res, t0 => T0, t1 => T1, s0 => S0, s1 => S1}
         || {{set, {var, N}, _} = Cmd, Res, T0, T1, S0, S1} <- Run
        ]
     || Run <- Runs
    ],
    Timing = timing(Branches),
    Result =
        case linearize(Module, State, Env, Branches, true) of
            true ->
                ok;
            false ->
                case linearize(Module, State, Env, Branches, false) of
                    true -> no_real_time_order;
                    false -> no_possible_interleaving
                end
        end,
    {Result, Timing}.

timing(Branches) ->
    case [T0 || B <- Branches, #{t0 := T0} <- B] of
        [] ->
            [];
        Calls ->
            Base = lists:min(Calls),
            [
                {N, I, T0 - Base, T1 - Base}
             || {I, B} <- lists:zip(lists:seq(1, length(Branches)), Branches),
                #{n := N, t0 := T0, t1 := T1} <- B
            ]
    end.

%% Does some order of all operations satisfy the postconditions, keep every branch's order
%% and (with `RealTime`) never put an operation before one that had already returned when
%% it was called? Depth first, with the dead ends `{remaining, state}` remembered.
linearize(Module, State, Env, Branches, RealTime) ->
    {Found, _Dead} = search(Module, State, Env, Branches, RealTime, #{}),
    Found.

search(_Module, _State, _Env, Branches, _RealTime, Dead) when
    Branches =:= []
->
    {true, Dead};
search(Module, State, Env, Branches, RealTime, Dead) ->
    case lists:all(fun(B) -> B =:= [] end, Branches) of
        true ->
            {true, Dead};
        false ->
            Key = {[{length(B), is_begun(B)} || B <- Branches], State},
            case maps:is_key(Key, Dead) of
                true -> {false, Dead};
                false -> try_heads(Module, State, Env, Branches, RealTime, Dead, Key, 1)
            end
    end.

try_heads(_Module, _State, _Env, Branches, _RealTime, Dead, Key, I) when I > length(Branches) ->
    {false, Dead#{Key => true}};
try_heads(Module, State, Env, Branches, RealTime, Dead, Key, I) ->
    case lists:nth(I, Branches) of
        [] ->
            try_heads(Module, State, Env, Branches, RealTime, Dead, Key, I + 1);
        [Op | Rest] ->
            case RealTime andalso returned_before(Op, Branches) of
                true ->
                    try_heads(Module, State, Env, Branches, RealTime, Dead, Key, I + 1);
                false ->
                    case step(Module, State, Env, Op) of
                        {Progress, State2, Env2} ->
                            Left =
                                case Progress of
                                    done -> Rest;
                                    midway -> [Op#{begun => true} | Rest]
                                end,
                            Branches2 = replace_nth(I, Left, Branches),
                            case search(Module, State2, Env2, Branches2, RealTime, Dead) of
                                {true, _} = Done ->
                                    Done;
                                {false, Dead2} ->
                                    try_heads(
                                        Module, State, Env, Branches, RealTime, Dead2, Key, I + 1
                                    )
                            end;
                        error ->
                            try_heads(Module, State, Env, Branches, RealTime, Dead, Key, I + 1)
                    end
            end
    end.

%% Another branch's next operation returned before this one was called, so it goes first.
%% (A later operation of that branch returned later still, so the head is enough.)
returned_before(#{s0 := S0, n := N}, Branches) ->
    lists:any(
        fun
            ([#{n := M, s1 := S1} | _]) -> M =/= N andalso S1 < S0;
            ([]) -> false
        end,
        Branches
    ).

is_begun([#{begun := true} | _]) -> true;
is_begun(_) -> false.

%% One instant of an operation: the whole of it (`done`), or the first of the two that
%% `Module:midway/3` gives it.
step(Module, State, Env, #{n := N, call := {set, _, {call, M, F, A}}, res := Res} = Op) ->
    Call = {call, proper_symb:eval(Env, M), proper_symb:eval(Env, F), proper_symb:eval(Env, A)},
    case is_begun([Op]) orelse Module:postcondition(State, Call, Res) of
        true ->
            Env2 = lists:keystore(N, 1, Env, {N, Res}),
            {Progress, State2} = progress(Module, State, Res, Call, is_begun([Op])),
            {Progress, proper_symb:eval(Env2, State2), Env2};
        false ->
            error
    end.

progress(Module, State, Res, Call, true) ->
    {done, Module:finish(State, Res, Call)};
progress(Module, State, Res, Call, false) ->
    case erlang:function_exported(Module, midway, 3) andalso Module:midway(State, Res, Call) of
        {midway, _} = Midway -> Midway;
        _ -> {done, Module:next_state(State, Res, Call)}
    end.

replace_nth(I, New, List) ->
    {Before, [_ | After]} = lists:split(I - 1, List),
    Before ++ [New | After].

%%% ---------------------------------------------------------------------
%%% Counterexample file
%%% ---------------------------------------------------------------------

%% Writes `{Key, Value}.` terms, one per line, readable by `file:consult/1`.
save(Opts, Info, Commands) ->
    Dir = maps:get(failure_dir, Opts, failure_dir()),
    File = file_in(Dir, maps:get(module, Info), maps:get(kind, Info), maps:get(tag, Info)),
    ok = filelib:ensure_path(Dir),
    Terms =
        [
            {module, maps:get(module, Info)},
            {kind, maps:get(kind, Info)},
            {seed, maps:get(seed, Info)},
            {size, maps:get(size, Info)},
            {cases, maps:get(cases, Info)},
            {case_index, maps:get(case_index, Info)},
            {shrunk, maps:get(shrunk, Info)},
            {result, maps:get(result, Info)}
        ] ++ timing_terms(maps:get(timing, Info, undefined)) ++ [{commands, Commands}],
    Text = [io_lib:format("~0tp.~n", [Term]) || Term <- Terms],
    ok = file:write_file(File, unicode:characters_to_binary(Text)),
    File.

-doc "The default counterexample file of `Module`'s `Kind` property for `Tag` (the case index, or the first seed component for a soak).".
-spec failure_file(module(), kind(), string()) -> file:filename().
failure_file(Module, Kind, Tag) -> file_in(failure_dir(), Module, Kind, Tag).

file_in(Dir, Module, Kind, Tag) ->
    filename:join(Dir, lists:flatten(io_lib:format("~s-~s-~s.term", [Module, Kind, Tag]))).

%% `_build/test/model-failures`, found from where this app's beams were loaded so it
%% does not depend on the node's working directory (the isolation runner starts each
%% module's node in a directory of its own).
failure_dir() ->
    case code:lib_dir(beamtalk_test_support) of
        {error, _} -> filename:join(["_build", "test", "model-failures"]);
        LibDir -> filename:join([filename:dirname(filename:dirname(LibDir)), "model-failures"])
    end.

%% `{real_time, [{Var, Branch, CallNs, ReturnNs}]}`: nanoseconds from the first call of the
%% run, so a reader sees which command returned before which was called.
timing_terms(Timing) when is_list(Timing), Timing =/= [] -> [{real_time, Timing}];
timing_terms(_) -> [].

report_timing(Timing) when is_list(Timing), Timing =/= [] ->
    io:format("  real-time order of the failing run {var, branch, call_ns, return_ns}:~n~tp~n", [
        Timing
    ]);
report_timing(_) ->
    ok.

report_first_failure(undefined) ->
    ok;
report_first_failure({Result, History}) ->
    io:format(
        "  first failing run (before shrinking): ~tp~n  end of its history: ~tp~n",
        [Result, History]
    ).

%% The counterexample term in the log: ci-triage.yml reads logs and cannot download artifacts.
report(Info, Commands) ->
    io:format(
        "~p: ~p model property failed (case ~b of ~b, seed ~w, shrunk ~p)~n"
        "  counterexample:~n~tp~n"
        "  saved: ~s~n",
        [
            maps:get(module, Info),
            maps:get(kind, Info),
            maps:get(case_index, Info),
            maps:get(cases, Info),
            maps:get(seed, Info),
            maps:get(shrunk, Info),
            Commands,
            maps:get(file, Info)
        ]
    ).
