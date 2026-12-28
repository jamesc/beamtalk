%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_hot_reload).

%%% **DDD Context:** Hot Reload Context

-moduledoc """
Hot reload domain service for state migration during code upgrades.

This domain service implements the StateMigrator pattern from the DDD model.
It centralizes code_change/3 logic for OTP hot code upgrade, providing a
consistent state migration strategy across all gen_server behaviors in the
runtime.

**Current Migrations:**
- Rewrites `__class__` → `$beamtalk_class` tag key for actors
  with legacy state maps.
- Field migration — when Extra contains `#{module := Module}`, delegates to
  `beamtalk_shape_migration:migrate/3` (ADR 0123 Phase 2, BT-3536): runs the
  class's migration chain (if any `'shape_migrations'` are declared — none
  are, until Phase 3 ships the `shapeVersion:`/`migrateFromVN:` language
  surface) and reconciles the result against the **flattened** declared
  field list (inherited fields included, BT-3531), defaulting from
  `Module:init(#{'__skip_initialize__' => true})` (BT-3532). This module's
  own job is narrower now: read `'__shape_version__'` from the *old* state
  before any new default seeds it (`migrate_state/3`'s read-before-seed,
  BT-3534), strip/re-attach the internal keys `beamtalk_shape_migration`
  never sees, and let a migration failure propagate as `{error, _}` so
  `change_all/3`'s suspend-on-failure path (BT-3534) catches
  it — unchanged from before this delegation.

**References:**
- docs/beamtalk-ddd-model.md (Hot Reload Context, StateMigrator)
- docs/ADR/0123-versioned-state-migration.md
- http://erlang.org/doc/design_principles/appup_cookbook.html
""".

-include("beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").
-include_lib("beamtalk_runtime/include/beamtalk_sentinel_tags.hrl").

%% How long one reload waits for all its actors together before reporting the ones
%% still not upgraded as `timeout` (BT-6766).
-define(CHANGE_WAIT_MS, 5000).
%% How many actors of one reload migrate at the same time (BT-6766). It bounds the
%% migrations, not the actors waited for: a busy actor takes no place until it
%% is free, so busy actors never hold up idle ones.
-define(MAX_CONCURRENT_CHANGES, 50).
%% Bounds the resume after a successful change (BT-5084). The suspend and the
%% change themselves wait without a bound: the worker, not the caller, owns the
%% suspension, and a dead actor ends the wait. A wedged actor therefore parks the
%% worker until it recovers or dies (BT-5110); giving up would need a resume
%% queued behind the stale suspend, which can un-suspend a failed migration.
-define(RESUME_TIMEOUT_MS, 60000).
%% Re-suspends when an overlapping reload resumed the actor under us.
-define(CHANGE_RETRIES, 3).
%% How often a crashed worker is replaced before the reload reports the crash.
-define(WORKER_REPLACEMENTS, 3).

%% Public API
-export([
    code_change/3,
    trigger_code_change/2,
    trigger_code_change/3,
    trigger_code_change/4,
    trigger_code_changes/1,
    trigger_code_changes/2,
    failures_left_suspended/1,
    failures_still_busy/1,
    failures_not_upgraded/1
]).

-ifdef(TEST).
-export([change_then_resume/4]).
-endif.

%% One module's actors to upgrade, with the `Extra` their `code_change/3` gets.
-type change() :: {Module :: atom(), [pid()], Extra :: term()}.
%% `{ok, Upgraded, Failures}`: how many actors were upgraded, and why the others
%% were not.
-type change_result() :: {ok, non_neg_integer(), [{pid(), term()}]}.
-type change_opts() :: #{change_wait_ms => pos_integer(), max_concurrent => pos_integer()}.

-export_type([change/0, change_result/0, change_opts/0]).

%% One actor to upgrade; `Index` is the place of its change in the reload.
-type job() :: {Index :: pos_integer(), pid(), Module :: atom(), Extra :: term()}.
-type worker() :: {
    Job :: pos_integer(), Monitor :: reference(), job(), Crashes :: non_neg_integer()
}.
-type workers() :: #{pid() => worker()}.
-type start_fun() :: fun((pos_integer(), job()) -> {ok, {pid(), reference()}} | system_limit).

%%====================================================================
%% Public API
%%====================================================================

-doc """
Migrate state during hot code upgrade.

This is the domain service implementation of OTP's code_change/3 callback.
Called by all gen_server behaviors in the runtime when BEAM loads a new
version of a module.

**Current Migrations:**
- Rewrites `__class__` → `$beamtalk_class` for legacy actor state maps.
  Idempotent: already-migrated state is returned unchanged.
- When Extra is `#{module := Module}`, migrates actor state by calling
  the module's init to get new defaults, then merging (ADR 0123 Phase 0,
  BT-3534). `Extra` carries only the module — the flattened field list is
  derived from the state's own class tag, not passed by the caller.
""".
%% @param OldVsn The old version (either {down, Vsn} or Vsn atom/term) — ignored;
%%        the state's own '__shape_version__' is the source of truth (ADR 0123).
%% @param State The current gen_server state
%% @param Extra Application-specific upgrade data passed via sys:change_code/4
%% @returns {ok, NewState} on success, or {error, Reason} on failure
-spec code_change(OldVsn :: term(), State :: term(), Extra :: term()) ->
    {ok, NewState :: term()} | {error, Reason :: term()}.
code_change(_OldVsn, State, #{module := Module} = Extra) when is_map(State), is_atom(Module) ->
    %% Field migration during hot reload
    ?LOG_DEBUG("code_change: field migration", #{
        module => Module,
        domain => [beamtalk, runtime]
    }),
    MigratedState = maybe_migrate_class_key(State),
    SkipStrayWarning = maps:get(skip_stray_warning, Extra, false),
    beamtalk_migration_status:track(
        beamtalk_tagged_map:class_of(MigratedState, unknown),
        fun() -> migrate_state(MigratedState, Module, SkipStrayWarning) end
    );
code_change(_OldVsn, State, _Extra) when is_map(State) ->
    ?LOG_DEBUG("code_change: class key migration check", #{domain => [beamtalk, runtime]}),
    {ok, maybe_migrate_class_key(State)};
code_change(_OldVsn, State, _Extra) ->
    {ok, State}.

-doc """
Trigger code_change for a list of actor PIDs after module reload.

Calls sys:change_code/4 for each actor PID with empty Extra.
""".
%% @param Module The module that was reloaded
%% @param Pids List of actor PIDs to upgrade
%% @returns {ok, Upgraded, Failures} where Upgraded is count of successes
%%          and Failures is list of {Pid, Reason} tuples
-spec trigger_code_change(atom(), [pid()]) ->
    {ok, non_neg_integer(), [{pid(), term()}]}.
trigger_code_change(Module, Pids) ->
    trigger_code_change(Module, Pids, []).

-doc """
Trigger code_change for a list of actor PIDs with Extra data.

Extra can be `#{module := Module}` to enable field migration (ADR 0123
Phase 0, BT-3534). Calls sys:change_code/4 for each actor PID. Failures
are collected but do not prevent other actors from being upgraded — and,
per BT-3534, a failed actor is left **suspended** rather than resumed
onto new code with its old-shaped state (see `change_all/3`).
""".
-spec trigger_code_change(atom(), [pid()], term()) ->
    {ok, non_neg_integer(), [{pid(), term()}]}.
trigger_code_change(Module, Pids, Extra) ->
    trigger_code_change(Module, Pids, Extra, #{}).

-doc """
`trigger_code_change/3` with the options of `trigger_code_changes/2`.
""".
-spec trigger_code_change(atom(), [pid()], term(), change_opts()) -> change_result().
trigger_code_change(Module, Pids, Extra, Opts) ->
    [Result] = trigger_code_changes([{Module, Pids, Extra}], Opts),
    Result.

-doc "`trigger_code_changes/2` with the default options.".
-spec trigger_code_changes([change()]) -> [change_result()].
trigger_code_changes(Changes) ->
    trigger_code_changes(Changes, #{}).

-doc """
Upgrade the actors of every module in `Changes`, answering one result per entry,
in order. This is one reload's work: a class and its loaded subclasses.

**Parallel, with one deadline (BT-6766).** Every actor is asked to suspend at
once, each by a worker of its own, so an actor that is busy in a long method
delays nobody else. The call answers when all are done, or after `change_wait_ms`
(default 5000) in total, however many actors are still busy; those are reported
as `timeout`. At most `max_concurrent` (default 50) migrations run at the same
time; an actor waiting for its turn is suspended already. The bound ends with the
deadline: what is left then runs as soon as it can.

So migration hooks of one reload overlap, and every other actor being upgraded is
suspended or migrating while a hook runs. A hook must not wait for one of them:
two that wait for each other both time out, and both actors stay suspended.

**An actor reported as `timeout` is still upgraded** once it is free: its worker
keeps waiting, and the suspend request is in the actor's mailbox. An Erlang
process takes its mailbox in order, so messages that arrived before the request
are handled first, by the new code on the old state.

A test of the timeout path passes a short `change_wait_ms` rather than waiting for
the default to expire (BT-6081).

**All or none start (BT-6961).** No actor is suspended until every worker exists. If
the node has no room for one of them, no actor of this reload is upgraded: each is left
as it was, with its old state, and is reported as `{not_upgraded, Error}`. A running
actor runs on; one that an earlier failed migration suspended stays suspended. A later
reload upgrades both.
""".
-spec trigger_code_changes([change()], change_opts()) -> [change_result()].
trigger_code_changes(Changes, Opts) ->
    WaitMs = maps:get(change_wait_ms, Opts, ?CHANGE_WAIT_MS),
    Limit = maps:get(max_concurrent, Opts, ?MAX_CONCURRENT_CHANGES),
    Jobs = [
        {Index, Pid, Module, Extra}
     || {Index, {Module, Pids, Extra}} <- lists:enumerate(Changes), Pid <- Pids
    ],
    ?LOG_DEBUG("Triggering code_change", #{
        modules => [Module || {Module, _, _} <- Changes],
        actor_count => length(Jobs),
        domain => [beamtalk, runtime]
    }),
    Outcomes = change_all(Jobs, WaitMs, Limit),
    ByChange = maps:groups_from_list(
        fun({{Index, _, _, _}, _}) -> Index end,
        fun({{_, Pid, _, _}, Outcome}) -> {Pid, Outcome} end,
        lists:zip(Jobs, Outcomes)
    ),
    [
        change_result(Module, maps:get(Index, ByChange, []))
     || {Index, {Module, _, _}} <- lists:enumerate(Changes)
    ].

-spec change_result(atom(), [{pid(), ok | {error, term()}}]) -> change_result().
change_result(Module, Outcomes) ->
    Failures = [{Pid, Reason} || {Pid, {error, Reason}} <- Outcomes],
    Upgraded = length(Outcomes) - length(Failures),
    log_still_busy(Module, [Pid || {Pid, _} <- failures_still_busy(Failures)]),
    case Failures of
        [] ->
            ?LOG_DEBUG("code_change complete", #{
                module => Module,
                upgraded => Upgraded,
                domain => [beamtalk, runtime]
            });
        _ ->
            ?LOG_WARNING("code_change complete with failures", #{
                module => Module,
                upgraded => Upgraded,
                failure_count => length(Failures),
                domain => [beamtalk, runtime]
            })
    end,
    {ok, Upgraded, Failures}.

%% Never silent (BT-5021): the reload answers while these are not upgraded yet. A
%% failure that lands later is reported by `report_late_failure/3`.
-spec log_still_busy(atom(), [pid()]) -> ok.
log_still_busy(_Module, []) ->
    ok;
log_still_busy(Module, Pids) ->
    ?LOG_ERROR(
        #{
            msg =>
                <<"code change still running; each actor is resumed if its change succeeds and left suspended if it fails">>,
            module => Module,
            pids => Pids
        },
        #{domain => [beamtalk, runtime]}
    ).

-doc """
The subset of `trigger_code_change/3`'s `Failures` whose actor is really left
suspended (BT-5110): a migration that returned `{error, _}`, tagged
`{left_suspended, Reason}` by `change_then_resume/4`, plus a crashed worker (it may have
left an ownerless suspension). A `timeout` (the worker may
still resume the actor), `retries_exhausted` (an overlapping reload resumed it),
or `noproc` (the actor is dead) is not suspended and must not be
reported as such (`instances_suspended`).
""".
-spec failures_left_suspended([{pid(), term()}]) -> [{pid(), term()}].
failures_left_suspended(Failures) ->
    %% A crashed worker (killed after its suspend succeeded) may leave an ownerless
    %% suspension, so it is reported too; an unowned suspension is what the finding exists for.
    [
        F
     || {_Pid, Reason} = F <- Failures,
        case Reason of
            {left_suspended, _} -> true;
            {_, worker_crashed} -> true;
            _ -> false
        end
    ].

-doc """
The subset of `trigger_code_changes/2`'s `Failures` that had not finished when
the reload stopped waiting (BT-6766): the actor was busy in a method, or its
migration is slow. It is upgraded once it is free.
""".
-spec failures_still_busy([{pid(), term()}]) -> [{pid(), term()}].
failures_still_busy(Failures) ->
    [F || {_Pid, timeout} = F <- Failures].

-doc """
The subset of `trigger_code_changes/2`'s `Failures` that the reload did not touch,
because the node had no room for its worker processes (BT-6961): the actors run with
their old state until the next reload. Each reason holds a `#beamtalk_error{}`.
""".
-spec failures_not_upgraded([{pid(), term()}]) -> [{pid(), term()}].
failures_not_upgraded(Failures) ->
    [F || {_Pid, {not_upgraded, _}} = F <- Failures].

%%====================================================================
%% Internal functions
%%====================================================================

-doc """
Migrate old `__class__` tag key to `$beamtalk_class`.

Idempotent: migration may add the new key and/or remove the old key,
but will not change an existing `$beamtalk_class` value.
Only adds the new key when the legacy value is an atom (actor class names);
when both keys exist, the legacy key is removed regardless to complete cleanup.
""".
-spec maybe_migrate_class_key(map()) -> map().
maybe_migrate_class_key(State) ->
    ClassKey = beamtalk_tagged_map:class_key(),
    case {maps:find(ClassKey, State), maps:find('__class__', State)} of
        {error, {ok, Class}} when is_atom(Class) ->
            %% New key missing, old key present - migrate and remove legacy key
            maps:remove('__class__', State#{ClassKey => Class});
        {{ok, _}, {ok, _}} ->
            %% Both keys present - keep new key, remove legacy key
            maps:remove('__class__', State);
        _ ->
            State
    end.

-doc """
Migrate actor state during hot reload by delegating to
`beamtalk_shape_migration:migrate/3` (ADR 0123 Phase 2, BT-3536).

**Read before seed.** `'__shape_version__'` is read from the *incoming*
`OldState` before anything from the new module's defaults can overwrite it
— the ordering BT-3534 established, still required now that the version
feeds `migrate/3`'s `FromVersion` argument (rather than just being
restamped unchanged).

Strips the internal keys (`beamtalk_tagged_map:internal_fields/0`) before
calling `beamtalk_shape_migration:migrate/3` — its `Fields` contract is user
fields only, no `'$beamtalk_class'`/`'__methods__'`/etc. — and re-attaches
them from `Module:init(#{'__skip_initialize__' => true})`'s own defaults on
success, the same "internal keys come from the new module" rule
`migrate_fields/2` (this function's ADR 0123 Phase 0/1 predecessor) used,
finally overlaying `migrate/3`'s returned `ToVersion` as the new
`'__shape_version__'`.

A migration failure (a raising `migrateFromVN:` hook, or a typed field left
unset — see `beamtalk_shape_migration:migrate/3`) returns `{error, _}`
unchanged: `code_change/3`'s caller, `change_all/3`, already treats any
non-`{ok, _}` return as "leave this pid suspended, state intact" (BT-3534) —
the same suspend-on-failure contract the migration hook napkin spike
(BT-3535) exercised, generalised here to the whole chain.

**`SkipStrayWarning`** (BT-3543): `true` when the class-level reload
orchestration (`beamtalk_repl_loader_activate:hot_reload_instances/1`) already ran
`beamtalk_shape_migration:check_stray_migrations/1` once for this class
before triggering `code_change/3` across its live instances — passed through
so this per-instance call does not repeat that same class-process check (and
any resulting `?LOG_WARNING`) once per live instance.
""".
-spec migrate_state(map(), atom(), boolean()) -> {ok, map()} | {error, term()}.
migrate_state(OldState, Module, SkipStrayWarning) ->
    %% BT-3534/BT-3536: read-before-seed — capture the old version before
    %% anything below can seed a different one. Absent means version 1.
    OldShapeVersion = maps:get('__shape_version__', OldState, 1),
    ClassName = beamtalk_tagged_map:class_of(OldState, unknown),
    InternalKeys = beamtalk_tagged_map:internal_fields(),
    OldInternalKeys = maps:with(InternalKeys, OldState),
    UserFields = maps:without(InternalKeys, OldState),
    MigrateOpts = #{skip_stray_warning => SkipStrayWarning},
    case beamtalk_shape_migration:migrate(ClassName, OldShapeVersion, UserFields, MigrateOpts) of
        {ok, NewFields, NewShapeVersion} ->
            BaseState = seed_internal_keys(ClassName, Module, InternalKeys, OldInternalKeys),
            {ok, maps:merge(BaseState, NewFields#{'__shape_version__' => NewShapeVersion})};
        {error, _BeamtalkError} = Err ->
            Err
    end.

-doc """
Seed the internal keys (`'$beamtalk_class'`, `'__class_mod__'`,
`'__methods__'`, `'__registry_pid__'`) from the freshly reloaded module's own
`init(#{'__skip_initialize__' => true})` defaults — the updated method
table, in particular, must come from the *new* code, never carried over from
old state. Falls back to `FallbackKeys` (the incoming state's own internal
keys, unchanged) when `init/1` is not usable — the same "keep what we had"
degrade the pre-BT-3536 `migrate_fields/3` fell back to wholesale, now
scoped to just the internal keys since `beamtalk_shape_migration`'s own
reconcile step degrades the user fields independently — with a
`?LOG_WARNING` naming the returned shape.
""".
-spec seed_internal_keys(atom(), atom(), [atom()], map()) -> map().
seed_internal_keys(ClassName, Module, InternalKeys, FallbackKeys) ->
    case
        try
            Module:init(#{?BT_SKIP_INITIALIZE_KEY => true})
        catch
            InitClass:InitReason:Stack -> {init_error, InitClass, InitReason, Stack}
        end
    of
        {ok, NewDefaults} when is_map(NewDefaults) ->
            lists:foldl(
                fun(Key, Acc) ->
                    % elp:fixme W0032 maps:find with complex branch logic
                    case maps:find(Key, NewDefaults) of
                        {ok, Val} -> Acc#{Key => Val};
                        error -> Acc
                    end
                end,
                #{},
                InternalKeys
            );
        Other ->
            ?LOG_WARNING(
                "Hot reload: unexpected init/1 return while seeding internal keys",
                #{
                    class => ClassName,
                    module => Module,
                    returned => Other,
                    domain => [beamtalk, runtime]
                }
            ),
            FallbackKeys
    end.

-doc """
Change every job's actor, answering the outcomes in the order of `Jobs`.

**Suspend-on-failure** (ADR 0123 §3, BT-3534): only a *successful*
`sys:change_code/4` resumes the actor. A pid whose `code_change` fails —
returns `{error, _}`, or raises (`sys`'s own `system_code_change/4` wraps
the callback in a bare catch, so a throw or exit becomes `{error, Reason}`
before it ever reaches here) — is left suspended, state intact,
`'__shape_version__'` unchanged; resuming it would run new code on top of
its still-old-shaped state, the exact outcome this rule exists to
prevent. `sys:get_state/1` still works for inspection while suspended.
The next reload re-suspends — `sys:suspend/1` is idempotent on an
already-suspended pid — and retries the migration from the old version. A
`sys:resume/1` failure after a *successful* `change_code` (e.g. the pid exits in
the gap) is swallowed: it must not turn a successful migration into a reported
failure.

**Who owns the suspension (BT-5084).** The suspend / change / resume sequence
runs in a worker process per actor, so the actor is never left suspended by
anything but a failed migration. If the reloading process dies, or stops
waiting at the deadline (`{error, timeout}`), the worker carries on: a change that
finishes late resumes the actor only if it succeeded. A second reload that
starts while the first migration is still running waits behind it, then retries.
Only a migration that returned `{error, _}` stays suspended; it is logged at
ERROR by the worker, and the reload reports those pids (`instances_suspended`).

**A worker that is killed (BT-6961)** leaves its actor suspended, whether it was still
waiting for its turn or the change was running. While the reload waits, another worker
takes its place and changes the actor again, which a migration allows: it starts from
the version the state then has. A worker killed after the reload stopped waiting is not
replaced: its actor stays suspended until the class is reloaded again.

**One worker per actor, not a pool.** A worker is occupied for as long as its actor is
busy, so with fewer workers than actors the busy ones would hold up the idle ones.
""".
-spec change_all([job()], pos_integer(), pos_integer()) ->
    [ok | {error, term()}].
change_all([], _WaitMs, _Limit) ->
    [];
change_all(Jobs, WaitMs, Limit) ->
    %% An alias: once we stop waiting, a worker's late message is dropped at the
    %% source instead of sitting in this (possibly long-lived) mailbox.
    Alias = alias([explicit_unalias]),
    %% BT-5136: who owns reporting a failure that lands after the caller stopped
    %% waiting, one slot per worker. 0 = undecided, 1 = the worker delivered its
    %% result to the caller, 2 = the caller gave up. Whoever moves it off 0 first
    %% decides, so a failure is reported exactly once: by the caller's reply, or
    %% by the worker.
    Claims = atomics:new(length(Jobs), []),
    Caller = self(),
    Start = fun(Job, {_, Pid, Module, Extra}) ->
        beamtalk_late_spawn:attempt(fun() ->
            spawn_monitor(fun() ->
                change_worker(Pid, Module, Extra, {Caller, Alias}, {Claims, Job}, WaitMs)
            end)
        end)
    end,
    case start_workers(lists:enumerate(Jobs), Start, #{}) of
        {ok, Workers} ->
            Timer = erlang:start_timer(WaitMs, self(), Alias),
            maps:foreach(fun(Worker, _) -> Worker ! {start, Alias} end, Workers),
            Outcomes = collect(#{
                alias => Alias,
                timer => Timer,
                claims => Claims,
                wait_ms => WaitMs,
                start => Start,
                workers => Workers,
                free => Limit,
                waiting => queue:new(),
                changing => #{},
                outcomes => #{}
            }),
            _ = erlang:cancel_timer(Timer),
            unalias(Alias),
            flush(Alias, Timer),
            [maps:get(Job, Outcomes) || Job <- lists:seq(1, length(Jobs))];
        {system_limit, Started} ->
            maps:foreach(
                fun(Worker, {_Job, Mon, _Change, _Crashes}) ->
                    Worker ! {call_off, Alias},
                    erlang:demonitor(Mon, [flush])
                end,
                Started
            ),
            unalias(Alias),
            Error = not_upgraded_error(),
            ?LOG_ERROR("Hot reload: no instance was upgraded", #{
                reason => system_limit,
                instance_count => length(Jobs),
                domain => [beamtalk, runtime]
            }),
            [{error, {not_upgraded, Error}} || _ <- Jobs]
    end.

%% One worker per job, each waiting for `start` or `call_off`; `{system_limit, Started}`
%% if the node has no room for all of them.
-spec start_workers([{pos_integer(), job()}], start_fun(), workers()) ->
    {ok, workers()} | {system_limit, workers()}.
start_workers([], _Start, Workers) ->
    {ok, Workers};
start_workers([{Job, Change} | Jobs], Start, Workers) ->
    case Start(Job, Change) of
        {ok, {Worker, Mon}} ->
            start_workers(Jobs, Start, Workers#{Worker => {Job, Mon, Change, 0}});
        system_limit ->
            {system_limit, Workers}
    end.

-spec not_upgraded_error() -> #beamtalk_error{}.
not_upgraded_error() ->
    beamtalk_error:with_message(
        beamtalk_late_spawn:no_room_error('Behaviour', reload),
        <<"the reload upgraded no instance: the node is at its process limit">>
    ).

%% Hands out the turns and gathers the outcomes until every worker has reported or
%% the deadline passes. `workers` are the ones still to report, `waiting` those with
%% a suspended actor and no turn yet, `changing` those that have one.
-spec collect(map()) -> #{pos_integer() => ok | {error, term()}}.
collect(#{workers := Workers, outcomes := Outcomes}) when map_size(Workers) =:= 0 ->
    Outcomes;
collect(#{alias := Alias, timer := Timer, workers := Workers} = Collector) ->
    receive
        {Alias, suspended, Worker} ->
            #{waiting := Waiting} = Collector,
            collect(grant_turns(Collector#{waiting := queue:in(Worker, Waiting)}));
        {Alias, changed, Worker, Outcome} ->
            Worker ! {result_received, Alias},
            collect(finished(Worker, Outcome, Collector));
        {'DOWN', Mon, process, Worker, Reason} when
            element(2, map_get(Worker, Workers)) =:= Mon
        ->
            collect(crashed(Worker, Reason, Collector));
        {timeout, Timer, Alias} ->
            maps:fold(
                fun(Worker, {Job, Mon, _Change, _Crashes}, Acc) ->
                    Acc#{Job => stop_waiting(Worker, Job, Mon, Collector)}
                end,
                maps:get(outcomes, Collector),
                Workers
            )
    end.

-spec grant_turns(map()) -> map().
grant_turns(#{free := 0} = Collector) ->
    Collector;
grant_turns(#{alias := Alias, free := Free, waiting := Waiting, changing := Changing} = Collector) ->
    case queue:out(Waiting) of
        {empty, _} ->
            Collector;
        {{value, Worker}, Rest} ->
            case is_map_key(Worker, maps:get(workers, Collector)) of
                true ->
                    Worker ! {go, Alias},
                    grant_turns(Collector#{
                        free := Free - 1, waiting := Rest, changing := Changing#{Worker => true}
                    });
                false ->
                    %% It crashed while it waited.
                    grant_turns(Collector#{waiting := Rest})
            end
    end.

-spec finished(pid(), ok | {error, term()}, map()) -> map().
finished(Worker, Outcome, Collector) ->
    {{Job, _Mon, _Change, _Crashes}, Left} = forget(Worker, Collector),
    with_outcome(Job, Outcome, Left).

-spec with_outcome(pos_integer(), ok | {error, term()}, map()) -> map().
with_outcome(Job, Outcome, #{outcomes := Outcomes} = Collector) ->
    Collector#{outcomes := Outcomes#{Job => Outcome}}.

%% The worker no longer counts, and its turn goes to another one.
-spec forget(pid(), map()) -> {worker(), map()}.
forget(Worker, #{workers := Workers, changing := Changing, free := Free} = Collector) ->
    {{_Job, Mon, _Change, _Crashes} = Entry, Left} = maps:take(Worker, Workers),
    erlang:demonitor(Mon, [flush]),
    Without = Collector#{workers := Left},
    case maps:take(Worker, Changing) of
        {true, StillChanging} ->
            {Entry, grant_turns(Without#{changing := StillChanging, free := Free + 1})};
        error ->
            {Entry, Without}
    end.

%% Its actor may be suspended, before, during or after the change: a new worker does
%% the whole change again. Only if none can be started, or they keep crashing, is the
%% crash the outcome.
-spec crashed(pid(), term(), map()) -> map().
crashed(Worker, Reason, #{alias := Alias, claims := Claims, start := Start} = Collector) ->
    {{Job, _Mon, {_, Pid, Module, _} = Change, Crashes}, Left} = forget(Worker, Collector),
    ?LOG_ERROR(
        #{msg => <<"code change worker crashed">>, module => Module, pid => Pid},
        #{reason => Reason, crashes => Crashes + 1, domain => [beamtalk, runtime]}
    ),
    %% The dead worker may have claimed the report without sending it.
    ok = atomics:put(Claims, Job, 0),
    case Crashes < ?WORKER_REPLACEMENTS andalso Start(Job, Change) of
        {ok, {Next, Mon}} ->
            Next ! {start, Alias},
            #{workers := Workers} = Left,
            Left#{workers := Workers#{Next => {Job, Mon, Change, Crashes + 1}}};
        _ ->
            with_outcome(Job, {error, {Reason, worker_crashed}}, Left)
    end.

%% The deadline passed. The worker keeps the suspension, no longer needs a turn,
%% and resumes the actor once the change has succeeded.
-spec stop_waiting(pid(), pos_integer(), reference(), map()) -> ok | {error, term()}.
stop_waiting(Worker, Job, Mon, #{alias := Alias, claims := Claims, wait_ms := WaitMs}) ->
    Worker ! {go, Alias},
    erlang:demonitor(Mon, [flush]),
    case atomics:compare_exchange(Claims, Job, 0, 2) of
        ok ->
            {error, timeout};
        _ ->
            %% The worker finished in the same instant and is sending its result:
            %% that is the real outcome. Bounded: if the worker died between its
            %% claim and the send, report a timeout rather than block the
            %% reloading process.
            receive
                {Alias, changed, Worker, Outcome} ->
                    Worker ! {result_received, Alias},
                    Outcome
            after WaitMs ->
                {error, timeout}
            end
    end.

%% Drop what reached this mailbox before the alias and the timer were stopped.
-spec flush(reference(), reference()) -> ok.
flush(Alias, Timer) ->
    receive
        {Alias, suspended, _} -> flush(Alias, Timer);
        {Alias, changed, _, _} -> flush(Alias, Timer);
        {timeout, Timer, Alias} -> flush(Alias, Timer)
    after 0 ->
        ok
    end.

%% One actor's change, in a process of its own. It touches the actor only once the
%% reloading process has all its workers.
-spec change_worker(
    pid(),
    atom(),
    term(),
    {pid(), reference()},
    {atomics:atomics_ref(), pos_integer()},
    pos_integer()
) -> ok.
change_worker(Pid, Module, Extra, {Caller, Alias} = Reload, Claim, WaitMs) ->
    CallerMon = erlang:monitor(process, Caller),
    Start =
        receive
            {start, Alias} -> true;
            {call_off, Alias} -> false;
            %% Killed while it started its workers: those that exist do their part.
            {'DOWN', CallerMon, process, _, _} -> true
        end,
    erlang:demonitor(CallerMon, [flush]),
    case Start of
        true -> change_actor(Pid, Module, Extra, Reload, Claim, WaitMs);
        false -> ok
    end.

-spec change_actor(
    pid(),
    atom(),
    term(),
    {pid(), reference()},
    {atomics:atomics_ref(), pos_integer()},
    pos_integer()
) -> ok.
change_actor(Pid, Module, Extra, {Caller, Alias}, {Claims, Job}, WaitMs) ->
    Turn = fun() -> await_turn(Caller, Alias) end,
    Outcome = run_change(Pid, Module, Extra, ?CHANGE_RETRIES, Turn),
    case atomics:compare_exchange(Claims, Job, 0, 1) of
        ok ->
            CallerMon = erlang:monitor(process, Caller),
            Alias ! {Alias, changed, self(), Outcome},
            await_result_received(Module, Pid, Outcome, Alias, CallerMon, WaitMs);
        _ ->
            report_late_failure(Module, Pid, Outcome)
    end.

%% The actor is suspended: wait for a turn to migrate it. The reloading process
%% gives one to every worker when it stops waiting, and its death counts as one,
%% so a suspended actor is never left behind.
-spec await_turn(pid(), reference()) -> ok.
await_turn(Caller, Alias) ->
    CallerMon = erlang:monitor(process, Caller),
    Alias ! {Alias, suspended, self()},
    receive
        {go, Alias} -> ok;
        {'DOWN', CallerMon, process, _, _} -> ok
    end,
    erlang:demonitor(CallerMon, [flush]),
    ok.

%% BT-5167: the worker delivered a failed result, but the caller may have died
%% before reading it (the send to a dead alias is silently dropped). The caller
%% acks a result it read; a failure with no ack and a dead caller is reported
%% here. A caller that is alive yet never acks (it answered `timeout` in the
%% instant the worker claimed) is covered by the bounded wait.
-spec await_result_received(
    atom(), pid(), ok | {error, term()}, reference(), reference(), pos_integer()
) -> ok.
await_result_received(_Module, _Pid, ok, _Alias, CallerMon, _WaitMs) ->
    erlang:demonitor(CallerMon, [flush]),
    ok;
await_result_received(Module, Pid, Failure, Alias, CallerMon, WaitMs) ->
    receive
        {result_received, Alias} ->
            erlang:demonitor(CallerMon, [flush]),
            ok;
        {'DOWN', CallerMon, process, _, _} ->
            %% The caller may have acked just before dying.
            receive
                {result_received, Alias} -> ok
            after 0 ->
                report_late_failure(Module, Pid, Failure)
            end
    after WaitMs * 2 ->
        erlang:demonitor(CallerMon, [flush]),
        report_late_failure(Module, Pid, Failure)
    end.

-doc """
A migration that failed after the reloading process stopped waiting (BT-5136):
the reload already answered `timeout`, so nothing would otherwise tell the user
the actor is now left suspended. Reports it through the workspace's reload
findings (`beamtalk_workspace_callback:report_late_hot_reload_failure/3`) when a
workspace is running; the worker's ERROR log stays the only record otherwise.
Never raises.
""".
-spec report_late_failure(atom(), pid(), ok | {error, term()}) -> ok.
report_late_failure(Module, Pid, {error, {left_suspended, _}} = Failure) ->
    try
        _ = beamtalk_workspace_callback:report_late_hot_reload_failure(Module, Pid, Failure),
        ok
    catch
        Class:Reason ->
            ?LOG_WARNING(
                "Could not report a late hot-reload failure",
                #{error_class => Class, reason => Reason, domain => [beamtalk, runtime]}
            ),
            ok
    end;
report_late_failure(_Module, _Pid, _Result) ->
    ok.

%% The suspend / change_code / resume sequence for one actor. Runs in its
%% `change_worker/6`; `AwaitTurn` returns when the suspended actor may migrate.
%%
%% Both `sys` calls wait with `infinity`: the caller's wait is bounded on its own
%% (?CHANGE_WAIT_MS), and a dead actor exits either call with `noproc`. A timeout
%% on the suspend must NOT queue a blind resume: when a previous reload's slow
%% migration is still running, that resume would run after it and resume an actor
%% whose migration failed (ADR 0123 §3). Waiting lets this worker retry the
%% migration after the earlier one, and only its own result decides to resume.
-spec run_change(pid(), atom(), term(), non_neg_integer(), fun(() -> ok)) ->
    ok | {error, term()}.
run_change(Pid, Module, Extra, Attempts, AwaitTurn) ->
    try
        ok = sys:suspend(Pid, infinity),
        ok = AwaitTurn(),
        change_then_resume(Pid, Module, Extra, Attempts)
    catch
        exit:{noproc, _} ->
            {error, noproc};
        Class:Error:Stacktrace ->
            ?LOG_DEBUG(
                "Code change failed for ~p: ~p:~p",
                [Module, Class, beamtalk_migration_status:log_reason(Module, Error)],
                #{stacktrace => Stacktrace, domain => [beamtalk, runtime]}
            ),
            {error, {Class, Error}}
    end.

-spec change_then_resume(pid(), atom(), term(), non_neg_integer()) -> ok | {error, term()}.
change_then_resume(Pid, Module, Extra, Attempts) ->
    %% The worker owns the outcome, so it waits for it: a resume sent before the
    %% change finished would run after it whatever it returned, resuming a failed
    %% migration onto new code with old-shaped state (ADR 0123 §3).
    case sys:change_code(Pid, Module, undefined, Extra, infinity) of
        ok ->
            _ = resume_quietly(Pid),
            ok;
        {error, {unknown_system_msg, _}} when Attempts > 0 ->
            %% An overlapping reload's earlier worker resumed the actor between our
            %% suspend and this change. That reload may have migrated it to an older
            %% version of the module, so suspend again and re-run this migration (it
            %% reconciles against the current declared fields, so a re-run is safe).
            %% The turn is still ours.
            run_change(Pid, Module, Extra, Attempts - 1, fun() -> ok end);
        {error, {unknown_system_msg, _}} ->
            %% Retries exhausted (BT-5110): overlapping reloads kept resuming the
            %% actor. It is running, not suspended, so say so and do not report it
            %% as an `instances_suspended` pid.
            ?LOG_ERROR(
                #{
                    msg =>
                        <<"code change gave up after repeated resumes by overlapping reloads; the actor is running on its previous shape">>,
                    module => Module,
                    pid => Pid
                },
                #{domain => [beamtalk, runtime]}
            ),
            {error, retries_exhausted};
        {error, Reason} ->
            %% ADR 0123 §3: left suspended, state intact. Logged here because the
            %% caller may have stopped waiting; the reload also reports the pid in
            %% its `instances_suspended` finding when it is still waiting.
            ?LOG_ERROR(
                #{
                    msg =>
                        <<"code change failed; the actor is left suspended (ADR 0123 section 3)">>,
                    module => Module,
                    pid => Pid,
                    reason => beamtalk_migration_status:log_reason(Module, Reason)
                },
                #{domain => [beamtalk, runtime]}
            ),
            {error, {left_suspended, Reason}}
    end.

%% Resume, swallowing a failure (the actor may have exited): a resume failure
%% after a successful change must not turn it into a reported failure.
-spec resume_quietly(pid()) -> ok.
resume_quietly(Pid) ->
    try
        ok = sys:resume(Pid, ?RESUME_TIMEOUT_MS)
    catch
        _:_ -> ok
    end.
