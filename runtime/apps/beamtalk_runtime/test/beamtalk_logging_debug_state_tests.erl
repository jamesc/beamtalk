%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_logging_debug_state_tests).

-moduledoc """
EUnit tests for the lifetime of `Logger enableDebug:` state (BT-5022).

The debug-target table must outlive the (usually short-lived) process that
first enabled debug, the log must not stay open to debug events when the last
target is gone, and enabling debug for N actors must cost one filter and no
per-pid atoms. The events a target shows, at every level of the node's log, are
tested through a handler in the place of the workspace's log file (BT-6954).
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%% Logger handler callback.
-export([log/2]).

-define(TABLE, beamtalk_debug_targets).
-define(SCOPE_FILTER, beamtalk_debug_scope).

debug_state_test_() ->
    {setup, fun setup/0, fun cleanup/1, [
        {"the table is created at app start and names the heir", fun table_names_heir/0},
        {"debug enabled by an exited process can still be disabled",
            fun disable_all_after_enabling_process_exits/0},
        {"a dead actor's row is removed and the log closed", fun dead_actor_is_pruned/0},
        {"a stale unwatch keeps the monitor of a re-enabled actor",
            fun stale_unwatch_keeps_monitor/0},
        {"disableAllDebug leaves the watcher no monitor", fun disable_all_demonitors/0},
        {"the log closes only with the last actor", fun filter_outlives_other_actors/0},
        {"N actors cost one filter and no per-pid atoms", fun n_actors_one_filter_no_atoms/0},
        {"registered filters are external funs", fun filters_are_external_funs/0},
        {"without a target the log's level decides", fun no_target_shows_nothing/0},
        {"a class target shows that class only", fun class_target/0},
        {"a class target outlives the class", fun class_target_by_name/0},
        {"an actor target shows that process only", fun actor_target/0},
        {"#user shows user code, not the runtime", fun user_target/0},
        {"#runtime shows the runtime, not user code", fun runtime_target/0},
        {"a subsystem shows its modules only", fun subsystem_target/0},
        {"#supervisor shows OTP's progress reports", fun supervisor_target/0},
        {"enabling twice is the same as once", fun enabling_twice/0},
        {"two targets, one disabled", fun two_targets/0},
        {"two subsystems that share modules", fun overlapping_subsystems/0},
        {"logLevel: while a target is active", fun level_change_while_active/0},
        {"logLevel: and enableDebug: at once", fun level_change_races_a_target/0},
        {"primary filters see a target's events", fun primary_filters_run/0},
        {"the enabling process may die", fun target_outlives_its_process/0}
    ]}.

%% The node's log for these tests: a handler with the id of the workspace's log
%% file, at `info`, under a primary level of `notice`.
setup() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    beamtalk_logging_config:disableAllDebug(),
    #{level := Primary} = logger:get_primary_config(),
    _ = logger:remove_handler(beamtalk_file_log),
    ok = logger:add_handler(beamtalk_file_log, ?MODULE, #{level => info}),
    ok = logger:set_primary_config(level, notice),
    beamtalk_class_metadata:new(),
    lists:foreach(fun insert_class_row/1, ['A', 'B', 'Bt5022Class']),
    Primary.

%% A class target has to be there when it is turned on.
insert_class_row(Name) ->
    beamtalk_test_class_row:insert(Name, lists, undefined, undefined, undefined).

cleanup(Primary) ->
    beamtalk_logging_config:disableAllDebug(),
    lists:foreach(fun beamtalk_test_class_row:delete/1, ['A', 'B', 'Bt5022Class']),
    ok = logger:set_primary_config(level, Primary),
    ok = logger:remove_handler(beamtalk_file_log).

-doc "Handler callback: hand the event to the test that made it.".
log(#{meta := #{test := Test}} = Event, _Config) ->
    Test ! {logged, Event},
    ok;
log(_Event, _Config) ->
    ok.

%% What the log gets from `Fun`: the `what` of each event, in order. A handler
%% runs in the process that logs, so nothing is missing when `Fun` is done.
logged(Fun) ->
    _ = Fun(),
    drain().

drain() ->
    receive
        {logged, #{meta := #{what := What}}} -> [What | drain()]
    after 0 -> []
    end.

%% `Logger debug:` in a method of `Class`.
user_debug(Class) ->
    user_debug(Class, self()).

user_debug(Class, Test) ->
    nil = beamtalk_logging_config:log(debug, {beamtalk_string, <<"x">>}, #{
        domain => [beamtalk, user], beamtalk_class => Class, test => Test, what => Class
    }).

%% `?LOG_DEBUG` in the runtime module `Module`, as the macro expands.
runtime_debug(Module) ->
    runtime_log(Module, debug, [beamtalk, runtime]).

runtime_log(Module, Level, Domain) ->
    case logger:allow(Level, Module) of
        true ->
            Location = #{mfa => {Module, f, 0}, file => "f.erl", line => 1},
            Meta = #{domain => Domain, test => self(), what => Module},
            logger:macro_log(Location, Level, "x", Meta);
        false ->
            ok
    end.

no_target_shows_nothing() ->
    beamtalk_logging_config:disableAllDebug(),
    ?assertEqual([], logged(fun() -> user_debug('A') end)),
    ?assertEqual([], logged(fun() -> runtime_debug(beamtalk_dispatch) end)),
    ?assertMatch(#{level := info}, log_config()).

class_target() ->
    beamtalk_logging_config:disableAllDebug(),
    nil = beamtalk_logging_config:enableDebug(class_ref('A')),
    ?assertEqual(
        ['A'],
        logged(fun() ->
            user_debug('A'),
            user_debug('B'),
            runtime_debug(beamtalk_dispatch)
        end)
    ),
    ?assertEqual(notice, beamtalk_logging_config:logLevel()),
    nil = beamtalk_logging_config:disableDebug(class_ref('A')),
    ?assertEqual([], logged(fun() -> user_debug('A') end)),
    ?assertMatch(#{level := info}, log_config()),
    ?assertNot(log_is_open()).

%% A class that is reloaded has new module code and, once removed, no metadata.
class_target_by_name() ->
    beamtalk_logging_config:disableAllDebug(),
    nil = beamtalk_logging_config:enableDebug(class_ref('A')),
    beamtalk_test_class_row:insert('A', maps, undefined, undefined, undefined),
    ?assertEqual(['A'], logged(fun() -> user_debug('A') end)),
    beamtalk_test_class_row:delete('A'),
    ?assertEqual([{class, 'A'}], beamtalk_logging_config:activeDebugTargets()),
    nil = beamtalk_logging_config:disableDebug(class_ref('A')),
    ?assertEqual([], beamtalk_logging_config:activeDebugTargets()),
    insert_class_row('A'),
    ?assertEqual([], logger:get_module_level(lists)),
    ?assertNot(log_is_open()).

actor_target() ->
    beamtalk_logging_config:disableAllDebug(),
    Test = self(),
    nil = beamtalk_logging_config:enableDebug(actor_ref(self())),
    ?assertEqual(['A'], logged(fun() -> user_debug('A') end)),
    ?assertEqual(
        [],
        logged(fun() ->
            beamtalk_test_proc:in_fresh_process(fun() -> user_debug('A', Test) end)
        end)
    ),
    nil = beamtalk_logging_config:disableAllDebug().

user_target() ->
    beamtalk_logging_config:disableAllDebug(),
    nil = beamtalk_logging_config:enableDebug(user),
    ?assertEqual(
        ['A', 'B'],
        logged(fun() ->
            user_debug('A'),
            runtime_debug(beamtalk_dispatch),
            user_debug('B')
        end)
    ),
    nil = beamtalk_logging_config:disableDebug(user),
    ?assertEqual([], logged(fun() -> user_debug('A') end)).

runtime_target() ->
    beamtalk_logging_config:disableAllDebug(),
    nil = beamtalk_logging_config:enableDebug(runtime),
    ?assertEqual(
        [beamtalk_dispatch, beamtalk_class_publish, beamtalk_stdlib],
        logged(fun() ->
            user_debug('A'),
            runtime_debug(beamtalk_dispatch),
            runtime_debug(beamtalk_class_publish),
            runtime_log(beamtalk_stdlib, debug, [beamtalk, stdlib])
        end)
    ),
    nil = beamtalk_logging_config:disableDebug(runtime),
    ?assertEqual([], logged(fun() -> runtime_debug(beamtalk_dispatch) end)).

subsystem_target() ->
    beamtalk_logging_config:disableAllDebug(),
    nil = beamtalk_logging_config:enableDebug(dispatch),
    ?assertEqual(
        [beamtalk_dispatch],
        logged(fun() ->
            user_debug('A'),
            runtime_debug(beamtalk_dispatch),
            runtime_debug(beamtalk_class_publish)
        end)
    ),
    nil = beamtalk_logging_config:disableDebug(dispatch),
    ?assertEqual([], logger:get_module_level(beamtalk_dispatch)).

supervisor_target() ->
    beamtalk_logging_config:disableAllDebug(),
    nil = beamtalk_logging_config:logLevel(warning),
    Progress = fun() -> runtime_log(supervisor, info, [otp, sasl]) end,
    try
        ?assertEqual([], logged(Progress)),
        nil = beamtalk_logging_config:enableDebug(supervisor),
        ?assertEqual([supervisor], logged(Progress)),
        nil = beamtalk_logging_config:disableDebug(supervisor),
        ?assertEqual([], logged(Progress)),
        ?assertEqual([], logger:get_module_level(supervisor))
    after
        reset_levels()
    end.

enabling_twice() ->
    beamtalk_logging_config:disableAllDebug(),
    Targets = [class_ref('A'), actor_ref(self()), user, runtime, supervisor],
    [nil = beamtalk_logging_config:enableDebug(T) || T <- Targets ++ Targets],
    ?assertEqual(5, length(beamtalk_logging_config:activeDebugTargets())),
    ?assertEqual(['B'], logged(fun() -> user_debug('B') end)),
    [nil = beamtalk_logging_config:disableDebug(T) || T <- Targets],
    ?assertEqual([], beamtalk_logging_config:activeDebugTargets()),
    ?assertEqual([], logged(fun() -> user_debug('A') end)),
    ?assertMatch(#{level := info}, log_config()),
    ?assertNot(log_is_open()).

two_targets() ->
    beamtalk_logging_config:disableAllDebug(),
    Both = fun() ->
        user_debug('A'),
        user_debug('B')
    end,
    nil = beamtalk_logging_config:enableDebug(class_ref('A')),
    nil = beamtalk_logging_config:enableDebug(class_ref('B')),
    ?assertEqual(['A', 'B'], logged(Both)),
    nil = beamtalk_logging_config:disableDebug(class_ref('A')),
    ?assertEqual(['B'], logged(Both)),
    nil = beamtalk_logging_config:disableDebug(class_ref('B')),
    ?assertEqual([], logged(Both)).

overlapping_subsystems() ->
    beamtalk_logging_config:disableAllDebug(),
    Dispatch = fun() -> runtime_debug(beamtalk_dispatch) end,
    nil = beamtalk_logging_config:enableDebug(runtime),
    nil = beamtalk_logging_config:enableDebug(dispatch),
    nil = beamtalk_logging_config:disableDebug(dispatch),
    ?assertEqual([beamtalk_dispatch], logged(Dispatch)),
    nil = beamtalk_logging_config:enableDebug(dispatch),
    nil = beamtalk_logging_config:disableDebug(runtime),
    ?assertEqual([beamtalk_dispatch], logged(Dispatch)),
    nil = beamtalk_logging_config:disableAllDebug(),
    ?assertEqual([], logged(Dispatch)).

level_change_while_active() ->
    beamtalk_logging_config:disableAllDebug(),
    try
        nil = beamtalk_logging_config:enableDebug(class_ref('A')),
        nil = beamtalk_logging_config:logLevel(error),
        ?assertEqual(error, beamtalk_logging_config:logLevel()),
        ?assertEqual(['A'], logged(fun() -> user_debug('A') end)),
        ?assertEqual([], logged(fun() -> runtime_log(m, warning, [beamtalk, runtime]) end)),
        nil = beamtalk_logging_config:disableDebug(class_ref('A')),
        ?assertMatch(#{level := error}, log_config())
    after
        reset_levels()
    end.

%% Redaction is a primary filter.
primary_filters_run() ->
    beamtalk_logging_config:disableAllDebug(),
    nil = beamtalk_logging_config:enableDebug(user),
    Redact = fun(#{meta := Meta} = Event, _) -> Event#{meta := Meta#{what => redacted}} end,
    ok = logger:add_primary_filter(bt_6954_redact, {Redact, []}),
    try
        ?assertEqual([redacted], logged(fun() -> user_debug('A') end))
    after
        ok = logger:remove_primary_filter(bt_6954_redact)
    end.

target_outlives_its_process() ->
    beamtalk_logging_config:disableAllDebug(),
    nil = beamtalk_test_proc:in_fresh_process(fun() ->
        beamtalk_logging_config:enableDebug(class_ref('A'))
    end),
    ?assertEqual([{class, 'A'}], beamtalk_logging_config:activeDebugTargets()),
    ?assertEqual(
        ['A'],
        logged(fun() ->
            user_debug('A'),
            user_debug('B')
        end)
    ),
    nil = beamtalk_logging_config:disableAllDebug(),
    ?assertNot(log_is_open()).

%% `logLevel:` sets both; `setup/0` has them differ.
reset_levels() ->
    beamtalk_logging_config:disableAllDebug(),
    ok = logger:set_primary_config(level, notice),
    ok = logger:update_handler_config(beamtalk_file_log, level, info).

%% Whichever comes first, the log then has the new level, and is open exactly
%% while the target is active.
level_change_races_a_target() ->
    beamtalk_logging_config:disableAllDebug(),
    A = class_ref('A'),
    try
        lists:foreach(
            fun(Round) ->
                Level = lists:nth(1 + Round rem 2, [error, warning]),
                at_once(
                    fun() -> beamtalk_logging_config:logLevel(Level) end,
                    fun() -> beamtalk_logging_config:enableDebug(A) end
                ),
                ?assertMatch(#{level := debug}, log_config()),
                at_once(
                    fun() -> beamtalk_logging_config:logLevel(notice) end,
                    fun() -> beamtalk_logging_config:disableDebug(A) end
                ),
                ?assertMatch(#{level := notice, filters := []}, log_config())
            end,
            lists:seq(1, 300)
        )
    after
        reset_levels()
    end.

at_once(A, B) ->
    {Pid, Ref} = spawn_monitor(fun() -> nil = A() end),
    nil = B(),
    receive
        {'DOWN', Ref, process, Pid, Reason} -> ?assertEqual(normal, Reason)
    end.

log_config() ->
    {ok, Config} = logger:get_handler_config(beamtalk_file_log),
    Config.

log_is_open() ->
    #{filters := Filters} = log_config(),
    lists:keymember(?SCOPE_FILTER, 1, Filters).

class_ref(Name) ->
    {?BT_CLASS_OBJECT_TAG, Name}.

table_names_heir() ->
    ?assertNotEqual(undefined, ets:whereis(?TABLE)),
    ?assertEqual(whereis(beamtalk_ets_heir), ets:info(?TABLE, heir)).

disable_all_after_enabling_process_exits() ->
    beamtalk_logging_config:disableAllDebug(),
    ClassRef = {?BT_CLASS_OBJECT_TAG, 'Bt5022Class'},
    %% A short-lived process (like a REPL eval) enables debug, then exits.
    nil = beamtalk_test_proc:in_fresh_process(fun() ->
        beamtalk_logging_config:enableDebug(ClassRef)
    end),
    ?assertEqual([{class, 'Bt5022Class'}], beamtalk_logging_config:activeDebugTargets()),
    ?assert(log_is_open()),
    nil = beamtalk_logging_config:disableAllDebug(),
    ?assertNot(log_is_open()),
    ?assertEqual([], beamtalk_logging_config:activeDebugTargets()).

%% White-box: reads the debug-target table to wait for the dead actor's row to be pruned; `activeDebugTargets/0` is not used because it hides dead pids.
dead_actor_is_pruned() ->
    beamtalk_logging_config:disableAllDebug(),
    Pid = beamtalk_test_proc:spawn_idle(),
    nil = beamtalk_logging_config:enableDebug(actor_ref(Pid)),
    ?assert(log_is_open()),
    ?assertMatch([{actor, Pid, 'Counter'}], beamtalk_logging_config:activeDebugTargets()),
    beamtalk_test_proc:kill_and_wait(Pid),
    beamtalk_test_wait:until(fun() -> ets:lookup(?TABLE, Pid) =:= [] end),
    beamtalk_test_wait:until(fun() -> not log_is_open() end),
    ?assertEqual([], beamtalk_logging_config:activeDebugTargets()).

stale_unwatch_keeps_monitor() ->
    beamtalk_logging_config:disableAllDebug(),
    Pid = beamtalk_test_proc:spawn_idle(),
    nil = beamtalk_logging_config:enableDebug(actor_ref(Pid)),
    %% A concurrent disable deleted the row, a re-enable re-inserted it, and
    %% only then did the disable's unwatch cast arrive.
    %% White-box on purpose: reproduces the race (row deleted, re-inserted, then the stale unwatch arrives) that no public sequence can force.
    ets:delete(?TABLE, Pid),
    ets:insert(?TABLE, {Pid, actor_instance, 'Counter'}),
    beamtalk_debug_actor_watcher:unwatch(Pid),
    beamtalk_test_wait:sync(beamtalk_debug_actor_watcher),
    beamtalk_test_proc:kill_and_wait(Pid),
    beamtalk_test_wait:until(fun() -> ets:lookup(?TABLE, Pid) =:= [] end),
    beamtalk_test_wait:until(fun() -> not log_is_open() end).

%% White-box: reads the watcher's gen_server state (a map keyed by watched pid) to pin that `disableAllDebug` demonitors; the unwatch cast is also ordered by this call.
disable_all_demonitors() ->
    beamtalk_logging_config:disableAllDebug(),
    Pid = beamtalk_test_proc:spawn_idle(),
    nil = beamtalk_logging_config:enableDebug(actor_ref(Pid)),
    ?assert(maps:is_key(Pid, sys:get_state(beamtalk_debug_actor_watcher))),
    nil = beamtalk_logging_config:disableAllDebug(),
    %% unwatch is a cast; sys:get_state is a call, so it is handled after it.
    ?assertNot(maps:is_key(Pid, sys:get_state(beamtalk_debug_actor_watcher))),
    beamtalk_test_proc:stop(Pid).

%% White-box: reads the debug-target table to check which actor rows remain after one actor dies; the public reader hides dead pids.
filter_outlives_other_actors() ->
    beamtalk_logging_config:disableAllDebug(),
    A = beamtalk_test_proc:spawn_idle(),
    B = beamtalk_test_proc:spawn_idle(),
    nil = beamtalk_logging_config:enableDebug(actor_ref(A)),
    nil = beamtalk_logging_config:enableDebug(actor_ref(B)),
    beamtalk_test_proc:kill_and_wait(A),
    beamtalk_test_wait:until(fun() -> ets:lookup(?TABLE, A) =:= [] end),
    ?assert(log_is_open()),
    %% The filter still passes B's events and stops A's.
    {Fun, Extra} = scope_filter(),
    EventB = #{level => debug, msg => {string, "hi"}, meta => #{pid => B}},
    EventA = #{level => debug, msg => {string, "hi"}, meta => #{pid => A}},
    ?assertEqual(ignore, Fun(EventB, Extra)),
    ?assertEqual(stop, Fun(EventA, Extra)),
    nil = beamtalk_logging_config:disableDebug(actor_ref(B)),
    ?assertNot(log_is_open()),
    beamtalk_test_proc:stop(B).

n_actors_one_filter_no_atoms() ->
    beamtalk_logging_config:disableAllDebug(),
    N = 50,
    %% Warm up so one-off atoms (the filter id, table keys) are not counted.
    Warm = beamtalk_test_proc:spawn_idle(),
    nil = beamtalk_logging_config:enableDebug(actor_ref(Warm)),
    Pids = [beamtalk_test_proc:spawn_idle() || _ <- lists:seq(1, N)],
    Before = erlang:system_info(atom_count),
    lists:foreach(fun(P) -> nil = beamtalk_logging_config:enableDebug(actor_ref(P)) end, Pids),
    After = erlang:system_info(atom_count),
    ?assert(After - Before < N div 2),
    #{filters := Filters} = log_config(),
    ?assertEqual(1, length([Id || {Id, _} <- Filters, Id =:= ?SCOPE_FILTER])),
    lists:foreach(fun beamtalk_test_proc:stop/1, [Warm | Pids]).

filters_are_external_funs() ->
    beamtalk_logging_config:disableAllDebug(),
    Pid = beamtalk_test_proc:spawn_idle(),
    ClassRef = {?BT_CLASS_OBJECT_TAG, 'Bt5022Class'},
    nil = beamtalk_logging_config:enableDebug(actor_ref(Pid)),
    nil = beamtalk_logging_config:enableDebug(ClassRef),
    nil = beamtalk_logging_config:enableDebug(runtime),
    {Fun, _} = scope_filter(),
    ?assertEqual({type, external}, erlang:fun_info(Fun, type)),
    beamtalk_logging_config:disableAllDebug(),
    beamtalk_test_proc:stop(Pid).

actor_ref(Pid) ->
    #beamtalk_object{class = 'Counter', class_mod = counter, pid = Pid}.

scope_filter() ->
    #{filters := Filters} = log_config(),
    {_, Filter} = lists:keyfind(?SCOPE_FILTER, 1, Filters),
    Filter.
