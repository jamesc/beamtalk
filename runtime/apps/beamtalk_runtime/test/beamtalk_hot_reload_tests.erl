%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%% **DDD Context:** Hot Reload Context

-module(beamtalk_hot_reload_tests).

-moduledoc """
EUnit tests for beamtalk_hot_reload module.

Tests hot code reloading, actor migration, and module replacement.
""".
-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%% BT-6081: a test of the change-wait timeout passes a short wait to the reload
%% and a migration that outlasts it, instead of waiting out the 5 s default.
-define(SHORT_WAIT, #{change_wait_ms => 200}).
-define(SLOW_MIGRATION_MS, 700).

%% gen_server callbacks for a minimal test actor used to exercise
%% trigger_code_change/2,3 success paths via sys:change_code/4.
-behaviour(gen_server).
-export([
    init/1, handle_call/3, handle_cast/2, code_change/3, log/2, report_late_hot_reload_failure/3
]).

%%====================================================================
%% Tests for beamtalk_hot_reload domain service
%%====================================================================

%% Basic behavior tests
code_change_returns_ok_tuple_test() ->
    State = #{foo => bar},
    Result = beamtalk_hot_reload:code_change(old_version, State, extra),
    ?assertMatch({ok, _}, Result).

code_change_preserves_state_test() ->
    State = #{field1 => value1, field2 => 42},
    {ok, NewState} = beamtalk_hot_reload:code_change(old_version, State, extra),
    ?assertEqual(State, NewState).

%% Test with different OldVsn formats
code_change_handles_atom_version_test() ->
    State = #{data => <<"test">>},
    {ok, NewState} = beamtalk_hot_reload:code_change('1.0', State, extra),
    ?assertEqual(State, NewState).

code_change_handles_down_tuple_version_test() ->
    State = #{count => 0},
    {ok, NewState} = beamtalk_hot_reload:code_change({down, '2.0'}, State, extra),
    ?assertEqual(State, NewState).

code_change_handles_undefined_version_test() ->
    State = #{},
    {ok, NewState} = beamtalk_hot_reload:code_change(undefined, State, extra),
    ?assertEqual(State, NewState).

%% Test with different state types
code_change_handles_empty_map_test() ->
    State = #{},
    {ok, NewState} = beamtalk_hot_reload:code_change(v1, State, []),
    ?assertEqual(State, NewState).

code_change_handles_complex_state_test() ->
    State = #{
        '$beamtalk_class' => 'Counter',
        '__methods__' => #{increment => fun() -> ok end},
        value => 42,
        nested => #{deep => #{value => <<"test">>}}
    },
    {ok, NewState} = beamtalk_hot_reload:code_change(v1, State, extra),
    ?assertEqual(State, NewState).

code_change_handles_list_state_test() ->
    %% Some gen_servers might use list states
    State = [1, 2, 3],
    {ok, NewState} = beamtalk_hot_reload:code_change(v1, State, extra),
    ?assertEqual(State, NewState).

code_change_handles_tuple_state_test() ->
    %% Some gen_servers might use tuple states
    State = {state, 42, <<"data">>},
    {ok, NewState} = beamtalk_hot_reload:code_change(v1, State, extra),
    ?assertEqual(State, NewState).

%% Test with different Extra values
code_change_handles_various_extra_test() ->
    State = #{test => true},
    ?assertMatch({ok, State}, beamtalk_hot_reload:code_change(v1, State, undefined)),
    ?assertMatch({ok, State}, beamtalk_hot_reload:code_change(v1, State, [])),
    ?assertMatch({ok, State}, beamtalk_hot_reload:code_change(v1, State, #{config => value})),
    ?assertMatch({ok, State}, beamtalk_hot_reload:code_change(v1, State, {migration, data})).

%%====================================================================
%% Tests for __class__ → $beamtalk_class migration
%%====================================================================

%% Old state with __class__ is migrated to $beamtalk_class
migrate_old_class_key_test() ->
    OldState = #{'__class__' => 'Counter', value => 0},
    {ok, NewState} = beamtalk_hot_reload:code_change(v1, OldState, extra),
    ?assertEqual('Counter', maps:get('$beamtalk_class', NewState)),
    ?assertNot(maps:is_key('__class__', NewState)),
    ?assertEqual(0, maps:get(value, NewState)).

%% Already-migrated state (with $beamtalk_class) is unchanged
migrate_new_state_unchanged_test() ->
    State = #{'$beamtalk_class' => 'Counter', value => 42},
    {ok, NewState} = beamtalk_hot_reload:code_change(v1, State, extra),
    ?assertEqual(State, NewState).

%% Non-map state is unchanged
migrate_non_map_state_unchanged_test() ->
    {ok, ListState} = beamtalk_hot_reload:code_change(v1, [1, 2], extra),
    ?assertEqual([1, 2], ListState),
    {ok, TupleState} = beamtalk_hot_reload:code_change(v1, {state, 42}, extra),
    ?assertEqual({state, 42}, TupleState),
    {ok, AtomState} = beamtalk_hot_reload:code_change(v1, undefined, extra),
    ?assertEqual(undefined, AtomState).

%% State with BOTH keys leaves $beamtalk_class unchanged and removes old key
migrate_both_keys_no_overwrite_test() ->
    State = #{'$beamtalk_class' => 'NewClass', '__class__' => 'OldClass', value => 1},
    {ok, NewState} = beamtalk_hot_reload:code_change(v1, State, extra),
    ?assertEqual('NewClass', maps:get('$beamtalk_class', NewState)),
    ?assertNot(maps:is_key('__class__', NewState)).

%% Empty map is unchanged
migrate_empty_map_unchanged_test() ->
    {ok, NewState} = beamtalk_hot_reload:code_change(v1, #{}, extra),
    ?assertEqual(#{}, NewState).

%% Map without either class key is unchanged
migrate_plain_map_unchanged_test() ->
    State = #{foo => bar, count => 0},
    {ok, NewState} = beamtalk_hot_reload:code_change(v1, State, extra),
    ?assertEqual(State, NewState).

%% Migration is idempotent (applying twice yields same result)
migrate_idempotent_test() ->
    OldState = #{'__class__' => 'Counter', value => 0},
    {ok, Once} = beamtalk_hot_reload:code_change(v1, OldState, extra),
    {ok, Twice} = beamtalk_hot_reload:code_change(v1, Once, extra),
    ?assertEqual(Once, Twice).

%% Old state with methods and fields is fully migrated
migrate_full_actor_state_test() ->
    OldState = #{
        '__class__' => 'Counter',
        '__methods__' => #{increment => fun() -> ok end},
        value => 42,
        name => <<"test">>
    },
    {ok, NewState} = beamtalk_hot_reload:code_change(v1, OldState, extra),
    ?assertEqual('Counter', maps:get('$beamtalk_class', NewState)),
    ?assertNot(maps:is_key('__class__', NewState)),
    ?assertEqual(42, maps:get(value, NewState)),
    ?assertEqual(<<"test">>, maps:get(name, NewState)),
    ?assert(maps:is_key('__methods__', NewState)).

%%====================================================================
%% Tests for trigger_code_change/2
%%====================================================================

trigger_code_change_empty_pids_test() ->
    {ok, Upgraded, Failures} = beamtalk_hot_reload:trigger_code_change(test_module, []),
    ?assertEqual(0, Upgraded),
    ?assertEqual([], Failures).

trigger_code_change_dead_pid_test() ->
    %% A dead PID should result in a failure (noproc)
    DeadPid = spawn(fun() -> ok end),
    Ref = erlang:monitor(process, DeadPid),
    ?awaitMessage({'DOWN', Ref, process, DeadPid, _}, 1000),
    {ok, 0, Failures} = beamtalk_hot_reload:trigger_code_change(test_module, [DeadPid]),
    ?assertEqual(1, length(Failures)),
    [{DeadPid, _Reason}] = Failures.

trigger_code_change_multiple_dead_pids_test() ->
    %% Multiple dead PIDs all produce failures
    Pids = [spawn(fun() -> ok end) || _ <- lists:seq(1, 3)],
    %% Wait for all to die
    lists:foreach(
        fun(Pid) ->
            Ref = erlang:monitor(process, Pid),
            ?awaitMessage({'DOWN', Ref, process, Pid, _}, 1000)
        end,
        Pids
    ),
    {ok, 0, Failures} = beamtalk_hot_reload:trigger_code_change(test_module, Pids),
    ?assertEqual(3, length(Failures)).

%%====================================================================
%% Tests for trigger_code_change/3 (with Extra)
%%====================================================================

trigger_code_change_3_empty_pids_test() ->
    Extra = #{module => some_module},
    {ok, Upgraded, Failures} = beamtalk_hot_reload:trigger_code_change(
        test_module, [], Extra
    ),
    ?assertEqual(0, Upgraded),
    ?assertEqual([], Failures).

trigger_code_change_3_dead_pid_test() ->
    DeadPid = spawn(fun() -> ok end),
    Ref = erlang:monitor(process, DeadPid),
    ?awaitMessage({'DOWN', Ref, process, DeadPid, _}, 1000),
    Extra = #{module => some_module},
    {ok, 0, Failures} = beamtalk_hot_reload:trigger_code_change(
        test_module, [DeadPid], Extra
    ),
    ?assertEqual(1, length(Failures)).

%%====================================================================
%% Tests for code_change/3 with field migration (#{module => Module})
%%====================================================================

field_migration_setup() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    beamtalk_test_boot:boot_real_stdlib('Integer'),
    ok = beamtalk_test_class:ensure_counter_loaded(),
    ok = beamtalk_test_class:ensure_fixture_loaded('InitHookCounter', 'bt@init_hook_counter'),
    ok = beamtalk_test_class:ensure_fixture_loaded('TypedFieldCounter', 'bt@typed_field_counter'),
    ok = beamtalk_test_class:ensure_fixture_loaded('LoggingCounter', 'bt@logging_counter'),
    ok.

field_migration_teardown(_) ->
    ok.

field_migration_test_() ->
    {setup, fun field_migration_setup/0, fun field_migration_teardown/1, fun(_) ->
        [
            {"adds new fields with defaults", fun test_field_migration_adds_new_fields/0},
            {"migrates legacy __class__ key during field migration",
                fun test_field_migration_with_legacy_class_key/0},
            {"init failure preserves state unchanged",
                fun test_field_migration_init_failure_preserves_state/0},
            {"drops removed fields", fun test_field_migration_drops_removed_fields/0},
            {"preserves internal keys from new defaults",
                fun test_field_migration_preserves_internal_keys/0},
            {"adds new field default for a class with an initialize method (BT-3532)",
                fun test_field_migration_initialize_class_adds_new_field/0},
            {"adds new field default for a class with a typed no-default field (BT-3532)",
                fun test_field_migration_typed_no_default_class_adds_new_field/0},
            {"does not fire lifecycle start telemetry during migration (BT-3532)",
                fun test_field_migration_initialize_class_no_telemetry/0},
            {"logs a warning when init/1 returns an unexpected shape (BT-3532)",
                fun test_field_migration_unexpected_init_return_logs_warning/0},
            {"the warning about a raising init/1 has the error (BT-7290)",
                fun test_field_migration_raising_init_logs_the_error/0},
            {"subclass reload preserves an inherited field's value (BT-3531)",
                fun test_field_migration_subclass_preserves_inherited_field_value/0},
            {"superclass reload adds a new defaulted field to a live subclass instance (BT-3531)",
                fun test_field_migration_subclass_gains_ancestor_field/0},
            {"no dropped-fields warning for inherited fields (BT-3531)",
                fun test_field_migration_subclass_no_dropped_fields_warning/0},
            {"init/1 stamps '__shape_version__' => 1 into migrated state (BT-3534)",
                fun test_field_migration_stamps_shape_version/0},
            {"read-before-seed: old '__shape_version__' survives the new default's seed (BT-3534)",
                fun test_field_migration_read_before_seed_preserves_old_version/0},
            {"absent '__shape_version__' on old state reads as version 1 (BT-3534)",
                fun test_field_migration_absent_shape_version_defaults_to_one/0}
        ]
    end}.

%% `init/1` writes the actor marker into the calling process; run it elsewhere so
%% the shared test process never looks like an actor to a scan (ADR 0150).
counter_defaults() ->
    beamtalk_test_proc:in_fresh_process(fun() ->
        'bt@counter':init(#{'__skip_initialize__' => true})
    end).

test_field_migration_adds_new_fields() ->
    OldState = #{'$beamtalk_class' => 'Counter', '__class_mod__' => 'bt@counter', value => 42},
    {ok, Defaults} = counter_defaults(),
    {ok, NewState} = beamtalk_hot_reload:code_change(
        v1, OldState, #{module => 'bt@counter'}
    ),
    %% Old value should be preserved
    ?assertEqual(42, maps:get(value, NewState)),
    %% Internal keys come from new defaults (init), not old state
    ?assertEqual(maps:get('__class_mod__', Defaults), maps:get('__class_mod__', NewState)).

test_field_migration_with_legacy_class_key() ->
    {ok, Defaults} = counter_defaults(),
    OldState = #{'__class__' => 'Counter', '__class_mod__' => 'bt@counter', value => 10},
    {ok, NewState} = beamtalk_hot_reload:code_change(
        v1, OldState, #{module => 'bt@counter'}
    ),
    %% Legacy __class__ key should be removed (migrated by maybe_migrate_class_key)
    ?assertNot(maps:is_key('__class__', NewState)),
    %% Old user field value should be preserved
    ?assertEqual(10, maps:get(value, NewState)),
    %% Internal keys come from new defaults
    ?assertEqual(maps:get('__class_mod__', Defaults), maps:get('__class_mod__', NewState)).

%% ADR 0123 Phase 2 (BT-3536): field migration now delegates to
%% beamtalk_shape_migration:migrate/3, which resolves its Module from Class
%% via beamtalk_class_metadata:lookup_module/1 — the class registry, not
%% Extra's Module directly (see the moduledoc). 'Fake' was never a real
%% registered class (this test predates any registry lookup at all — the
%% pre-ADR-0123-Phase-2 code took Module from Extra and never consulted the
%% registry), so this is now a `class_not_found` failure rather than a
%% silent "init unusable, keep state unchanged" degrade: a live actor
%% tagged with an unregistered class is a genuinely exceptional state, and
%% failing loudly (suspend-on-failure, BT-3534) is the correct outcome, not
%% a corner case worth preserving. `beamtalk_shape_migration_tests` covers
%% the "init/1 unusable" degrade directly, against a real registered class.
test_field_migration_init_failure_preserves_state() ->
    OldState = #{'$beamtalk_class' => 'Fake', value => 99},
    {error, Reason} = beamtalk_hot_reload:code_change(
        v1, OldState, #{module => nonexistent_module}
    ),
    ?assertMatch(#beamtalk_error{kind = class_not_found, class = 'Fake'}, Reason).

test_field_migration_drops_removed_fields() ->
    OldState = maps:merge(
        #{'$beamtalk_class' => 'Counter', '__class_mod__' => 'bt@counter', value => 5},
        #{obsolete_field => <<"should be dropped">>}
    ),
    {ok, NewState} = beamtalk_hot_reload:code_change(
        v1, OldState, #{module => 'bt@counter'}
    ),
    ?assertNot(maps:is_key(obsolete_field, NewState)),
    ?assertEqual(5, maps:get(value, NewState)).

test_field_migration_preserves_internal_keys() ->
    {ok, Defaults} = counter_defaults(),
    OldState = #{'$beamtalk_class' => 'Counter', '__class_mod__' => old_mod, value => 1},
    {ok, NewState} = beamtalk_hot_reload:code_change(
        v1, OldState, #{module => 'bt@counter'}
    ),
    ?assertEqual(maps:get('__class_mod__', Defaults), maps:get('__class_mod__', NewState)).

%% BT-3532: InitHookCounter defines `initialize`, so its generated init/1
%% returns {ok, State, {continue, initialize}} (a 3-tuple) unless called
%% with '__skip_initialize__' => true. Before the fix, migrate_fields/3
%% called bare init(#{}), matched only {ok, map()}, and silently kept
%% OldState unchanged — 'label' would never be added. Simulate reloading
%% into a version that added 'label' by omitting it from OldState.
test_field_migration_initialize_class_adds_new_field() ->
    %% BT-3534: migrate_fields/2 now derives the flattened field list itself
    %% (from the class registry, via OldState's own class tag) rather than
    %% having it passed in Extra — this sanity-checks the registry agrees
    %% 'label' is there, independent of what migrate_fields does with it.
    ?assert(lists:member(label, beamtalk_runtime_api:all_field_names('InitHookCounter'))),
    OldState = #{
        '$beamtalk_class' => 'InitHookCounter',
        '__class_mod__' => 'bt@init_hook_counter',
        value => 7
    },
    {ok, NewState} = beamtalk_hot_reload:code_change(
        v1, OldState, #{module => 'bt@init_hook_counter'}
    ),
    %% Old value preserved.
    ?assertEqual(7, maps:get(value, NewState)),
    %% New field appears with the plain field default, not the value
    %% `initialize` would have computed — migration must not run initialize.
    ?assertEqual({beamtalk_string, <<"default">>}, maps:get(label, NewState)).

%% BT-3532: TypedFieldCounter has a typed-no-default field and no
%% `initialize` method — chain_has_typed_no_default alone (ADR 0078)
%% selects the same guarded init/1 branch as a class with `initialize`,
%% so this must be fixed independently of the `initialize` case above.
%%
%% ADR 0123 Phase 2 (BT-3536) supersedes this test's original expectation:
%% beamtalk_shape_migration's reconcile step now fails a migration that
%% would leave a typed-no-default field unset, rather than silently
%% defaulting it to nil (the same promise ADR 0078's post-`initialize`
%% check already makes at spawn time — a migration may not leave a typed
%% slot unset). `label` is absent from OldState and has no declared
%% default, so this reload now fails and the actor stays suspended
%% (BT-3534's suspend-on-failure), instead of silently gaining
%% `label => nil`.
test_field_migration_typed_no_default_class_adds_new_field() ->
    ?assert(lists:member(label, beamtalk_runtime_api:all_field_names('TypedFieldCounter'))),
    OldState = #{
        '$beamtalk_class' => 'TypedFieldCounter',
        '__class_mod__' => 'bt@typed_field_counter',
        value => 3
    },
    {error, Reason} = beamtalk_hot_reload:code_change(
        v1, OldState, #{module => 'bt@typed_field_counter'}
    ),
    ?assertMatch(
        #beamtalk_error{
            kind = shape_migration_failed, class = 'TypedFieldCounter', selector = label
        },
        Reason
    ).

%% BT-3532: migration must never fire lifecycle start telemetry — that's
%% only for real actor spawns, and firing it during a code_change would
%% double-report actor starts.
test_field_migration_initialize_class_no_telemetry() ->
    ok = beamtalk_test_boot:telemetry(),
    %% The start/stop events are opt-in (BT-4997): without this the test would
    %% pass whatever the migration did.
    ok = beamtalk_telemetry:enable_lifecycle_events(),
    HandlerId = {beamtalk_hot_reload_tests, make_ref()},
    ok = telemetry:attach(
        HandlerId,
        [beamtalk, actor, lifecycle, start],
        fun(Event, Measurements, Metadata, #{dest := Dest}) ->
            Dest ! {telemetry_event, Event, Measurements, Metadata}
        end,
        #{dest => self()}
    ),
    try
        OldState = #{
            '$beamtalk_class' => 'InitHookCounter',
            '__class_mod__' => 'bt@init_hook_counter',
            value => 1
        },
        {ok, _NewState} = beamtalk_hot_reload:code_change(
            v1, OldState, #{module => 'bt@init_hook_counter'}
        ),
        %% sleep: proves code_change/3 emits no telemetry event
        receive
            {telemetry_event, _, _, _} ->
                ?assert(false)
        after 200 ->
            ok
        end,
        %% The handler is live: a real start does reach it.
        ok = beamtalk_actor:lifecycle_started('HotReloadListenerCheck'),
        ?awaitMessage(
            {telemetry_event, [beamtalk, actor, lifecycle, start], _, #{
                class := 'HotReloadListenerCheck'
            }},
            1000
        )
    after
        telemetry:detach(HandlerId),
        ok = beamtalk_telemetry:disable_lifecycle_events()
    end.

%% BT-3532, updated for ADR 0123 Phase 2 (BT-3536): an init/1 return that is
%% still not {ok, Map} (module loaded, no exception, just an unexpected
%% shape) must be logged at ?LOG_WARNING — not silently treated as "keep old
%% state" without a trace. `code_change/3`'s `Module` argument (threaded
%% through `migrate_state/2`) only ever reaches this module's own
%% `seed_internal_keys/4`; `beamtalk_shape_migration:safe_init_defaults/2`
%% never sees it — it resolves its own module for `ClassName` independently,
%% via `beamtalk_class_metadata:lookup_module/1` — so this uses a real
%% registered class ('Counter') for field reconciliation (that lookup
%% resolves to the real, unmodified 'bt@counter', whose own init/1 succeeds
%% and needs no misbehavior here), while the misbehaving `init/1` exercised
%% by `seed_internal_keys/4` lives on `beamtalk_hot_reload_bad_init_test_helper`
%% (a disposable stub module, never 'bt@counter' itself).
%%
%% `meck:new('bt@counter', [passthrough])` cannot be used here (or on any
%% other `bt@...` module): `.bt` classes compile straight to Core Erlang via
%% `compile:forms(..., [from_core | Opts])` (AGENTS.md), which never
%% produces a real `raw_abstract_v1` abstract-code chunk — the `.beam` still
%% carries the chunk, but with an empty forms list. meck's
%% `backup_original/4` reads it unconditionally (regardless of the
%% `passthrough` option) and recompiles it via `compile:forms/2`, which
%% degrades an empty forms list to `{error, ...}` rather than raising —
%% `meck_code:compile_and_load_forms/2` then turns that `{error, ...}` into
%% `exit({compile_forms, {error, ...}})`, killing the meck_proc gen_server
%% (BT flaky-test fix — see overnight CI runs of BT-3531..BT-3537).
test_field_migration_unexpected_init_return_logs_warning() ->
    %% test/sys.config pins the primary logger level to `error` to keep CI
    %% output clean, which would otherwise drop this ?LOG_WARNING before it
    %% reaches any handler (BT-1822 uses the same trick for an error-level
    %% log, where it's a no-op).
    beamtalk_test_log:with_capture(all, fun() ->
        StubMod = beamtalk_hot_reload_bad_init_test_helper,
        OldState = #{'$beamtalk_class' => 'Counter', '__class_mod__' => 'bt@counter', value => 3},
        {ok, NewState} = beamtalk_hot_reload:code_change(
            v1, OldState, #{module => StubMod}
        ),
        %% Migration still succeeds (value was already present in ChainedFields,
        %% so the failed init/1 defaults were never actually needed) and stamps
        %% '__shape_version__' the same as any other successful migration.
        ?assertEqual(1, maps:get('__shape_version__', NewState)),
        ?assertEqual(OldState, maps:remove('__shape_version__', NewState)),
        ?assert(
            receive_bad_init_warning(StubMod, {error, not_a_state_map})
        )
    end).

%% BT-7290: the warning names the error, not only that there was one.
test_field_migration_raising_init_logs_the_error() ->
    StubMod = beamtalk_hot_reload_raising_init_stub,
    ok = beamtalk_test_module:load(
        StubMod,
        "-module(beamtalk_hot_reload_raising_init_stub).\n"
        "-export([init/1]).\n"
        "init(_) -> error(bad_default).\n"
    ),
    try
        beamtalk_test_log:with_capture(all, fun() ->
            OldState = #{
                '$beamtalk_class' => 'Counter', '__class_mod__' => 'bt@counter', value => 3
            },
            {ok, _} = beamtalk_hot_reload:code_change(v1, OldState, #{module => StubMod}),
            {ok, #{meta := #{returned := Returned}}} = beamtalk_test_log:await(
                fun(#{meta := Meta}) ->
                    maps:get(module, Meta, none) =:= StubMod andalso is_map_key(returned, Meta)
                end,
                1000
            ),
            ?assertMatch({init_error, error, bad_default, [{StubMod, init, 1, _} | _]}, Returned)
        end)
    after
        beamtalk_test_module:unload(StubMod)
    end.

%% Waits for a captured `warning` naming Module and Returned — either
%% seed_internal_keys/4's or beamtalk_shape_migration:safe_init_defaults/2's
%% warning matches.
receive_bad_init_warning(Module, Returned) ->
    Matches = fun
        (#{level := warning, meta := Meta}) ->
            maps:get(module, Meta, undefined) =:= Module andalso
                maps:get(returned, Meta, undefined) =:= Returned;
        (_) ->
            false
    end,
    case beamtalk_test_log:await(Matches, 1000) of
        {ok, _} -> true;
        timeout -> false
    end.

%% BT-3531: LoggingCounter (Counter subclass, adds `logCount`) — before the
%% fix, migrate_fields/3 was handed only LoggingCounter's own declared
%% fields (via instance_variables/1), so Counter's inherited `value` was
%% never in NewInstanceVars and got treated as a removed field, dropping
%% its live value. Using the flattened field list (all_field_names/1) must
%% keep it.
%%
%% BT-3534: migrate_fields/2 now derives this flattened list itself from
%% the registry (via OldState's own class tag) rather than having it
%% handed in Extra — the sanity-check assertion below independently
%% confirms the registry still agrees, decoupled from what Extra carries.
test_field_migration_subclass_preserves_inherited_field_value() ->
    ?assertEqual(
        ['logCount', 'value'], lists:sort(beamtalk_runtime_api:all_field_names('LoggingCounter'))
    ),
    OldState = #{
        '$beamtalk_class' => 'LoggingCounter',
        '__class_mod__' => 'bt@logging_counter',
        value => 7,
        logCount => 3
    },
    {ok, NewState} = beamtalk_hot_reload:code_change(
        v1, OldState, #{module => 'bt@logging_counter'}
    ),
    ?assertEqual(7, maps:get(value, NewState)),
    ?assertEqual(3, maps:get(logCount, NewState)).

%% BT-3531: simulates a superclass reload reaching a live subclass instance
%% — LoggingCounter's flattened field list already includes Counter's
%% `value`; an instance predating that field (as if Counter had just
%% gained it) must have it added with its default, not silently skipped.
test_field_migration_subclass_gains_ancestor_field() ->
    OldState = #{
        '$beamtalk_class' => 'LoggingCounter',
        '__class_mod__' => 'bt@logging_counter',
        logCount => 9
    },
    {ok, NewState} = beamtalk_hot_reload:code_change(
        v1, OldState, #{module => 'bt@logging_counter'}
    ),
    ?assertEqual(9, maps:get(logCount, NewState)),
    ?assertEqual(0, maps:get(value, NewState)).

%% BT-3531: with the flattened field list, an inherited field is never
%% misclassified as "removed" — no "Hot reload dropped fields" warning for
%% `value` when migrating a LoggingCounter instance.
test_field_migration_subclass_no_dropped_fields_warning() ->
    beamtalk_test_log:with_capture(all, fun() ->
        OldState = #{
            '$beamtalk_class' => 'LoggingCounter',
            '__class_mod__' => 'bt@logging_counter',
            value => 1,
            logCount => 2
        },
        {ok, _NewState} = beamtalk_hot_reload:code_change(
            v1, OldState, #{module => 'bt@logging_counter'}
        ),
        ?assertEqual(
            timeout,
            beamtalk_test_log:await(
                fun
                    (#{msg := {string, "Hot reload dropped fields"}}) -> true;
                    (_) -> false
                end,
                200
            )
        )
    end).

%%====================================================================
%% Tests for '__shape_version__' tracking (ADR 0123 Phase 0, BT-3534)
%%====================================================================

%% Generated init/1 now stamps '__shape_version__' => 1 into its defaults
%% (shapeVersion: itself is a later phase, so every class is version 1
%% today) — migrate_fields/2 must carry that stamp through into the
%% migrated state, as an internal key (never surfaced by user_field_keys/1).
test_field_migration_stamps_shape_version() ->
    OldState = #{'$beamtalk_class' => 'Counter', '__class_mod__' => 'bt@counter', value => 42},
    {ok, NewState} = beamtalk_hot_reload:code_change(
        v1, OldState, #{module => 'bt@counter'}
    ),
    ?assertEqual(1, maps:get('__shape_version__', NewState)),
    ?assertNot(lists:member('__shape_version__', beamtalk_tagged_map:user_field_keys(NewState))).

%% Read-before-seed (BT-3534, superseded by BT-3536's beamtalk_shape_migration
%% pipeline): the old '__shape_version__' (7, simulated directly here, since
%% nothing produces a value other than 1 yet — shapeVersion: is a later
%% phase) is read as FromVersion before anything overwrites it — proven by
%% ToVersion coming back as 1 (Counter's real, declared meta), not
%% `undefined` or a crash. A stale OldState version older than the class's
%% current one is exactly the downgrade case
%% `test_migrate_downgrade_runs_reconcile_only` (beamtalk_shape_migration_tests.erl)
%% covers: `migrate/3` stamps ToVersion (the class's own current version),
%% never FromVersion — this OldState's `value` field is still preserved by
%% reconcile falling through to the chained/declared value, just not its
%% stale version number.
test_field_migration_read_before_seed_preserves_old_version() ->
    OldState = #{
        '$beamtalk_class' => 'Counter',
        '__class_mod__' => 'bt@counter',
        '__shape_version__' => 7,
        value => 42
    },
    {ok, NewState} = beamtalk_hot_reload:code_change(
        v1, OldState, #{module => 'bt@counter'}
    ),
    ?assertEqual(1, maps:get('__shape_version__', NewState)),
    ?assertEqual(42, maps:get(value, NewState)).

%% Absent '__shape_version__' on the old state (a pre-BT-3534 instance,
%% migrated before generated init/1 started writing this key) reads as
%% version 1, not `undefined` or a crash.
test_field_migration_absent_shape_version_defaults_to_one() ->
    OldState = #{'$beamtalk_class' => 'Counter', '__class_mod__' => 'bt@counter', value => 5},
    ?assertNot(maps:is_key('__shape_version__', OldState)),
    {ok, NewState} = beamtalk_hot_reload:code_change(
        v1, OldState, #{module => 'bt@counter'}
    ),
    ?assertEqual(1, maps:get('__shape_version__', NewState)).

%%====================================================================
%% Helpers
%%====================================================================

%%====================================================================
%% trigger_code_change — live actor success and error branches
%%====================================================================

%% Minimal gen_server for testing sys:change_code/4 success and
%% suspend-on-failure (BT-3534) paths.
init(State) -> {ok, State}.
handle_call(migrated, _From, State) -> {reply, maps:get(migrated, State, undefined), State};
handle_call(_Msg, _From, State) -> {reply, ok, State}.
handle_cast(wait_for_release, State) ->
    receive
        release -> {noreply, State}
    end;
handle_cast({set, New}, _State) ->
    {noreply, New};
handle_cast(_, State) ->
    {noreply, State}.
code_change(_OldVsn, _State, {crash, Reason}) ->
    exit(Reason);
code_change(_OldVsn, _State, {fail, Reason}) ->
    {error, Reason};
code_change(_OldVsn, State, {slow_notify, Ms, Parent}) ->
    Parent ! change_started,
    %% sleep: keeps the migration in flight while the test kills the reloader
    timer:sleep(Ms),
    {ok, State};
code_change(_OldVsn, State, {slow_mark_notify, Ms, Parent, Tag}) ->
    Parent ! change_started,
    %% sleep: keeps the first migration running while a second reload starts
    timer:sleep(Ms),
    {ok, State#{migrated => Tag}};
code_change(_OldVsn, State, {gate, Tag, Parent}) ->
    Parent ! {changing, self()},
    receive
        release -> {ok, State#{migrated => Tag}}
    end;
code_change(_OldVsn, State, {count_concurrent, Running, Max}) ->
    record_max(Max, atomics:add_get(Running, 1, 1)),
    %% sleep: a migration has to last for others to overlap with it
    timer:sleep(5),
    atomics:sub(Running, 1, 1),
    {ok, State};
code_change(_OldVsn, State, kill_worker) ->
    {monitored_by, Workers} = process_info(self(), monitored_by),
    lists:foreach(fun(Worker) -> exit(Worker, kill) end, Workers),
    {ok, State};
code_change(_OldVsn, State, {mark, Tag}) ->
    {ok, State#{migrated => Tag}};
code_change(_OldVsn, _State, {slow_fail_notify, Ms, Parent}) ->
    Parent ! change_started,
    %% sleep: keeps the first migration running while a second reload starts
    timer:sleep(Ms),
    {error, slow_failure};
code_change(_OldVsn, _State, {slow_fail, Ms}) ->
    %% sleep: a migration slower than the caller's wait that then fails
    timer:sleep(Ms),
    {error, slow_failure};
code_change(_OldVsn, State, {slow, Ms}) ->
    %% sleep: simulates a migration slower than the caller's change wait
    timer:sleep(Ms),
    {ok, State};
code_change(_OldVsn, State, _Extra) ->
    {ok, State}.

trigger_code_change_live_actor_success_test() ->
    %% trigger_code_change/2 reports Upgraded = 1 on a live actor
    %% that accepts sys:change_code/4.
    {ok, Pid} = gen_server:start_link(?MODULE, #{v => 1}, []),
    try
        {ok, Upgraded, Failures} = beamtalk_hot_reload:trigger_code_change(?MODULE, [Pid]),
        ?assertEqual(1, Upgraded),
        ?assertEqual([], Failures)
    after
        unlink(Pid),
        gen_server:stop(Pid)
    end.

trigger_code_change_3_live_actor_success_test() ->
    %% trigger_code_change/3 reports Upgraded = 1 on a live actor
    %% with explicit Extra.
    {ok, Pid} = gen_server:start_link(?MODULE, #{v => 1}, []),
    try
        {ok, Upgraded, Failures} =
            beamtalk_hot_reload:trigger_code_change(?MODULE, [Pid], some_extra),
        ?assertEqual(1, Upgraded),
        ?assertEqual([], Failures)
    after
        unlink(Pid),
        gen_server:stop(Pid)
    end.

trigger_code_change_mixed_success_and_failure_test() ->
    %% Mixed live + dead pids — Upgraded counts live ones, Failures the dead.
    {ok, LivePid} = gen_server:start_link(?MODULE, #{}, []),
    DeadPid = spawn(fun() -> ok end),
    Ref = erlang:monitor(process, DeadPid),
    ?awaitMessage({'DOWN', Ref, process, DeadPid, _}, 1000),
    try
        {ok, Upgraded, Failures} =
            beamtalk_hot_reload:trigger_code_change(?MODULE, [LivePid, DeadPid]),
        ?assertEqual(1, Upgraded),
        ?assertEqual(1, length(Failures)),
        [{DeadPid, Reason}] = Failures,
        ?assertEqual(noproc, Reason)
    after
        unlink(LivePid),
        gen_server:stop(LivePid)
    end.

%% BT-5021: a `sys:change_code/4` timeout is reported at ERROR rather than
%% returning `{error, timeout}` silently. BT-5084: the actor is not left
%% suspended; the change's owner resumes it once the change has finished.
try_change_code_timeout_logs_error_and_resumes_when_change_finishes_test_() ->
    {timeout, 30, fun() ->
        OldLevel = maps:get(level, logger:get_primary_config()),
        ok = logger:set_primary_config(level, all),
        HandlerId = beamtalk_test_unique:atom("bt5021_hot_reload"),
        ok = logger:add_handler(HandlerId, ?MODULE, #{config => #{parent => self()}, level => all}),
        {ok, Pid} = gen_server:start_link(?MODULE, #{v => 1}, []),
        try
            {ok, 0, Failures} =
                beamtalk_hot_reload:trigger_code_change(
                    ?MODULE, [Pid], {slow, ?SLOW_MIGRATION_MS}, ?SHORT_WAIT
                ),
            ?assertEqual([{Pid, timeout}], Failures),
            ?awaitMessage({hot_reload_log_event, #{level := error}}, 1000),
            %% The slow migration is still running: suspended for now ...
            ?assertEqual(suspended, sys_state(Pid)),
            %% ... and resumed by the worker once it finishes.
            ok = beamtalk_test_wait:until(fun() -> running =:= sys_state(Pid) end, 15000)
        after
            logger:remove_handler(HandlerId),
            logger:set_primary_config(level, OldLevel),
            unlink(Pid),
            beamtalk_test_proc:stop(Pid)
        end
    end}.

%%====================================================================
%% Parallel upgrade under one deadline (BT-6766)
%%====================================================================

%% 50 busy actors cost one deadline, not 50, and each is upgraded when it is free,
%% before it handles a message sent after the reload.
busy_actors_share_one_deadline_test() ->
    Pids = start_actors(50),
    try
        lists:foreach(fun(Pid) -> gen_server:cast(Pid, wait_for_release) end, Pids),
        Start = erlang:monotonic_time(millisecond),
        {ok, 0, Failures} =
            beamtalk_hot_reload:trigger_code_change(?MODULE, Pids, {mark, new}, ?SHORT_WAIT),
        Elapsed = erlang:monotonic_time(millisecond) - Start,
        %% One after another they would take 50 * 200 ms.
        ?assert(Elapsed < 2500, {elapsed_ms, Elapsed}),
        ?assertEqual([{Pid, timeout} || Pid <- Pids], Failures),
        ?assertEqual(Failures, beamtalk_hot_reload:failures_still_busy(Failures)),
        ?assertEqual([], beamtalk_hot_reload:failures_left_suspended(Failures)),
        Requests = [{Pid, gen_server:send_request(Pid, migrated)} || Pid <- Pids],
        lists:foreach(fun(Pid) -> Pid ! release end, Pids),
        lists:foreach(
            fun({Pid, Request}) ->
                ?assertEqual({Pid, {reply, new}}, {Pid, gen_server:wait_response(Request, 3000)})
            end,
            Requests
        )
    after
        stop_actors(Pids)
    end.

%% A busy actor takes no place among those that migrate, so with one place the idle
%% ones behind it in the list are still upgraded.
busy_actor_does_not_hold_up_idle_ones_test() ->
    [Busy | Idle] = Pids = start_actors(4),
    try
        gen_server:cast(Busy, wait_for_release),
        ?assertEqual(
            {ok, 3, [{Busy, timeout}]},
            beamtalk_hot_reload:trigger_code_change(
                ?MODULE, Pids, {mark, new}, maps:put(max_concurrent, 1, ?SHORT_WAIT)
            )
        ),
        ?assertEqual([new, new, new], [gen_server:call(Pid, migrated) || Pid <- Idle]),
        Busy ! release,
        ?assertEqual(new, gen_server:call(Busy, migrated))
    after
        stop_actors(Pids)
    end.

at_most_max_concurrent_migrations_run_at_once_test() ->
    Pids = start_actors(20),
    Running = atomics:new(1, []),
    Max = atomics:new(1, []),
    try
        ?assertEqual(
            {ok, 20, []},
            beamtalk_hot_reload:trigger_code_change(
                ?MODULE, Pids, {count_concurrent, Running, Max}, #{max_concurrent => 3}
            )
        ),
        ?assertEqual(3, atomics:get(Max, 1))
    after
        stop_actors(Pids)
    end.

%% The reloading process dies while one actor migrates and another, already
%% suspended, waits for its turn: both are still upgraded and resumed.
reloader_killed_with_an_actor_waiting_for_its_turn_test() ->
    Pids = start_actors(2),
    Test = self(),
    Reloader = spawn(fun() ->
        beamtalk_hot_reload:trigger_code_change(
            ?MODULE, Pids, {gate, new, Test}, #{max_concurrent => 1}
        )
    end),
    try
        First =
            receive
                {changing, Changing} -> Changing
            end,
        [Second] = Pids -- [First],
        ?assertEqual(suspended, sys_state(Second)),
        exit(Reloader, kill),
        ?awaitMessage({changing, Second}, 3000),
        lists:foreach(fun(Pid) -> Pid ! release end, Pids),
        ?assertEqual([new, new], [gen_server:call(Pid, migrated) || Pid <- Pids])
    after
        stop_actors(Pids)
    end.

%% Every worker is killed while one actor migrates and the other, suspended, waits for
%% its turn. New workers take over: no actor stays suspended, and both are upgraded.
killed_workers_are_replaced_test() ->
    Pids = start_actors(2),
    Test = self(),
    {Reloader, Mon} = spawn_monitor(fun() ->
        exit(
            {answer,
                beamtalk_hot_reload:trigger_code_change(
                    ?MODULE, Pids, {gate, new, Test}, #{max_concurrent => 1}
                )}
        )
    end),
    try
        First =
            receive
                {changing, Changing} -> Changing
            end,
        [Second] = Pids -- [First],
        ?assertEqual(suspended, sys_state(Second)),
        %% The reloader's own list of its workers: who watches the reloader is learnt
        %% from a signal, which can still be on its way.
        {monitors, Monitored} = process_info(Reloader, monitors),
        Workers = [Worker || {process, Worker} <- Monitored],
        ?assertEqual(2, length(Workers)),
        %% The reloader stands still until both are dead. Otherwise it can give the turn
        %% of the first to the second before that one is killed, and the second actor
        %% is changed once more than this test releases it.
        true = erlang:suspend_process(Reloader),
        lists:foreach(fun(Worker) -> exit(Worker, kill) end, Workers),
        lists:foreach(fun beamtalk_test_wait:dead/1, Workers),
        true = erlang:resume_process(Reloader),
        %% The first actor's change ends without a worker, and then is made again. Either
        %% new worker can get the one turn first.
        First ! release,
        Next =
            receive
                {changing, Again} -> Again
            after 3000 -> error(not_changed_again)
            end,
        Next ! release,
        [Last] = Pids -- [Next],
        ?awaitMessage({changing, Last}, 3000),
        Last ! release,
        ?awaitMessage({'DOWN', Mon, process, _, {answer, {ok, 2, []}}}, 3000),
        ?assertEqual([new, new], [gen_server:call(Pid, migrated) || Pid <- Pids])
    after
        stop_actors(Pids)
    end.

%% A worker that is killed every time does not keep the reload going round.
worker_that_keeps_dying_is_reported_test() ->
    [Pid] = start_actors(1),
    try
        ?assertEqual(
            {ok, 0, [{Pid, {killed, worker_crashed}}]},
            beamtalk_hot_reload:trigger_code_change(?MODULE, [Pid], kill_worker)
        )
    after
        stop_actors([Pid])
    end.

%% One reload covers several modules: one result per entry, in order.
each_change_gets_its_own_result_test() ->
    [A, B, Busy] = Pids = start_actors(3),
    try
        gen_server:cast(Busy, wait_for_release),
        ?assertEqual(
            [{ok, 1, []}, {ok, 0, []}, {ok, 1, [{Busy, timeout}]}],
            beamtalk_hot_reload:trigger_code_changes(
                [
                    {?MODULE, [A], {mark, first}},
                    {?MODULE, [], {mark, none}},
                    {?MODULE, [Busy, B], {mark, last}}
                ],
                ?SHORT_WAIT
            )
        ),
        ?assertEqual([first, last], [gen_server:call(Pid, migrated) || Pid <- [A, B]])
    after
        stop_actors(Pids)
    end.

%% The reloading process keeps nothing of the exchange in its mailbox.
late_results_leave_no_message_behind_test() ->
    [Busy] = Pids = start_actors(1),
    try
        gen_server:cast(Busy, wait_for_release),
        %% A process of its own: other tests' log handlers write to this one.
        {_, Mon} = spawn_monitor(fun() ->
            {ok, 0, [{Busy, timeout}]} =
                beamtalk_hot_reload:trigger_code_change(?MODULE, Pids, {mark, new}, ?SHORT_WAIT),
            Busy ! release,
            new = gen_server:call(Busy, migrated),
            exit(process_info(self(), messages))
        end),
        ?awaitMessage({'DOWN', Mon, process, _, {messages, []}}, 4000)
    after
        stop_actors(Pids)
    end.

start_actors(N) ->
    [
        begin
            {ok, Pid} = gen_server:start(?MODULE, #{}, []),
            Pid
        end
     || _ <- lists:seq(1, N)
    ].

%% The release is for an actor a failed assertion left waiting.
stop_actors(Pids) ->
    lists:foreach(fun(Pid) -> Pid ! release end, Pids),
    lists:foreach(fun beamtalk_test_proc:stop/1, Pids).

record_max(Max, Value) ->
    case atomics:get(Max, 1) of
        Seen when Seen >= Value ->
            ok;
        Seen ->
            _ = atomics:compare_exchange(Max, 1, Seen, Value),
            record_max(Max, Value)
    end.

%% BT-5136: a migration that fails after the reload stopped waiting (it already
%% answered `timeout`) is reported through the workspace callback, once.
late_migration_failure_is_reported_test_() ->
    {timeout, 30, fun() ->
        Name = bt5136_late_report,
        true = register(Name, self()),
        ok = beamtalk_workspace_callback:register(?MODULE),
        {ok, Pid} = gen_server:start_link(?MODULE, #{v => 1}, []),
        try
            {ok, 0, [{Pid, timeout}]} =
                beamtalk_hot_reload:trigger_code_change(
                    ?MODULE, [Pid], {slow_fail, ?SLOW_MIGRATION_MS}, ?SHORT_WAIT
                ),
            ?awaitMessage(
                {late_failure, ?MODULE, Pid, {error, {left_suspended, _}}}, 15000
            ),
            ?assertEqual(suspended, sys_state(Pid))
        after
            ok = beamtalk_workspace_callback:unregister(),
            unregister(Name),
            unlink(Pid),
            beamtalk_test_proc:stop(Pid)
        end
    end}.

report_late_hot_reload_failure(Module, Pid, Failure) ->
    bt5136_late_report ! {late_failure, Module, Pid, Failure},
    ok.

%% BT-5084: the process doing the reload dies mid-change. The actor must still
%% be resumed once the change finishes (it was left suspended before).
reloader_killed_mid_change_still_resumes_actor_test_() ->
    {timeout, 30, fun() ->
        {ok, Pid} = gen_server:start_link(?MODULE, #{v => 1}, []),
        unlink(Pid),
        Parent = self(),
        Reloader = spawn(fun() ->
            beamtalk_hot_reload:trigger_code_change(?MODULE, [Pid], {slow_notify, 1500, Parent})
        end),
        try
            %% The migration is running inside the actor, which is suspended.
            ?awaitMessage(change_started, 5000),
            exit(Reloader, kill),
            beamtalk_test_wait:dead(Reloader),
            ok = beamtalk_test_wait:until(fun() -> running =:= sys_state(Pid) end, 15000)
        after
            beamtalk_test_proc:stop(Pid)
        end
    end}.

%% BT-5167: the reloading process dies mid-change and the migration then fails.
%% The worker's result goes to a dead caller; the failure must still be reported
%% through the workspace callback (it used to reach only the ERROR log).
failure_after_reloader_death_is_reported_test_() ->
    {timeout, 30, fun() ->
        Name = bt5136_late_report,
        true = register(Name, self()),
        ok = beamtalk_workspace_callback:register(?MODULE),
        {ok, Pid} = gen_server:start_link(?MODULE, #{v => 1}, []),
        unlink(Pid),
        Parent = self(),
        Reloader = spawn(fun() ->
            beamtalk_hot_reload:trigger_code_change(
                ?MODULE, [Pid], {slow_fail_notify, 1500, Parent}
            )
        end),
        try
            ?awaitMessage(change_started, 5000),
            exit(Reloader, kill),
            beamtalk_test_wait:dead(Reloader),
            ?awaitMessage(
                {late_failure, ?MODULE, Pid, {error, {left_suspended, _}}}, 15000
            )
        after
            ok = beamtalk_workspace_callback:unregister(),
            unregister(Name),
            try
                sys:resume(Pid)
            catch
                _:_ -> ok
            end,
            beamtalk_test_proc:stop(Pid)
        end
    end}.

%% BT-5084 (review): a migration that outlasts the caller's wait and THEN FAILS
%% must not be resumed onto new code with old-shaped state (ADR 0123 §3).
slow_failing_migration_is_not_resumed_test_() ->
    {timeout, 30, fun() ->
        {ok, Pid} = gen_server:start_link(?MODULE, #{v => 1}, []),
        unlink(Pid),
        try
            {ok, 0, [{Pid, timeout}]} =
                beamtalk_hot_reload:trigger_code_change(
                    ?MODULE, [Pid], {slow_fail, ?SLOW_MIGRATION_MS}, ?SHORT_WAIT
                ),
            %% `status` is a system message, so it answers only after the failing
            %% migration has finished; the actor must still be suspended then.
            ?assertEqual(suspended, sys_state(Pid))
        after
            try
                sys:resume(Pid)
            catch
                _:_ -> ok
            end,
            beamtalk_test_proc:stop(Pid)
        end
    end}.

%% BT-5084 (review): a second reload that starts while the first one's slow
%% migration is still running must not resume the actor when the first fails.
overlapping_reload_does_not_resume_a_failed_migration_test_() ->
    {timeout, 60, fun() ->
        {ok, Pid} = gen_server:start_link(?MODULE, #{v => 1}, []),
        unlink(Pid),
        Parent = self(),
        spawn(fun() ->
            beamtalk_hot_reload:trigger_code_change(
                ?MODULE, [Pid], {slow_fail_notify, ?SLOW_MIGRATION_MS, Parent}, ?SHORT_WAIT
            )
        end),
        try
            ?awaitMessage(change_started, 5000),
            %% Reload B queues behind A's migration; its caller gives up after the
            %% short wait.
            {ok, 0, [{Pid, timeout}]} =
                beamtalk_hot_reload:trigger_code_change(
                    ?MODULE, [Pid], {fail, second}, ?SHORT_WAIT
                ),
            %% `status` is a system message: it answers only after A has failed and
            %% B's worker has retried (and failed too).
            ?assertEqual(suspended, sys_state(Pid))
        after
            try
                sys:resume(Pid)
            catch
                _:_ -> ok
            end,
            beamtalk_test_proc:stop(Pid)
        end
    end}.

%% BT-5084 (review): reload A (older code) finishes and resumes the actor while
%% reload B (newer code) is queued behind it. B's change must still run on the
%% suspended actor, so the final state has B's shape and the actor is running.
%% White-box: reads the test gen_server's state map (`migrated`) to pin which migration ran last; the state belongs to this module's own stand-in server.
overlapping_reload_reruns_the_later_migration_test_() ->
    {timeout, 60, fun() ->
        {ok, Pid} = gen_server:start_link(?MODULE, #{v => 1}, []),
        unlink(Pid),
        Parent = self(),
        spawn(fun() ->
            beamtalk_hot_reload:trigger_code_change(
                ?MODULE, [Pid], {slow_mark_notify, ?SLOW_MIGRATION_MS, Parent, a}, ?SHORT_WAIT
            )
        end),
        try
            ?awaitMessage(change_started, 5000),
            %% B's caller gives up after the short wait; its worker is queued behind A.
            {ok, 0, [{Pid, timeout}]} =
                beamtalk_hot_reload:trigger_code_change(?MODULE, [Pid], {mark, b}, ?SHORT_WAIT),
            ok = beamtalk_test_wait:until(
                fun() ->
                    running =:= sys_state(Pid) andalso
                        b =:= maps:get(migrated, sys:get_state(Pid), undefined)
                end,
                20000
            )
        after
            beamtalk_test_proc:stop(Pid)
        end
    end}.

%% BT-5110 (item 4): the overlapping-reload retry branch, deterministically. An
%% actor that is not suspended answers `change_code` with `unknown_system_msg`,
%% exactly what a worker sees when another reload's resume wins the race.
%% White-box: reads the test gen_server's state map (`migrated`) to pin that the retried change ran; the state belongs to this module's own stand-in server.
change_retries_after_a_resume_won_the_race_test() ->
    {ok, Pid} = gen_server:start_link(?MODULE, #{v => 1}, []),
    try
        ok = beamtalk_hot_reload:change_then_resume(Pid, ?MODULE, {mark, retried}, 1),
        ?assertEqual(retried, maps:get(migrated, sys:get_state(Pid))),
        ?assertEqual(running, sys_state(Pid))
    after
        unlink(Pid),
        beamtalk_test_proc:stop(Pid)
    end.

%% BT-5110 (item 1): retries exhausted is not "suspended": the actor is running.
%% White-box: reads the test gen_server's state map (`migrated`) to pin that no change ran; the state belongs to this module's own stand-in server.
change_retries_exhausted_reports_not_suspended_test() ->
    {ok, Pid} = gen_server:start_link(?MODULE, #{v => 1}, []),
    try
        ?assertEqual(
            {error, retries_exhausted},
            beamtalk_hot_reload:change_then_resume(Pid, ?MODULE, {mark, never}, 0)
        ),
        ?assertEqual(running, sys_state(Pid)),
        ?assertEqual(error, maps:find(migrated, sys:get_state(Pid)))
    after
        unlink(Pid),
        beamtalk_test_proc:stop(Pid)
    end.

%% BT-5110 (item 2): only a migration that returned an error is "suspended".
failures_left_suspended_excludes_timeout_exhausted_and_dead_test() ->
    P = self(),
    ?assertEqual(
        [{P, {left_suspended, x}}, {P, {boom, worker_crashed}}],
        beamtalk_hot_reload:failures_left_suspended([
            {P, timeout},
            {P, retries_exhausted},
            {P, noproc},
            {P, {exit, {killed, dead}}},
            {P, {left_suspended, x}},
            {P, {boom, worker_crashed}}
        ])
    ).

%% BT-5084: a migration that returns an error still leaves the actor suspended
%% (ADR 0123 §3, state integrity); that is the one deliberate case.
failed_migration_stays_suspended_test() ->
    {ok, Pid} = gen_server:start_link(?MODULE, #{}, []),
    try
        {ok, 0, [{Pid, _}]} =
            beamtalk_hot_reload:trigger_code_change(?MODULE, [Pid], {crash, why}),
        ?assertEqual(suspended, sys_state(Pid))
    after
        unlink(Pid),
        try
            sys:resume(Pid)
        catch
            _:_ -> ok
        end,
        beamtalk_test_proc:stop(Pid)
    end.

%% The actor's OTP sys state (`running` | `suspended`), once the actor answers.
%% `beamtalk_process_navigation:status/1` gives up after 2 s and answers `nil`,
%% and an actor running a slow migration answers no system message until the
%% migration ends. Several tests here ask while a 6-7 s migration is still
%% running, so a single `status/1` raced the migration's end (BT-5120: `nil`
%% on a loaded macOS runner). Ask again until the actor answers.
sys_state(Pid) ->
    beamtalk_test_wait:value(
        fun() ->
            case beamtalk_process_navigation:status(Pid) of
                #{sysState := State} -> {ok, State};
                nil -> no_answer
            end
        end,
        20000
    ).

%% logger handler callback: forward events to the test process.
log(LogEvent, #{config := #{parent := Parent}}) ->
    Parent ! {hot_reload_log_event, LogEvent},
    ok.

try_change_code_crash_produces_exception_failure_test() ->
    %% code_change that exits is caught by the change worker and
    %% surfaces as {error, _} — where the reason is either a structured
    %% {Class, Error} tuple (general catch) or an atomic reason derived
    %% from sys:change_code's OTP wrapping. Either way the failure is
    %% reported without propagating the exit to the caller.
    {ok, Pid} = gen_server:start_link(?MODULE, #{}, []),
    try
        {ok, 0, Failures} =
            beamtalk_hot_reload:trigger_code_change(?MODULE, [Pid], {crash, my_reason}),
        ?assertEqual(1, length(Failures)),
        [{Pid, Reason}] = Failures,
        %% Reason must NOT be noproc (the process was alive) nor timeout,
        %% ruling out those two specific catch clauses — this verifies the
        %% Class:Error catch-all path produced a non-empty failure record.
        ?assertNotEqual(noproc, Reason),
        ?assertNotEqual(timeout, Reason),
        %% BT-3534 suspend-on-failure: the pid is alive but left suspended,
        %% not resumed onto new code with its old-shaped state.
        ?assertEqual(suspended, sys_state(Pid))
    after
        %% Process may have already been killed by the exit; guard teardown.
        %% sys:resume/1 is a no-op on a process that was never suspended and
        %% harmless to call again here regardless of which branch above ran.
        case is_process_alive(Pid) of
            true ->
                _ =
                    (try
                        sys:resume(Pid)
                    catch
                        _:_ -> ok
                    end),
                unlink(Pid),
                gen_server:stop(Pid);
            false ->
                ok
        end
    end.

%%====================================================================
%% Tests for suspend-on-failure (ADR 0123 §3, BT-3534)
%%====================================================================

%% The change sequence's `after`-block used to unconditionally sys:resume/1
%% regardless of whether sys:change_code/4 succeeded — resuming the actor
%% onto new code sitting on top of its still-old-shaped state. Only a
%% *successful* change_code may resume the pid now; a failed one leaves it
%% suspended, state intact, inspectable via sys:get_state/1.
%% White-box: reads the suspended stand-in server's state to pin that a failed change leaves it intact; the test is about sys:get_state still working on a suspended process.
try_change_code_failure_leaves_actor_suspended_and_inspectable_test() ->
    {ok, Pid} = gen_server:start_link(?MODULE, #{v => 1}, []),
    try
        {ok, 0, Failures} =
            beamtalk_hot_reload:trigger_code_change(?MODULE, [Pid], {fail, boom}),
        %% sys's system_code_change/4 wraps ANY non-{ok, State} callback
        %% return (including an explicit {error, _}) in its own {error, _}
        %% before returning from sys:change_code/4 — so the reported
        %% failure reason is {error, boom}, not the bare boom the callback
        %% returned.
        ?assertEqual([{Pid, {left_suspended, {error, boom}}}], Failures),
        ?assertEqual(suspended, sys_state(Pid)),
        %% sys:get_state/1 still works on a suspended process — state is
        %% intact, not lost, not reset.
        ?assertEqual(#{v => 1}, sys:get_state(Pid))
    after
        _ =
            (try
                sys:resume(Pid)
            catch
                _:_ -> ok
            end),
        unlink(Pid),
        gen_server:stop(Pid)
    end.

%% A second `Cart reload` after a suspended failure must successfully
%% re-suspend (sys:suspend/1 is idempotent on an already-suspended pid —
%% not an "already suspended" error) and, once the hook is fixed, resume
%% the actor on success.
try_change_code_retry_after_fix_resumes_and_succeeds_test() ->
    {ok, Pid} = gen_server:start_link(?MODULE, #{v => 1}, []),
    try
        %% sys wraps the callback's {error, boom} return in its own
        %% {error, _} before returning — see the sibling test above.
        {ok, 0, [{Pid, {left_suspended, {error, boom}}}]} =
            beamtalk_hot_reload:trigger_code_change(?MODULE, [Pid], {fail, boom}),
        ?assertEqual(suspended, sys_state(Pid)),
        %% Retry with corrected Extra ("the author fixes the hook") — the
        %% pid is re-suspended (idempotent) and, on success, resumed.
        {ok, 1, []} =
            beamtalk_hot_reload:trigger_code_change(?MODULE, [Pid], normal_extra),
        ?assertEqual(running, sys_state(Pid)),
        %% Genuinely responsive again, not merely reported so.
        ?assertEqual(ok, gen_server:call(Pid, ping))
    after
        unlink(Pid),
        gen_server:stop(Pid)
    end.

%%====================================================================
%% field migration error path — non-map state
%%====================================================================

field_migration_with_non_map_state_falls_through_test() ->
    %% The field-migration code_change head only matches when
    %% State is a map. A non-map state falls through to the generic head
    %% and is returned unchanged even when Extra is a #{module := _} map.
    State = [1, 2, 3],
    {ok, NewState} =
        beamtalk_hot_reload:code_change(v1, State, #{module => some_module}),
    ?assertEqual(State, NewState).

%%====================================================================
%% init failure exception — covers init_error catch branch (line 105 of src)
%%====================================================================

%% ADR 0123 Phase 2 (BT-3536): 'X' was never a real registered class either
%% (see test_field_migration_init_failure_preserves_state's comment above) —
%% Class resolution now fails before Module:init/1 is ever reached, so this
%% is a class_not_found failure, same as that sibling test.
field_migration_init_throws_returns_old_state_test() ->
    OldState = #{'$beamtalk_class' => 'X', value => 99},
    {error, Reason} =
        beamtalk_hot_reload:code_change(
            v1, OldState, #{module => lists}
        ),
    ?assertMatch(#beamtalk_error{kind = class_not_found, class = 'X'}, Reason).

%%====================================================================
%% Helpers
%%====================================================================
