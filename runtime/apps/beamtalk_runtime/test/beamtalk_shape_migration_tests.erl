%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%% **DDD Context:** Hot Reload Context

-module(beamtalk_shape_migration_tests).

-moduledoc """
EUnit tests for beamtalk_shape_migration (ADR 0123 Phase 2, BT-3536).

`migrate/3` is exercised against real registered classes — `ShapeChainCart`
unmocked (defaults: no `'shape_version'`/`'shape_migrations'` in its meta
yet, Phase 3 has not shipped), `TypedFieldCounter` (typed-no-default
reconcile failure), and `ShapeChainCart` again with its `__beamtalk_meta/0`
meck'd to report those keys for real (a real two-step
`migrateFromV1:`/`migrateFromV2:` chain, invoked via `local_call/3` — meck
stands in only for the meta lookup Phase 3 will eventually populate for
real; the hooks themselves are real compiled methods). `pack/1`/`unpack/1`
are exercised against hand-built tagged instance maps — pack/unpack care
about a class's registered shape, not how an instance came to exist, so
there is no need to actually spawn one via `new`. Every fixture here is
this test file's own (never a class shared with another test file's
setup), so there is no cross-file ordering dependency on when some other
suite happens to register it first.
""".
-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").

%% Called from the dynamically-compiled meta-stub module installed by
%% with_shape_chain_cart_meta/3 below — must be exported since it's invoked
%% as beamtalk_shape_migration_tests:apply_meta_override/1 from that other
%% module.
-export([apply_meta_override/1]).

%% Reused by beamtalk_dist_wire_tests (BT-3601, ADR 0126 Phase 3b) for its
%% own two-node "migrate forward across the wire" test, per AGENTS.md's
%% no-duplicate-implementation rule: build_delegate_proxy/3 is the one place
%% that already knows how to stub a compiled `.bt` class's exports (here,
%% `shape_version`/`shape_migrations` meta) without tripping meck's
%% `.bt`-module incompatibility (see this function's own doc). That test
%% needs the stub installed on a *different* node than the one running the
%% setup/teardown `rpc:call`s, so it drives build_delegate_proxy/3 directly
%% with its own baked-in-literal override source rather than reusing
%% with_shape_chain_cart_meta/3, whose pdict-based override value is only
%% visible to the process that set it — fine for this module's own
%% single-process tests, not for a value read by a *different* node's actor
%% process during dispatch.
-export([build_delegate_proxy/3]).

apply_meta_override(Real) ->
    {ShapeVersion, Migrations} = get(bt_3536_shape_chain_cart_meta_override),
    Real#{shape_version => ShapeVersion, shape_migrations => Migrations}.

%%====================================================================
%% Fixture
%%====================================================================

setup() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    beamtalk_test_boot:boot_real_stdlib('Integer'),
    ok = beamtalk_test_class:ensure_fixture_loaded('TypedFieldCounter', 'bt@typed_field_counter'),
    ok = beamtalk_test_class:ensure_fixture_loaded('ShapeChainCart', 'bt@shape_chain_cart'),
    ok = beamtalk_test_class:ensure_fixture_loaded('ShapePoint', 'bt@shape_point'),
    ok = beamtalk_test_class:ensure_fixture_loaded('ShapeBox', 'bt@shape_box'),
    ok = beamtalk_test_class:ensure_fixture_loaded('ShapeHandleBox', 'bt@shape_handle_box'),
    ok = beamtalk_test_class:ensure_fixture_loaded('ShapeHazardWorker', 'bt@shape_hazard_worker'),
    ok = beamtalk_test_class:ensure_fixture_loaded('ShapeHazardCart', 'bt@shape_hazard_cart'),
    ok = beamtalk_test_class:ensure_fixture_loaded('ShapeHandleCart', 'bt@shape_handle_cart'),
    ok = beamtalk_test_class:ensure_fixture_loaded('ShapePlainObject', 'bt@shape_plain_object'),
    ok = beamtalk_test_class:ensure_fixture_loaded(
        'ShapeUnionHandleCart', 'bt@shape_union_handle_cart'
    ),
    ok = beamtalk_test_class:ensure_fixture_loaded('ShapeUnionBox', 'bt@shape_union_box'),
    ok = beamtalk_test_class:ensure_fixture_loaded(
        'TypedLateSlotActor', 'bt@typed_late_slot_actor'
    ),
    ok = beamtalk_test_class:ensure_fixture_loaded(
        'UntypedLateSlotActor', 'bt@untyped_late_slot_actor'
    ),
    ok = beamtalk_test_class:ensure_fixture_loaded(
        'UntypedFieldCounter', 'bt@untyped_field_counter'
    ),
    ok.

teardown(_) ->
    ok.

shape_migration_test_() ->
    {setup, fun setup/0, fun teardown/1, fun(_) ->
        [
            {"absent shape_version/shape_migrations meta default to 1/#{}",
                fun test_migrate_defaults_when_meta_absent/0},
            {"unregistered class fails with class_not_found",
                fun test_migrate_unregistered_class_fails/0},
            {"chain order v1 -> v2 -> v3 via real local_call/3 hooks",
                fun test_migrate_chain_order_via_real_hooks/0},
            {"a gap step no-ops; reconcile runs once at the end",
                fun test_migrate_gap_step_then_single_reconcile/0},
            {"downgrade (To < From) runs reconcile only",
                fun test_migrate_downgrade_runs_reconcile_only/0},
            {"idempotent when From =:= To", fun test_migrate_idempotent_when_current/0},
            {"typed field left unset by the chain fails the migration",
                fun test_migrate_typed_field_unset_fails/0},
            {"typed field with a declared default still fails when init/1 is unavailable",
                fun test_migrate_typed_field_with_default_fails_when_init_unavailable/0},
            {"undeclared field is dropped with a warning",
                fun test_migrate_drops_undeclared_field/0},
            {"absent late field stays absent on a typed class (ADR 0124 Section 8/B9)",
                fun test_migrate_typed_late_field_absent_stays_absent/0},
            {"absent late field stays absent on an untyped class (ADR 0124 Section 8/B9)",
                fun test_migrate_untyped_late_field_absent_stays_absent/0},
            {"present late field is kept regardless of kind (ADR 0124 Section 8/B9)",
                fun test_migrate_late_field_present_is_kept/0},
            {"declared-but-absent late slot stays in the keep set (allFieldNames invariant)",
                fun test_late_field_stays_in_all_field_names_even_when_unassigned/0},
            {
                "reconcile_declared/7's (kind, key present?, has default?, typed?) decision "
                "table matches the shared conformance corpus (BT-3556)",
                fun test_late_reconcile_conformance_matches_shared_corpus/0
            },
            {"a migrateFromV* class method absent from shape_migrations warns (ADR 0123 §2)",
                fun test_migrate_warns_when_class_method_outside_shape_migrations_table/0},
            {"migrate/4 with skip_stray_warning => true suppresses the warning (BT-3543)",
                fun test_migrate_skip_stray_warning_suppresses_warning/0},
            {"check_stray_migrations/1 warns directly, independent of migrate (BT-3543)",
                fun test_check_stray_migrations_warns_directly/0},
            {"field_tier/1 matches the shared compile-time conformance corpus (BT-3542)",
                fun test_sendability_tier_conformance_matches_shared_corpus/0},
            {"field_tier/1 does not compose a generic annotation's type_args (BT-3542)",
                fun test_field_tier_does_not_compose_generic_type_args/0},
            {"field_tier/1 grades a union by its weakest member (BT-6839)",
                fun test_field_tier_union_takes_weakest_member/0},
            {"pack/1 rejects a union with a builtin handle member (BT-6839)",
                fun test_pack_rejects_union_with_handle_member/0},
            {"pack/1 envelopes a Value held in a union-typed field (BT-6839)",
                fun test_pack_nests_value_in_union_field/0},
            {"pack/1 rejects a SendableRef (Actor-typed) field",
                fun test_pack_rejects_sendable_ref_field/0},
            {"pack/1 rejects a HandleScoped field", fun test_pack_rejects_handle_scoped_field/0},
            {"pack/1 packs a nested Value field recursively; unpack/1 reverses it",
                fun test_pack_unpack_nested_value_round_trip/0},
            {"pack/1 passes a builtin Array field through as a raw term",
                fun test_pack_passthrough_builtin_array_field/0},
            {"an Array where a Value is declared keeps its elements",
                fun test_pack_array_in_value_field_round_trip/0},
            {"unpack/1 rejects an envelope nested past the recursion depth limit",
                fun test_unpack_rejects_excessive_nesting/0}
        ]
    end}.

%%====================================================================
%% migrate/3 — meta defaults, class resolution
%%====================================================================

test_migrate_defaults_when_meta_absent() ->
    %% ShapeChainCart has no 'shape_version'/'shape_migrations' key in its
    %% real (unmocked) meta (Phase 3 has not shipped) — migrate/3 must still
    %% work, defaulting to ToVersion 1 and an empty migrations table. Every
    %% declared field is already present, so nothing is added or dropped.
    Fields = #{itemCount => 5, total => 0, tag => <<"none">>},
    {ok, NewFields, ToVersion} = beamtalk_shape_migration:migrate('ShapeChainCart', 1, Fields),
    ?assertEqual(Fields, NewFields),
    ?assertEqual(1, ToVersion).

test_migrate_unregistered_class_fails() ->
    {error, Reason} = beamtalk_shape_migration:migrate('ShapeMigrationNoSuchClass', 1, #{}),
    ?assertMatch(
        #beamtalk_error{kind = class_not_found, class = 'ShapeMigrationNoSuchClass'}, Reason
    ).

%%====================================================================
%% Chain order, gaps, downgrade, idempotency
%%====================================================================

test_migrate_chain_order_via_real_hooks() ->
    with_shape_chain_cart_meta(3, #{1 => 'migrateFromV1:', 2 => 'migrateFromV2:'}, fun() ->
        {ok, NewFields, ToVersion} =
            beamtalk_shape_migration:migrate('ShapeChainCart', 1, #{itemCount => 4}),
        %% migrateFromV1: sets total := itemCount * 10 (= 40); migrateFromV2:
        %% then sets tag := "migrated" — both real class-side methods,
        %% invoked via local_call/3.
        ?assertEqual(3, ToVersion),
        ?assertEqual(4, maps:get(itemCount, NewFields)),
        ?assertEqual(40, maps:get(total, NewFields)),
        ?assertEqual(<<"migrated">>, maps:get(tag, NewFields))
    end).

test_migrate_gap_step_then_single_reconcile() ->
    %% Only v1 has a declared hook; v2 is a gap. The chain's raw result
    %% therefore never sets `tag` — the single final reconcile pass fills
    %% it from the class's own declared default ("none"), not from any
    %% step in between.
    with_shape_chain_cart_meta(3, #{1 => 'migrateFromV1:'}, fun() ->
        {ok, NewFields, ToVersion} =
            beamtalk_shape_migration:migrate('ShapeChainCart', 1, #{itemCount => 2}),
        ?assertEqual(3, ToVersion),
        ?assertEqual(20, maps:get(total, NewFields)),
        ?assertEqual({beamtalk_string, <<"none">>}, maps:get(tag, NewFields))
    end).

test_migrate_downgrade_runs_reconcile_only() ->
    %% From (3) > To (1, meck'd as the class's "current" version) — no
    %% chain steps run (migrateFromV1: would raise via should_not_run/0 if
    %% it did); reconcile still fills declared fields from their defaults.
    with_shape_chain_cart_meta(1, #{1 => 'shouldNotRun:'}, fun() ->
        {ok, NewFields, ToVersion} =
            beamtalk_shape_migration:migrate('ShapeChainCart', 3, #{itemCount => 7}),
        ?assertEqual(1, ToVersion),
        ?assertEqual(7, maps:get(itemCount, NewFields)),
        %% total/tag were never chained — reconcile defaults them.
        ?assertEqual(0, maps:get(total, NewFields)),
        ?assertEqual({beamtalk_string, <<"none">>}, maps:get(tag, NewFields))
    end).

test_migrate_idempotent_when_current() ->
    with_shape_chain_cart_meta(2, #{1 => 'shouldNotRun:'}, fun() ->
        Fields = #{itemCount => 1, total => 10, tag => <<"kept">>},
        {ok, NewFields, ToVersion} = beamtalk_shape_migration:migrate('ShapeChainCart', 2, Fields),
        ?assertEqual(2, ToVersion),
        ?assertEqual(Fields, NewFields)
    end).

%%====================================================================
%% Reconcile failure/warning modes
%%====================================================================

test_migrate_typed_field_unset_fails() ->
    %% TypedFieldCounter's `label :: String` has no declared default and no
    %% migration touches it — a migration may not leave a typed slot unset.
    {error, Reason} = beamtalk_shape_migration:migrate('TypedFieldCounter', 1, #{value => 3}),
    ?assertMatch(
        #beamtalk_error{
            kind = shape_migration_failed, class = 'TypedFieldCounter', selector = label
        },
        Reason
    ).

%% Review finding (BT-3536 PR): a typed field that *declares* a default is
%% not exempt from the "may not leave a typed slot unset" rule when the
%% real default can't actually be computed. TypedFieldCounter's
%% `value :: Integer = 0` has a declared default; `label` is supplied so
%% only `value` is missing, and init/1 is stubbed unavailable so
%% safe_init_defaults/2 degrades to `#{}` — silently defaulting `value` to
%% `nil` here would defeat the typed-slot invariant just as surely as the
%% no-default case above.
%%
%% `meck:new('bt@typed_field_counter', [passthrough])` can't be used here
%% (see with_class_module_override/3's moduledoc): `.bt` classes compile
%% straight to Core Erlang, so their `.beam` carries an empty
%% `raw_abstract_v1` chunk rather than real abstract code, and meck's
%% unconditional (any option set) recompile-from-forms step in
%% `backup_original/4` crashes on it. A disposable delegate-proxy stub
%% (build_delegate_proxy/3) with only `init/1` overridden, installed via
%% with_class_module_override/3, gets the same effect without going through
%% meck at all. The stub must still forward `'__beamtalk_meta'/0` to the
%% real module rather than omitting it: `beamtalk_shape_migration:reconcile/5`
%% reads `is_typed` from the stub's meta (falling back to `false` when a
%% module has no `'__beamtalk_meta'/0` at all — see `read_meta/1`), and this
%% test's whole point is exercising the *typed*-slot-unset path.
test_migrate_typed_field_with_default_fails_when_init_unavailable() ->
    RealMod = 'bt@typed_field_counter',
    StubMod = bt_3536_typed_field_counter_bad_init,
    build_delegate_proxy(RealMod, StubMod, [
        {{init, 1}, "init(_Args) -> {error, boom}."}
    ]),
    try
        with_class_module_override('TypedFieldCounter', StubMod, fun() ->
            {error, Reason} = beamtalk_shape_migration:migrate(
                'TypedFieldCounter', 1, #{label => <<"x">>}
            ),
            ?assertMatch(
                #beamtalk_error{
                    kind = shape_migration_failed, class = 'TypedFieldCounter', selector = value
                },
                Reason
            )
        end)
    after
        beamtalk_test_module:unload(StubMod)
    end.

test_migrate_drops_undeclared_field() ->
    Fields = #{itemCount => 1, total => 0, tag => <<"none">>, ghost => true},
    {ok, NewFields, _ToVersion} = beamtalk_shape_migration:migrate('ShapeChainCart', 1, Fields),
    ?assertNot(maps:is_key(ghost, NewFields)),
    ?assertEqual(1, maps:get(itemCount, NewFields)).

%%====================================================================
%% `late` reconcile (ADR 0124 Section 8/B9, BT-3556)
%%====================================================================

%% TypedFieldCounter-shaped failure (a typed, no-default field left unset by
%% the chain) would fail here too if `proc`'s `late` kind were not consulted
%% before the typed-no-default branch — this is the regression that
%% `reconcile_declared/7`'s kind check guards.
test_migrate_typed_late_field_absent_stays_absent() ->
    {ok, NewFields, ToVersion} = beamtalk_shape_migration:migrate('TypedLateSlotActor', 1, #{}),
    ?assertEqual(1, ToVersion),
    ?assertNot(maps:is_key(proc, NewFields)),
    ?assertEqual({beamtalk_string, <<"unset">>}, maps:get(label, NewFields)).

test_migrate_untyped_late_field_absent_stays_absent() ->
    {ok, NewFields, ToVersion} = beamtalk_shape_migration:migrate('UntypedLateSlotActor', 1, #{}),
    ?assertEqual(1, ToVersion),
    ?assertNot(maps:is_key(proc, NewFields)),
    ?assertEqual({beamtalk_string, <<"unset">>}, maps:get(label, NewFields)).

%% A `late` slot that *was* assigned before this migration ran is kept as-is
%% — the "present -> kept" branch never even consults KindsMap.
test_migrate_late_field_present_is_kept() ->
    {ok, NewFields, _ToVersion} = beamtalk_shape_migration:migrate(
        'TypedLateSlotActor', 1, #{proc => <<"/bin/bash">>}
    ),
    ?assertEqual(<<"/bin/bash">>, maps:get(proc, NewFields)),
    ?assertEqual({beamtalk_string, <<"unset">>}, maps:get(label, NewFields)).

%% Regression guard for the acceptance-criteria invariant: a declared-but-
%% never-assigned `late` slot still shows up in `allFieldNames`/the keep
%% set reconcile walks (`classAllFieldNamesByName/1`) — a regression that
%% instead derived the keep set from `init/1`'s defaults (which never
%% mentions `proc`, since a `late` field can declare none) would drop it
%% from the declared-field walk entirely and this would fail.
test_late_field_stays_in_all_field_names_even_when_unassigned() ->
    DeclaredFields = beamtalk_behaviour_intrinsics:classAllFieldNamesByName('TypedLateSlotActor'),
    ?assert(lists:member(proc, DeclaredFields)),
    ?assert(lists:member(label, DeclaredFields)).

%% BT-3556 (ADR 0124 §8/B9): the shared Rust/Erlang conformance fixture
%% (`late_reconcile_conformance.json`) pins `reconcile_declared/7`'s
%% `(slot kind, key present?, has default?, typed?) -> outcome` decision
%% table — the "boundary you cannot delete"
%% (`docs/development/architecture-principles.md` §7) between this module's
%% Erlang implementation and the Rust side's compiled `field_kinds`/
%% `field_has_default`/`is_typed` meta emission it reads. Each row drives a
%% real `migrate/3` call against a real compiled fixture class (never a
%% hand-built map standing in for one), so a drift in either side's meta
%% emission or this reconcile logic fails here. The Rust side asserts each
%% row's fixture compiles to the declared `kind`/`has_default`/`is_typed`
%% meta in
%% `core_erlang::tests::late_reconcile_conformance::rust_meta_matches_shared_corpus`.
test_late_reconcile_conformance_matches_shared_corpus() ->
    Cases = beamtalk_test_corpus:load_json_fixture([
        "runtime",
        "apps",
        "beamtalk_runtime",
        "test",
        "fixtures",
        "late_reconcile_conformance.json"
    ]),
    ?assert(length(Cases) > 0),
    lists:foreach(fun assert_late_reconcile_case/1, Cases).

assert_late_reconcile_case(Case) ->
    ClassName = binary_to_existing_atom(maps:get(<<"class_name">>, Case), utf8),
    FieldName = binary_to_existing_atom(maps:get(<<"field_name">>, Case), utf8),
    Outcome = maps:get(<<"outcome">>, Case),
    Why = maps:get(<<"why">>, Case, <<>>),
    KeyPresent = maps:get(<<"key_present">>, Case),
    Fields =
        case KeyPresent of
            true -> #{FieldName => maps:get(<<"present_value">>, Case)};
            false -> #{}
        end,
    Result = beamtalk_shape_migration:migrate(ClassName, 1, Fields),
    assert_late_reconcile_outcome(Outcome, FieldName, Case, Result, Why).

assert_late_reconcile_outcome(<<"kept">>, FieldName, Case, Result, Why) ->
    {ok, NewFields, _ToVersion} = Result,
    ?assertEqual(
        maps:get(<<"present_value">>, Case), maps:get(FieldName, NewFields), {Why, FieldName}
    );
assert_late_reconcile_outcome(<<"default">>, FieldName, Case, Result, Why) ->
    {ok, NewFields, _ToVersion} = Result,
    %% BT-4173: String defaults reconcile as tagged Strings; the shared
    %% corpus still spells them as plain JSON strings.
    Expected =
        case maps:get(<<"default_value">>, Case) of
            DefaultBin when is_binary(DefaultBin) -> {beamtalk_string, DefaultBin};
            DefaultOther -> DefaultOther
        end,
    ?assertEqual(Expected, maps:get(FieldName, NewFields), {Why, FieldName});
assert_late_reconcile_outcome(<<"nil">>, FieldName, _Case, Result, Why) ->
    {ok, NewFields, _ToVersion} = Result,
    ?assertEqual(nil, maps:get(FieldName, NewFields), {Why, FieldName});
assert_late_reconcile_outcome(<<"absent">>, FieldName, _Case, Result, Why) ->
    {ok, NewFields, _ToVersion} = Result,
    ?assertNot(maps:is_key(FieldName, NewFields), {Why, FieldName});
assert_late_reconcile_outcome(<<"typed_field_unset_error">>, FieldName, _Case, Result, Why) ->
    {error, Reason} = Result,
    ?assertMatch(
        #beamtalk_error{kind = shape_migration_failed, selector = FieldName},
        Reason,
        {Why, FieldName}
    ).

%% ADR 0123 §2: `ShapeChainCart`'s `migrateFromV2:` is a real, installed
%% class-side method (see the fixture), but this scenario's meck'd
%% `shape_migrations` table only lists `migrateFromV1:` — modelling a fun
%% installed outside the compiler-emitted table (e.g. a bare
%% `ClassBuilder addClassMethod:body:` patch with no recompile). `migrate/3`
%% must still succeed (the gap is a no-op step, same as any other gap) while
%% also warning that `migrateFromV2:` exists but will not run.
test_migrate_warns_when_class_method_outside_shape_migrations_table() ->
    beamtalk_test_log:with_capture(all, fun() ->
        with_shape_chain_cart_meta(3, #{1 => 'migrateFromV1:'}, fun() ->
            {ok, NewFields, ToVersion} =
                beamtalk_shape_migration:migrate('ShapeChainCart', 1, #{itemCount => 2}),
            ?assertEqual(3, ToVersion),
            %% migrateFromV1: still ran (it IS in the table); migrateFromV2:
            %% is a gap from the chain's point of view — reconcile defaults
            %% `tag`, it does not run the stray method.
            ?assertEqual(20, maps:get(total, NewFields)),
            ?assertEqual({beamtalk_string, <<"none">>}, maps:get(tag, NewFields)),
            ?assert(receive_stray_migration_warning('ShapeChainCart', 'migrateFromV2:', 1000))
        end)
    end).

%% BT-3543: the same scenario as
%% test_migrate_warns_when_class_method_outside_shape_migrations_table/0, but
%% via migrate/4 with skip_stray_warning => true — the per-instance hot-reload
%% call path (beamtalk_hot_reload:migrate_state/3) — which must not warn,
%% since beamtalk_repl_loader_activate:hot_reload_instances/1 already ran the check once
%% for the class before fanning out to instances.
test_migrate_skip_stray_warning_suppresses_warning() ->
    beamtalk_test_log:with_capture(all, fun() ->
        with_shape_chain_cart_meta(3, #{1 => 'migrateFromV1:'}, fun() ->
            {ok, _NewFields, ToVersion} =
                beamtalk_shape_migration:migrate('ShapeChainCart', 1, #{itemCount => 2}, #{
                    skip_stray_warning => true
                }),
            ?assertEqual(3, ToVersion),
            ?assertNot(receive_stray_migration_warning('ShapeChainCart', 'migrateFromV2:', 200))
        end)
    end).

%% BT-3543: check_stray_migrations/1 is the once-per-reload call site
%% (beamtalk_repl_loader_activate:hot_reload_instances/1) — it must still warn on its own,
%% with no migrate/3-4 call at all.
test_check_stray_migrations_warns_directly() ->
    beamtalk_test_log:with_capture(all, fun() ->
        with_shape_chain_cart_meta(3, #{1 => 'migrateFromV1:'}, fun() ->
            ok = beamtalk_shape_migration:check_stray_migrations('ShapeChainCart'),
            ?assert(receive_stray_migration_warning('ShapeChainCart', 'migrateFromV2:', 1000))
        end)
    end).

%% Waits for the stray-migration warning naming Class and Selector.
receive_stray_migration_warning(Class, Selector, Timeout) ->
    Matches = fun
        (#{level := warning, meta := Meta}) ->
            maps:get(class, Meta, undefined) =:= Class andalso
                lists:member(Selector, maps:get(selectors, Meta, []));
        (_) ->
            false
    end,
    case beamtalk_test_log:await(Matches, Timeout) of
        {ok, _} -> true;
        timeout -> false
    end.

%%====================================================================
%% field_tier/1 — cross-boundary sendability conformance (BT-3542)
%%====================================================================

%% BT-3542: field_tier/1's kind-based branches (`ClassMeta`'s `kind`/
%% `handle_scope` keys) necessarily re-derive the same core mapping the
%% compile-time checker's kind-based fallback
%% (`sendability.rs`'s `tier_of_known`) already encodes — the two cannot
%% literally share code across the Rust/Erlang boundary (ADR 0123
%% commissions this walk as new work, not a port). This corpus is the
%% single source of truth both are pinned to; the Rust side asserts the
%% identical cases in
%% `sendability::tests::runtime_field_tier_kind_mapping_matches_compile_time_base_tier`.
test_sendability_tier_conformance_matches_shared_corpus() ->
    Cases = beamtalk_test_corpus:load_json_fixture([
        "runtime",
        "apps",
        "beamtalk_runtime",
        "test",
        "fixtures",
        "sendability_tier_conformance.json"
    ]),
    ?assert(length(Cases) > 0),
    lists:foreach(
        fun(Case) ->
            ClassNameBin = maps:get(<<"class_name">>, Case),
            ExpectedBin = maps:get(<<"erlang_field_tier">>, Case),
            Why = maps:get(<<"why">>, Case, <<>>),
            ClassName = binary_to_existing_atom(ClassNameBin, utf8),
            Expected = binary_to_existing_atom(ExpectedBin, utf8),
            ?assertEqual(
                Expected,
                beamtalk_shape_migration:field_tier(ClassName),
                {corpus_mismatch, ClassName, Why}
            )
        end,
        Cases
    ).

%% BT-3542 acceptance criterion 3: pins the documented scope gap down as a
%% regression, rather than only a doc comment — `List(Port)` grades on
%% `List`'s own kind (`value_nested`, a `Collection` → `Value`) here, not
%% `Port`'s `handle_scoped` hazard the compile-time checker's generic
%% `type_args` composition would produce (see
%% `sendability.rs::tests::generic_collection_composes_element_tier`, the
%% compile-time counterpart that DOES compose). If this starts asserting
%% `handle_scoped`, field_tier/1 gained generic composition — update this
%% test (and the field_tier/1 doc) deliberately rather than treating it as
%% a stale assertion to relax.
test_field_tier_does_not_compose_generic_type_args() ->
    ?assertEqual(value_nested, beamtalk_shape_migration:field_tier({generic, 'List', ['Port']})),
    %% The flat atom of a module compiled before BT-6772.
    ?assertEqual(value_nested, beamtalk_shape_migration:field_tier('List(Port)')).

%%====================================================================
%% pack/1 — Sendable-tier walk
%%====================================================================

test_field_tier_union_takes_weakest_member() ->
    Tier = fun beamtalk_shape_migration:field_tier/1,
    ?assertEqual(handle_scoped, Tier({union, ['Port', 'Nil']})),
    ?assertEqual(handle_scoped, Tier({union, ['ShapeHazardWorker', 'ShapeHandleBox']})),
    ?assertEqual(sendable_ref, Tier({union, ['Pid', 'ShapePoint', 'Nil']})),
    ?assertEqual(value_nested, Tier({union, [{generic, 'List', ['Port']}, 'Nil']})),
    ?assertEqual(handle_scoped, Tier({intersection, 'ShapePoint', 'Port'})),
    ?assertEqual(sendable_ref, Tier({difference, 'Pid', 'Nil'})),
    %% The flat atom of a module compiled before BT-6772.
    ?assertEqual(handle_scoped, Tier('Port | Nil')),
    ?assertEqual(handle_scoped, Tier('Dictionary(Symbol, Integer | Nil) | Port')).

test_pack_rejects_union_with_handle_member() ->
    Instance = #{'$beamtalk_class' => 'ShapeUnionHandleCart', port => nil},
    ?assertMatch(
        {error, #beamtalk_error{
            kind = not_serialisable, class = 'ShapeUnionHandleCart', selector = port
        }},
        beamtalk_shape_migration:pack(Instance)
    ).

test_pack_nests_value_in_union_field() ->
    Instance = #{
        '$beamtalk_class' => 'ShapeUnionBox',
        origin => #{'$beamtalk_class' => 'ShapePoint', x => 1, y => 2}
    },
    ?assertMatch(
        {ok,
            {beamtalk_shape, 'ShapeUnionBox', _, #{
                origin := {beamtalk_shape, 'ShapePoint', 1, #{x := 1, y := 2}}
            }}},
        beamtalk_shape_migration:pack(Instance)
    ).

test_pack_rejects_sendable_ref_field() ->
    Instance = #{
        '$beamtalk_class' => 'ShapeHazardCart',
        '__shape_version__' => 1,
        worker => nil,
        label => <<"cart">>
    },
    {error, Reason} = beamtalk_shape_migration:pack(Instance),
    ?assertMatch(
        #beamtalk_error{kind = not_serialisable, class = 'ShapeHazardCart', selector = worker},
        Reason
    ).

test_pack_rejects_handle_scoped_field() ->
    Instance = #{
        '$beamtalk_class' => 'ShapeHandleCart',
        '__shape_version__' => 1,
        handle => nil,
        label => <<"cart">>
    },
    {error, Reason} = beamtalk_shape_migration:pack(Instance),
    ?assertMatch(
        #beamtalk_error{kind = not_serialisable, class = 'ShapeHandleCart', selector = handle},
        Reason
    ).

%%====================================================================
%% pack/1 + unpack/1 — nested Value packing, builtin pass-through
%%====================================================================

test_pack_unpack_nested_value_round_trip() ->
    Origin = #{'$beamtalk_class' => 'ShapePoint', x => 3, y => 4},
    History = #{'$beamtalk_class' => 'Array', data => #{0 => <<"first">>}},
    Instance = #{
        '$beamtalk_class' => 'ShapeBox',
        '__shape_version__' => 1,
        origin => Origin,
        history => History,
        label => <<"hi">>
    },
    {ok, Envelope} = beamtalk_shape_migration:pack(Instance),
    {beamtalk_shape, 'ShapeBox', 1, PackedFields} = Envelope,
    %% The nested Value field gained its own versioned envelope.
    ?assertEqual(
        {beamtalk_shape, 'ShapePoint', 1, #{x => 3, y => 4}}, maps:get(origin, PackedFields)
    ),
    %% The builtin Array field passed through as a raw term, unversioned.
    ?assertEqual(History, maps:get(history, PackedFields)),
    ?assertEqual(<<"hi">>, maps:get(label, PackedFields)),

    {ok, Unpacked} = beamtalk_shape_migration:unpack(Envelope),
    ?assertEqual('ShapeBox', maps:get('$beamtalk_class', Unpacked)),
    %% Values never carry '__shape_version__' (BT-5143): an unpacked Value
    %% must equal a freshly built one.
    ?assertNot(maps:is_key('__shape_version__', Unpacked)),
    ?assertEqual(<<"hi">>, maps:get(label, Unpacked)),
    ?assertEqual(History, maps:get(history, Unpacked)),
    %% The nested envelope was unpacked back into a tagged instance map.
    ?assertEqual(
        #{'$beamtalk_class' => 'ShapePoint', x => 3, y => 4},
        maps:get(origin, Unpacked)
    ).

test_pack_passthrough_builtin_array_field() ->
    History = #{'$beamtalk_class' => 'Array', data => #{0 => 1, 1 => 2}},
    Instance = #{
        '$beamtalk_class' => 'ShapeBox',
        '__shape_version__' => 1,
        origin => #{'$beamtalk_class' => 'ShapePoint', x => 0, y => 0},
        history => History,
        label => <<"box">>
    },
    {ok, {beamtalk_shape, 'ShapeBox', 1, PackedFields}} = beamtalk_shape_migration:pack(Instance),
    %% Bit-for-bit unchanged — not re-tagged, not re-versioned.
    ?assertEqual(History, maps:get(history, PackedFields)).

%% The tier of a field comes from its declared type (here a Value, as `Collection`
%% is), so the class of the value has to say that it is an Array.
test_pack_array_in_value_field_round_trip() ->
    Array = #{'$beamtalk_class' => 'Array', data => #{0 => 1, 1 => 2}},
    Instance = #{'$beamtalk_class' => 'ShapeUnionBox', origin => Array},
    lists:foreach(
        fun(Pack) ->
            {ok, {beamtalk_shape, 'ShapeUnionBox', _, Fields} = Envelope} = Pack(Instance),
            ?assertEqual(Array, maps:get(origin, Fields)),
            ?assertEqual({ok, Instance}, beamtalk_shape_migration:unpack(Envelope)),
            {ok, ArrayEnvelope} = Pack(Array),
            ?assertEqual({ok, Array}, beamtalk_shape_migration:unpack(ArrayEnvelope))
        end,
        [fun beamtalk_shape_migration:pack/1, fun beamtalk_shape_migration:pack_wire/1]
    ).

%% unpack/1 recurses on any {beamtalk_shape, ...} value it finds inside a
%% field dictionary, regardless of the outer class's own declared field
%% types (persistence/distribution data is not obliged to match a live
%% class's current shape) — so a synthetic, artificially deep chain of
%% ShapePoint envelopes exercises the depth guard without needing a
%% self-referential fixture class.
test_unpack_rejects_excessive_nesting() ->
    TooDeep = build_nested_shape_point_envelope(40),
    {error, Reason} = beamtalk_shape_migration:unpack(TooDeep),
    ?assertMatch(#beamtalk_error{kind = not_serialisable}, Reason).

build_nested_shape_point_envelope(0) ->
    {beamtalk_shape, 'ShapePoint', 1, #{x => 0, y => 0}};
build_nested_shape_point_envelope(N) ->
    {beamtalk_shape, 'ShapePoint', 1, #{x => build_nested_shape_point_envelope(N - 1), y => 0}}.

%%====================================================================
%% Helpers
%%====================================================================

%% Stub ShapeChainCart's __beamtalk_meta/0 to report `shape_version` and
%% `shape_migrations` — the Phase 3 language surface (shapeVersion:,
%% migrateFromVN: parsing and meta emission) has not shipped yet, so these
%% keys do not exist on any compiled class today (ADR 0123 § Runtime
%% contract: absent means 1/#{}). The migrateFromV1:/migrateFromV2: class
%% methods themselves are real, compiled, and invoked via local_call/3 —
%% only the meta lookup is stubbed.
%%
%% `meck:new('bt@shape_chain_cart', [passthrough])` + `meck:passthrough/1`
%% inside the expectation can't be used here: see
%% with_class_module_override/3's moduledoc for why meck can never back up
%% a `.bt` class's original code. The stub is a build_delegate_proxy/3
%% delegate proxy with only `'__beamtalk_meta'/0` overridden — it calls the
%% real one directly (an ordinary remote call, no meck involved) and
%% overlays the requested keys via apply_meta_override/1.
with_shape_chain_cart_meta(ShapeVersion, Migrations, Fun) ->
    RealMod = 'bt@shape_chain_cart',
    StubMod = bt_3536_shape_chain_cart_meta_stub,
    put(bt_3536_shape_chain_cart_meta_override, {ShapeVersion, Migrations}),
    OverrideSrc =
        "'__beamtalk_meta'() -> "
        "Real = apply('" ++ atom_to_list(RealMod) ++
            "', '__beamtalk_meta', []), "
            "beamtalk_shape_migration_tests:apply_meta_override(Real).",
    build_delegate_proxy(RealMod, StubMod, [{{'__beamtalk_meta', 0}, OverrideSrc}]),
    try
        with_class_module_override('ShapeChainCart', StubMod, Fun)
    after
        beamtalk_test_module:unload(StubMod),
        erase(bt_3536_shape_chain_cart_meta_override)
    end.

%% Build and load a disposable module named StubMod that delegates every
%% export of RealMod to RealMod via apply/3, except the {Name, Arity} pairs
%% named in OverrideSources, whose given source text (a complete
%% "name(Args) -> Body." form) is used instead.
%%
%% Used in place of `meck:new(RealMod, [passthrough])`: `.bt` classes
%% compile straight to Core Erlang via
%% `compile:forms(..., [from_core | Opts])` (AGENTS.md), which never
%% produces a real `raw_abstract_v1` abstract-code chunk — the `.beam` still
%% carries the chunk (so meck's `abstract_code/1` doesn't throw
%% `no_abstract_code`), but with an empty forms list. meck's
%% `backup_original/4` reads it and recompiles it via `compile:forms/2`
%% *unconditionally*, regardless of the `passthrough` option — an empty
%% forms list degrades that recompile to `{error, ...}` rather than
%% raising, and `meck_code:compile_and_load_forms/2` turns that into
%% `exit({compile_forms, {error, ...}})`, killing the meck_proc gen_server
%% the instant `meck:new/2` is called on any `bt@...` module (the flaky
%% "N cancelled" `test-runtime` failures across the BT-3531..BT-3537
%% overnight runs). The proxy built here needs no backup step at all: it's
%% compiled fresh from a real export list (via beam_lib, so it reflects the
%% actual compiled `.beam` rather than a hand-kept list that could drift)
%% and every non-overridden call forwards straight to RealMod, still fully
%% loaded and untouched throughout.
build_delegate_proxy(RealMod, StubMod, OverrideSources) ->
    {ok, {RealMod, [{exports, AllExports}]}} = beam_lib:chunks(code:which(RealMod), [exports]),
    %% The stub is compiled from Erlang forms, so erlc adds its own
    %% module_info/0,1; delegating RealMod's (BT-4067) would redefine them.
    Exports = [FA || {F, _} = FA <- AllExports, F =/= module_info],
    ExportsDecl =
        "-export([" ++
            string:join(
                ["'" ++ atom_to_list(F) ++ "'/" ++ integer_to_list(A) || {F, A} <- Exports],
                ", "
            ) ++
            "]).",
    Bodies = [
        case lists:keyfind({F, A}, 1, OverrideSources) of
            {_, Source} -> Source;
            false -> delegate_source(RealMod, F, A)
        end
     || {F, A} <- Exports
    ],
    Forms = beamtalk_test_erl_forms:parse_forms(
        ["-module(" ++ atom_to_list(StubMod) ++ ")." | [ExportsDecl | Bodies]]
    ),
    ok = beamtalk_test_module:load(StubMod, Forms),
    ok.

%% Source text for a single delegate-proxy function body that forwards its
%% arguments to RealMod via apply/3.
delegate_source(RealMod, F, A) ->
    Args = string:join(["A" ++ integer_to_list(N) || N <- lists:seq(1, A)], ", "),
    QuotedF = "'" ++ atom_to_list(F) ++ "'",
    QuotedF ++
        "(" ++ Args ++ ") -> apply('" ++ atom_to_list(RealMod) ++ "', " ++ QuotedF ++ ", [" ++
        Args ++ "]).".

%% Temporarily repoint Class's registered module (beamtalk_class_metadata's
%% class->module row) to TempModule for the duration of Fun/0, restoring
%% the original row afterward — used instead of `meck:new/2` on a compiled
%% `.bt` module (see build_delegate_proxy/3's moduledoc for why). Swapping
%% the class->module row never touches meck or recompiles anything:
%% `beamtalk_class_registry`'s pid-based method dispatch (used by
%% `local_call/3`, e.g. for `migrateFromVN:` hooks) is a separate table,
%% keyed and populated independently of `beamtalk_class_metadata`, so it is
%% unaffected by this swap.
%%
%% Uses `merge_identity/5`, not `insert/5`: `ClassName` already has a row
%% (this is an update, not row creation), and `insert/5`'s own moduledoc
%% warns that overwriting an existing row resets `has_runtime_class_methods`
%% to `false` on every call — `merge_identity/5` updates the same four
%% fields without touching that gate, so the "restore" leaves the row
%% exactly as it was, not just field-for-field equal.
with_class_module_override(ClassName, TempModule, Fun) ->
    {ok, OrigModule, Selectors} = beamtalk_class_metadata:lookup_methods(ClassName),
    {ok, Superclass} = beamtalk_class_metadata:lookup_superclass(ClassName),
    {ok, IsAbstract} = beamtalk_class_metadata:lookup_is_abstract(ClassName),
    ok = beamtalk_test_class_row:merge_identity(
        ClassName, TempModule, Selectors, Superclass, IsAbstract
    ),
    try
        Fun()
    after
        beamtalk_test_class_row:merge_identity(
            ClassName, OrigModule, Selectors, Superclass, IsAbstract
        )
    end.
