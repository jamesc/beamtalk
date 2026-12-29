%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_loader_shape_recheck_tests).

-moduledoc """
End-to-end wiring tests for ADR 0105 Phase 2: a real class-body
reload (`beamtalk_repl_loader:handle_load/3`, twice against the same file
path) through `beamtalk_workspace_shape_store`'s two-phase capture,
`beamtalk_recheck:trigger_shape/2`'s dependent lookup, and the same
publish/clearing path other reload-triggered re-checks built
(`beamtalk_workspace_findings_store` + the `'ReloadCheckCompleted'`
announcement).

Unlike `beamtalk_recheck_tests.erl`'s `trigger_shape/2` integration tests
(which supply a hand-built ambient `class_hierarchy` and call `trigger_shape/2`
directly), this module compiles and installs *real* `.bt` source twice,
so the ambient class-hierarchy cache the dependent's re-check reads is
populated by an actual `register_class/0` call — the same path production
takes. This is the layer `beamtalk_repl_loader_recheck_tests.erl` covers for
the method-signature path; this module is its shape
counterpart.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%% Called from the compiled `LoaderShapeBusy`.
-export([waitFor/1]).
%% Called from the compiled `LoaderShapeHookMutual`.
-export([askPeer/1]).

-define(PREFIX, <<"LoaderShape">>).

shape_loader_setup() ->
    beamtalk_test_recheck_fixtures:setup(fixture_opts()).

shape_loader_teardown(_) ->
    beamtalk_test_recheck_fixtures:teardown(fixture_opts()).

fixture_opts() ->
    #{
        workspace_id => <<"shape_loader_test_ws">>,
        restart => [
            beamtalk_workspace_shape_store,
            beamtalk_workspace_shape_recheck_worker,
            beamtalk_workspace_findings_store
        ]
    }.

%%====================================================================
%% Integration fixture: real compiler port + xref + workspace_meta + stores
%%====================================================================

%% ADR 0123 §4 (BT-3538): the shape-reload findings push — a distinct
%% announcement class from 'ReloadCheckCompleted', riding the same
%% `reload_check` subscription (`subscribe_self_to_reload_check/0` already
%% covers both, see `beamtalk_repl_subscriptions:announcement_classes/1`).
receive_shape_reload_findings_announcement() ->
    ?awaitMessage(
        {beamtalk_announcement, _SubRef, 'ShapeReloadFindingsCompleted', _Handler, Event}, 2000
    ),
    Event.

state0() -> beamtalk_repl_state:new().

%% BT-4272: `handle_load/3` returns before the shape store has captured the
%% just-installed generation. `activate_module/4` only *casts* the capture
%% (`spawn_shape_recheck/1` -> `beamtalk_workspace_shape_recheck_worker:
%% enqueue/1`), and for a class's first install `prime/1` has recorded
%% `undefined`, so until the worker runs `capture/1`,
%% `beamtalk_workspace_shape_store:previous/1` answers `undefined` and
%% `precheck_class_shape/2` returns `{ok, []}` ("no baseline"). A test that
%% prechecks straight after `handle_load/3` therefore raced the worker; it
%% lost whenever the worker was slow to be scheduled (a loaded machine).
%%
%% This is the sync point: the cast was sent from this process, and messages
%% between one pair of processes arrive in order, so a `sys:get_state/1`
%% round trip returns only after the worker has handled every cast queued
%% ahead of it, including the capture for every `handle_load/3` above. The
%% assertion makes a missed baseline fail here, by name, instead of as an
%% empty findings list (or a vacuous pass) further down.
wait_for_shape_capture(ClassNameBin) ->
    ok = drain_shape_recheck_worker(),
    ?assertNotEqual(undefined, beamtalk_workspace_shape_store:previous(ClassNameBin)),
    ok.

%% Block until `beamtalk_workspace_shape_recheck_worker` has handled every
%% cast this process sent it (see `wait_for_shape_capture/1`).
drain_shape_recheck_worker() ->
    ok = beamtalk_test_wait:sync(beamtalk_workspace_shape_recheck_worker),
    ok.

%%====================================================================
%% Fixtures
%%====================================================================

counter_source_gen1() ->
    <<
        "Actor subclass: LoaderShapeCounter\n"
        "  state: count :: Integer = 0\n"
        "  state: name :: String = \"\"\n"
    >>.

%% Generation 2: `name` removed.
counter_source_gen2() ->
    <<
        "Actor subclass: LoaderShapeCounter\n"
        "  state: count :: Integer = 0\n"
    >>.

%%====================================================================
%% End-to-end: reload removes a state: slot, dependent gets flagged
%%====================================================================

removing_a_state_slot_flags_the_real_dependent_test_() ->
    {timeout, 30,
        {foreach, fun shape_loader_setup/0, fun shape_loader_teardown/1, [
            ?_test(begin
                beamtalk_test_recheck_fixtures:subscribe_self_to_reload_check(),
                UniqueId = beamtalk_test_unique:id(),
                Path = filename:join(
                    beamtalk_test_fs:base_dir(),
                    io_lib:format("loader_shape_counter_~s.bt", [UniqueId])
                ),

                %% Generation 1: count + name. First-ever install of this
                %% class this session — the shape store has nothing to
                %% diff against yet, so this must NOT publish anything.
                ok = file:write_file(Path, counter_source_gen1()),
                State0 = beamtalk_repl_state:new(),
                {ok, _, State1} = beamtalk_repl_loader:handle_load(
                    Path, State0, beamtalk_repl_compiler:build_class_indexes()
                ),

                %% Register the dependent AFTER generation 1 installs (so
                %% its own source/xref registration is not itself part of
                %% what generation 1's install triggers) but BEFORE
                %% generation 2, since that is the reload trigger_shape/2
                %% must find it for.
                ok = beamtalk_xref:register_class(
                    'LoaderShapeDashboard',
                    beamtalk_test_recheck_fixtures:dashboard_name_accessor_xref(?PREFIX)
                ),
                ok = beamtalk_workspace_meta:set_class_source(
                    <<"LoaderShapeDashboard">>,
                    beamtalk_test_recheck_fixtures:dashboard_name_accessor_source(?PREFIX)
                ),

                %% Generation 2: `name` removed. The shape store already
                %% holds generation 1 (captured post-install above), so
                %% this reload diffs a real shape_change and triggers the
                %% dependent re-check against the newly-installed ambient
                %% hierarchy (no name slot).
                ok = file:write_file(Path, counter_source_gen2()),
                {ok, _, _State2} = beamtalk_repl_loader:handle_load(
                    Path, State1, beamtalk_repl_compiler:build_class_indexes()
                ),

                Event = beamtalk_test_recheck_fixtures:receive_reload_check_announcement(),
                ?assertEqual(<<"LoaderShapeCounter">>, maps:get(changedClass, Event)),
                ?assertEqual(shape_change, maps:get(classification, Event)),
                ?assert(
                    lists:member(<<"LoaderShapeDashboard">>, maps:get(checkedOwners, Event))
                ),

                StoredFindings = beamtalk_workspace_findings_store:for_owner(
                    <<"LoaderShapeDashboard">>
                ),
                ?assertEqual(1, length(StoredFindings)),
                [Finding] = StoredFindings,
                ?assertEqual(shape_change, maps:get(classification, Finding)),
                ?assertEqual(<<"name">>, maps:get(selector, Finding)),
                ?assertEqual(<<"Dnu">>, maps:get(category, Finding))
            end)
        ]}}.

%%====================================================================
%% End-to-end: a clean shape re-check still announces — an empty Findings
%% with non-empty CheckedOwners is the
%% "reload-fixes-reload" clearing signal, not silence.
%%====================================================================

%% `spawnWith:` (unlike a field's own accessor selectors) is *always* in
%% `trigger_shape/2`'s dependent-selector set regardless of classification
%% (`beamtalk_recheck:shape_dependent_selectors/1` — every field change,
%% `added` included, can flip a call site's key/value validity). Using it
%% here sidesteps a real gotcha: `Actor` classes never auto-generate field
%% accessors at all (only `ClassKind::Value` does — see
%% `beamtalk_recheck:field_accessor_atoms/1`'s doc), so a `c name`-style
%% dependent on an `Actor` receiver is *always* a DNU independent of any
%% shape change, which would not actually exercise a clean re-check.
%% Generation 2 only *adds* an unrelated `count` slot — `name` (the only key
%% the dependent's `spawnWith:` map uses) stays valid across both
%% generations, so the dependent recompiles clean.
clean_counter_source_gen1() ->
    <<
        "Actor subclass: LoaderShapeCleanCounter\n"
        "  state: name :: String = \"\"\n"
    >>.

clean_counter_source_gen2() ->
    <<
        "Actor subclass: LoaderShapeCleanCounter\n"
        "  state: name :: String = \"\"\n"
        "  state: count :: Integer = 0\n"
    >>.

clean_dashboard_spawn_with_xref() ->
    [
        #{
            class_side => false,
            selector => build,
            line => 2,
            sends => [#{selector => 'spawnWith:', line => 2, recv_kind => other}],
            references => [#{class => 'LoaderShapeCleanCounter', line => 2}],
            source_status => indexed,
            provenance => class_body
        }
    ].

%% `#name` is the only key used, and it is valid (declared, `String`-typed,
%% "x" is a `String` literal) in both generations — clean regardless of the
%% newly-added, unreferenced `count` slot.
clean_dashboard_spawn_with_source() ->
    <<
        "Object subclass: LoaderShapeCleanDashboard\n"
        "  build => LoaderShapeCleanCounter spawnWith: #{#name => \"x\"}\n"
    >>.

adding_an_unrelated_field_with_no_stale_dependents_still_announces_test_() ->
    {timeout, 30,
        {foreach, fun shape_loader_setup/0, fun shape_loader_teardown/1, [
            ?_test(begin
                beamtalk_test_recheck_fixtures:subscribe_self_to_reload_check(),
                UniqueId = beamtalk_test_unique:id(),
                Path = filename:join(
                    beamtalk_test_fs:base_dir(),
                    io_lib:format("loader_shape_clean_counter_~s.bt", [UniqueId])
                ),

                %% Generation 1: first-ever install this session — no_op,
                %% nothing published (same reasoning as the sibling test).
                ok = file:write_file(Path, clean_counter_source_gen1()),
                State0 = beamtalk_repl_state:new(),
                {ok, _, State1} = beamtalk_repl_loader:handle_load(
                    Path, State0, beamtalk_repl_compiler:build_class_indexes()
                ),

                ok = beamtalk_xref:register_class(
                    'LoaderShapeCleanDashboard', clean_dashboard_spawn_with_xref()
                ),
                ok = beamtalk_workspace_meta:set_class_source(
                    <<"LoaderShapeCleanDashboard">>, clean_dashboard_spawn_with_source()
                ),

                %% Generation 2: an unrelated `count` slot is added. The
                %% dependent is swept into trigger_shape/2's candidate
                %% set (spawnWith: is always included, added changes
                %% included) and re-checks clean — checked_owners is
                %% non-empty, findings is empty.
                ok = file:write_file(Path, clean_counter_source_gen2()),
                {ok, _, _State2} = beamtalk_repl_loader:handle_load(
                    Path, State1, beamtalk_repl_compiler:build_class_indexes()
                ),

                Event = beamtalk_test_recheck_fixtures:receive_reload_check_announcement(),
                ?assertEqual(<<"LoaderShapeCleanCounter">>, maps:get(changedClass, Event)),
                ?assertEqual(shape_change, maps:get(classification, Event)),
                ?assert(
                    lists:member(
                        <<"LoaderShapeCleanDashboard">>, maps:get(checkedOwners, Event)
                    )
                ),
                ?assertEqual([], maps:get(findings, Event)),

                ?assertEqual(
                    [],
                    beamtalk_workspace_findings_store:for_owner(
                        <<"LoaderShapeCleanDashboard">>
                    )
                )
            end)
        ]}}.

%%====================================================================
%% End-to-end: a skipped (no live source) shape-change candidate gets its
%% pre-existing finding marked stale — the shape-path counterpart
%% of `beamtalk_repl_loader_recheck_tests:skipped_candidate_with_existing_finding_gets_marked_stale_test_`.
%% `do_trigger_shape/2` and `publish/3` share
%% `not_verified_owners/2` and `mark_unverified_findings_stale/2` with the
%% instance-selector path, but nothing in this module exercised the
%% skipped/no-live-source outcome specifically until now.
%%====================================================================

%% Same shape as `clean_counter_source_gen1/2` above (an unrelated `count`
%% slot added in generation 2, `name` untouched) but under its own class
%% name — kept distinct from `LoaderShapeCleanCounter` so this test's
%% dependent-owner xref/seed fixtures below (which reference
%% `LoaderShapeSkippedCounter`) can't accidentally pass by matching the
%% wrong changed class.
skipped_counter_source_gen1() ->
    <<
        "Actor subclass: LoaderShapeSkippedCounter\n"
        "  state: name :: String = \"\"\n"
    >>.

skipped_counter_source_gen2() ->
    <<
        "Actor subclass: LoaderShapeSkippedCounter\n"
        "  state: name :: String = \"\"\n"
        "  state: count :: Integer = 0\n"
    >>.

%% `spawnWith:` (not a field accessor) so this is a valid dependent
%% regardless of `Actor` never auto-generating accessors — same reasoning as
%% `clean_dashboard_spawn_with_xref/0` above. Deliberately no
%% `beamtalk_workspace_meta:set_class_source/2` call for the dependent: its
%% source is never recorded, so `recheck_owner_for_shape/4` reaches its
%% `undefined` source branch and returns `{skipped, []}`.
skipped_dashboard_spawn_with_xref() ->
    [
        #{
            class_side => false,
            selector => build,
            line => 2,
            sends => [#{selector => 'spawnWith:', line => 2, recv_kind => other}],
            references => [#{class => 'LoaderShapeSkippedCounter', line => 2}],
            source_status => indexed,
            provenance => class_body
        }
    ].

skipped_candidate_shape_change_marks_existing_finding_stale_test_() ->
    {timeout, 30,
        {foreach, fun shape_loader_setup/0, fun shape_loader_teardown/1, [
            ?_test(begin
                UniqueId = beamtalk_test_unique:id(),
                Path = filename:join(
                    beamtalk_test_fs:base_dir(),
                    io_lib:format("loader_shape_skipped_counter_~s.bt", [UniqueId])
                ),

                %% Generation 1: first-ever install this session — no_op,
                %% nothing to diff against yet.
                ok = file:write_file(Path, skipped_counter_source_gen1()),
                State0 = beamtalk_repl_state:new(),
                {ok, _, State1} = beamtalk_repl_loader:handle_load(
                    Path, State0, beamtalk_repl_compiler:build_class_indexes()
                ),

                %% Register the dependent via xref only — no
                %% `set_class_source/2`, so it stays a `skipped` outcome
                %% once generation 2 triggers its re-check.
                ok = beamtalk_xref:register_class(
                    'LoaderShapeSkippedDashboard', skipped_dashboard_spawn_with_xref()
                ),

                %% Seed a stale finding as if an earlier reload (when the
                %% dependent's source WAS still recorded) had already
                %% flagged it.
                SeedFinding = #{
                    owner => <<"LoaderShapeSkippedDashboard">>,
                    changed_class => <<"LoaderShapeSkippedCounter">>,
                    selector => <<"name">>,
                    classification => shape_change,
                    severity => <<"warning">>,
                    category => <<"Dnu">>,
                    message => <<"stale generation-A shape finding">>,
                    note => undefined,
                    sites => [#{method => build, line => 2}],
                    start => 0,
                    'end' => 5
                },
                _ = beamtalk_workspace_findings_store:put_owner_origin(
                    <<"LoaderShapeSkippedDashboard">>,
                    <<"LoaderShapeSkippedCounter">>,
                    [SeedFinding]
                ),

                %% Generation 2: an unrelated `count` slot is added,
                %% triggering a shape_change re-check. The dependent's
                %% source is still unrecorded, so its outcome is
                %% `skipped`, not `ok` — it must never reach
                %% `checked_owners`.
                ok = file:write_file(Path, skipped_counter_source_gen2()),
                {ok, _, _State2} = beamtalk_repl_loader:handle_load(
                    Path, State1, beamtalk_repl_compiler:build_class_indexes()
                ),

                %% The shape re-check runs asynchronously on
                %% `beamtalk_workspace_shape_recheck_worker`'s single-cast
                %% queue (`maybe_trigger_shape_recheck_for_class/1`'s
                %% doc). Unlike the sibling tests above, this scenario's
                %% only candidate is `skipped`, so `CheckedOwners` stays
                %% empty and `publish/3` never
                %% broadcasts a `'ReloadCheckCompleted'` announcement
                %% (gated on `CheckedOwners` being non-empty — see that
                %% function's doc) even though the unconditional
                %% `mark_unverified_findings_stale/2` call still ran. A
                %% `sys:get_state/1` round trip to the worker forces it to
                %% finish draining its mailbox in FIFO order — our
                %% `enqueue/1` cast above is already queued ahead of this
                %% synchronous system message — without depending on an
                %% announcement this scenario deliberately never sends.
                ok = drain_shape_recheck_worker(),

                %% The seeded finding's message/severity/classification
                %% stay untouched (no diagnostics round-trip actually
                %% ran for this owner) but its `note` is overwritten to
                %% flag it as not re-checked this reload — exactly like
                %% the instance-selector path's skipped case.
                [DashboardFinding] = beamtalk_workspace_findings_store:get_origin(
                    <<"LoaderShapeSkippedDashboard">>, <<"LoaderShapeSkippedCounter">>
                ),
                ?assertEqual(
                    <<"stale generation-A shape finding">>,
                    maps:get(message, DashboardFinding)
                ),
                Note = maps:get(note, DashboardFinding),
                ?assert(is_binary(Note)),
                ?assert(
                    binary:match(Note, <<"not re-checked against the latest reload">>) =/=
                        nomatch
                )
            end)
        ]}}.

%%====================================================================
%% End-to-end: ADR 0123 §4 shape-reload findings (BT-3538)
%%
%% One test per row of the findings table, each driving a real class-body
%% reload through `beamtalk_repl_loader:handle_load/3` twice and asserting
%% on the `'ShapeReloadFindingsCompleted'` push (`beamtalk_repl_loader:
%% publish_reload_findings/2`) — the workspace-level counterpart to
%% `beamtalk_shape_diff_tests`' pure per-row unit tests.
%%====================================================================

find_finding(Kind, Findings) ->
    case [F || F <- Findings, maps:get(kind, F) =:= Kind] of
        [F] -> F;
        [] -> error({no_finding_of_kind, Kind, Findings})
    end.

%% Row 1: field removed, shapeVersion unchanged -> Warning.
row1_dropped_without_bump_test_() ->
    {timeout, 30,
        {foreach, fun shape_loader_setup/0, fun shape_loader_teardown/1, [
            ?_test(begin
                beamtalk_test_recheck_fixtures:subscribe_self_to_reload_check(),
                UniqueId = beamtalk_test_unique:id(),
                Path = filename:join(
                    beamtalk_test_fs:base_dir(),
                    io_lib:format("loader_shape_row1_~s.bt", [UniqueId])
                ),
                Gen1 =
                    <<
                        "Actor subclass: LoaderShapeRow1Counter\n"
                        "  state: count :: Integer = 0\n"
                        "  state: name :: String = \"\"\n"
                    >>,
                Gen2 =
                    <<
                        "Actor subclass: LoaderShapeRow1Counter\n"
                        "  state: count :: Integer = 0\n"
                    >>,
                ok = file:write_file(Path, Gen1),
                {ok, _, State1} = beamtalk_repl_loader:handle_load(
                    Path, state0(), beamtalk_repl_compiler:build_class_indexes()
                ),
                ok = file:write_file(Path, Gen2),
                {ok, _, _State2} = beamtalk_repl_loader:handle_load(
                    Path, State1, beamtalk_repl_compiler:build_class_indexes()
                ),

                Event = receive_shape_reload_findings_announcement(),
                ?assertEqual(<<"LoaderShapeRow1Counter">>, maps:get(class, Event)),
                Finding = find_finding(dropped_without_bump, maps:get(findings, Event)),
                ?assertEqual(warning, maps:get(severity, Finding)),
                ?assertEqual([<<"name">>], maps:get(fields, Finding)),
                ?assertEqual(1, maps:get(from_version, Finding)),
                ?assertEqual(1, maps:get(to_version, Finding))
            end)
        ]}}.

%% Row 2: fields only added, version unchanged -> Hint.
row2_added_only_test_() ->
    {timeout, 30,
        {foreach, fun shape_loader_setup/0, fun shape_loader_teardown/1, [
            ?_test(begin
                beamtalk_test_recheck_fixtures:subscribe_self_to_reload_check(),
                UniqueId = beamtalk_test_unique:id(),
                Path = filename:join(
                    beamtalk_test_fs:base_dir(),
                    io_lib:format("loader_shape_row2_~s.bt", [UniqueId])
                ),
                Gen1 =
                    <<
                        "Actor subclass: LoaderShapeRow2Counter\n"
                        "  state: count :: Integer = 0\n"
                    >>,
                Gen2 =
                    <<
                        "Actor subclass: LoaderShapeRow2Counter\n"
                        "  state: count :: Integer = 0\n"
                        "  state: name :: String = \"\"\n"
                    >>,
                ok = file:write_file(Path, Gen1),
                {ok, _, State1} = beamtalk_repl_loader:handle_load(
                    Path, state0(), beamtalk_repl_compiler:build_class_indexes()
                ),
                ok = file:write_file(Path, Gen2),
                {ok, _, _State2} = beamtalk_repl_loader:handle_load(
                    Path, State1, beamtalk_repl_compiler:build_class_indexes()
                ),

                Event = receive_shape_reload_findings_announcement(),
                Finding = find_finding(added_only, maps:get(findings, Event)),
                ?assertEqual(hint, maps:get(severity, Finding)),
                ?assertEqual([<<"name">>], maps:get(fields, Finding)),
                ?assertEqual(1, maps:get(from_version, Finding)),
                ?assertEqual(1, maps:get(to_version, Finding))
            end)
        ]}}.

%% Row 3: version bumped N -> N+1, no migrateFromVN: -> Hint.
row3_bumped_without_migration_test_() ->
    {timeout, 30,
        {foreach, fun shape_loader_setup/0, fun shape_loader_teardown/1, [
            ?_test(begin
                beamtalk_test_recheck_fixtures:subscribe_self_to_reload_check(),
                UniqueId = beamtalk_test_unique:id(),
                Path = filename:join(
                    beamtalk_test_fs:base_dir(),
                    io_lib:format("loader_shape_row3_~s.bt", [UniqueId])
                ),
                Gen1 =
                    <<
                        "Actor subclass: LoaderShapeRow3Counter\n"
                        "  state: count :: Integer = 0\n"
                    >>,
                Gen2 =
                    <<
                        "Actor subclass: LoaderShapeRow3Counter\n"
                        "  shapeVersion: 2\n"
                        "  state: count :: Integer = 0\n"
                    >>,
                ok = file:write_file(Path, Gen1),
                {ok, _, State1} = beamtalk_repl_loader:handle_load(
                    Path, state0(), beamtalk_repl_compiler:build_class_indexes()
                ),
                ok = file:write_file(Path, Gen2),
                {ok, _, _State2} = beamtalk_repl_loader:handle_load(
                    Path, State1, beamtalk_repl_compiler:build_class_indexes()
                ),

                Event = receive_shape_reload_findings_announcement(),
                Finding = find_finding(bumped_without_migration, maps:get(findings, Event)),
                ?assertEqual(hint, maps:get(severity, Finding)),
                ?assertEqual(1, maps:get(from_version, Finding)),
                ?assertEqual(2, maps:get(to_version, Finding))
            end)
        ]}}.

%% Row 4: version decreased -> Warning.
row4_version_decreased_test_() ->
    {timeout, 30,
        {foreach, fun shape_loader_setup/0, fun shape_loader_teardown/1, [
            ?_test(begin
                beamtalk_test_recheck_fixtures:subscribe_self_to_reload_check(),
                UniqueId = beamtalk_test_unique:id(),
                Path = filename:join(
                    beamtalk_test_fs:base_dir(),
                    io_lib:format("loader_shape_row4_~s.bt", [UniqueId])
                ),
                Gen1 =
                    <<
                        "Actor subclass: LoaderShapeRow4Counter\n"
                        "  shapeVersion: 3\n"
                        "  state: count :: Integer = 0\n"
                    >>,
                Gen2 =
                    <<
                        "Actor subclass: LoaderShapeRow4Counter\n"
                        "  shapeVersion: 2\n"
                        "  state: count :: Integer = 0\n"
                    >>,
                ok = file:write_file(Path, Gen1),
                {ok, _, State1} = beamtalk_repl_loader:handle_load(
                    Path, state0(), beamtalk_repl_compiler:build_class_indexes()
                ),
                ok = file:write_file(Path, Gen2),
                {ok, _, _State2} = beamtalk_repl_loader:handle_load(
                    Path, State1, beamtalk_repl_compiler:build_class_indexes()
                ),

                Event = receive_shape_reload_findings_announcement(),
                Finding = find_finding(version_decreased, maps:get(findings, Event)),
                ?assertEqual(warning, maps:get(severity, Finding)),
                ?assertEqual(3, maps:get(from_version, Finding)),
                ?assertEqual(2, maps:get(to_version, Finding))
            end)
        ]}}.

%% Row 5: any instance left suspended by a failed migration -> Error.
%% Spawns a real live instance under generation 1, then reloads to a
%% generation whose migrateFromV1: hook unconditionally raises
%% `does_not_understand` (`old bogusPrecheckSelector`) — `beamtalk_shape_chain`
%% catches it as a step failure, `beamtalk_hot_reload` leaves the instance
%% suspended (BT-3534), and `hot_reload_instances/1` publishes this
%% synchronously (not via the async shape-recheck worker the other four
%% rows go through — see its doc).
row5_instances_suspended_test_() ->
    {timeout, 30,
        {foreach, fun shape_loader_setup/0, fun shape_loader_teardown/1, [
            ?_test(begin
                beamtalk_test_recheck_fixtures:subscribe_self_to_reload_check(),
                UniqueId = beamtalk_test_unique:id(),
                Path = filename:join(
                    beamtalk_test_fs:base_dir(),
                    io_lib:format("loader_shape_row5_~s.bt", [UniqueId])
                ),
                Gen1 =
                    <<
                        "Actor subclass: LoaderShapeRow5Counter\n"
                        "  state: count :: Integer = 0\n"
                    >>,
                Gen2 =
                    <<
                        "Actor subclass: LoaderShapeRow5Counter\n"
                        "  shapeVersion: 2\n"
                        "  state: count :: Integer = 0\n"
                        "\n"
                        "  class migrateFromV1: old -> Dictionary =>\n"
                        "    old bogusPrecheckSelector\n"
                    >>,
                ok = file:write_file(Path, Gen1),
                {ok, _, State1} = beamtalk_repl_loader:handle_load(
                    Path, state0(), beamtalk_repl_compiler:build_class_indexes()
                ),

                {ok, _, _, _, _} = beamtalk_repl_eval:do_eval(
                    "LoaderShapeRow5Counter spawn", state0()
                ),
                [Pid] = beamtalk_runtime_api:all_instances('LoaderShapeRow5Counter'),

                ok = file:write_file(Path, Gen2),
                {ok, _, _State2} = beamtalk_repl_loader:handle_load(
                    Path, State1, beamtalk_repl_compiler:build_class_indexes()
                ),

                Event = receive_shape_reload_findings_announcement(),
                ?assertEqual(<<"LoaderShapeRow5Counter">>, maps:get(class, Event)),
                Finding = find_finding(instances_suspended, maps:get(findings, Event)),
                ?assertEqual(error, maps:get(severity, Finding)),
                ?assertEqual(1, maps:get(suspended, Finding)),
                ?assertEqual([Pid], maps:get(pids, Finding)),
                ?assertEqual(
                    suspended, maps:get(sysState, beamtalk_process_navigation:status(Pid))
                )
            end)
        ]}}.

%% BT-7317 (ADR 0172 §5): a reload removes a method that an instance waits for.
%% The one that waits for a method that is still there is not named.
instances_waiting_test_() ->
    {timeout, 30,
        {foreach, fun shape_loader_setup/0, fun shape_loader_teardown/1, [
            ?_test(begin
                beamtalk_test_recheck_fixtures:subscribe_self_to_reload_check(),
                Path = filename:join(
                    beamtalk_test_fs:base_dir(),
                    "loader_shape_waiting_" ++ beamtalk_test_unique:id() ++ ".bt"
                ),
                Class = [
                    "Actor subclass: LoaderShapeWaiting\n",
                    "  start: name => (self after: 60000) perform: name\n",
                    "  stay => nil\n"
                ],
                ok = file:write_file(Path, [Class, "  look => nil\n"]),
                {ok, _, State1} = beamtalk_repl_loader:handle_load(
                    Path, state0(), beamtalk_repl_compiler:build_class_indexes()
                ),
                [Waiting, Staying, _Idle] = [
                    beamtalk_class_dispatch:class_send('LoaderShapeWaiting', spawn, [])
                 || _ <- [1, 2, 3]
                ],
                _ = beamtalk_message_dispatch:send(Waiting, 'start:', [look]),
                _ = beamtalk_message_dispatch:send(Staying, 'start:', [stay]),
                ok = file:write_file(Path, Class),
                {ok, _, _} = beamtalk_repl_loader:handle_load(
                    Path, State1, beamtalk_repl_compiler:build_class_indexes()
                ),
                Event = receive_shape_reload_findings_announcement(),
                Finding = find_finding(instances_waiting, maps:get(findings, Event)),
                ?assertEqual(warning, maps:get(severity, Finding)),
                ?assertEqual([Waiting#beamtalk_object.pid], maps:get(pids, Finding))
            end),
            %% A class that answers what it has no method for gets the message, so there is
            %% nothing to warn about, also if it inherits its `doesNotUnderstand:args:`
            %% (BT-7345). The cast shows what holds.
            ?_test(begin
                Load = fun(Source, State) ->
                    Path = filename:join(
                        beamtalk_test_fs:base_dir(),
                        "loader_shape_proxy_" ++ beamtalk_test_unique:id() ++ ".bt"
                    ),
                    ok = file:write_file(Path, Source),
                    {ok, _, Next} = beamtalk_repl_loader:handle_load(
                        Path, State, beamtalk_repl_compiler:build_class_indexes()
                    ),
                    Next
                end,
                Loaded = Load(
                    [
                        "Actor subclass: LoaderShapeProxy\n",
                        "  state: seen = nil\n",
                        "  seen => self.seen\n",
                        "  start: name => (self after: 60000) perform: name\n",
                        "  doesNotUnderstand: selector args: _args =>\n",
                        "    self.seen := selector\n",
                        "    nil\n"
                    ],
                    state0()
                ),
                _ = Load("LoaderShapeProxy subclass: LoaderShapeProxyHeir\n", Loaded),
                [
                    begin
                        Actor = beamtalk_class_dispatch:class_send(Class, spawn, []),
                        Pid = Actor#beamtalk_object.pid,
                        _ = beamtalk_message_dispatch:send(Actor, 'start:', [refresh]),
                        ok = beamtalk_message_dispatch:cast(Actor, refresh, []),
                        Seen = beamtalk_message_dispatch:send(Actor, seen, []),
                        Lost = beamtalk_actor_waits:without_method(Class, [Pid]),
                        ?assertEqual({Class, Outcome}, {Class, {Seen, [S || {_, S} <- Lost]}})
                    end
                 || {Class, Outcome} <- [
                        {'LoaderShapeProxy', {refresh, []}},
                        {'LoaderShapeProxyHeir', {refresh, []}}
                    ]
                ]
            end),
            %% BT-7345: a reload of a superclass adds and removes its `doesNotUnderstand:args:`. A
            %% running actor of a subclass, whose own module stays as it was, follows with its next
            %% message and keeps its state.
            ?_test(begin
                Base = filename:join(
                    beamtalk_test_fs:base_dir(),
                    "loader_shape_dnu_" ++ beamtalk_test_unique:id()
                ),
                Load = fun(Name, Source, State) ->
                    Path = Base ++ Name ++ ".bt",
                    ok = file:write_file(Path, Source),
                    {ok, _, Next} = beamtalk_repl_loader:handle_load(
                        Path, State, beamtalk_repl_compiler:build_class_indexes()
                    ),
                    Next
                end,
                Without = [
                    "Actor subclass: LoaderShapeDnu\n",
                    "  state: seen = 0\n",
                    "  seen => self.seen\n",
                    "  later => (self after: 0) refresh\n"
                ],
                With = fun(Step) ->
                    [
                        Without,
                        "  doesNotUnderstand: _selector args: _args =>\n",
                        "    self.seen := self.seen + ",
                        Step,
                        "\n"
                    ]
                end,
                State1 = Load("base", Without, state0()),
                State2 = Load("heir", "LoaderShapeDnu subclass: LoaderShapeDnuHeir\n", State1),
                Actor = beamtalk_class_dispatch:class_send('LoaderShapeDnuHeir', spawn, []),
                Module = Actor#beamtalk_object.class_mod,
                Md5 = Module:module_info(md5),
                Send = fun(Selector) -> beamtalk_message_dispatch:send(Actor, Selector, []) end,
                %% The send, the cast and the timer's message each count.
                All = fun() ->
                    _ = Send(refresh),
                    ok = beamtalk_message_dispatch:cast(Actor, refresh, []),
                    Before = Send(seen),
                    _ = Send(later),
                    beamtalk_test_wait:until(fun() -> Send(seen) > Before end),
                    Send(seen)
                end,
                Nothing = fun(Seen) ->
                    ?assertBtError(does_not_understand, Send(refresh)),
                    ok = beamtalk_message_dispatch:cast(Actor, refresh, []),
                    ?assertEqual(Seen, Send(seen))
                end,
                Nothing(0),
                State3 = Load("base", With("1"), State2),
                ?assertEqual(3, All()),
                State4 = Load("base", With("10"), State3),
                ?assertEqual(33, All()),
                State5 = Load("base", Without, State4),
                Nothing(33),
                _ = Load("base", With("1"), State5),
                ?assertEqual(36, All()),
                ?assertEqual(Md5, Module:module_info(md5))
            end)
        ]}}.

%% BT-6766: a busy instance does not hold the reload up, is reported as
%% `instances_busy` next to how many were upgraded, and is upgraded once it is
%% free, before it answers a message sent after the reload.
instances_busy_test_() ->
    {timeout, 30,
        {foreach, fun shape_loader_setup/0, fun shape_loader_teardown/1, [
            ?_test(begin
                beamtalk_test_recheck_fixtures:subscribe_self_to_reload_check(),
                Path = filename:join(
                    beamtalk_test_fs:base_dir(),
                    "loader_shape_busy_" ++ beamtalk_test_unique:id() ++ ".bt"
                ),
                Source = fun(Field) ->
                    [
                        "Actor subclass: LoaderShapeBusy\n",
                        "  state: count = 1\n",
                        Field,
                        "\n",
                        "  count => self.count\n",
                        "  waitFor: test => Erlang ",
                        atom_to_list(?MODULE),
                        " waitFor: test\n"
                    ]
                end,
                ok = file:write_file(Path, Source("")),
                {ok, _, State1} = beamtalk_repl_loader:handle_load(
                    Path, state0(), beamtalk_repl_compiler:build_class_indexes()
                ),
                [Busy, Idle] = [
                    beamtalk_class_dispatch:class_send('LoaderShapeBusy', spawn, [])
                 || _ <- [1, 2]
                ],
                BusyPid = Busy#beamtalk_object.pid,
                Test = self(),
                {_, Waiter} = spawn_monitor(fun() ->
                    exit({answered, beamtalk_message_dispatch:send(Busy, 'waitFor:', [Test])})
                end),
                ?awaitMessage({busy, BusyPid}, 5000),
                %% A short deadline in place of the default 5 s.
                ok = meck:new(beamtalk_runtime_api, [passthrough, no_link]),
                try
                    ok = meck:expect(beamtalk_runtime_api, trigger_code_changes, fun(Changes) ->
                        beamtalk_hot_reload:trigger_code_changes(
                            Changes, #{change_wait_ms => 300}
                        )
                    end),
                    ok = file:write_file(Path, Source("  state: added = 7\n")),
                    {ok, _, _State2} = beamtalk_repl_loader:handle_load(
                        Path, State1, beamtalk_repl_compiler:build_class_indexes()
                    )
                after
                    meck:unload(beamtalk_runtime_api)
                end,
                Event = receive_shape_reload_findings_announcement(),
                Finding = find_finding(instances_busy, maps:get(findings, Event)),
                ?assertEqual(1, maps:get(migrated, Finding)),
                ?assertEqual([BusyPid], maps:get(pids, Finding)),
                BusyPid ! {release, done},
                ?awaitMessage({'DOWN', Waiter, process, _, {answered, done}}, 5000),
                lists:foreach(
                    fun(Actor) ->
                        ?assertEqual(
                            7, beamtalk_message_dispatch:send(Actor, 'fieldAt:', [added])
                        ),
                        ?assertEqual(1, beamtalk_message_dispatch:send(Actor, count, []))
                    end,
                    [Busy, Idle]
                ),
                [beamtalk_test_proc:stop(A#beamtalk_object.pid) || A <- [Busy, Idle]]
            end)
        ]}}.

%% BT-6961: a reload that had no processes for its workers says so, with the instances
%% it left on their old state. Until then they answer, with the new code; `reload` of the
%% class upgrades them, though its file has not changed.
not_upgraded_instances_are_reported_test_() ->
    migration_test("LoaderShapeNoRoom", fun(Reload, Spawn) ->
        #beamtalk_object{pid = Pid} = Actor = Spawn(),
        _ = beamtalk_message_dispatch:send(Actor, 'peer:', [41]),
        ok = meck:new(beamtalk_runtime_api, [passthrough, no_link]),
        try
            ok = meck:expect(beamtalk_runtime_api, trigger_code_changes, fun(Changes) ->
                Error = beamtalk_late_spawn:no_room_error('Behaviour', reload),
                [{ok, 0, [{P, {not_upgraded, Error}} || P <- Pids]} || {_, Pids, _} <- Changes]
            end),
            Reload("  isNew => true\n", "    old at: #peer put: 42\n")
        after
            meck:unload(beamtalk_runtime_api)
        end,
        Event = receive_shape_reload_findings_announcement(),
        Finding = find_finding(instances_not_upgraded, maps:get(findings, Event)),
        ?assertEqual([Pid], maps:get(pids, Finding)),
        ?assertEqual(0, maps:get(migrated, Finding)),
        assert_mentions(maps:get(message, Finding), [
            <<"new code with their old state">>, <<"`LoaderShapeNoRoom reload`">>
        ]),
        ?assertEqual(true, beamtalk_message_dispatch:send(Actor, isNew, [])),
        ?assertEqual(41, beamtalk_message_dispatch:send(Actor, peer, [])),
        %% What `LoaderShapeNoRoom reload` runs in a workspace.
        {ok, Module} = beamtalk_class_metadata:lookup_module('LoaderShapeNoRoom'),
        Path = beamtalk_native_text:to_native(beamtalk_reflection:source_file_from_module(Module)),
        {ok, _} = beamtalk_workspace_callback_impl:reload_class_file(Path, 'LoaderShapeNoRoom'),
        ?assertEqual(42, beamtalk_message_dispatch:send(Actor, peer, []))
    end).

%% A failed migration leaves the actor suspended (ADR 0123 section 3). The finding
%% and the error of a caller that times out name the migration method and what it
%% raised; a fixed reload brings the actor back with its state.
failed_migration_is_named_test_() ->
    migration_test("LoaderShapeHookRaises", fun(Reload, Spawn) ->
        Actor = Spawn(),
        _ = beamtalk_message_dispatch:send(Actor, 'peer:', [41]),
        Reload("", "    old bogusSelector\n"),
        Event = receive_shape_reload_findings_announcement(),
        #{message := Message} = find_finding(instances_suspended, maps:get(findings, Event)),
        assert_mentions(Message, [
            <<"1 instance(s) of LoaderShapeHookRaises suspended: ">>,
            <<"LoaderShapeHookRaises class >> migrateFromV1: raised">>,
            <<"bogusSelector">>
        ]),
        Error = timeout_of(Actor),
        ?assertMatch(
            #beamtalk_error{
                class = 'LoaderShapeHookRaises',
                selector = peer,
                details = #{cause := migration_failed}
            },
            Error
        ),
        assert_mentions(Error, [
            pid_to_list(Actor#beamtalk_object.pid),
            <<"LoaderShapeHookRaises class >> migrateFromV1: raised">>,
            <<"bogusSelector">>,
            <<"Fix it and reload LoaderShapeHookRaises, or end the actor">>
        ]),
        %% A cast has no waiting caller: it still answers at once.
        ok = beamtalk_message_dispatch:cast(Actor, 'peer:', [42]),
        Reload("", "    old\n"),
        ?assertEqual(42, beamtalk_message_dispatch:send(Actor, peer, []))
    end).

%% The text of an error can quote the state, so a class with `secretState` shows
%% neither it nor the state.
failed_migration_of_a_class_with_secrets_test_() ->
    migration_test("LoaderShapeHookSecret", fun(Reload, Spawn) ->
        Actor = Spawn(),
        _ = beamtalk_message_dispatch:send(Actor, 'peer:', [{beamtalk_string, <<"hunter2">>}]),
        %% The log is written before the reload answers.
        Logged = beamtalk_test_log:with_capture(debug, fun() ->
            Reload(
                "\n  class secretState -> List(Symbol) => #(#peer)\n",
                "    self error: (old at: #peer)\n"
            ),
            [Msg || #{msg := Msg} <- beamtalk_test_log:drain()]
        end),
        ?assertEqual(
            nomatch, string:find(lists:flatten(io_lib:format("~p", [Logged])), "hunter2")
        ),
        ?assertEqual(
            [
                #{
                    class => 'LoaderShapeHookSecret',
                    selector => 'migrateFromV1:',
                    error => user_error
                }
            ],
            [Why || {report, #{msg := <<"code change failed", _/binary>>, reason := Why}} <- Logged]
        ),
        Event = receive_shape_reload_findings_announcement(),
        #{message := Message} = find_finding(instances_suspended, maps:get(findings, Event)),
        #beamtalk_error{details = Details} = Error = timeout_of(Actor),
        [
            begin
                assert_mentions(Text, [<<"LoaderShapeHookSecret class >> migrateFromV1: raised">>]),
                ?assertEqual(nomatch, binary:match(to_text(Text), <<"hunter2">>))
            end
         || Text <- [Message, Error, maps:get(reason, Details)]
        ]
    end).

%% BT-6766: the migrations of one reload overlap, so two that wait for each other
%% both fail. Their errors say why, and a fixed reload brings both actors back.
migrations_that_wait_for_each_other_test_() ->
    migration_test("LoaderShapeHookMutual", fun(Reload, Spawn) ->
        [A, B] = [Spawn(), Spawn()],
        _ = beamtalk_message_dispatch:send(A, 'peer:', [B]),
        _ = beamtalk_message_dispatch:send(B, 'peer:', [A]),
        Hooks = counters:new(1, []),
        persistent_term:put({?MODULE, hooks_running}, Hooks),
        Reload(
            "",
            [
                "    Erlang ",
                atom_to_list(?MODULE),
                " askPeer: (old at: #peer).\n    old\n"
            ]
        ),
        ?assertEqual(2, counters:get(Hooks, 1)),
        persistent_term:erase({?MODULE, hooks_running}),
        Event = receive_shape_reload_findings_announcement(),
        #{message := Message, pids := Pids} =
            find_finding(instances_suspended, maps:get(findings, Event)),
        ?assertEqual(
            lists:sort([A#beamtalk_object.pid, B#beamtalk_object.pid]), lists:sort(Pids)
        ),
        assert_mentions(Message, [
            <<"must not wait for another instance that the same reload upgrades">>
        ]),
        Reload("", "    old\n"),
        ?assertMatch(#beamtalk_object{}, beamtalk_message_dispatch:send(A, peer, [])),
        ?assertMatch(#beamtalk_object{}, beamtalk_message_dispatch:send(B, peer, []))
    end).

%% Called from the `LoaderShapeHookMutual` migration: a send with a short timeout. It waits
%% until both hooks run: the first actor to be suspended gets its turn at once, and a peer
%% that is not suspended yet would still answer it.
askPeer(Peer) ->
    Hooks = persistent_term:get({?MODULE, hooks_running}),
    ok = counters:add(Hooks, 1, 1),
    ok = beamtalk_test_wait:until(fun() -> counters:get(Hooks, 1) >= 2 end, 2000),
    beamtalk_message_dispatch:send(Peer, peer, [], 300).

%% Run `Test(Reload, Spawn)` with version 1 of the actor class `Name` loaded.
%% `Reload(Extra, HookBody)` loads version 2 with that body of `migrateFromV1:`.
migration_test(Name, Test) ->
    {timeout, 30,
        {foreach, fun shape_loader_setup/0, fun shape_loader_teardown/1, [
            ?_test(begin
                beamtalk_test_recheck_fixtures:subscribe_self_to_reload_check(),
                Path = filename:join(
                    beamtalk_test_fs:base_dir(),
                    "loader_shape_hook_" ++ beamtalk_test_unique:id() ++ ".bt"
                ),
                Load = fun(Version, Rest) ->
                    ok = file:write_file(Path, [
                        "Actor subclass: ",
                        Name,
                        "\n",
                        Version,
                        "  state: peer = nil\n",
                        "  peer => self.peer\n",
                        "  peer: other => self.peer := other\n",
                        Rest
                    ]),
                    {ok, _, _} = beamtalk_repl_loader:handle_load(
                        Path, state0(), beamtalk_repl_compiler:build_class_indexes()
                    )
                end,
                Load("", ""),
                ClassName = list_to_atom(Name),
                Spawn = fun() -> beamtalk_class_dispatch:class_send(ClassName, spawn, []) end,
                Reload = fun(Extra, HookBody) ->
                    Load("  shapeVersion: 2\n", [
                        Extra,
                        "\n  class migrateFromV1: old :: Dictionary -> Dictionary =>\n",
                        HookBody
                    ])
                end,
                try
                    Test(Reload, Spawn)
                after
                    [
                        beamtalk_test_proc:stop(Pid)
                     || Pid <- beamtalk_runtime_api:all_instances(list_to_atom(Name))
                    ]
                end
            end)
        ]}}.

%% The error of a caller that `Actor` does not answer in time.
timeout_of(Actor) ->
    ?assertBtErrorWith(
        timeout,
        _,
        peer,
        fun(Error) -> self() ! {timed_out, Error} end,
        beamtalk_message_dispatch:send(Actor, peer, [], 50)
    ),
    receive
        {timed_out, Error} -> Error
    end.

assert_mentions(Text, Parts) ->
    [
        ?assertNotEqual({nomatch, Part, to_text(Text)}, {
            binary:match(to_text(Text), iolist_to_binary(Part)), Part, to_text(Text)
        })
     || Part <- Parts
    ].

to_text(#beamtalk_error{} = Error) -> beamtalk_error:format(Error);
to_text(Text) when is_binary(Text) -> Text.

%% Called from the compiled `LoaderShapeBusy`: keeps the actor in its method until
%% the test releases it.
waitFor(Test) ->
    Test ! {busy, self()},
    receive
        {release, Answer} -> Answer
    end.

%%====================================================================
%% Pre-save advisory: precheck_class_shape/2 (ADR 0105 Phase 3, ADR 0123 §4,
%% BT-3538) — fires the same "dropped without bump" finding before install.
%%====================================================================

precheck_class_shape_flags_dropped_field_before_install_test_() ->
    {timeout, 30,
        {foreach, fun shape_loader_setup/0, fun shape_loader_teardown/1, [
            ?_test(begin
                UniqueId = beamtalk_test_unique:id(),
                Path = filename:join(
                    beamtalk_test_fs:base_dir(),
                    io_lib:format("loader_shape_precheck_~s.bt", [UniqueId])
                ),
                Gen1 =
                    <<
                        "Actor subclass: LoaderShapePrecheckCounter\n"
                        "  state: count :: Integer = 0\n"
                        "  state: name :: String = \"\"\n"
                    >>,
                ok = file:write_file(Path, Gen1),
                {ok, _, _State1} = beamtalk_repl_loader:handle_load(
                    Path, state0(), beamtalk_repl_compiler:build_class_indexes()
                ),
                ok = wait_for_shape_capture(<<"LoaderShapePrecheckCounter">>),

                %% A pending edit that would drop `name` without bumping
                %% shapeVersion — never installed via handle_load/3 at
                %% all, unlike every other test in this module.
                PendingSource =
                    <<
                        "Actor subclass: LoaderShapePrecheckCounter\n"
                        "  state: count :: Integer = 0\n"
                    >>,
                {ok, Findings} = beamtalk_repl_loader_methods:precheck_class_shape(
                    <<"LoaderShapePrecheckCounter">>, PendingSource
                ),
                Finding = find_finding(dropped_without_bump, Findings),
                ?assertEqual(warning, maps:get(severity, Finding)),
                ?assertEqual([<<"name">>], maps:get(fields, Finding)),

                %% Never installed: the store's own captured generation
                %% is untouched — a *real* reload of this same pending
                %% edit still finds the same "previous" baseline.
                Prev = beamtalk_workspace_shape_store:previous(
                    <<"LoaderShapePrecheckCounter">>
                ),
                ?assertEqual(
                    #{
                        <<"count">> => {<<"Integer">>, <<"eager">>},
                        <<"name">> => {<<"String">>, <<"eager">>}
                    },
                    maps:get(shape, Prev)
                )
            end)
        ]}}.

%% BT-3945: the product race behind the flaky precheck test above.
%% `handle_load/3` only *casts* the install's shape capture to
%% `beamtalk_workspace_shape_recheck_worker`, so a precheck issued right
%% after the load used to read `previous/1` before the capture ran and
%% report `{ok, []}` ("no baseline"). This forces that interleaving
%% deterministically by suspending the worker across the load (the issue's
%% 300 ms sleep in the worker produces the same interleaving, less
%% deterministically): without the `sync/1` drain in
%% `precheck_class_shape/2`, the precheck returns no findings here; with
%% it, the precheck blocks until the resumed worker has captured and
%% reports the dropped field.
precheck_class_shape_waits_for_pending_capture_test_() ->
    {timeout, 30,
        {foreach, fun shape_loader_setup/0, fun shape_loader_teardown/1, [
            ?_test(begin
                UniqueId = beamtalk_test_unique:id(),
                Path = filename:join(
                    beamtalk_test_fs:base_dir(),
                    io_lib:format("loader_shape_precheck_race_~s.bt", [UniqueId])
                ),
                Gen1 =
                    <<
                        "Actor subclass: LoaderShapePrecheckRaceCounter\n"
                        "  state: count :: Integer = 0\n"
                        "  state: name :: String = \"\"\n"
                    >>,
                ok = file:write_file(Path, Gen1),
                Worker = whereis(beamtalk_workspace_shape_recheck_worker),
                ok = sys:suspend(Worker),
                try
                    {ok, _, _State1} = beamtalk_repl_loader:handle_load(
                        Path, state0(), beamtalk_repl_compiler:build_class_indexes()
                    ),
                    %% Let the worker run again shortly: the precheck
                    %% below must block on the drain until then rather
                    %% than report "no baseline".
                    spawn(fun() ->
                        %% sleep: simulates the worker resuming later; the
                        %% precheck below must block on the drain until then
                        timer:sleep(300),
                        sys:resume(beamtalk_workspace_shape_recheck_worker)
                    end),
                    T0 = erlang:monotonic_time(millisecond),
                    {ok, Findings} = beamtalk_repl_loader_methods:precheck_class_shape(
                        <<"LoaderShapePrecheckRaceCounter">>,
                        <<
                            "Actor subclass: LoaderShapePrecheckRaceCounter\n"
                            "  state: count :: Integer = 0\n"
                        >>
                    ),
                    Elapsed = erlang:monotonic_time(millisecond) - T0,
                    Finding = find_finding(dropped_without_bump, Findings),
                    ?assertEqual(warning, maps:get(severity, Finding)),
                    ?assertEqual([<<"name">>], maps:get(fields, Finding)),
                    %% The 300 ms delayed resume proves the precheck
                    %% waited for the capture instead of racing past it.
                    ?assert(Elapsed >= 200)
                after
                    try
                        sys:resume(beamtalk_workspace_shape_recheck_worker)
                    catch
                        _:_ -> ok
                    end
                end
            end)
        ]}}.

%% A pending edit with nothing shape-relevant changed (e.g. just a method
%% body tweak — here, literally unchanged) reports no findings.
precheck_class_shape_reports_nothing_for_a_clean_edit_test_() ->
    {timeout, 30,
        {foreach, fun shape_loader_setup/0, fun shape_loader_teardown/1, [
            ?_test(begin
                UniqueId = beamtalk_test_unique:id(),
                Path = filename:join(
                    beamtalk_test_fs:base_dir(),
                    io_lib:format("loader_shape_precheck_clean_~s.bt", [UniqueId])
                ),
                Source =
                    <<
                        "Actor subclass: LoaderShapePrecheckCleanCounter\n"
                        "  state: count :: Integer = 0\n"
                    >>,
                ok = file:write_file(Path, Source),
                {ok, _, _State1} = beamtalk_repl_loader:handle_load(
                    Path, state0(), beamtalk_repl_compiler:build_class_indexes()
                ),
                ok = wait_for_shape_capture(<<"LoaderShapePrecheckCleanCounter">>),

                {ok, Findings} = beamtalk_repl_loader_methods:precheck_class_shape(
                    <<"LoaderShapePrecheckCleanCounter">>, Source
                ),
                ?assertEqual([], Findings)
            end)
        ]}}.

%% precheck_class_shape/2 must never leak an atom per call (atoms are never
%% garbage collected, and an editor prechecks on every pending edit). It
%% reads the pending meta off the Core Erlang text and loads no module
%% (BT-4285), so the node's atom count is unchanged after several calls,
%% including a couple of failing (bad source) ones — a compile failure must
%% not leak either.
precheck_class_shape_does_not_leak_atoms_test_() ->
    {timeout, 30,
        {foreach, fun shape_loader_setup/0, fun shape_loader_teardown/1, [
            ?_test(begin
                UniqueId = beamtalk_test_unique:id(),
                Path = filename:join(
                    beamtalk_test_fs:base_dir(),
                    io_lib:format("loader_shape_precheck_leak_~s.bt", [UniqueId])
                ),
                Source =
                    <<
                        "Actor subclass: LoaderShapePrecheckLeakCounter\n"
                        "  state: count :: Integer = 0\n"
                        "  state: name :: String = \"\"\n"
                    >>,
                ok = file:write_file(Path, Source),
                {ok, _, _State1} = beamtalk_repl_loader:handle_load(
                    Path, state0(), beamtalk_repl_compiler:build_class_indexes()
                ),
                ok = wait_for_shape_capture(<<"LoaderShapePrecheckLeakCounter">>),

                PendingSource =
                    <<
                        "Actor subclass: LoaderShapePrecheckLeakCounter\n"
                        "  state: count :: Integer = 0\n"
                    >>,
                %% Warm up once before measuring, so any atom a first
                %% compile mints isn't counted against the repeated calls
                %% below.
                {ok, _} = beamtalk_repl_loader_methods:precheck_class_shape(
                    <<"LoaderShapePrecheckLeakCounter">>, PendingSource
                ),
                AtomCountBefore = erlang:system_info(atom_count),

                lists:foreach(
                    fun(_) ->
                        {ok, _} = beamtalk_repl_loader_methods:precheck_class_shape(
                            <<"LoaderShapePrecheckLeakCounter">>, PendingSource
                        ),
                        %% A syntactically-broken pending edit must not
                        %% leak an atom either.
                        {ok, _} = beamtalk_repl_loader_methods:precheck_class_shape(
                            <<"LoaderShapePrecheckLeakCounter">>, <<"not valid beamtalk (((">>
                        )
                    end,
                    lists:seq(1, 5)
                ),

                AtomCountAfter = erlang:system_info(atom_count),
                ?assertEqual(AtomCountBefore, AtomCountAfter)
            end)
        ]}}.

%% BT-4285: a precheck must never mutate the live class. It used to load the
%% pending compile under a scratch module, whose generated `on_load`
%% `register_class/0` re-registered the REAL class onto that scratch module
%% (then deleted it): the live class's module became
%% `beamtalk_precheck_scratch`, a "Class redefined from different module"
%% collision warning was recorded, and constructing an instance failed.
precheck_class_shape_leaves_the_live_class_untouched_test_() ->
    {timeout, 30,
        {foreach, fun shape_loader_setup/0, fun shape_loader_teardown/1, [
            ?_test(begin
                UniqueId = beamtalk_test_unique:id(),
                Path = filename:join(
                    beamtalk_test_fs:base_dir(),
                    io_lib:format("loader_shape_precheck_live_~s.bt", [UniqueId])
                ),
                Source =
                    <<
                        "Actor subclass: LoaderShapePrecheckLiveCounter\n"
                        "  state: count :: Integer = 7\n"
                        "  state: name :: String = \"\"\n"
                        "\n"
                        "  count -> Integer => self.count\n"
                    >>,
                ok = file:write_file(Path, Source),
                {ok, _, _State1} = beamtalk_repl_loader:handle_load(
                    Path, state0(), beamtalk_repl_compiler:build_class_indexes()
                ),
                ok = wait_for_shape_capture(<<"LoaderShapePrecheckLiveCounter">>),
                ClassName = 'LoaderShapePrecheckLiveCounter',
                ModuleBefore = beamtalk_runtime_api:module_name(ClassName),
                _ = beamtalk_class_registry:drain_class_warnings_by_names([ClassName]),

                PendingSource =
                    <<
                        "Actor subclass: LoaderShapePrecheckLiveCounter\n"
                        "  state: count :: Integer = 7\n"
                        "\n"
                        "  count -> Integer => self.count\n"
                    >>,
                {ok, Findings} = beamtalk_repl_loader_methods:precheck_class_shape(
                    <<"LoaderShapePrecheckLiveCounter">>, PendingSource
                ),
                %% The precheck still sees the pending shape...
                _ = find_finding(dropped_without_bump, Findings),

                %% ...but the live class is exactly as it was.
                ?assertEqual(ModuleBefore, beamtalk_runtime_api:module_name(ClassName)),
                ?assertEqual(
                    [], beamtalk_class_registry:drain_class_warnings_by_names([ClassName])
                ),
                ?assertEqual(false, code:is_loaded(beamtalk_precheck_scratch)),
                Instance = beamtalk_class_dispatch:class_send(ClassName, spawn, []),
                ?assertEqual(7, beamtalk_message_dispatch:send(Instance, count, [])),

                %% The meta the precheck reads off the Core Erlang text
                %% agrees with what the installed module's own
                %% `__beamtalk_meta/0` returns for the shape keys.
                ShapeKeys = [field_types, field_kinds, shape_version, shape_migrations],
                {ok, #{core_erlang := Core}} = beamtalk_compiler:compile(
                    Source, beamtalk_repl_compiler:build_class_indexes()
                ),
                {ok, ParsedMeta} = beamtalk_compiler:class_meta_from_core_erlang(Core),
                ?assertEqual(
                    maps:with(ShapeKeys, ModuleBefore:'__beamtalk_meta'()),
                    maps:with(ShapeKeys, ParsedMeta)
                )
            end)
        ]}}.

%% BT-4285: concurrent prechecks of different pending sources for the same
%% class each see their OWN pending shape. The old scratch-module design
%% loaded every pending compile under one fixed module name behind a
%% `global:trans/3` lock whose LockRequesterId was a constant, so the lock was
%% shared, not exclusive, and two prechecks could read each other's meta.
concurrent_prechecks_each_see_their_own_pending_source_test_() ->
    {timeout, 60,
        {foreach, fun shape_loader_setup/0, fun shape_loader_teardown/1, [
            ?_test(begin
                UniqueId = beamtalk_test_unique:id(),
                Path = filename:join(
                    beamtalk_test_fs:base_dir(),
                    io_lib:format("loader_shape_precheck_concurrent_~s.bt", [UniqueId])
                ),
                Source =
                    <<
                        "Actor subclass: LoaderShapePrecheckConcurrent\n"
                        "  state: count :: Integer = 0\n"
                        "  state: name :: String = \"\"\n"
                    >>,
                ok = file:write_file(Path, Source),
                {ok, _, _State1} = beamtalk_repl_loader:handle_load(
                    Path, state0(), beamtalk_repl_compiler:build_class_indexes()
                ),
                ok = wait_for_shape_capture(<<"LoaderShapePrecheckConcurrent">>),
                Dropping =
                    <<
                        "Actor subclass: LoaderShapePrecheckConcurrent\n"
                        "  state: count :: Integer = 0\n"
                    >>,
                Parent = self(),
                Jobs = lists:append(lists:duplicate(4, [Source, Dropping])),
                Refs = [
                    begin
                        Ref = make_ref(),
                        spawn_link(fun() ->
                            {ok, Fs} = beamtalk_repl_loader_methods:precheck_class_shape(
                                <<"LoaderShapePrecheckConcurrent">>, Pending
                            ),
                            Parent ! {Ref, Fs}
                        end),
                        {Ref, Pending}
                    end
                 || Pending <- Jobs
                ],
                lists:foreach(
                    fun({Ref, Pending}) ->
                        Fs =
                            begin
                                ?awaitMessage({Ref, F}, 30000),
                                F
                            end,
                        case Pending of
                            Source ->
                                ?assertEqual([], Fs);
                            Dropping ->
                                Finding = find_finding(dropped_without_bump, Fs),
                                ?assertEqual([<<"name">>], maps:get(fields, Finding))
                        end
                    end,
                    Refs
                )
            end)
        ]}}.

%% A class never captured this session (no baseline) has nothing to compare
%% against — [], not an error.
precheck_class_shape_with_no_baseline_reports_nothing_test_() ->
    {foreach, fun shape_loader_setup/0, fun shape_loader_teardown/1, [
        ?_test(begin
            {ok, Findings} = beamtalk_repl_loader_methods:precheck_class_shape(
                <<"NeverCapturedClassXyz">>,
                <<"Actor subclass: NeverCapturedClassXyz\n  state: count :: Integer = 0\n">>
            ),
            ?assertEqual([], Findings)
        end)
    ]}.

%% BT-3560 regression: a subclass shadows an ancestor's same-named,
%% same-typed field (`count`). A pending edit drops the subclass's own
%% override, reverting to purely inherited — the field is still covered by
%% the ancestor, so this must report [], never a false `dropped_without_bump`.
%% Before the fix, the precheck derived the ancestor contribution by
%% subtracting the subclass's *previous* own-field keys back out of its
%% flattened shape (`maps:without(maps:keys(PrevOwnShape), PrevShape)`) — but
%% a flattened shape only keeps one value per field name, so once the
%% subclass's own `count` shadowed the ancestor's, the ancestor's `count`
%% contribution was invisible to that subtraction and got wrongly reported as
%% dropped.
precheck_class_shape_does_not_false_positive_on_shadowed_ancestor_field_test_() ->
    {timeout, 30,
        {foreach, fun shape_loader_setup/0, fun shape_loader_teardown/1, [
            ?_test(begin
                UniqueId = beamtalk_test_unique:id(),
                SuperPath = filename:join(
                    beamtalk_test_fs:base_dir(),
                    io_lib:format("loader_shape_ancestor_super_~s.bt", [UniqueId])
                ),
                SubPath = filename:join(
                    beamtalk_test_fs:base_dir(),
                    io_lib:format("loader_shape_ancestor_sub_~s.bt", [UniqueId])
                ),
                SuperSource =
                    <<
                        "Actor subclass: LoaderShapeAncestorSuper\n"
                        "  state: count :: Integer = 0\n"
                    >>,
                %% The subclass shadows the ancestor's `count` field with
                %% its own — same name, same declared type.
                SubSource =
                    <<
                        "LoaderShapeAncestorSuper subclass: LoaderShapeAncestorSub\n"
                        "  state: count :: Integer = 0\n"
                    >>,
                ok = file:write_file(SuperPath, SuperSource),
                {ok, _, State1} = beamtalk_repl_loader:handle_load(
                    SuperPath, state0(), beamtalk_repl_compiler:build_class_indexes()
                ),
                ok = file:write_file(SubPath, SubSource),
                {ok, _, _State2} = beamtalk_repl_loader:handle_load(
                    SubPath, State1, beamtalk_repl_compiler:build_class_indexes()
                ),
                ok = wait_for_shape_capture(<<"LoaderShapeAncestorSub">>),

                %% Pending edit: drop the subclass's own `count` override
                %% entirely — never installed via handle_load/3.
                PendingSource =
                    <<"LoaderShapeAncestorSuper subclass: LoaderShapeAncestorSub\n">>,
                {ok, Findings} = beamtalk_repl_loader_methods:precheck_class_shape(
                    <<"LoaderShapeAncestorSub">>, PendingSource
                ),
                ?assertEqual([], Findings)
            end)
        ]}}.
